//! Source defaults are predicates of the declaration. A caller, re-export or
//! later instantiation must never apply the calling ingot's default a second time.

use super::{
    diagnostics::{TyDiagCollection, TyLowerDiag},
    provider::authorized_builtin_ingot_view_in_scope,
    trait_resolution::PredicateListId,
    ty_def::Kind,
    ty_lower,
};
use crate::span::DynLazySpan;
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{PathRes, resolve_path},
    },
    hir_def::{
        GenericParam, GenericParamOwner, IngotView, TopLevelMod, Trait, TraitRefId, TypeBound,
        scope_graph::ScopeId,
    },
    lower::{AttrMisuseError, AttrMisuseErrorKind, default_bounds_header},
};
use common::stdlib::{BuiltinLibrary, is_embedded_builtin};
use rustc_hash::{FxHashMap, FxHashSet};

/// Only direct children of the selected library root participate. A module
/// named `prelude` in an application cannot set a dependency's policy.
fn core_module<'db>(
    db: &'db dyn HirAnalysisDb,
    core: IngotView<'db>,
    name: &str,
) -> Option<TopLevelMod<'db>> {
    let root = core.root_mod_at(db);
    core.all_modules_at(db)
        .iter()
        .copied()
        .find(|m| m.name(db).data(db) == name && m.parent(db) == Some(root))
}

fn core_view<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> Option<IngotView<'db>> {
    authorized_builtin_ingot_view_in_scope(db, scope, BuiltinLibrary::Core)
}

/// Bootstrap from authored declarations alone. Resolving a default by proving
/// the trait would depend on the very premises we are collecting.
#[salsa::tracked(returns(ref))]
fn markers<'db>(db: &'db dyn HirAnalysisDb, core: IngotView<'db>) -> Vec<Trait<'db>> {
    let Some(module) = core_module(db, core, "marker") else {
        return Vec::new();
    };
    let mut declarations = FxHashMap::default();
    for &item in module.all_traits(db) {
        if item.scope().parent_module(db) == Some(module.scope())
            && let Some(name) = item.name(db).to_opt()
        {
            declarations
                .entry(name)
                .and_modify(|slot| *slot = None)
                .or_insert(Some(item));
        }
    }
    declarations
        .into_values()
        .flatten()
        .filter(|item| item.is_ownership_marker(db))
        .collect()
}

fn named_marker<'db>(
    db: &'db dyn HirAnalysisDb,
    core: IngotView<'db>,
    name: &str,
) -> Option<Trait<'db>> {
    markers(db, core)
        .iter()
        .copied()
        .find(|item| item.name(db).to_opt().is_some_and(|n| n.data(db) == name))
}

/// Structural disposal is specific to this builtin. Other eligible markers
/// use their own implementation rules.
pub(crate) fn marker<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> Option<Trait<'db>> {
    named_marker(db, core_view(db, scope)?, "Droppable")
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) struct DefaultBound<'db> {
    pub(crate) file: TopLevelMod<'db>,
    pub(crate) entry: usize,
    pub(crate) marker: Trait<'db>,
}

fn policy_file<'db>(db: &'db dyn HirAnalysisDb, ingot: IngotView<'db>) -> Option<TopLevelMod<'db>> {
    let root = ingot.root_mod_at(db);
    if default_bounds_header(db, root).is_some() {
        return Some(root);
    }
    let core = core_view(db, root.scope())?;
    (ingot != core)
        .then(|| core_module(db, core, "prelude"))
        .flatten()
}

#[salsa::tracked(returns(ref))]
fn header_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    file: TopLevelMod<'db>,
) -> Result<Vec<DefaultBound<'db>>, usize> {
    let Some(Ok(header)) = default_bounds_header(db, file) else {
        // The lowering diagnostic for malformed syntax blocks inheritance.
        return Ok(Vec::new());
    };
    let core = core_view(db, file.scope());
    let mut seen = FxHashSet::default();
    let mut bounds = Vec::new();
    for (entry, (name, _)) in header.markers.iter().enumerate() {
        let Some(marker) = core
            .and_then(|core| named_marker(db, core, name))
            .filter(|m| seen.insert(*m))
        else {
            return Err(entry);
        };
        bounds.push(DefaultBound {
            file,
            entry,
            marker,
        });
    }
    Ok(bounds)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum ProviderError {
    Unauthorized,
    Untrusted,
}

/// Check the provider selected by each reachable ingot against this build
/// root. Never consult caller trust when computing an exported signature.
#[salsa::tracked]
fn rejected_provider<'db>(
    db: &'db dyn HirAnalysisDb,
    root: IngotView<'db>,
) -> Option<(IngotView<'db>, ProviderError)> {
    let base = root.ingot(db).base(db);
    if is_embedded_builtin(base) {
        return None;
    }
    let graph = db.dependency_graph();
    if !graph.is_trust_root(db, base) {
        return None;
    }
    let trusted = graph.trusted_ingots_for(db, base);
    let mut todo = vec![root];
    let mut seen = FxHashSet::default();
    while let Some(view) = todo.pop() {
        if !seen.insert(view) {
            continue;
        }
        if let Some(selected) = super::provider::builtin_provider_in_scope(
            db,
            view.root_mod_at(db).scope(),
            BuiltinLibrary::Core,
        ) {
            let core = match selected {
                Ok(core) => core,
                Err(alias) => return Some((alias, ProviderError::Unauthorized)),
            };
            let url = core.ingot(db).base(db);
            if !is_embedded_builtin(url) && !trusted.contains(url) {
                return Some((core, ProviderError::Untrusted));
            }
        }
        todo.extend(
            view.resolved_external_ingots_at(db)
                .iter()
                .map(|(_, dep)| *dep),
        );
    }
    None
}

pub(crate) fn policy_error<'db>(
    db: &'db dyn HirAnalysisDb,
    module: TopLevelMod<'db>,
) -> Option<Box<dyn crate::analysis::diagnostics::DiagnosticVoucher + 'db>> {
    let ingot = module.ingot_view(db);
    let file = if module == ingot.root_mod_at(db) {
        if let Some((provider, reason)) = rejected_provider(db, ingot) {
            return Some(Box::new(
                crate::analysis::diagnostics::RejectedCoreProvider {
                    reason: *reason,
                    root: module,
                    provider: provider.root_mod_at(db),
                },
            ));
        }
        policy_file(db, ingot)?
    } else if core_view(db, module.scope()) == Some(ingot)
        && core_module(db, ingot, "prelude") == Some(module)
    {
        // Check the provider's own prelude before any consumer selects it.
        module
    } else {
        return None;
    };
    let entry = *header_bounds(db, file).as_ref().err()?;
    let header = default_bounds_header(db, file).as_ref()?.as_ref().ok()?;
    Some(Box::new(AttrMisuseError {
        kind: AttrMisuseErrorKind::InvalidForm {
            expected_form: "distinct public, empty, authored traits from the builtin core marker module",
        },
        file: file.file(db),
        primary_range: header.markers[entry].1,
        attr_name: "default_bounds".into(),
        is_inner: true,
        target: "ingot",
        item_name: None,
    }))
}

fn is_marker<'db>(db: &'db dyn HirAnalysisDb, item: Trait<'db>) -> bool {
    core_view(db, item.scope()).is_some_and(|core| markers(db, core).contains(&item))
}

fn resolve_marker<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    reference: TraitRefId<'db>,
) -> Option<Trait<'db>> {
    if !reference
        .generic_args(db)
        .is_some_and(|args| args.is_empty(db))
    {
        return None;
    }
    let path = reference.path(db).to_opt()?;
    let PathRes::Trait(inst) =
        resolve_path(db, path, scope, PredicateListId::empty_list(db), false).ok()?
    else {
        return None;
    };
    let marker = inst.def(db);
    markers(db, core_view(db, scope)?)
        .contains(&marker)
        .then_some(marker)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) enum Binder {
    SelfType,
    Parameter(usize),
    Associated(usize),
}

#[derive(Debug, Clone, Default, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) struct Defaults<'db> {
    additions: Vec<(Binder, DefaultBound<'db>)>,
    pub(crate) diagnostics: Vec<TyDiagCollection<'db>>,
}

impl<'db> Defaults<'db> {
    pub(crate) fn for_binder(
        &self,
        binder: Binder,
    ) -> impl Iterator<Item = DefaultBound<'db>> + '_ {
        self.additions
            .iter()
            .filter_map(move |&(key, bound)| (key == binder).then_some(bound))
    }
}

/// Validate and elaborate the same binder once, including inline and where
/// bounds. Relaxing a marker never removes a written or inherited predicate.
#[salsa::tracked(returns(ref))]
pub(crate) fn defaults<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Defaults<'db> {
    type Written<'db> = Vec<(&'db TypeBound<'db>, DynLazySpan<'db>)>;
    let mut result = Defaults::default();
    // Decoder inputs and log providers on desugared methods are compiler
    // parameters. Quoted Fe declarations still use the receiving policy.
    if let GenericParamOwner::Func(func) = owner
        && matches!(func.origin(db), crate::span::HirOrigin::Desugared(_))
    {
        return result;
    }
    let scope = owner.scope();
    let selected = policy_file(db, scope.ingot_view(db))
        .and_then(|file| header_bounds(db, file).as_ref().ok())
        .map(Vec::as_slice)
        .unwrap_or_default();
    let mut check = |bounds: Written<'db>,
                     binder: Option<Binder>,
                     trait_self: Option<Trait<'db>>| {
        let mut relaxed = FxHashSet::default();
        for (bound, span) in &bounds {
            let TypeBound::Relaxed(r) = bound else {
                continue;
            };
            let reason = if binder.is_none() {
                "a default can only be relaxed on a proper type parameter declared here"
            } else if let Some(marker) = resolve_marker(db, scope, *r) {
                let same = |r| resolve_marker(db, scope, r) == Some(marker);
                if bounds
                    .iter()
                    .any(|(b, _)| matches!(b, TypeBound::Trait(r,_) if same(*r)))
                    || trait_self
                        .is_some_and(|t| t.super_trait_refs(db).any(|tr| same(tr.trait_ref(db))))
                {
                    "a bound and its relaxation cannot be written on the same binder"
                } else {
                    relaxed.insert(marker);
                    continue;
                }
            } else {
                "only an eligible builtin core marker can relax a default"
            };
            result.diagnostics.push(
                TyLowerDiag::InvalidOwnershipBound {
                    span: span.clone(),
                    reason,
                }
                .into(),
            );
        }
        let Some(binder) = binder else { return };
        // Applying the other markers to this marker's Self would make the
        // definitions depend on one another even without an explicit bound.
        if trait_self.is_some_and(|t| is_marker(db, t)) {
            return;
        }
        result.additions.extend(
            selected
                .iter()
                .filter(|bound| !relaxed.contains(&bound.marker))
                .map(|&bound| (binder, bound)),
        );
    };
    let param_set = ty_lower::collect_generic_params(db, owner);
    let mut predicates = FxHashMap::<usize, Written<'db>>::default();
    let mut self_bounds = Written::new();
    if let Some(clause) = owner.where_clause_owner() {
        for pred in clause.clause(db).predicates(db) {
            let bounds = pred
                .hir_pred(db)
                .bounds
                .iter()
                .enumerate()
                .map(|(i, b)| (b, pred.span().bounds().bound(i).into()));
            if pred.is_self_subject(db) {
                self_bounds.extend(bounds);
            } else if let Some(index) = pred.param_original_index(db) {
                predicates.entry(index).or_default().extend(bounds);
            } else {
                check(bounds.collect(), None, None);
            }
        }
    }
    for view in owner.params(db) {
        let GenericParam::Type(param) = view.param else {
            continue;
        };
        let mut bounds = predicates.remove(&view.idx).unwrap_or_default();
        bounds.extend(
            param
                .bounds
                .iter()
                .enumerate()
                .map(|(i, b)| (b, view.span().into_type_param().bounds().bound(i).into())),
        );
        let eligible = param_set
            .param_by_original_idx(db, view.idx)
            .is_some_and(|ty| matches!(ty.kind(db), Kind::Star));
        check(
            bounds,
            eligible.then_some(Binder::Parameter(view.idx)),
            None,
        );
    }
    for bounds in predicates.into_values() {
        check(bounds, None, None);
    }
    if let GenericParamOwner::Trait(t) = owner {
        check(
            self_bounds,
            matches!(t.self_param(db).kind(db), Kind::Star).then_some(Binder::SelfType),
            Some(t),
        );
        for (idx, assoc) in t.assoc_types(db).enumerate() {
            let raw = assoc.bounds_raw(db);
            let eligible = matches!(
                ty_lower::lower_kind_in_bounds(raw).unwrap_or(Kind::Star),
                Kind::Star
            );
            let bounds = raw
                .iter()
                .enumerate()
                .map(|(i, b)| (b, assoc.span().bounds().bound(i).into()))
                .collect();
            check(
                bounds,
                (eligible && !assoc.is_shape(db)).then_some(Binder::Associated(idx)),
                None,
            );
        }
    } else {
        check(self_bounds, None, None);
    }
    result
}
