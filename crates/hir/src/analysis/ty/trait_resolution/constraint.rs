use crate::core::hir_def::{
    GenericParam, GenericParamOwner, IdentId, ItemKind, PathId, Trait, TraitRefId, TypeBound,
    WhereClauseOwner, scope_graph::ScopeId, types::TypeId as HirTypeId,
};
use crate::hir_def::CallableDef;
use crate::hir_def::ModeMarker;
use common::indexmap::{IndexMap, IndexSet};
use either::Either;

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{PathRes, resolve_path_with_minter},
    ty::{
        binder::Binder,
        const_ty::{ConstBodyLowering, LoweringContext, RebaseConstUseEnv},
        effects::{canonical_effect_identity_for_binding, place_effect_provider_param_index_map},
        fold::TyFoldable,
        instantiate_trait_self,
        normalize::{normalize_from_assumptions, normalize_ty},
        trait_def::{ImplementorOrigin, TraitInstId, resolve_trait_impl_instance},
        trait_lower::{lower_impl_trait, lower_trait_ref, lower_trait_ref_with_minter},
        trait_resolution::{
            PredicateListId, Selection, TraitSolveCx, assoc_type_implied_supertrait_bounds,
        },
        ty_def::{TyBase, TyData, TyId, TyVarSort},
        ty_lower::{collect_generic_params, lower_hir_ty, lower_hir_ty_with_minter},
        unify::InferenceKey,
    },
};
use crate::hir_def::PathKind;

/// Collect provider constraints induced by a function's `uses` clause.
///
/// A trait-key effect bounds its hidden provider type by the trait. A type
/// key's provider has no bound: it is the key's type.
pub(crate) fn collect_func_effect_provider_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    func: crate::hir_def::Func<'db>,
) -> Vec<TraitInstId<'db>> {
    let provider_map = place_effect_provider_param_index_map(db, func);
    let provider_params = CallableDef::Func(func).params(db);
    let scope = func.scope();
    let assumptions = collect_func_decl_constraints(db, func.into(), true)
        .instantiate_identity()
        .extend_all_bounds(db);

    let mut out = Vec::new();
    // The bounds don't depend on the effects' modes.
    for binding in func.effect_requirements(db, func.modes(db)[0]) {
        let Some(provider_idx) = provider_map
            .get(binding.binding_idx as usize)
            .copied()
            .flatten()
        else {
            continue;
        };
        let Some(&provider_ty) = provider_params.get(provider_idx) else {
            continue;
        };

        let identity = canonical_effect_identity_for_binding(db, binding, scope, assumptions, None);

        if let Some(inst) = identity.key_trait {
            out.push(instantiate_trait_self(db, inst, provider_ty).with_mode(db, ModeMarker::None));
        }
    }

    out
}

/// Returns a constraints list which is derived from the given type.
#[salsa::tracked(returns(copy))]
pub(crate) fn ty_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> PredicateListId<'db> {
    let (base, args) = ty.decompose_ty_app(db);
    let (params, base_constraints) = match base.data(db) {
        TyData::TyBase(TyBase::Adt(adt)) => (
            adt.params(db),
            collect_constraints(db, adt.as_generic_param_owner(db)),
        ),
        TyData::TyBase(TyBase::Func(func_def)) => (
            func_def.params(db),
            collect_func_def_constraints(db, *func_def, true),
        ),
        _ => {
            return PredicateListId::empty_list(db);
        }
    };

    let mut args = args.to_vec();

    // Generalize unbound type parameters.
    for &arg in params.iter().skip(args.len()) {
        let key = InferenceKey(args.len() as u32, Default::default());
        let ty_var = if let Some(const_ty) = arg.const_ty_ty(db) {
            TyId::const_ty_var(db, const_ty, TyVarSort::General, key)
        } else {
            TyId::ty_var(db, TyVarSort::General, arg.kind(db).clone(), key)
        };
        args.push(ty_var);
    }

    base_constraints.instantiate(db, &args)
}

/// Collect super traits of the given trait.
/// The returned trait ref is bound by the given trait's generic parameters.
#[salsa::tracked]
pub fn super_trait_cycle<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
) -> Option<Vec<Trait<'db>>> {
    super_trait_cycle_impl(db, trait_, &[])
}

pub fn super_trait_cycle_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    chain: &[Trait<'db>],
) -> Option<Vec<Trait<'db>>> {
    if chain.contains(&trait_) {
        return Some(chain.to_vec());
    }
    let bounds = trait_.super_traits(db);
    if bounds.is_empty() {
        return None;
    }

    let chain = [chain, &[trait_]].concat();
    for t in bounds {
        if let Some(cycle) = super_trait_cycle_impl(db, t.skip_binder().def(db), &chain)
            && cycle.contains(&trait_)
        {
            return Some(cycle.clone());
        }
    }
    None
}

#[salsa::tracked(returns(copy), cycle_initial=collect_func_def_constraints_cycle_initial)]
pub(crate) fn collect_func_decl_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    func: CallableDef<'db>,
    include_parent: bool,
) -> Binder<'db, PredicateListId<'db>> {
    let hir_func = match func {
        CallableDef::Func(func) => func,
        CallableDef::VariantCtor(var) if include_parent => {
            return collect_constraints(db, var.enum_.into());
        }
        CallableDef::VariantCtor(var) => {
            return Binder::bind(var.enum_.into(), PredicateListId::empty_list(db));
        }
        CallableDef::StructCtor(s) if include_parent => {
            return collect_constraints(db, s.into());
        }
        CallableDef::StructCtor(s) => {
            return Binder::bind(s.into(), PredicateListId::empty_list(db));
        }
    };

    let bounds = callable_bounds(db, func.generic_owner());
    let pairs = if include_parent {
        &bounds.pairs[..]
    } else {
        &bounds.pairs[bounds.inherited..]
    };
    Binder::bind(
        hir_func.into(),
        PredicateListId::new(db, pairs.iter().map(|&(inst, _)| inst).collect::<Vec<_>>()),
    )
}

/// The context in which the implementation method is available. A method's
/// own requirements cannot serve as evidence that it refines the trait.
pub(crate) fn inherited_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    func: CallableDef<'db>,
) -> PredicateListId<'db> {
    let bounds = callable_bounds(db, func.generic_owner());
    PredicateListId::new(
        db,
        bounds.pairs[..bounds.inherited]
            .iter()
            .map(|&(inst, _)| inst)
            .collect::<Vec<_>>(),
    )
}

/// The constraints enforced on a call to `func` (parent constraints first,
/// then the function's own — the list `collect_func_decl_constraints(..,
/// true)` interns, in the same order), each paired with the written bound it
/// was collected from.
pub(crate) fn collect_func_decl_constraint_pairs<'db>(
    db: &'db dyn HirAnalysisDb,
    func: CallableDef<'db>,
) -> Vec<(TraitInstId<'db>, PredicateSource<'db>)> {
    callable_bounds(db, func.generic_owner()).pairs.clone()
}

pub(crate) fn pending_callable_bound<'db>(
    db: &'db dyn HirAnalysisDb,
    func: CallableDef<'db>,
) -> Option<super::PendingReason> {
    callable_bounds(db, func.generic_owner()).pending
}

// Lower the method and its parent together. A missing predicate cannot be
// recovered from a list containing only the successfully resolved bounds.
#[salsa::tracked(cycle_initial=bounds_initial)]
fn callable_bounds<'db>(db: &'db dyn HirAnalysisDb, owner: GenericParamOwner<'db>) -> Bounds<'db> {
    let GenericParamOwner::Func(hir_func) = owner else {
        return decl_bounds(db, owner).clone();
    };
    let parent = match hir_func.scope().parent_item(db) {
        Some(ItemKind::Trait(trait_)) => decl_bounds(db, trait_.into()),
        Some(ItemKind::Impl(impl_)) => decl_bounds(db, impl_.into()),
        Some(ItemKind::ImplTrait(impl_trait)) => {
            let parent = decl_bounds(db, impl_trait.into());
            if lower_impl_trait(db, impl_trait).is_none() {
                let mut bounds = decl_bounds(db, owner).clone();
                bounds.pending = bounds.pending.max(parent.pending);
                return bounds;
            }
            parent
        }
        _ => return decl_bounds(db, owner).clone(),
    };
    let mut bounds =
        collect_decl_constraint_pairs_impl(db, owner, &parent.pairs, &LoweringContext::new());
    bounds.pending = bounds.pending.max(parent.pending);
    bounds
}

#[salsa::tracked(returns(copy), cycle_initial=collect_func_def_constraints_cycle_initial)]
pub(crate) fn collect_func_def_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    func: CallableDef<'db>,
    include_parent: bool,
) -> Binder<'db, PredicateListId<'db>> {
    let CallableDef::Func(hir_func) = func else {
        return collect_func_decl_constraints(db, func, include_parent);
    };

    let mut predicates: IndexSet<_> = collect_func_decl_constraints(db, func, include_parent)
        .instantiate_identity()
        .list(db)
        .iter()
        .copied()
        .collect();
    for inst in collect_func_effect_provider_constraints(db, hir_func) {
        predicates.insert(inst);
    }

    Binder::bind(
        hir_func.into(),
        PredicateListId::new(db, predicates.into_iter().collect::<Vec<_>>()),
    )
}

fn collect_func_def_constraints_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    func: CallableDef<'db>,
    _include_parent: bool,
) -> Binder<'db, PredicateListId<'db>> {
    Binder::bind(func.generic_owner(), PredicateListId::empty_list(db))
}

/// Where a collected predicate was written. Recorded during constraint
/// collection so diagnostics can point at the originating bound without
/// re-deriving it from a list index: the final list is parent-first,
/// deduplicated, and resolution-ordered, so indices don't map back to
/// written bounds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum PredicateSource<'db> {
    /// The binder is implicit for a trait's Self. The other location is the
    /// Fe source of the default, possibly in a different ingot.
    Default {
        owner: GenericParamOwner<'db>,
        ast_idx: Option<usize>,
        origin: crate::analysis::ty::ownership::DefaultBound<'db>,
    },
    GenericParam {
        owner: GenericParamOwner<'db>,
        ast_idx: usize,
        bound_idx: usize,
    },
    WherePredicate {
        owner: WhereClauseOwner<'db>,
        pred_idx: usize,
        bound_idx: usize,
    },
}

#[salsa::tracked(returns(copy), cycle_initial=collect_constraints_cycle_initial)]
pub(crate) fn collect_decl_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Binder<'db, PredicateListId<'db>> {
    Binder::bind(
        owner,
        PredicateListId::new(
            db,
            decl_constraint_pairs(db, owner)
                .iter()
                .map(|(inst, _)| *inst)
                .collect::<Vec<_>>(),
        ),
    )
}

/// Declared constraints of `owner` paired with the bound each was collected
/// from. The key sequence is exactly the `PredicateListId` order.
pub(crate) fn decl_constraint_pairs<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> &'db Vec<(TraitInstId<'db>, PredicateSource<'db>)> {
    &decl_bounds(db, owner).pairs
}

pub(crate) fn decl_bounds_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Option<super::PendingReason> {
    decl_bounds(db, owner).pending
}

#[salsa::tracked(cycle_initial=bounds_initial)]
fn decl_bounds<'db>(db: &'db dyn HirAnalysisDb, owner: GenericParamOwner<'db>) -> Bounds<'db> {
    collect_decl_constraint_pairs_impl(db, owner, &[], &LoweringContext::new())
}

#[derive(Clone, Debug, PartialEq, Eq, Default, salsa::SalsaValue)]
struct Bounds<'db> {
    // The parent contributes a prefix, even after const-use rebasing.
    // Ownership of a requirement is independent of its diagnostic span.
    inherited: usize,
    pairs: Vec<(TraitInstId<'db>, PredicateSource<'db>)>,
    pending: Option<super::PendingReason>,
}

fn bounds_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: GenericParamOwner<'db>,
) -> Bounds<'db> {
    Bounds::default()
}

#[salsa::tracked(cycle_initial=bounds_initial)]
fn candidate_decl_constraint_pairs<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Bounds<'db> {
    let parent = match owner {
        GenericParamOwner::Func(func) if func.is_associated_func(db) => owner.parent(db),
        _ => None,
    }
    .map(|parent| candidate_decl_constraint_pairs(db, parent));
    let initial = parent
        .as_ref()
        .map(|parent| parent.pairs.as_slice())
        .unwrap_or_default();
    let mut bounds =
        collect_decl_constraint_pairs_impl(db, owner, initial, &LoweringContext::deferred());
    bounds.pending = bounds
        .pending
        .or_else(|| parent.and_then(|parent| parent.pending));
    bounds
}

pub(crate) fn candidate_bounds_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Option<super::PendingReason> {
    candidate_decl_constraint_pairs(db, owner).pending
}

fn collect_decl_constraint_pairs_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    initial: &[(TraitInstId<'db>, PredicateSource<'db>)],
    lowering_cx: &LoweringContext<'db>,
) -> Bounds<'db> {
    let mut deferred: Vec<Deferred<'db>> = Vec::new();
    let owner_scope = owner.scope();

    // Elaborate defaults on declarations only. The resulting predicates
    // follow the same substitution and deduplication path as written bounds.
    let mut all_predicates: IndexMap<TraitInstId<'db>, PredicateSource<'db>> =
        initial.iter().copied().collect();
    use crate::analysis::ty::ownership;
    let defaults = ownership::defaults(db, owner);
    let mut add_default = |ty, binder, ast_idx| {
        for origin in defaults.for_binder(binder) {
            let inst = TraitInstId::new_simple(db, origin.marker, vec![ty]);
            all_predicates
                .entry(inst)
                .or_insert(PredicateSource::Default {
                    owner,
                    ast_idx,
                    origin,
                });
        }
    };
    if let GenericParamOwner::Trait(trait_) = owner {
        add_default(trait_.self_param(db), ownership::Binder::SelfType, None);
    }
    // Generic parameter bounds
    let param_set = collect_generic_params(db, owner);
    for view in owner.params(db) {
        let GenericParam::Type(hir_param) = view.param else {
            continue;
        };
        let Some(ty) = param_set.param_by_original_idx(db, view.idx) else {
            continue;
        };
        add_default(
            ty,
            ownership::Binder::Parameter(view.idx),
            Some(view.ast_idx),
        );
        for (bound_idx, bound) in hir_param.bounds.iter().enumerate() {
            if let TypeBound::Trait(trait_ref, mode) = bound {
                deferred.push(Deferred {
                    bound_ty: Either::Right(ty),
                    trait_ref: *trait_ref,
                    mode: *mode,
                    scope: owner_scope,
                    source: PredicateSource::GenericParam {
                        owner,
                        ast_idx: view.ast_idx,
                        bound_idx,
                    },
                });
            }
        }
    }

    // Where-clause predicates (directly over HIR)
    //
    // We intentionally operate on the raw where-clause HIR here rather than the
    // semantic view helpers to avoid re-entering constraint collection via
    // `constraints_for`. This keeps the fixed-point iteration semantics
    // identical to the legacy implementation while the semantic layer remains
    // the main traversal API for other callers.
    if let Some(w_owner) = owner.where_clause_owner() {
        let where_clause = w_owner.where_clause(db);
        for (pred_idx, pred) in where_clause.type_predicates(db) {
            let Some(hir_ty) = pred.ty.to_opt() else {
                continue;
            };

            // Filter out super-trait constraints on `Self`; those are handled
            // in `collect_super_traits`.
            if hir_ty.is_self_ty(db) && matches!(owner, GenericParamOwner::Trait(_)) {
                continue;
            }

            for (bound_idx, bound) in pred.bounds.iter().enumerate() {
                if let TypeBound::Trait(trait_ref, mode) = *bound {
                    deferred.push(Deferred {
                        bound_ty: Either::Left(hir_ty),
                        trait_ref,
                        mode,
                        scope: owner_scope,
                        source: PredicateSource::WherePredicate {
                            owner: w_owner,
                            pred_idx,
                            bound_idx,
                        },
                    });
                }
            }
        }
    }

    let mut saw_pending = None;
    // fixed-point iteration over deferred predicates
    while !deferred.is_empty() {
        let assumptions =
            PredicateListId::new(db, all_predicates.keys().copied().collect::<Vec<_>>());

        let before = deferred.len();
        deferred.retain(|p| {
            match try_resolve_type_bound(db, p, assumptions, lowering_cx, &mut saw_pending) {
                Some(inst) => {
                    let source = all_predicates.entry(inst).or_insert(p.source);
                    // Prefer a written location within the same declaration. A
                    // method repeating a parent requirement still inherits it.
                    if matches!(*source, PredicateSource::Default { owner: declared, .. } if declared == owner) {
                        *source = p.source;
                    }
                    false
                }
                None => true,
            }
        });
        if deferred.len() == before {
            break;
        }
    }

    // A const use in a bound records the constraints it was solved under,
    // which include this very list while a cycle computes it, so recording
    // them makes every iteration differ from the last and the cycle never
    // settles. A use keeps the list's predicates its parameters reach, with
    // the uses inside them in their comparison form instead: that cannot
    // refer back to the list, and it holds the bounds, such as an enclosing
    // item's `T: Gate<{ T::W }>`, that select the use's implementation once
    // the list is instantiated.
    let mut rebase = RebaseConstUseEnv::stored(db, all_predicates.keys().copied());
    let mut rebased = IndexMap::new();
    let mut inherited = 0;
    for (idx, (inst, source)) in all_predicates.into_iter().enumerate() {
        rebased
            .entry(inst.fold_with(db, &mut rebase))
            .or_insert(source);
        if idx < initial.len() {
            inherited = rebased.len();
        }
    }
    Bounds {
        inherited,
        pairs: rebased.into_iter().collect(),
        pending: saw_pending,
    }
}

fn collect_constraints_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    owner: GenericParamOwner<'db>,
) -> Binder<'db, PredicateListId<'db>> {
    Binder::bind(owner, PredicateListId::empty_list(db))
}

#[salsa::tracked(returns(copy), cycle_initial=collect_constraints_cycle_initial)]
pub fn collect_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Binder<'db, PredicateListId<'db>> {
    match owner {
        GenericParamOwner::Func(func) => collect_func_def_constraints(db, func.into(), true),
        _ => collect_decl_constraints(db, owner),
    }
}

#[salsa::tracked(returns(copy), cycle_initial=collect_constraints_cycle_initial)]
pub(crate) fn collect_candidate_constraints<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Binder<'db, PredicateListId<'db>> {
    Binder::bind(
        owner,
        PredicateListId::new(
            db,
            candidate_decl_constraint_pairs(db, owner)
                .pairs
                .iter()
                .map(|(inst, _)| *inst)
                .collect::<Vec<_>>(),
        ),
    )
}

struct Deferred<'db> {
    bound_ty: Either<HirTypeId<'db>, TyId<'db>>,
    trait_ref: TraitRefId<'db>,
    /// The modes the bound grants the trait's `mut?` methods at.
    mode: ModeMarker,
    scope: ScopeId<'db>,
    source: PredicateSource<'db>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum AssocItemPathRes<'db> {
    Found(TraitInstId<'db>, usize),
    Ambiguous(Vec<TraitInstId<'db>>),
    NotFound,
}

fn canonical_row_inst<'db>(db: &'db dyn HirAnalysisDb, inst: TraitInstId<'db>) -> TraitInstId<'db> {
    TraitInstId::new(
        db,
        inst.def(db),
        inst.args(db).to_vec(),
        IndexMap::new(),
        ModeMarker::None,
    )
}

/// If `binding_ident` names a trait-keyed effect parameter of the enclosing
/// function, returns its provider type parameter and the expanded trait bounds
/// induced by that effect binding (`stage: mut Send<Blur>` -> `Send<stage, Blur>`).
fn effect_binding_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    binding_ident: IdentId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Option<(TyId<'db>, PredicateListId<'db>)> {
    let ItemKind::Func(func) = scope.item() else {
        return None;
    };
    let provider_map = place_effect_provider_param_index_map(db, func);
    let provider_params = CallableDef::Func(func).params(db);
    let mut matched_provider = None;
    let mut bounds = Vec::new();
    for effect in func.effect_params(db) {
        if effect.name(db) != Some(binding_ident) {
            continue;
        }
        let Some(provider_idx) = provider_map.get(effect.index()).copied().flatten() else {
            continue;
        };
        let Some(&provider_ty) = provider_params.get(provider_idx) else {
            continue;
        };
        matched_provider.get_or_insert(provider_ty);
        let Some(key_path) = effect.key_path(db) else {
            continue;
        };
        if let Ok(PathRes::Trait(trait_inst)) =
            resolve_path_with_minter(db, key_path, func.scope(), assumptions, false, lowering_cx)
        {
            let trait_inst = normalize_from_assumptions(db, trait_inst, func.scope(), assumptions);
            bounds.push(
                instantiate_trait_self(db, trait_inst, provider_ty).with_mode(db, ModeMarker::None),
            );
        }
    }
    let provider_ty = matched_provider?;
    Some((
        provider_ty,
        PredicateListId::new(db, bounds).extend_all_bounds(db),
    ))
}

/// The trait instance and item a path names, among the items `item` finds
/// in a trait by name: `<A as Trait>::I` directly, `I` or `Self::I` in a trait
/// or an implementation of one (or one of its supertraits), and `X::I` for a
/// type `X` or trait-keyed effect binding `stage` bounded by traits defining
/// `I`. Reports ambiguity when multiple in-scope bounds define `I`.
pub(crate) fn resolve_assoc_item_path<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
    item: impl Fn(Trait<'db>, IdentId<'db>) -> Option<usize>,
) -> AssocItemPathRes<'db> {
    if !path.generic_args(db).is_empty(db) {
        return AssocItemPathRes::NotFound;
    }
    let Some(name) = path.ident(db).to_opt() else {
        return AssocItemPathRes::NotFound;
    };
    let own = enclosing_trait_inst(db, scope);
    let mut extra_bounds = None;
    let self_ty = match path.parent(db) {
        None => match own {
            Some(inst) => inst.self_ty(db),
            None => return AssocItemPathRes::NotFound,
        },
        Some(parent) => {
            match resolve_path_with_minter(db, parent, scope, assumptions, false, lowering_cx) {
                Ok(PathRes::Ty(ty)) if let TyData::QualifiedTy(trait_inst) = ty.data(db) => {
                    return match item(trait_inst.def(db), name) {
                        Some(idx) => AssocItemPathRes::Found(*trait_inst, idx),
                        None => AssocItemPathRes::NotFound,
                    };
                }
                Ok(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) => ty,
                Err(_) => {
                    if let PathKind::QualifiedType { type_, trait_ } = parent.kind(db)
                        && let crate::hir_def::TypeKind::Path(crate::hir_def::Partial::Present(
                            ty_path,
                        )) = type_.data(db)
                        && ty_path.parent(db).is_none()
                        && ty_path.generic_args(db).is_empty(db)
                        && let Some(binding_ident) = ty_path.ident(db).to_opt()
                        && let Some((provider_ty, _)) = effect_binding_bounds(
                            db,
                            scope,
                            binding_ident,
                            assumptions,
                            lowering_cx,
                        )
                    {
                        let lowered = match lowering_cx.const_bodies() {
                            ConstBodyLowering::Eager => {
                                lower_trait_ref(db, provider_ty, trait_, scope, assumptions, None)
                            }
                            ConstBodyLowering::Deferred => lower_trait_ref_with_minter(
                                db,
                                provider_ty,
                                trait_,
                                scope,
                                assumptions,
                                None,
                                lowering_cx,
                            ),
                        };
                        return match lowered {
                            Ok(inst) => match item(inst.def(db), name) {
                                Some(idx) => AssocItemPathRes::Found(inst, idx),
                                None => AssocItemPathRes::NotFound,
                            },
                            Err(_) => AssocItemPathRes::NotFound,
                        };
                    }
                    if parent.parent(db).is_none()
                        && parent.generic_args(db).is_empty(db)
                        && let Some(binding_ident) = parent.ident(db).to_opt()
                        && let Some((provider_ty, binding_bounds)) = effect_binding_bounds(
                            db,
                            scope,
                            binding_ident,
                            assumptions,
                            lowering_cx,
                        )
                    {
                        extra_bounds = Some(binding_bounds);
                        provider_ty
                    } else {
                        return AssocItemPathRes::NotFound;
                    }
                }
                _ => return AssocItemPathRes::NotFound,
            }
        }
    };
    if path.parent(db).is_none_or(|parent| parent.is_self_ty(db))
        && let Some(own_inst) = own
        && own_inst.self_ty(db) == self_ty
        && let Some(idx) = item(own_inst.def(db), name)
    {
        return AssocItemPathRes::Found(own_inst, idx);
    }
    let own_inst = own;
    let own = own.map(|inst| PredicateListId::new(db, vec![inst]).extend_all_bounds(db));
    let bounds = assumptions.extend_all_bounds(db);
    let lists = if path.parent(db).is_none_or(|parent| parent.is_self_ty(db)) {
        [own, Some(bounds), None]
    } else {
        [extra_bounds, Some(bounds), own]
    };
    let mut candidates = indexmap::IndexSet::new();
    for list in lists.into_iter().flatten() {
        let norm_assumptions = if list == bounds {
            bounds
        } else {
            PredicateListId::new(
                db,
                bounds
                    .list(db)
                    .iter()
                    .chain(list.list(db).iter())
                    .copied()
                    .collect::<Vec<_>>(),
            )
        };
        let norm_self_ty = normalize_ty(db, self_ty, scope, norm_assumptions);
        for inst in list.list(db).iter().copied() {
            let inst = inst.normalize(db, scope, norm_assumptions);
            if inst.self_ty(db) != self_ty && inst.self_ty(db) != norm_self_ty {
                continue;
            }
            let Some(idx) = item(inst.def(db), name) else {
                continue;
            };
            candidates.insert((canonical_row_inst(db, inst), idx));
        }
        if !candidates.is_empty() {
            break;
        }
    }
    if let TyData::AssocTy(assoc_ty) = self_ty.data(db) {
        let check_assumptions = match own_inst {
            Some(inst) => assumptions.merge(db, PredicateListId::new(db, vec![inst])),
            None => assumptions,
        };
        let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(check_assumptions);
        if matches!(
            resolve_trait_impl_instance(db, solve_cx, assoc_ty.trait_.as_predicate(db)),
            Selection::Unique(resolved)
                if matches!(resolved.selected().origin(db), ImplementorOrigin::Assumption)
        ) {
            let norm_assumptions = check_assumptions.extend_all_bounds(db);
            let norm_self_ty = normalize_ty(db, self_ty, scope, norm_assumptions);
            let owner_trait = assoc_ty.trait_.def(db);
            candidates.extend(
                assoc_type_implied_supertrait_bounds(db, owner_trait, assoc_ty.name)
                    .list(db)
                    .iter()
                    .copied()
                    .map(|bound| {
                        let bound_inst = Binder::bind(owner_trait.into(), bound)
                            .instantiate(db, assoc_ty.trait_.args(db));
                        normalize_from_assumptions(db, bound_inst, scope, norm_assumptions)
                    })
                    .filter(|inst| inst.self_ty(db) == self_ty || inst.self_ty(db) == norm_self_ty)
                    .filter_map(|inst| {
                        Some((canonical_row_inst(db, inst), item(inst.def(db), name)?))
                    }),
            );
        }
    }
    match candidates.len() {
        0 => AssocItemPathRes::NotFound,
        1 => AssocItemPathRes::Found(candidates[0].0, candidates[0].1),
        _ => AssocItemPathRes::Ambiguous(candidates.into_iter().map(|(inst, _)| inst).collect()),
    }
}

/// The trait instance whose items `scope` names unqualified: that of the
/// trait whose definition it is in, or the one the implementation it is in
/// implements.
fn enclosing_trait_inst<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Option<TraitInstId<'db>> {
    let mut item = Some(scope.item());
    while let Some(current) = item {
        match current {
            ItemKind::Trait(trait_def) => {
                return Some(TraitInstId::new_simple(
                    db,
                    trait_def,
                    trait_def.params(db).to_vec(),
                ));
            }
            ItemKind::ImplTrait(impl_trait) => {
                return impl_trait.candidate_trait_inst_result(db).ok();
            }
            ItemKind::Impl(_) => return None,
            _ => {}
        }
        item = current.scope().parent_item(db);
    }
    None
}

fn try_resolve_type_bound<'db>(
    db: &'db dyn HirAnalysisDb,
    deferred: &Deferred<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
    pending: &mut Option<super::PendingReason>,
) -> Option<TraitInstId<'db>> {
    let ty = match deferred.bound_ty {
        Either::Left(hir_ty) => {
            let ty = match lowering_cx.const_bodies() {
                ConstBodyLowering::Eager => lower_hir_ty(db, hir_ty, deferred.scope, assumptions),
                ConstBodyLowering::Deferred => {
                    lower_hir_ty_with_minter(db, hir_ty, deferred.scope, assumptions, lowering_cx)
                }
            };
            if ty.has_invalid(db) {
                if let Some(reason) = crate::analysis::ty::visitor::pending_reason(db, ty) {
                    pending.get_or_insert(match reason {
                        super::PendingReason::GeneratedModule => super::PendingReason::AuthoredImpl,
                        other => other,
                    });
                }
                return None;
            }
            ty
        }
        Either::Right(ty) => ty,
    };

    match lowering_cx.const_bodies() {
        ConstBodyLowering::Eager => lower_trait_ref(
            db,
            ty,
            deferred.trait_ref,
            deferred.scope,
            assumptions,
            None,
        ),
        ConstBodyLowering::Deferred => lower_trait_ref_with_minter(
            db,
            ty,
            deferred.trait_ref,
            deferred.scope,
            assumptions,
            None,
            lowering_cx,
        ),
    }
    .inspect(|&inst| {
        if let Some(reason) = crate::analysis::ty::visitor::pending_reason(db, inst) {
            pending.get_or_insert(match reason {
                super::PendingReason::GeneratedModule => super::PendingReason::AuthoredImpl,
                other => other,
            });
        }
    })
    .inspect_err(|e| {
        if e.is_pending() {
            pending.get_or_insert(super::PendingReason::AuthoredImpl);
        }
    })
    .ok()
    .map(|inst| inst.with_mode(db, deferred.mode))
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;

    use super::*;
    use crate::analysis::ty::{GoalSatisfiability, TraitSolveCx, is_goal_satisfiable};
    use crate::test_db::HirAnalysisTestDb;

    fn find_func<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: crate::hir_def::TopLevelMod<'db>,
        func_name: &str,
    ) -> crate::hir_def::Func<'db> {
        top_mod
            .children_non_nested(db)
            .find_map(|item| match item {
                ItemKind::Func(func)
                    if func
                        .name(db)
                        .to_opt()
                        .is_some_and(|name| name.data(db) == func_name) =>
                {
                    Some(func)
                }
                _ => None,
            })
            .expect("missing function")
    }

    fn find_trait<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: crate::hir_def::TopLevelMod<'db>,
        trait_name: &str,
    ) -> Trait<'db> {
        top_mod
            .children_non_nested(db)
            .find_map(|item| match item {
                ItemKind::Trait(trait_)
                    if trait_
                        .name(db)
                        .to_opt()
                        .is_some_and(|name| name.data(db) == trait_name) =>
                {
                    Some(trait_)
                }
                _ => None,
            })
            .expect("missing trait")
    }

    #[test]
    fn source_and_full_parameters_keep_their_declared_scope() {
        use crate::analysis::ty::ty_def::TyData;
        use crate::analysis::ty::ty_lower::{
            collect_generic_params, collect_source_generic_params,
        };
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("generic_scope_with_effect.fe"),
            r#"
trait Value { type Output }
trait Marker {}
trait Effect { fn act(self) }
fn inspect<A, B>(a: A, b: B) uses (effect: Effect)
where A: Value, A::Output: Marker, B: Value, B::Output: Marker
{}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let func = find_func(&db, top_mod, "inspect");
        let owner = GenericParamOwner::Func(func);
        let source = collect_source_generic_params(&db, owner);
        let full = collect_generic_params(&db, owner);
        assert!(
            full.offset_to_explicit_params_position(&db)
                > source.offset_to_explicit_params_position(&db)
        );
        for set in [source, full] {
            for (index, ty) in set.explicit_params(&db).iter().enumerate() {
                let TyData::TyParam(param) = ty.data(&db) else {
                    panic!("expected type parameter")
                };
                assert_eq!(param.original_idx(&db), index);
                assert_eq!(
                    param.scope(&db),
                    ScopeId::GenericParam(func.into(), index as u16)
                );
            }
        }
    }

    #[test]
    fn repeating_an_inherited_bound_does_not_strengthen_a_method() {
        use crate::analysis::initialize_analysis_pass;
        use crate::test_db::format_diagnostics;

        for (policy, bound) in [
            ("core::marker::Droppable", "Droppable"),
            ("core::marker::Clearable", "Clearable"),
            (
                "core::marker::Droppable, core::marker::Clearable",
                "Droppable + Clearable",
            ),
        ] {
            for (parent, stricter) in [
                (String::new(), false),
                (format!(": {bound}"), false),
                (format!(": ?{}", bound.replace(" + ", " + ?")), true),
            ] {
                let source = format!(
                    r#"#![default_bounds({policy})]
use core::marker::Clearable
trait Relay<T{parent}> {{
    fn relay(_ value: own T) -> T
}}
impl<T{parent}> Relay<T> for u8 {{
    fn relay(_ value: own T) -> T where T: {bound} {{ value }}
}}
"#
                );
                let mut db = HirAnalysisTestDb::default();
                let file = db.new_stand_alone("relay.fe".into(), &source);
                let (module, _) = db.top_mod(file);
                let diagnostics = initialize_analysis_pass().run_on_module(&db, module);
                let report = format_diagnostics(&db, &diagnostics);
                if stricter {
                    assert!(
                        report.contains("method has stricter bounds"),
                        "{source}\n{report}"
                    );
                } else {
                    assert!(report.is_empty(), "{source}\n{report}");
                }
                let method = module.all_impl_traits(&db)[0].methods(&db).next().unwrap();
                let local = collect_func_decl_constraints(&db, CallableDef::Func(method), false)
                    .instantiate_identity();
                let markers: Vec<_> = local
                    .list(&db)
                    .iter()
                    .map(|inst| inst.def(&db).name(&db).to_opt().unwrap().data(&db).as_str())
                    .collect();
                let expected: Vec<_> = bound.split(" + ").filter(|_| stricter).collect();
                assert_eq!(markers, expected, "{source}");
            }
        }
    }

    #[test]
    fn method_default_bound_labels_the_parameter_after_kind_binders() {
        use crate::span::LazySpan;

        let mut db = HirAnalysisTestDb::default();
        let source = r#"#![default_bounds(core::marker::Droppable)]
trait Relay<kind K, X: (K), T> {
    fn relay(_ value: own T) -> T
}
"#;
        let file = db.new_stand_alone("relay.fe".into(), source);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let method = find_trait(&db, module, "Relay")
            .methods(&db)
            .next()
            .unwrap();
        let pairs = collect_func_decl_constraint_pairs(&db, CallableDef::Func(method));
        let labels: Vec<_> = pairs
            .into_iter()
            .filter_map(|(_, predicate)| {
                let PredicateSource::Default {
                    owner,
                    ast_idx: Some(idx),
                    ..
                } = predicate
                else {
                    return None;
                };
                let span = owner
                    .params_span()
                    .param(idx)
                    .into_type_param()
                    .name()
                    .resolve(&db)
                    .unwrap();
                Some(&source[std::ops::Range::<usize>::from(span.range)])
            })
            .collect();
        assert_eq!(labels, ["T"]);
    }

    #[test]
    fn method_where_clause_resolves_with_parent_constraints() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("method_where_clause_resolves_with_parent_constraints.fe"),
            r#"
trait Decoder<A> {}

trait Abi {
    type Decoder: * -> *
}

fn needs_decoder<A, D>()
where D: Decoder<A>
{}

trait Decode<A: Abi> {
    fn decode_from<I>()
        where A::Decoder<I>: Decoder<A>
    {
        needs_decoder<A, A::Decoder<I>>()
    }
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }

    #[test]
    fn effect_constraints_canonicalize_omitted_const_expr_defaults() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("effect_constraints_canonicalize_omitted_const_expr_defaults.fe"),
            r#"
const fn plus1(_ x: usize) -> usize {
    x + 1
}

trait Cap<T> {}

struct Slot<const N: usize, const M: usize = plus1(N)> {}

fn f() uses (cap: Cap<Slot<4>>) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let func = find_func(&db, top_mod, "f");
        let cap_trait = find_trait(&db, top_mod, "Cap");
        let constraints = collect_func_effect_provider_constraints(&db, func);
        let cap_inst = constraints
            .into_iter()
            .find(|inst| inst.def(&db) == cap_trait)
            .expect("missing Cap constraint");
        let key_ty = cap_inst.args(&db)[1];
        assert_eq!(key_ty.pretty_print(&db).to_string(), "Slot<4, 5>");
    }

    #[test]
    fn effect_constraints_resolve_assoc_type_keys_and_provider_slots() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("effect_constraints_resolve_assoc_type_keys_and_provider_slots.fe"),
            r#"
trait HasSlot {
    type Assoc
}

trait Cap {}
struct Slot<T, const ROOT: u256> {}

fn f<T>() uses (cap: Cap, slot: T::Assoc)
where
    T: HasSlot<Assoc = Slot<u256, 3>>
{}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let func = find_func(&db, top_mod, "f");
        let provider_map = place_effect_provider_param_index_map(&db, func);
        assert_eq!(provider_map.len(), 2);
        assert!(provider_map[0].is_some(), "missing provider slot for cap");
        assert!(provider_map[1].is_none(), "provider slot for a type key");

        let effect_bindings = func.effect_requirements(&db, None);
        let slot_binding = effect_bindings
            .iter()
            .find(|binding| binding.binding_name.data(&db) == "slot")
            .expect("missing slot binding");
        let key_ty = slot_binding.key.key_ty().expect("missing type effect key");
        let args = key_ty.generic_args(&db);
        assert_eq!(args.len(), 2);
        assert_eq!(args[0], TyId::u256(&db));
        assert!(matches!(args[1].data(&db), TyData::ConstTy(_)));

        let provider_names: Vec<_> = CallableDef::Func(func)
            .params(&db)
            .iter()
            .filter_map(|ty| match ty.data(&db) {
                TyData::TyParam(param) if param.is_effect_provider() => {
                    Some(param.pretty_print(&db))
                }
                _ => None,
            })
            .collect();
        assert_eq!(provider_names, vec!["cap".to_string()]);
    }

    #[test]
    fn function_decl_constraints_instantiate_concrete_abi_trait_args() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("function_decl_constraints_instantiate_concrete_abi_trait_args.fe"),
            r#"
use core::abi::{Decode, Encode}
use std::abi::Sol

fn require_encode<T>() where T: Encode<Sol> {}
fn require_decode<T>() where T: Decode<Sol> {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let require_encode = find_func(&db, top_mod, "require_encode");
        let require_decode = find_func(&db, top_mod, "require_decode");
        let u256_ty = TyId::u256(&db);

        for (label, func) in [("encode", require_encode), ("decode", require_decode)] {
            let constraints =
                collect_func_decl_constraints(&db, func.into(), true).instantiate(&db, &[u256_ty]);
            let goal = *constraints
                .list(&db)
                .first()
                .unwrap_or_else(|| panic!("missing {label} constraint"));
            let solve_cx = TraitSolveCx::new(&db, func.scope());
            match is_goal_satisfiable(&db, solve_cx, goal) {
                GoalSatisfiability::Satisfied(_) => {}
                other => panic!(
                    "expected instantiated `{label}` goal `{}` to be satisfiable, got {other:?}",
                    goal.pretty_print(&db, true)
                ),
            }
        }
    }

    #[test]
    fn normalized_equivalent_row_bounds_deduplicate() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("normalized_equivalent_row_bounds.fe"),
            r#"
trait Has {
    type Item
}

trait Row<T> {
    uses E
}

fn use_row<A>() uses A::E
where
    A: Has<Item = u8> + Row<A::Item> + Row<u8>,
{}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }

    #[test]
    fn qualified_row_validates_associated_type_bindings() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("qualified_row_validates_assoc_binding.fe"),
            r#"
pub trait Has {
    type Item
    uses E
}

pub struct S {}

impl Has for S {
    type Item = u32
    uses E = ()
}

fn good_struct() uses (<S as Has<Item = u32>>::E) {}

fn bad_struct() uses (<S as Has<Item = bool>>::E) {}

fn bad_stage() uses (stage: mut Has, <stage as Has<Item = bool>>::E) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let rendered = crate::test_db::format_diagnostics(&db, &db.run_on_top_mod(top_mod));
        assert!(
            rendered.contains("bad_struct") && rendered.contains("bad_stage"),
            "expected unsatisfied qualified binding diagnostics for both struct and stage:\n{rendered}"
        );
        assert!(
            !rendered.contains("good_struct"),
            "did not expect diagnostic on matching good_struct binding:\n{rendered}"
        );
    }
}
