//! Pending imports and generated implementation locality (SPEC sections 4.3 and 4.4).
use crate::analysis::{
    name_resolution::{NameDerivation, NameResBucket, NameResolutionError, walk_open},
    probe::Choice,
};
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{
            EarlyNameQueryId, NameDomain, NameResKind, QueryDirective,
            path_resolver::resolve_type_path_definition, resolve_query,
        },
        ty::ty_def::{TyBase, TyData, TyId},
    },
    hir_def::{IdentId, ItemKind, Mod, Partial, PathId, Use, UsePathSegment, scope_graph::ScopeId},
    span::HirOrigin,
};
use rustc_hash::{FxHashMap, FxHashSet};

#[derive(Default)]
pub(crate) struct CheckCx<'db> {
    question: Option<(NameDomain, bool)>,
    use_memo: FxHashMap<(Use<'db>, NameDomain), Option<Mod<'db>>>,
    use_visited: FxHashSet<(Use<'db>, NameDomain)>,
}

fn mod_display_name(db: &dyn HirAnalysisDb, m: Mod<'_>) -> String {
    m.name(db)
        .to_opt()
        .map_or_else(|| "<mod>".to_string(), |n| n.data(db).to_string())
}

#[salsa::tracked(returns(ref))]
pub(crate) fn collect_pending_mods<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> Vec<Mod<'db>> {
    let mut out = Vec::new();
    for top_mod in view.module_tree_at(db).all_modules() {
        for item in top_mod.scope_graph(db).items_dfs() {
            if let ItemKind::Mod(m) = item
                && m.is_pending_mod(db)
            {
                out.push(m);
            }
        }
    }
    out
}

fn use_bound_name<'db>(db: &'db dyn HirAnalysisDb, u: Use<'db>) -> Option<IdentId<'db>> {
    if u.is_glob(db) {
        None
    } else if let Some(crate::hir_def::UseAlias::Ident(alias)) =
        u.alias(db).and_then(|a| a.to_opt())
    {
        Some(alias)
    } else {
        u.path(db).to_opt().and_then(|p| {
            p.data(db).last().and_then(|seg| match seg {
                Partial::Present(UsePathSegment::Ident(id)) => Some(*id),
                _ => None,
            })
        })
    }
}

#[derive(Clone, Copy)]
struct PendingImport<'db> {
    pending_mod: Mod<'db>,
    bound_name: Option<IdentId<'db>>, // None => glob import (`*`)
}

/// Returns the pending module that `use_item` crosses into, following
/// intermediate module re-exports (`pub use ...`).
fn use_crosses_pending_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    if let Some(&cached) = cx.use_memo.get(&(use_item, domain)) {
        return cached;
    }
    let is_top = cx.use_visited.is_empty();
    if !cx.use_visited.insert((use_item, domain)) {
        return None;
    }
    let result = use_crosses_pending_mod_uncached(db, use_item, domain, cx);
    // A settled prefix can shadow a pending glob inspected on the way.
    // Its negative answer says nothing about those nested imports.
    if is_top || result.is_some() {
        cx.use_memo.insert((use_item, domain), result);
    }
    if is_top {
        cx.use_visited.clear();
    }
    result
}

fn use_crosses_pending_mod_uncached<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    let path = use_item.path(db).to_opt()?;
    let segs = path.data(db);
    let (last, prefixes) = segs.split_last()?;
    let scope = use_item
        .scope()
        .parent(db)
        .unwrap_or_else(|| use_item.scope());
    if prefixes.is_empty() {
        let Partial::Present(UsePathSegment::Ident(name)) = last else {
            return None;
        };
        return cx
            .lookup(
                db,
                EarlyNameQueryId::new(db, *name, scope, QueryDirective::new()),
                domain,
                true,
            )
            .err();
    }
    let mut cur: Option<PathId<'db>> = None;
    for (idx, seg) in prefixes.iter().enumerate() {
        let Partial::Present(UsePathSegment::Ident(ident)) = seg else {
            break;
        };
        cur = Some(match cur {
            None => PathId::from_ident(db, *ident),
            Some(p) => p.push_ident(db, *ident),
        });
        let Some(prefix) = cur else {
            continue;
        };
        // A block import can shadow a resolved outer prefix. Keep the
        // current traversal so mutually dependent imports terminate.
        if idx == 0
            && let Err(m) = cx.lookup(
                db,
                EarlyNameQueryId::new(db, *ident, scope, QueryDirective::new()),
                NameDomain::TYPE,
                true,
            )
        {
            return Some(m);
        }
        if let Some(NameResKind::Scope(mod_scope)) = resolve_type_path_definition(db, prefix, scope)
        {
            if let ScopeId::Item(ItemKind::Mod(m)) = mod_scope
                && m.is_pending_mod(db)
            {
                return Some(m);
            }
            // Follow re-export chains inside `mod_scope` for the next segment.
            let next_seg = segs.get(idx + 1);
            if let Some(m) = mod_scope_reexport_pending(
                db,
                mod_scope,
                next_seg,
                if idx + 1 == prefixes.len() {
                    domain
                } else {
                    NameDomain::TYPE
                },
                cx,
            ) {
                return Some(m);
            }
        } else if idx == 0 {
            return None;
        }
    }
    None
}

fn mod_scope_reexport_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    next_seg: Option<&Partial<UsePathSegment<'db>>>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    let s_graph = mod_scope.scope_graph(db);
    for child in s_graph.child_items(mod_scope) {
        let ItemKind::Use(u) = child else {
            continue;
        };
        let bound = use_bound_name(db, u);
        let matches = match (bound, next_seg) {
            (None, Some(Partial::Present(UsePathSegment::Ident(want)))) => !explicit(
                resolve_query(
                    db,
                    EarlyNameQueryId::new(
                        db,
                        *want,
                        mod_scope,
                        QueryDirective::new().disallow_lex(),
                    ),
                ),
                domain,
            ),
            (_, Some(Partial::Present(UsePathSegment::Glob))) => true,
            (Some(b), Some(Partial::Present(UsePathSegment::Ident(want)))) => b == *want,
            _ => false,
        };
        if matches && let Some(m) = use_crosses_pending_mod(db, u, domain, cx) {
            return Some(m);
        }
    }
    None
}

fn collect_pending_imports<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    wanted: Option<IdentId<'db>>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Vec<PendingImport<'db>> {
    let mut out = Vec::new();
    let s_graph = mod_scope.scope_graph(db);
    for child in s_graph.child_items(mod_scope) {
        let ItemKind::Use(u) = child else {
            continue;
        };
        let bound_name = use_bound_name(db, u);
        if wanted.is_some() && bound_name.is_some() && wanted != bound_name {
            continue;
        }
        if let Some(pending_mod) = use_crosses_pending_mod(db, u, domain, cx) {
            out.push(PendingImport {
                pending_mod,
                bound_name,
            });
        }
    }
    out
}

/// A sole impl is usable without importing its trait. Only consult this
/// after exhausting the ordinary providers for an unrestricted lookup.
pub(crate) fn may_generate_provider<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> bool {
    let view = scope.ingot_view(db);
    view.stage(db) == common::ingot::Stage::InterfaceInput
        && !collect_pending_mods(db, view).is_empty()
}

/// Check only this frame. Trait visibility owns the enclosing walk.
pub(crate) fn trait_imports<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Result<(), Mod<'db>> {
    if may_generate_provider(db, scope)
        && let Some(import) =
            collect_pending_imports(db, scope, None, NameDomain::TYPE, &mut CheckCx::default())
                .first()
    {
        return Err(import.pending_mod);
    }
    Ok(())
}

fn is_builtin_or_primitive_name(name: &str, domain: NameDomain) -> bool {
    if domain == NameDomain::VALUE {
        return matches!(name, "self" | "true" | "false");
    }
    matches!(
        name,
        "u8" | "u16"
            | "u32"
            | "u64"
            | "u128"
            | "u256"
            | "i8"
            | "i16"
            | "i32"
            | "i64"
            | "i128"
            | "i256"
            | "bool"
            | "usize"
            | "isize"
            | "String"
            | "Self"
            | "self"
            | "super"
            | "ingot"
            | "core"
            | "std"
    )
}

fn explicit(bucket: &NameResBucket<'_>, domain: NameDomain) -> bool {
    bucket.pick(domain).as_ref().is_ok_and(|res| {
        matches!(
            res.derivation,
            NameDerivation::Def | NameDerivation::NamedImported(_)
        )
    })
}

impl<'db> CheckCx<'db> {
    // Each re-export asks a fresh question while sharing the active use edges.
    fn lookup(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        q: EarlyNameQueryId<'db>,
        domain: NameDomain,
        globs: bool,
    ) -> Result<NameResBucket<'db>, Mod<'db>> {
        let saved = self.question.replace((domain, globs));
        let result = walk_open(db, q, self);
        self.question = saved;
        result
    }

    pub(crate) fn layer(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        ident: IdentId<'db>,
        bucket: &NameResBucket<'db>,
    ) -> Result<Choice<()>, Mod<'db>> {
        let (domain, globs) = self.question.expect("open lookup");
        if let ScopeId::Item(ItemKind::Mod(m)) = scope
            && m.is_pending_mod(db)
        {
            return Err(m);
        }
        if matches!(
            scope,
            ScopeId::Block(..) | ScopeId::Item(ItemKind::Mod(_) | ItemKind::TopMod(_))
        ) {
            let imports = collect_pending_imports(db, scope, Some(ident), domain, self);
            if let Some(named) = imports.iter().find(|i| i.bound_name.is_some()) {
                return Err(named.pending_mod);
            }
            if globs
                && !explicit(bucket, domain)
                && let Some(glob) = imports.first()
                && !is_builtin_or_primitive_name(ident.data(db).as_str(), domain)
                && !bucket.pick(domain).as_ref().is_ok_and(|r| {
                    r.derivation
                        .use_stmt()
                        .is_some_and(|u| matches!(u.origin(db), HirOrigin::Synthetic))
                        && r.scope().is_some_and(|s| {
                            matches!(
                                s.ingot(db).kind(db),
                                common::ingot::IngotKind::Core | common::ingot::IngotKind::Std
                            )
                        })
                })
            {
                return Err(glob.pending_mod);
            }
        }
        Ok(match bucket.pick(domain) {
            Ok(_) => Choice::Selected(()),
            Err(NameResolutionError::NotFound) => Choice::Absent,
            Err(_) => Choice::Ambiguous(()),
        })
    }
}

#[salsa::tracked]
fn open_bucket<'db>(
    db: &'db dyn HirAnalysisDb,
    q: EarlyNameQueryId<'db>,
    domain: NameDomain,
    globs: bool,
) -> Result<NameResBucket<'db>, Mod<'db>> {
    CheckCx::default().lookup(db, q, domain, globs)
}

pub(crate) fn lookup<'db>(
    db: &'db dyn HirAnalysisDb,
    q: EarlyNameQueryId<'db>,
    domain: NameDomain,
    globs: bool,
) -> Result<&'db NameResBucket<'db>, Mod<'db>> {
    if !may_generate_provider(db, q.scope(db)) {
        return Ok(resolve_query(db, q));
    }
    open_bucket(db, q, domain, globs).as_ref().map_err(|m| *m)
}

fn scope_is_inside_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    owner_mod: Mod<'db>,
) -> bool {
    let target = owner_mod.scope();
    let mut cur = Some(scope);
    while let Some(s) = cur {
        if s == target {
            return true;
        }
        cur = s.parent(db);
    }
    false
}

/// Returns `true` if `ty` contains a rigid occurrence of a declaration owned by
/// `owner_mod` through structurally matched, injective type constructors (after
/// transparent alias expansion, which `TyId` lowering already performs).
fn ty_has_rigid_owned_decl<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    owner_mod: Mod<'db>,
) -> bool {
    let mut stack = vec![ty];
    let mut seen = FxHashSet::default();
    while let Some(ty) = stack.pop() {
        let ty = ty.as_view(db).unwrap_or(ty);
        if !seen.insert(ty) {
            continue;
        }
        let (head, args) = ty.decompose_ty_app(db);
        // Projections and parameters are not injective constructors.
        let TyData::TyBase(base) = head.data(db) else {
            continue;
        };
        let owned = match base {
            TyBase::Adt(adt) => scope_is_inside_mod(db, adt.adt_ref(db).scope(), owner_mod),
            TyBase::Contract(contract) => scope_is_inside_mod(db, contract.scope(), owner_mod),
            TyBase::TraitFamily(fc) => scope_is_inside_mod(db, fc.trait_(db).scope(), owner_mod),
            _ => false,
        };
        if owned {
            return true;
        }
        stack.extend(args.iter().copied());
    }
    false
}

pub(crate) fn owns_trait_goal<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: Mod<'db>,
    goal: crate::analysis::ty::trait_def::TraitInstId<'db>,
) -> bool {
    scope_is_inside_mod(db, goal.def(db).scope(), owner)
        || goal
            .args(db)
            .iter()
            .any(|&arg| ty_has_rigid_owned_decl(db, arg, owner))
}

/// Validates SPEC §4.4 implementation locality for all `impl` and `impl Trait`
/// items generated inside `mod name with (Provider)`.
pub(crate) fn validate_generated_module_locality<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: Mod<'db>,
    child: ItemKind<'db>,
) -> Option<String> {
    let mod_name = mod_display_name(db, mod_);
    match child {
        ItemKind::Impl(imp) => {
            let self_ty = imp.ty(db);
            if !self_ty.has_invalid(db) && !ty_has_rigid_owned_decl(db, self_ty, mod_) {
                return Some(format!(
                    "generated `impl` in `mod {mod_name}` must contain a rigid occurrence of a declaration owned by `mod {mod_name}`"
                ));
            }
        }
        ItemKind::ImplTrait(it) => {
            let self_ty = it.ty(db);
            let self_local = !self_ty.has_invalid(db) && ty_has_rigid_owned_decl(db, self_ty, mod_);
            let trait_local = it
                .trait_inst(db)
                .is_some_and(|inst| owns_trait_goal(db, mod_, inst));
            if !self_local && !trait_local {
                return Some(format!(
                    "generated `impl` in `mod {mod_name}` must contain a rigid occurrence of a declaration owned by `mod {mod_name}` in its trait reference or self type"
                ));
            }
        }
        _ => {}
    }
    None
}
