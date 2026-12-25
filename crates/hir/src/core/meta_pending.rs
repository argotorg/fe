//! Pending imports and generated implementation locality (SPEC sections 4.3 and 4.4).
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{
            EarlyNameQueryId, NameDomain, NameResKind, QueryDirective,
            path_resolver::resolve_type_path_definition, resolve_query,
        },
        ty::ty_def::{TyBase, TyData, TyId},
    },
    hir_def::{
        GenericParam, GenericParamOwner, IdentId, ItemKind, Mod, Partial, PathId, Use,
        UsePathSegment, scope_graph::ScopeId,
    },
    span::HirOrigin,
};
use rustc_hash::{FxHashMap, FxHashSet};

#[derive(Default)]
struct CheckCx<'db> {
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
        return lexical_pending_import(db, scope, *name, domain, true, cx);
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
            && let Some(m) = lexical_pending_import(db, scope, *ident, NameDomain::TYPE, true, cx)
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
            (None, Some(Partial::Present(UsePathSegment::Ident(want)))) => {
                !has_explicit_settled_binding(db, mod_scope, *want, domain, cx)
            }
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

/// Any unsettled use can introduce a trait, including an unnamed import.
/// Follow the same enclosing scopes as available_traits_in_scope.
pub(crate) fn pending_trait_import<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Option<Mod<'db>> {
    if !may_generate_provider(db, scope) {
        return None;
    }
    let mut cx = CheckCx::default();
    std::iter::successors(Some(scope), |s| s.parent(db)).find_map(|s| {
        collect_pending_imports(db, s, None, NameDomain::TYPE, &mut cx)
            .first()
            .map(|import| import.pending_mod)
    })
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

fn item_occupies_domain(db: &dyn HirAnalysisDb, item: ItemKind<'_>, domain: NameDomain) -> bool {
    match item {
        ItemKind::Func(_) | ItemKind::Const(_) => domain == NameDomain::VALUE,
        ItemKind::Struct(s) => {
            domain == NameDomain::TYPE || (domain == NameDomain::VALUE && s.is_tuple(db))
        }
        ItemKind::Enum(_)
        | ItemKind::TypeAlias(_)
        | ItemKind::Trait(_)
        | ItemKind::Mod(_)
        | ItemKind::TopMod(_)
        | ItemKind::Contract(_) => domain == NameDomain::TYPE,
        _ => false,
    }
}

/// Resolves a settled non-glob `use` statement's own target path in `mod_scope`
/// and returns `true` if that specific import binds an item in `domain`.
fn settled_use_occupies_domain<'db>(
    db: &'db dyn HirAnalysisDb,
    u: Use<'db>,
    mod_scope: ScopeId<'db>,
    domain: NameDomain,
) -> bool {
    let Some(path) = u.path(db).to_opt() else {
        return false;
    };
    let segs = path.data(db);
    let Some(Partial::Present(UsePathSegment::Ident(last_ident))) = segs.last() else {
        return false;
    };
    let target_scope = if segs.len() >= 2 {
        let mut prefix: Option<PathId<'db>> = None;
        for seg in &segs[..segs.len() - 1] {
            let Partial::Present(UsePathSegment::Ident(id)) = seg else {
                return false;
            };
            prefix = Some(match prefix {
                None => PathId::from_ident(db, *id),
                Some(p) => p.push_ident(db, *id),
            });
        }
        let Some(prefix) = prefix else {
            return false;
        };
        match resolve_type_path_definition(db, prefix, mod_scope) {
            Some(NameResKind::Scope(target)) => target,
            _ => return false,
        }
    } else {
        mod_scope
    };
    let dir = QueryDirective::for_scope(db, target_scope).disallow_lex();
    let q = EarlyNameQueryId::new(db, *last_ident, target_scope, dir);
    resolve_query(db, q).pick(domain).is_ok()
}

/// Returns `true` if `mod_scope` has an explicit local item or explicit settled
/// named `use` binding `ident` in `domain` (which takes precedence over a glob
/// `use a::*`).
fn has_explicit_settled_binding<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> bool {
    let s_graph = mod_scope.scope_graph(db);
    for child in s_graph.child_items(mod_scope) {
        if let ItemKind::Use(u) = child {
            if !u.is_glob(db)
                && use_bound_name(db, u) == Some(ident)
                && use_crosses_pending_mod(db, u, domain, cx).is_none()
                && settled_use_occupies_domain(db, u, mod_scope, domain)
            {
                return true;
            }
        } else if child.name(db) == Some(ident) && item_occupies_domain(db, child, domain) {
            return true;
        }
    }
    false
}

fn is_generic_param_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
) -> bool {
    if let ScopeId::Item(item) = scope
        && let Some(owner) = GenericParamOwner::from_item_opt(item)
    {
        for param in owner.params_list(db).data(db) {
            let param_domain = match param {
                GenericParam::Type(_) => NameDomain::TYPE,
                GenericParam::Const(_) => NameDomain::VALUE,
            };
            if param_domain == domain && param.name().to_opt() == Some(ident) {
                return true;
            }
        }
    }
    false
}

/// Returns `true` if `ident` resolves in `mod_scope` via the synthetic builtin
/// prelude (`use core::prelude::*`), not a user-written glob like `use core::meta::*`.
fn resolves_to_builtin_prelude<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
) -> bool {
    use crate::analysis::name_resolution::NameDerivation;
    let dir = QueryDirective::for_scope(db, mod_scope).disallow_lex();
    let q = EarlyNameQueryId::new(db, ident, mod_scope, dir);
    let bucket = resolve_query(db, q);
    let Ok(res) = bucket.pick(domain) else {
        return false;
    };
    let is_synthetic_prelude = match res.derivation.origin() {
        NameDerivation::GlobImported(u) | NameDerivation::NamedImported(u) => {
            matches!(u.origin(db), HirOrigin::Synthetic)
        }
        _ => false,
    };
    is_synthetic_prelude
        && res.scope().is_some_and(|s| {
            matches!(
                s.ingot(db).kind(db),
                common::ingot::IngotKind::Core | common::ingot::IngotKind::Std
            )
        })
}

/// Resolve pending module crossings and imports in the selected namespace.
/// Use the early import graph only. Looking up a semantic path here
/// would require resolving the very import being classified.
pub(crate) fn pending_name<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
) -> Option<Mod<'db>> {
    pending_import(db, scope, ident, domain, true)
}

/// Irrefutable bindings can shadow a glob. A match or condition must
/// first determine whether the name denotes a constant or unit variant.
pub(crate) fn pending_import<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
    include_globs: bool,
) -> Option<Mod<'db>> {
    let view = scope.ingot_view(db);
    if view.stage(db) != common::ingot::Stage::InterfaceInput
        || collect_pending_mods(db, view).is_empty()
    {
        return None;
    }
    if let ScopeId::Item(ItemKind::Mod(m)) = scope
        && m.is_pending_mod(db)
    {
        return Some(m);
    }
    lexical_pending_import(
        db,
        scope,
        ident,
        domain,
        include_globs,
        &mut CheckCx::default(),
    )
}

// Import targets and ordinary references obey the same shadowing rules.
// Keep the traversal context when following a prefix or an alias cycle.
fn lexical_pending_import<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
    include_globs: bool,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    // Search blocks from the inside out. A module does not inherit
    // imports from its parent.
    let mut current = scope;
    loop {
        if is_generic_param_in_scope(db, current, ident, domain) {
            return None;
        }
        let module = matches!(
            current,
            ScopeId::Item(ItemKind::TopMod(_) | ItemKind::Mod(_))
        );
        if (module || matches!(current, ScopeId::Block(..)))
            && let Some(result) = import_at_scope(db, current, ident, domain, include_globs, cx)
        {
            return result;
        }
        if module {
            return None;
        }
        current = current.parent(db)?;
    }
}

pub(crate) fn pending_block_value<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ident: IdentId<'db>,
) -> Option<Mod<'db>> {
    if !matches!(scope, ScopeId::Block(..)) || !may_generate_provider(db, scope) {
        return None;
    }
    import_at_scope(
        db,
        scope,
        ident,
        NameDomain::VALUE,
        true,
        &mut CheckCx::default(),
    )
    .flatten()
}

// None continues the lexical search. A settled binding stops it.
fn import_at_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    current: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
    include_globs: bool,
    cx: &mut CheckCx<'db>,
) -> Option<Option<Mod<'db>>> {
    let imports = collect_pending_imports(db, current, Some(ident), domain, cx);
    if let Some(import) = imports.iter().find(|imp| imp.bound_name == Some(ident)) {
        return Some(Some(import.pending_mod));
    }
    if (matches!(current, ScopeId::Block(..)) || !imports.is_empty())
        && has_explicit_settled_binding(db, current, ident, domain, cx)
    {
        return Some(None);
    }
    if include_globs
        && let Some(glob) = imports.iter().find(|imp| imp.bound_name.is_none())
        && !is_builtin_or_primitive_name(ident.data(db).as_str(), domain)
        && !resolves_to_builtin_prelude(db, current, ident, domain)
    {
        return Some(Some(glob.pending_mod));
    }
    None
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
