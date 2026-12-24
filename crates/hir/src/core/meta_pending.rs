//! Structural pending-dependency detection (`19-0000`, SPEC §4.3) and
//! rigid-occurrence locality validation for `mod name with (Provider)` (SPEC §4.4).

use common::generation::FrozenDiagLabel;
use rustc_hash::{FxHashMap, FxHashSet};

use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{
            EarlyNameQueryId, NameDomain, NameResKind, PathRes, QueryDirective,
            path_resolver::resolve_type_path_definition, resolve_path, resolve_query,
        },
        ty::{
            diagnostics::{BodyDiag, FuncBodyDiag},
            trait_resolution::PredicateListId,
            ty_check::{BodyOwner, infer_body},
            ty_def::{TyBase, TyData, TyId},
        },
    },
    hir_def::{
        Body, CallableDef, Expr, Func, GenericArg, GenericArgListId, GenericParam,
        GenericParamListId, GenericParamOwner, IdentId, ImplTrait, ItemKind, Mod, Partial, Pat,
        PathId, Stmt, Trait, TypeAlias, TypeBound, TypeId as HirTyId, TypeKind, Use,
        UsePathSegment, VariantKind, WhereClauseId, WhereClausePredicate, scope_graph::ScopeId,
    },
    span::HirOrigin,
};

/// A structural pending dependency discovered during `Stage::InterfaceInput`.
#[derive(Clone, Debug)]
pub struct PendingDiag {
    pub message: String,
    pub secondary_labels: Vec<FrozenDiagLabel>,
}

/// Traversal state to memoize re-export/alias pending checks and guard against cycles.
#[derive(Default)]
struct CheckCx<'db> {
    use_memo: FxHashMap<Use<'db>, Option<Mod<'db>>>,
    use_visited: FxHashSet<Use<'db>>,
    use_depth: usize,
    alias_memo: FxHashMap<TypeAlias<'db>, Option<PendingDiag>>,
    alias_visited: FxHashSet<TypeAlias<'db>>,
    alias_depth: usize,
}

fn item_label<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
    message: String,
) -> Option<FrozenDiagLabel> {
    let top_mod = item.top_mod(db);
    let file = top_mod.file(db).url(db)?;
    let range = match item {
        ItemKind::Mod(m) => match m.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return None,
        },
        ItemKind::Use(u) => match u.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return None,
        },
        ItemKind::ImplTrait(it) => match it.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return None,
        },
        ItemKind::Impl(imp) => match imp.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return None,
        },
        _ => return None,
    };
    Some(FrozenDiagLabel {
        message,
        file,
        range,
    })
}

fn mod_display_name(db: &dyn HirAnalysisDb, m: Mod<'_>) -> String {
    m.name(db)
        .to_opt()
        .map_or_else(|| "<mod>".to_string(), |n| n.data(db).to_string())
}

#[salsa::tracked(returns(ref))]
fn collect_pending_mods<'db>(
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

fn path_prefix<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    len: usize,
) -> Option<PathId<'db>> {
    let mut cur: Option<PathId<'db>> = None;
    for idx in 0..len {
        let seg = path.segment(db, idx)?;
        let ident = seg.ident(db).to_opt()?;
        cur = Some(match cur {
            None => PathId::from_ident(db, ident),
            Some(p) => p.push_ident(db, ident),
        });
    }
    cur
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
    use_item: Use<'db>,
    pending_mod: Mod<'db>,
    bound_name: Option<IdentId<'db>>, // None => glob import (`*`)
}

/// Returns the pending module that `use_item` crosses into, following
/// intermediate module re-exports (`pub use ...`).
fn use_crosses_pending_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    if let Some(&cached) = cx.use_memo.get(&use_item) {
        return cached;
    }
    if !cx.use_visited.insert(use_item) {
        return None;
    }
    let is_top = cx.use_depth == 0;
    cx.use_depth += 1;
    let result = use_crosses_pending_mod_uncached(db, use_item, cx);
    cx.use_depth -= 1;
    if is_top {
        if let Some(m) = result {
            cx.use_memo.insert(use_item, Some(m));
        } else {
            for visited in cx.use_visited.drain() {
                cx.use_memo.insert(visited, None);
            }
        }
        cx.use_visited.clear();
    }
    result
}

fn use_crosses_pending_mod_uncached<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    let path = use_item.path(db).to_opt()?;
    let segs = path.data(db);
    if segs.len() < 2 {
        return None;
    }
    let scope = use_item
        .scope()
        .parent(db)
        .unwrap_or_else(|| use_item.scope());
    let assumptions = PredicateListId::empty_list(db);
    let mut cur: Option<PathId<'db>> = None;
    for (idx, seg) in segs[..segs.len() - 1].iter().enumerate() {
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
        if let Ok(PathRes::Mod(mod_scope)) = resolve_path(db, prefix, scope, assumptions, false) {
            if let ScopeId::Item(ItemKind::Mod(m)) = mod_scope
                && m.is_pending_mod(db)
            {
                return Some(m);
            }
            // Follow re-export chains inside `mod_scope` for the next segment.
            let next_seg = segs.get(idx + 1);
            if let Some(m) = mod_scope_reexport_pending(db, mod_scope, next_seg, None, cx) {
                return Some(m);
            }
        }
    }
    None
}

fn mod_scope_reexport_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    next_seg: Option<&Partial<UsePathSegment<'db>>>,
    domain: Option<NameDomain>,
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
                domain.is_none_or(|domain| {
                    !has_explicit_settled_binding_in_mod(db, mod_scope, *want, domain, cx)
                })
            }
            (None, _) => true,
            (_, Some(Partial::Present(UsePathSegment::Glob))) => true,
            (Some(b), Some(Partial::Present(UsePathSegment::Ident(want)))) => b == *want,
            _ => false,
        };
        if matches && let Some(m) = use_crosses_pending_mod(db, u, cx) {
            return Some(m);
        }
    }
    None
}

fn enclosing_mod_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Option<ScopeId<'db>> {
    let mut cur = Some(scope);
    while let Some(s) = cur {
        if matches!(s, ScopeId::Item(ItemKind::TopMod(_) | ItemKind::Mod(_))) {
            return Some(s);
        }
        cur = s.parent(db);
    }
    None
}

/// Collects pending `use` items in the immediate enclosing module of `scope`.
/// Does NOT walk into parent `Mod`/`TopMod` scopes (Fe does not inherit parent
/// `use` items into child modules).
fn collect_pending_imports_in_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    cx: &mut CheckCx<'db>,
) -> Vec<PendingImport<'db>> {
    let mut out = Vec::new();
    let s_graph = mod_scope.scope_graph(db);
    for child in s_graph.child_items(mod_scope) {
        let ItemKind::Use(u) = child else {
            continue;
        };
        if let Some(pending_mod) = use_crosses_pending_mod(db, u, cx) {
            out.push(PendingImport {
                use_item: u,
                pending_mod,
                bound_name: use_bound_name(db, u),
            });
        }
    }
    out
}

fn is_builtin_or_primitive_name(name: &str) -> bool {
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
            | "true"
            | "false"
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
        let assumptions = PredicateListId::empty_list(db);
        match resolve_path(db, prefix, mod_scope, assumptions, false) {
            Ok(PathRes::Mod(target)) => target,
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
fn has_explicit_settled_binding_in_mod<'db>(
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
                && use_crosses_pending_mod(db, u, cx).is_none()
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

/// Returns `true` if `ident` is a generic parameter in any lexically enclosing
/// item of `scope` occupying `domain`.
fn is_generic_param_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
) -> bool {
    let mut cur = Some(scope);
    while let Some(s) = cur {
        if let ScopeId::Item(item) = s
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
        if matches!(s, ScopeId::Item(ItemKind::Mod(_) | ItemKind::TopMod(_))) {
            break;
        }
        cur = s.parent(db);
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

/// Test 1 (Path): does `path` cross into the contents of a pending module
/// (directly or via a module re-export)?
fn check_path_crosses_pending_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    let len = path.len(db);
    if len < 2 {
        return None;
    }
    let assumptions = PredicateListId::empty_list(db);
    for prefix_len in 1..len {
        let Some(prefix) = path_prefix(db, path, prefix_len) else {
            continue;
        };
        if let Ok(PathRes::Mod(mod_scope)) = resolve_path(db, prefix, scope, assumptions, false) {
            if let ScopeId::Item(ItemKind::Mod(m)) = mod_scope
                && m.is_pending_mod(db)
            {
                return Some(m);
            }
            if let Some(next_ident) = path
                .segment(db, prefix_len)
                .and_then(|s| s.ident(db).to_opt())
            {
                let next_seg = Partial::Present(UsePathSegment::Ident(next_ident));
                if let Some(m) = mod_scope_reexport_pending(
                    db,
                    mod_scope,
                    Some(&next_seg),
                    Some(if prefix_len + 1 == len {
                        domain
                    } else {
                        NameDomain::TYPE
                    }),
                    cx,
                ) {
                    return Some(m);
                }
            }
        }
    }
    None
}

fn check_pending_import_hit<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
    is_local_binding: bool,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    let pending_imports = collect_pending_imports_in_mod(db, mod_scope, cx);
    if pending_imports.is_empty() {
        return None;
    }
    for imp in pending_imports {
        let is_hit = match imp.bound_name {
            // A named import from a pending module can conflict/tie even if a
            // local item exists in the same module.
            Some(bound) => bound == ident,
            // A glob import cannot displace primitives, lexical locals/params,
            // generic params, explicit local items, explicit settled named
            // imports, or builtin prelude items.
            None => {
                !is_local_binding
                    && !is_builtin_or_primitive_name(ident.data(db).as_str())
                    && !has_explicit_settled_binding_in_mod(db, mod_scope, ident, domain, cx)
                    && !resolves_to_builtin_prelude(db, mod_scope, ident, domain)
            }
        };
        if is_hit {
            let mod_name = mod_display_name(db, imp.pending_mod);
            let mut labels = Vec::new();
            if let Some(lbl) = item_label(
                db,
                ItemKind::Use(imp.use_item),
                format!("unsettled import from pending module `{mod_name}`"),
            ) {
                labels.push(lbl);
            }
            if let Some(lbl) = item_label(
                db,
                ItemKind::Mod(imp.pending_mod),
                format!("pending module `{mod_name}` is not yet generated"),
            ) {
                labels.push(lbl);
            }
            return Some(PendingDiag {
                message: format!(
                    "name `{}` depends on an unsettled import from pending generated module `{mod_name}`",
                    ident.data(db)
                ),
                secondary_labels: labels,
            });
        }
    }
    None
}

/// Test 1 + Test 2 on a single `PathId` in `scope`, including following type
/// aliases and `self::` / `super::` / `ingot::` prefixes.
fn check_path_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    domain: NameDomain,
    body_locals: &FxHashSet<IdentId<'db>>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    // Test 1: path crosses into a pending module's contents (or re-export).
    if let Some(pending_mod) = check_path_crosses_pending_mod(db, path, scope, domain, cx) {
        let name = mod_display_name(db, pending_mod);
        let mut labels = Vec::new();
        if let Some(lbl) = item_label(
            db,
            ItemKind::Mod(pending_mod),
            format!("pending module `{name}` is not yet generated"),
        ) {
            labels.push(lbl);
        }
        return Some(PendingDiag {
            message: format!(
                "cannot resolve path through pending generated module `{name}` during interface preparation"
            ),
            secondary_labels: labels,
        });
    }

    // Test 2: unsettled named or glob import from a pending module.
    if let Some(first_ident) = path.segment(db, 0).and_then(|s| s.ident(db).to_opt()) {
        let first_str = first_ident.data(db).as_str();
        if matches!(first_str, "self" | "super" | "ingot") {
            // For `self::X`, `super::X`, `ingot::X`, check pending imports in
            // the target module resolved by the prefix.
            if path.len(db) >= 2 {
                let assumptions = PredicateListId::empty_list(db);
                for prefix_len in 1..path.len(db) {
                    let Some(prefix) = path_prefix(db, path, prefix_len) else {
                        continue;
                    };
                    if let Ok(PathRes::Mod(target_mod)) =
                        resolve_path(db, prefix, scope, assumptions, false)
                        && let Some(next_ident) = path
                            .segment(db, prefix_len)
                            .and_then(|s| s.ident(db).to_opt())
                    {
                        let next_domain = if prefix_len + 1 == path.len(db) {
                            domain
                        } else {
                            NameDomain::TYPE
                        };
                        if let Some(diag) = check_pending_import_hit(
                            db,
                            target_mod,
                            next_ident,
                            next_domain,
                            false,
                            cx,
                        ) {
                            return Some(diag);
                        }
                    }
                }
            }
        } else if !is_builtin_or_primitive_name(first_str)
            && let Some(mod_scope) = enclosing_mod_scope(db, scope)
        {
            let first_domain = if path.len(db) == 1 {
                domain
            } else {
                NameDomain::TYPE
            };
            let is_local_binding = (first_domain == NameDomain::VALUE
                && body_locals.contains(&first_ident))
                || is_generic_param_in_scope(db, scope, first_ident, first_domain);
            if let Some(diag) = check_pending_import_hit(
                db,
                mod_scope,
                first_ident,
                first_domain,
                is_local_binding,
                cx,
            ) {
                return Some(diag);
            }
        }
    }

    // Follow transparent type aliases (e.g. `type MyGenAlias = a::GenB`).
    if let Some(NameResKind::Scope(ScopeId::Item(ItemKind::TypeAlias(ta)))) =
        resolve_type_path_definition(db, path, scope)
    {
        if let Some(cached) = cx.alias_memo.get(&ta) {
            if let Some(diag) = cached {
                return Some(diag.clone());
            }
        } else if cx.alias_visited.insert(ta) {
            let is_top = cx.alias_depth == 0;
            cx.alias_depth += 1;
            let diag = ta
                .type_ref(db)
                .to_opt()
                .and_then(|rhs_ty| check_hir_ty_pending(db, rhs_ty, ta.scope(), cx));
            cx.alias_depth -= 1;
            if is_top {
                if let Some(ref d) = diag {
                    cx.alias_memo.insert(ta, Some(d.clone()));
                } else {
                    for visited in cx.alias_visited.drain() {
                        cx.alias_memo.insert(visited, None);
                    }
                }
                cx.alias_visited.clear();
            }
            if let Some(diag) = diag {
                return Some(diag);
            }
        }
    }

    // Also inspect generic arguments on every segment of `path`.
    for idx in 0..path.len(db) {
        if let Some(seg) = path.segment(db, idx)
            && let Some(diag) = check_generic_args_pending(db, seg.generic_args(db), scope, cx)
        {
            return Some(diag);
        }
    }
    None
}

fn check_generic_args_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    args: GenericArgListId<'db>,
    scope: ScopeId<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    for arg in args.data(db) {
        match arg {
            GenericArg::Type(ty_arg) => {
                if let Some(ty) = ty_arg.ty.to_opt()
                    && let Some(diag) = check_hir_ty_pending(db, ty, scope, cx)
                {
                    return Some(diag);
                }
            }
            GenericArg::AssocType(assoc_arg) => {
                if let Some(ty) = assoc_arg.ty.to_opt()
                    && let Some(diag) = check_hir_ty_pending(db, ty, scope, cx)
                {
                    return Some(diag);
                }
            }
            GenericArg::Const(const_arg) => {
                if let Some(body) = const_arg.value.to_opt()
                    && let Some(diag) =
                        check_body_paths_pending(db, body, &FxHashSet::default(), cx)
                {
                    return Some(diag);
                }
            }
            GenericArg::Mode(_) | GenericArg::Infer | GenericArg::Kind(_) => {}
        }
    }
    None
}

fn check_type_bounds_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    bounds: &[TypeBound<'db>],
    scope: ScopeId<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    let no_locals = FxHashSet::default();
    for bound in bounds {
        if let TypeBound::Trait(tr, _) = bound
            && let Some(p) = tr.path(db).to_opt()
            && let Some(d) = check_path_pending(db, p, scope, NameDomain::TYPE, &no_locals, cx)
        {
            return Some(d);
        }
    }
    None
}

fn check_generic_params_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    params: GenericParamListId<'db>,
    scope: ScopeId<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    for param in params.data(db) {
        match param {
            GenericParam::Type(tp) => {
                if let Some(d) = check_type_bounds_pending(db, &tp.bounds, scope, cx) {
                    return Some(d);
                }
                if let Some(default_ty) = tp.default_ty
                    && let Some(d) = check_hir_ty_pending(db, default_ty, scope, cx)
                {
                    return Some(d);
                }
            }
            GenericParam::Const(cp) => {
                if let Some(ty) = cp.ty.to_opt()
                    && let Some(d) = check_hir_ty_pending(db, ty, scope, cx)
                {
                    return Some(d);
                }
            }
        }
    }
    None
}

fn check_where_clause_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    where_clause: WhereClauseId<'db>,
    scope: ScopeId<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    for pred in where_clause.predicates(db) {
        match pred {
            WhereClausePredicate::Type(tp) => {
                if let Some(ty) = tp.ty.to_opt()
                    && let Some(d) = check_hir_ty_pending(db, ty, scope, cx)
                {
                    return Some(d);
                }
                if let Some(d) = check_type_bounds_pending(db, &tp.bounds, scope, cx) {
                    return Some(d);
                }
            }
            WhereClausePredicate::Const(body) => {
                if let Some(d) = check_body_paths_pending(db, *body, &FxHashSet::default(), cx) {
                    return Some(d);
                }
            }
        }
    }
    None
}

fn check_hir_ty_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    hir_ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    let no_locals = FxHashSet::default();
    match hir_ty.data(db) {
        TypeKind::Ptr(inner) | TypeKind::Mode(_, inner) => inner
            .to_opt()
            .and_then(|t| check_hir_ty_pending(db, t, scope, cx)),
        TypeKind::Path(path) => path
            .to_opt()
            .and_then(|p| check_path_pending(db, p, scope, NameDomain::TYPE, &no_locals, cx)),
        TypeKind::TraitFamily(tr) => tr
            .to_opt()
            .and_then(|t| t.path(db).to_opt())
            .and_then(|p| check_path_pending(db, p, scope, NameDomain::TYPE, &no_locals, cx)),
        TypeKind::Tuple(elems) => {
            for elem in elems.data(db) {
                if let Some(t) = elem.to_opt()
                    && let Some(diag) = check_hir_ty_pending(db, t, scope, cx)
                {
                    return Some(diag);
                }
            }
            None
        }
        TypeKind::Array(elem, len_body) => {
            if let Some(t) = elem.to_opt()
                && let Some(diag) = check_hir_ty_pending(db, t, scope, cx)
            {
                return Some(diag);
            }
            len_body
                .to_opt()
                .and_then(|b| check_body_paths_pending(db, b, &no_locals, cx))
        }
        TypeKind::Expr(body, args) => {
            if let Some(b) = body.to_opt()
                && let Some(diag) = check_body_paths_pending(db, b, &no_locals, cx)
            {
                return Some(diag);
            }
            check_generic_args_pending(db, *args, scope, cx)
        }
        TypeKind::Never => None,
    }
}

/// Collects local variable names introduced by `let`/`for` patterns in `body`
/// (plus any parameter names passed in `seed_locals`) so glob imports do not
/// false-positive on ordinary local bindings while preserving single-segment
/// `match` pattern checks against named pending imports.
fn collect_body_local_names<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    seed_locals: &FxHashSet<IdentId<'db>>,
    named_pending_imports: &FxHashSet<IdentId<'db>>,
) -> FxHashSet<IdentId<'db>> {
    let mut locals = seed_locals.clone();
    for (_, pat) in body.pats(db).iter() {
        if let Partial::Present(Pat::Path(Partial::Present(path), _)) = pat
            && path.len(db) == 1
            && let Some(ident) = path.ident(db).to_opt()
            && !named_pending_imports.contains(&ident)
        {
            locals.insert(ident);
        }
    }
    locals
}

fn check_body_paths_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    seed_locals: &FxHashSet<IdentId<'db>>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    let scope = body.scope();
    let mut named_pending_imports = FxHashSet::default();
    if let Some(mod_scope) = enclosing_mod_scope(db, scope) {
        for imp in collect_pending_imports_in_mod(db, mod_scope, cx) {
            if let Some(bound) = imp.bound_name {
                named_pending_imports.insert(bound);
            }
        }
    }
    let locals = collect_body_local_names(db, body, seed_locals, &named_pending_imports);

    for (_, stmt) in body.stmts(db).iter() {
        if let Partial::Present(Stmt::Let(_, Some(ty), _, _)) = stmt
            && let Some(diag) = check_hir_ty_pending(db, *ty, scope, cx)
        {
            return Some(diag);
        }
    }
    for (_, pat) in body.pats(db).iter() {
        let Partial::Present(pat) = pat else {
            continue;
        };
        match pat {
            Pat::Path(Partial::Present(path), _) => {
                // Multi-segment pattern paths (e.g. `a::E::V`) or single-segment
                // patterns matching a named pending import (`use a::UNIT_VAL`)
                // can reference pending modules.
                let is_named_pending = path.len(db) == 1
                    && path
                        .ident(db)
                        .to_opt()
                        .is_some_and(|id| named_pending_imports.contains(&id));
                if (path.len(db) >= 2 || is_named_pending)
                    && let Some(diag) =
                        check_path_pending(db, *path, scope, NameDomain::VALUE, &locals, cx)
                {
                    return Some(diag);
                }
            }
            Pat::PathTuple(Partial::Present(path), _) | Pat::Record(Partial::Present(path), _) => {
                if let Some(diag) =
                    check_path_pending(db, *path, scope, NameDomain::TYPE, &locals, cx)
                {
                    return Some(diag);
                }
            }
            _ => {}
        }
    }
    for (_, expr) in body.exprs(db).iter() {
        let Partial::Present(expr) = expr else {
            continue;
        };
        match expr {
            Expr::Path(Partial::Present(path)) => {
                if let Some(diag) =
                    check_path_pending(db, *path, scope, NameDomain::VALUE, &locals, cx)
                {
                    return Some(diag);
                }
            }
            Expr::RecordInit(Partial::Present(path), _) => {
                if let Some(diag) =
                    check_path_pending(db, *path, scope, NameDomain::TYPE, &locals, cx)
                {
                    return Some(diag);
                }
            }
            Expr::Cast(_, Partial::Present(ty)) => {
                if let Some(diag) = check_hir_ty_pending(db, *ty, scope, cx) {
                    return Some(diag);
                }
            }
            Expr::MethodCall(_, _, args, _) => {
                if let Some(diag) = check_generic_args_pending(db, *args, scope, cx) {
                    return Some(diag);
                }
            }
            _ => {}
        }
    }
    None
}

fn check_func_signature_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    let scope = func.scope();
    if let Some(d) = check_generic_params_pending(db, func.generic_params(db), scope, cx) {
        return Some(d);
    }
    if let Some(d) = check_where_clause_pending(db, func.where_clause(db), scope, cx) {
        return Some(d);
    }
    if let Some(params) = func.params_list(db).to_opt() {
        for p in params.data(db) {
            if let Some(ty) = p.ty.to_opt()
                && let Some(d) = check_hir_ty_pending(db, ty, scope, cx)
            {
                return Some(d);
            }
        }
    }
    if let Some(ret_ty) = func.ret_type_ref(db)
        && let Some(d) = check_hir_ty_pending(db, ret_ty, scope, cx)
    {
        return Some(d);
    }
    None
}

fn check_adt_fields_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    match item {
        ItemKind::Struct(s) => {
            let scope = s.scope();
            if let Some(d) = check_generic_params_pending(db, s.generic_params(db), scope, cx) {
                return Some(d);
            }
            if let Some(d) = check_where_clause_pending(db, s.where_clause(db), scope, cx) {
                return Some(d);
            }
            for f in s.fields(db).data(db) {
                if let Some(ty) = f.type_ref.to_opt()
                    && let Some(d) = check_hir_ty_pending(db, ty, scope, cx)
                {
                    return Some(d);
                }
            }
            None
        }
        ItemKind::Enum(e) => {
            let scope = e.scope();
            if let Some(d) = check_generic_params_pending(db, e.generic_params(db), scope, cx) {
                return Some(d);
            }
            if let Some(d) = check_where_clause_pending(db, e.where_clause(db), scope, cx) {
                return Some(d);
            }
            for v in e.variants_list(db).data(db) {
                match &v.kind {
                    VariantKind::Unit => {}
                    VariantKind::Tuple(tup) => {
                        for elem in tup.data(db) {
                            if let Some(ty) = elem.to_opt()
                                && let Some(d) = check_hir_ty_pending(db, ty, scope, cx)
                            {
                                return Some(d);
                            }
                        }
                    }
                    VariantKind::Record(fields) => {
                        for f in fields.data(db) {
                            if let Some(ty) = f.type_ref.to_opt()
                                && let Some(d) = check_hir_ty_pending(db, ty, scope, cx)
                            {
                                return Some(d);
                            }
                        }
                    }
                }
            }
            None
        }
        _ => None,
    }
}

/// Test 3 (Authored candidate): checks whether an authored `impl` in `ingot`
/// targeting `target_trait` (or with an unsettled trait ref) has a header
/// depending on a pending module.
fn check_authored_candidates_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    target_trait: Option<Trait<'db>>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    let target_name = target_trait.and_then(|t| t.name(db).to_opt());
    let no_locals = FxHashSet::default();
    for top_mod in view.module_tree_at(db).all_modules() {
        for item in top_mod.scope_graph(db).items_dfs() {
            match item {
                ItemKind::ImplTrait(it) => {
                    let scope = it.scope();
                    let trait_ref_pending = it
                        .hir_trait_ref(db)
                        .to_opt()
                        .and_then(|tr| tr.path(db).to_opt())
                        .and_then(|p| {
                            check_path_pending(db, p, scope, NameDomain::TYPE, &no_locals, cx)
                        });
                    let self_ty_pending = it
                        .type_ref(db)
                        .to_opt()
                        .and_then(|ty| check_hir_ty_pending(db, ty, scope, cx));
                    let generic_params_pending =
                        check_generic_params_pending(db, it.generic_params(db), scope, cx);
                    let where_pending =
                        check_where_clause_pending(db, it.where_clause(db), scope, cx);
                    let assoc_ty_pending = it.types(db).iter().find_map(|assoc| {
                        assoc
                            .type_ref
                            .to_opt()
                            .and_then(|ty| check_hir_ty_pending(db, ty, scope, cx))
                    });
                    let assoc_const_pending = it.consts(db).iter().find_map(|c| {
                        c.ty.to_opt()
                            .and_then(|ty| check_hir_ty_pending(db, ty, scope, cx))
                            .or_else(|| {
                                c.value
                                    .to_opt()
                                    .and_then(|b| check_body_paths_pending(db, b, &no_locals, cx))
                            })
                    });

                    let Some(mut header_diag) = trait_ref_pending
                        .clone()
                        .or(self_ty_pending)
                        .or(generic_params_pending)
                        .or(where_pending)
                        .or(assoc_ty_pending)
                        .or(assoc_const_pending)
                    else {
                        continue;
                    };

                    // Determine whether this unsettled candidate can match `target_trait`
                    // (including through trait import aliases like `use core::meta::Generate as G`).
                    let matches_target = if target_trait.is_none() || trait_ref_pending.is_some() {
                        true
                    } else if let Some(resolved_inst) = it.trait_inst(db) {
                        Some(resolved_inst.def(db)) == target_trait
                    } else if let Some(p) = it
                        .hir_trait_ref(db)
                        .to_opt()
                        .and_then(|tr| tr.path(db).to_opt())
                    {
                        match resolve_type_path_definition(db, p, scope) {
                            Some(NameResKind::Scope(ScopeId::Item(ItemKind::Trait(tr)))) => {
                                Some(tr) == target_trait
                            }
                            _ => p.ident(db).to_opt() == target_name,
                        }
                    } else {
                        false
                    };
                    if matches_target {
                        if let Some(lbl) = item_label(
                            db,
                            ItemKind::ImplTrait(it),
                            "authored `impl` header depends on a pending generated module".into(),
                        ) {
                            header_diag.secondary_labels.insert(0, lbl);
                        }
                        header_diag.message =
                            "trait resolution depends on an authored `impl` candidate with a pending module dependency"
                                .into();
                        return Some(header_diag);
                    }
                }
                ItemKind::Impl(imp) if target_trait.is_none() => {
                    let scope = imp.scope();
                    let self_ty_pending = imp
                        .type_ref(db)
                        .to_opt()
                        .and_then(|ty| check_hir_ty_pending(db, ty, scope, cx));
                    let generic_params_pending =
                        check_generic_params_pending(db, imp.generic_params(db), scope, cx);
                    let where_pending =
                        check_where_clause_pending(db, imp.where_clause(db), scope, cx);
                    let assoc_const_pending = imp.consts(db).iter().find_map(|c| {
                        c.ty.to_opt()
                            .and_then(|ty| check_hir_ty_pending(db, ty, scope, cx))
                            .or_else(|| {
                                c.value
                                    .to_opt()
                                    .and_then(|b| check_body_paths_pending(db, b, &no_locals, cx))
                            })
                    });
                    if let Some(mut header_diag) = self_ty_pending
                        .or(generic_params_pending)
                        .or(where_pending)
                        .or(assoc_const_pending)
                    {
                        if let Some(lbl) = item_label(
                            db,
                            ItemKind::Impl(imp),
                            "authored inherent `impl` header depends on a pending generated module"
                                .into(),
                        ) {
                            header_diag.secondary_labels.insert(0, lbl);
                        }
                        return Some(header_diag);
                    }
                }
                _ => {}
            }
        }
    }
    None
}

/// Checks Tests 1-3 on a `mod name with (Provider)` request header during `Stage::InterfaceInput`.
pub fn check_module_request_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: Mod<'db>,
) -> Option<PendingDiag> {
    let view = mod_.top_mod(db).ingot_view(db);
    let pending_mods = collect_pending_mods(db, view);
    if pending_mods.is_empty() {
        return None;
    }
    let mut cx = CheckCx::default();
    let parent_scope = mod_.scope().parent(db).unwrap_or_else(|| mod_.scope());
    if let Some(provider_ty) = mod_.generate_provider_ty(db)
        && let Some(diag) = check_hir_ty_pending(db, provider_ty, parent_scope, &mut cx)
    {
        return Some(diag);
    }
    let gen_trait = crate::core::meta::find_core_generate_trait(db);
    check_authored_candidates_pending(db, view, gen_trait, &mut cx)
}

/// Recursively inspects a reflected derive subject type (following transparent
/// type aliases and composite type wrappers) to catch same-ingot ADTs whose
/// fields or variants depend on a pending generated module.
fn check_reflected_subject_ty_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    ingot: common::ingot::Ingot<'db>,
    seen_aliases: &mut FxHashSet<TypeAlias<'db>>,
    cx: &mut CheckCx<'db>,
) -> Option<PendingDiag> {
    match ty.data(db) {
        TypeKind::Path(Partial::Present(p)) => {
            if let Some(NameResKind::Scope(ScopeId::Item(item))) =
                resolve_type_path_definition(db, *p, scope)
            {
                if let ItemKind::TypeAlias(ta) = item {
                    if seen_aliases.insert(ta)
                        && let Some(rhs) = ta.type_ref(db).to_opt()
                        && let Some(diag) = check_reflected_subject_ty_pending(
                            db,
                            rhs,
                            ta.scope(),
                            ingot,
                            seen_aliases,
                            cx,
                        )
                    {
                        return Some(diag);
                    }
                } else if item.top_mod(db).ingot(db) == ingot
                    && let Some(diag) = check_adt_fields_pending(db, item, cx)
                {
                    return Some(diag);
                }
            }
            for idx in 0..p.len(db) {
                if let Some(seg) = p.segment(db, idx) {
                    for arg in seg.generic_args(db).data(db) {
                        if let GenericArg::Type(t) = arg
                            && let Some(arg_ty) = t.ty.to_opt()
                            && let Some(diag) = check_reflected_subject_ty_pending(
                                db,
                                arg_ty,
                                scope,
                                ingot,
                                seen_aliases,
                                cx,
                            )
                        {
                            return Some(diag);
                        }
                    }
                }
            }
            None
        }
        TypeKind::Tuple(tup) => tup.data(db).iter().find_map(|elem| {
            elem.to_opt().and_then(|elem_ty| {
                check_reflected_subject_ty_pending(db, elem_ty, scope, ingot, seen_aliases, cx)
            })
        }),
        TypeKind::Array(elem, _) | TypeKind::Ptr(elem) | TypeKind::Mode(_, elem) => {
            elem.to_opt().and_then(|elem_ty| {
                check_reflected_subject_ty_pending(db, elem_ty, scope, ingot, seen_aliases, cx)
            })
        }
        _ => None,
    }
}

/// Checks Tests 1-3 on an `impl ... with (Provider)` request header during `Stage::InterfaceInput`.
pub fn check_derive_request_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Option<PendingDiag> {
    let view = impl_trait.top_mod(db).ingot_view(db);
    let ingot = view.ingot(db);
    let pending_mods = collect_pending_mods(db, view);
    if pending_mods.is_empty() {
        return None;
    }
    let mut cx = CheckCx::default();
    let no_locals = FxHashSet::default();
    let scope = impl_trait.scope();
    if let Some(provider_ty) = impl_trait.derive_provider(db)
        && let Some(diag) = check_hir_ty_pending(db, provider_ty, scope, &mut cx)
    {
        return Some(diag);
    }
    if let Some(subject_ty) = impl_trait.type_ref(db).to_opt() {
        if let Some(diag) = check_hir_ty_pending(db, subject_ty, scope, &mut cx) {
            return Some(diag);
        }
        // Reflected subject type: check its field/variant types (following
        // transparent aliases and composite wrappers like tuples/arrays/ptrs/modes).
        let mut seen_aliases = FxHashSet::default();
        if let Some(diag) = check_reflected_subject_ty_pending(
            db,
            subject_ty,
            scope,
            ingot,
            &mut seen_aliases,
            &mut cx,
        ) {
            return Some(diag);
        }
    }
    if let Some(tr) = impl_trait.hir_trait_ref(db).to_opt()
        && let Some(p) = tr.path(db).to_opt()
        && let Some(diag) = check_path_pending(db, p, scope, NameDomain::TYPE, &no_locals, &mut cx)
    {
        return Some(diag);
    }
    if let Some(diag) =
        check_generic_params_pending(db, impl_trait.generic_params(db), scope, &mut cx)
    {
        return Some(diag);
    }
    if let Some(diag) = check_where_clause_pending(db, impl_trait.where_clause(db), scope, &mut cx)
    {
        return Some(diag);
    }
    let derive_trait = crate::core::meta::find_core_derive_trait(db, scope);
    check_authored_candidates_pending(db, view, derive_trait, &mut cx)
}

/// Checks Tests 1-4 on a provider hook body (and its transitive same-ingot callees)
/// during `Stage::InterfaceInput`.
pub fn check_hook_body_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    hook_fn: Func<'db>,
    request_view: crate::hir_def::IngotView<'db>,
) -> Option<PendingDiag> {
    let pending_mods = collect_pending_mods(db, request_view);
    if pending_mods.is_empty() {
        return None;
    }

    let mut cx = CheckCx::default();
    let mut worklist = vec![BodyOwner::Func(hook_fn, None)];
    let mut visited = FxHashSet::default();

    while let Some(owner) = worklist.pop() {
        if !visited.insert(owner) {
            continue;
        }
        // Only inspect bodies in the same ingot and stage as the pending modules.
        if owner.scope().ingot_view(db) != request_view {
            continue;
        }

        let mut seed_locals = FxHashSet::default();
        let owner_assumptions = match owner {
            BodyOwner::Func(func, _) => {
                if let Some(diag) = check_func_signature_pending(db, func, &mut cx) {
                    return Some(diag);
                }
                if let Some(params) = func.params_list(db).to_opt() {
                    for p in params.data(db) {
                        if let Some(crate::hir_def::FuncParamName::Ident(name)) = p.name.to_opt() {
                            seed_locals.insert(name);
                        }
                    }
                }
                crate::semantic::func_body_assumptions(db, func)
            }
            BodyOwner::Const(c) => {
                if let Some(ty) = c.type_ref(db).to_opt()
                    && let Some(diag) = check_hir_ty_pending(db, ty, c.scope(), &mut cx)
                {
                    return Some(diag);
                }
                PredicateListId::empty_list(db)
            }
            _ => PredicateListId::empty_list(db),
        };

        let Some(body) = owner.body(db) else {
            continue;
        };

        // Tests 1 & 2 on all paths, patterns, and type annotations in `body`.
        if let Some(diag) = check_body_paths_pending(db, body, &seed_locals, &mut cx) {
            return Some(diag);
        }

        // Test 3: check trait references used in `body` against unsettled authored candidates.
        let scope = body.scope();
        for (_, expr) in body.exprs(db).iter() {
            let Partial::Present(Expr::Path(Partial::Present(path))) = expr else {
                continue;
            };
            if let Ok(res) = resolve_path(db, *path, scope, owner_assumptions, true) {
                match res {
                    PathRes::Trait(inst) | PathRes::TraitMethod(inst, _) => {
                        if let Some(diag) = check_authored_candidates_pending(
                            db,
                            request_view,
                            Some(inst.def(db)),
                            &mut cx,
                        ) {
                            return Some(diag);
                        }
                    }
                    PathRes::Func(func_ty) => {
                        if let TyData::TyBase(TyBase::Func(CallableDef::Func(callee))) =
                            func_ty.base_ty(db).data(db)
                        {
                            worklist.push(BodyOwner::Func(*callee, None));
                        }
                    }
                    PathRes::Const(c, _) => {
                        worklist.push(BodyOwner::Const(c));
                    }
                    _ => {}
                }
            }
        }

        // Run type inference on `owner` to follow `Expr::MethodCall` and
        // operator trait callees, and check Test 4 (Open input).
        let (diags, typed_body) = infer_body(db, owner);
        for (expr_id, _) in body.exprs(db).iter() {
            if let Some(callable) = typed_body.callable_expr(expr_id)
                && let CallableDef::Func(callee) = callable.callable_def
            {
                worklist.push(BodyOwner::Func(callee, None));
            }
        }

        // Test 4 (Open input): only fire on genuine open trait-goal / receiver
        // ambiguity diagnostics or unresolved inference variables at trait-call
        // or method-call sites, not unrelated type errors like `let x = []`.
        let has_open_trait_diag = diags.iter().any(|diag| {
            matches!(
                diag,
                FuncBodyDiag::Body(
                    BodyDiag::AmbiguousTrait { .. }
                        | BodyDiag::AmbiguousTraitInst { .. }
                        | BodyDiag::InvisibleAmbiguousTrait { .. }
                )
            )
        });
        let has_open_trait_var = body.exprs(db).iter().any(|(expr_id, expr)| {
            let is_trait_or_method_expr = match expr {
                Partial::Present(Expr::MethodCall(..)) => true,
                Partial::Present(Expr::Call(callee, _)) => {
                    matches!(
                        callee.data(db, body),
                        Partial::Present(Expr::Path(Partial::Present(path)))
                            if matches!(
                                resolve_path(db, *path, scope, owner_assumptions, true),
                                Ok(PathRes::Trait(_) | PathRes::TraitMethod(..))
                            )
                    )
                }
                _ => false,
            };
            is_trait_or_method_expr && typed_body.expr_ty(db, expr_id).has_var(db)
        });
        if has_open_trait_diag || has_open_trait_var {
            let mut labels = Vec::new();
            for &pm in pending_mods {
                let mod_name = mod_display_name(db, pm);
                if let Some(lbl) = item_label(
                    db,
                    ItemKind::Mod(pm),
                    format!(
                        "pending module `{mod_name}` may still supply a matching implementation"
                    ),
                ) {
                    labels.push(lbl);
                }
            }
            let message = if pending_mods.len() == 1 {
                let mod_name = mod_display_name(db, pending_mods[0]);
                format!(
                    "unresolved type inference in trait goal or receiver while generated module `{mod_name}` is still pending"
                )
            } else {
                "unresolved type inference in trait goal or receiver while generated modules are still pending"
                    .to_string()
            };
            return Some(PendingDiag {
                message,
                secondary_labels: labels,
            });
        }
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
    let ty = ty.as_view(db).unwrap_or(ty);
    let (head, args) = ty.decompose_ty_app(db);
    // Reject non-rigid / non-injective heads (associated type projections,
    // type parameters, inference variables, qualified types, type-level eval,
    // and invalid types).
    let TyData::TyBase(base) = head.data(db) else {
        return false;
    };
    let head_owned = match base {
        TyBase::Adt(adt) => scope_is_inside_mod(db, adt.adt_ref(db).scope(), owner_mod),
        TyBase::Contract(contract) => scope_is_inside_mod(db, contract.scope(), owner_mod),
        TyBase::TraitFamily(fc) => scope_is_inside_mod(db, fc.trait_(db).scope(), owner_mod),
        _ => false,
    };
    if head_owned {
        return true;
    }
    args.iter()
        .any(|&arg| ty_has_rigid_owned_decl(db, arg, owner_mod))
}

/// Validates SPEC §4.4 implementation locality for all `impl` and `impl Trait`
/// items generated inside `mod name with (Provider)`.
pub fn validate_generated_module_locality<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: Mod<'db>,
) -> Vec<String> {
    let mut errors = Vec::new();
    let mod_name = mod_display_name(db, mod_);
    let s_graph = mod_.top_mod(db).scope_graph(db);
    let mut stack = vec![mod_.scope()];
    while let Some(scope) = stack.pop() {
        for child in s_graph.child_items(scope) {
            match child {
                ItemKind::Mod(sub) => stack.push(sub.scope()),
                ItemKind::Impl(imp) => {
                    let self_ty = imp.ty(db);
                    if !self_ty.has_invalid(db) && !ty_has_rigid_owned_decl(db, self_ty, mod_) {
                        errors.push(format!(
                            "generated `impl` in `mod {mod_name}` must contain a rigid occurrence of a declaration owned by `mod {mod_name}`"
                        ));
                    }
                }
                ItemKind::ImplTrait(it) => {
                    let self_ty = it.ty(db);
                    let self_local =
                        !self_ty.has_invalid(db) && ty_has_rigid_owned_decl(db, self_ty, mod_);
                    let trait_local = it.trait_inst(db).is_some_and(|inst| {
                        scope_is_inside_mod(db, inst.def(db).scope(), mod_)
                            || inst
                                .args(db)
                                .iter()
                                .any(|&arg| ty_has_rigid_owned_decl(db, arg, mod_))
                    });
                    if !self_local && !trait_local {
                        errors.push(format!(
                            "generated `impl` in `mod {mod_name}` must contain a rigid occurrence of a declaration owned by `mod {mod_name}` in its trait reference or self type"
                        ));
                    }
                }
                _ => {}
            }
        }
    }
    errors
}
