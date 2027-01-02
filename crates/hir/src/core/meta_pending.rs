//! Pending imports and generated implementation locality (SPEC sections 4.3 and 4.4).
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{
            EarlyNameQueryId, NameDerivation, NameDomain, NameResBucket, NameResKind,
            NameResolutionError, PropagationResult, QueryDirective, glob_resolutions,
            is_scope_visible_from, is_use_visible, resolve_imports_raw, resolve_query, walk_open,
        },
        ty::{
            const_ty::{ConstTyData, ConstTyId},
            ty_def::{TyBase, TyData, TyId, TyVar, TyVarSort},
            visitor::{TyVisitor, walk_const_ty, walk_ty},
        },
    },
    hir_def::{IdentId, ItemKind, Mod, Partial, Use, UsePathSegment, scope_graph::ScopeId},
};
use rustc_hash::{FxHashMap, FxHashSet};

#[cfg(test)]
thread_local! {
    static DISPLACE_EVALS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

type ImportQuery<'db> = (Use<'db>, NameDomain, Option<IdentId<'db>>);
type DisplaceKey<'db> = (
    ScopeId<'db>,
    Option<ScopeId<'db>>,
    bool,
    NameResKind<'db>,
    IdentId<'db>,
    NameDomain,
);

#[derive(Default)]
pub(crate) struct CheckCx<'db> {
    binding_position: bool,
    visible_from: Option<ScopeId<'db>>,
    use_memo: FxHashMap<ImportQuery<'db>, Option<Mod<'db>>>,
    displace_memo: FxHashMap<DisplaceKey<'db>, Option<Mod<'db>>>,
    resolving: FxHashMap<Use<'db>, usize>,
    use_visited: FxHashSet<ImportQuery<'db>>,
    displace_visited: FxHashMap<DisplaceKey<'db>, usize>,
    frame_depth: usize,
    resolving_hit_depth: Option<usize>,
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

#[salsa::tracked(returns(copy))]
pub(crate) fn has_pending_mods_in_graph<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> bool {
    let mut stack = vec![view];
    let mut visited = FxHashSet::default();
    while let Some(cur) = stack.pop() {
        if !visited.insert(cur) {
            continue;
        }
        if !collect_pending_mods(db, cur).is_empty() {
            return true;
        }
        for &(_, dep) in cur.resolved_external_ingots_at(db) {
            stack.push(dep);
        }
    }
    false
}

fn walk_open_visible<'db>(
    db: &'db dyn HirAnalysisDb,
    query: EarlyNameQueryId<'db>,
    domain: NameDomain,
    visible_from: Option<ScopeId<'db>>,
    cx: &mut CheckCx<'db>,
) -> Result<NameResBucket<'db>, Mod<'db>> {
    let prev = std::mem::replace(&mut cx.visible_from, visible_from);
    let res = walk_open(db, query, domain, cx);
    cx.visible_from = prev;
    res
}

pub(crate) fn use_diag_is_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
    failed_segment: usize,
    domain: NameDomain,
    is_not_found: bool,
) -> bool {
    let mut cx = CheckCx::default();
    let Some(path) = use_item.path(db).to_opt() else {
        return false;
    };
    let len = path.data(db).len();
    cx.resolving.insert(use_item, cx.frame_depth);
    let pending = if failed_segment + 1 < len {
        use_path_pending_upto(
            db,
            use_item,
            Some(failed_segment),
            None,
            NameDomain::TYPE,
            &mut cx,
        )
        .is_some()
    } else if domain == (NameDomain::TYPE | NameDomain::VALUE) {
        let ty = use_path_pending_upto(
            db,
            use_item,
            Some(failed_segment),
            None,
            NameDomain::TYPE,
            &mut cx,
        )
        .is_some();
        let val = use_path_pending_upto(
            db,
            use_item,
            Some(failed_segment),
            None,
            NameDomain::VALUE,
            &mut cx,
        )
        .is_some();
        if is_not_found { ty || val } else { ty && val }
    } else {
        use_path_pending_upto(db, use_item, Some(failed_segment), None, domain, &mut cx).is_some()
    };
    cx.resolving.remove(&use_item);
    pending
}

/// Returns the pending module that `use_item` crosses into, following
/// intermediate module re-exports (`pub use ...`).
fn use_crosses_pending_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
    wanted: Option<IdentId<'db>>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    if let Some(&cached) = cx.use_memo.get(&(use_item, domain, wanted)) {
        return cached;
    }
    let is_top = cx.use_visited.is_empty();
    if !cx.use_visited.insert((use_item, domain, wanted)) {
        return None;
    }
    let only_self_resolving = cx.resolving.is_empty();
    cx.resolving.insert(use_item, cx.frame_depth);
    let result = use_path_pending_upto(db, use_item, None, wanted, domain, cx);
    cx.resolving.remove(&use_item);
    // A settled prefix can shadow a pending glob inspected on the way.
    // Its negative answer says nothing about those nested imports.
    if (is_top && only_self_resolving) || result.is_some() {
        cx.use_memo.insert((use_item, domain, wanted), result);
    }
    if is_top {
        cx.use_visited.clear();
    }
    result
}

fn use_path_pending_upto<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
    max_segment: Option<usize>,
    wanted: Option<IdentId<'db>>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    let path = use_item.path(db).to_opt()?;
    let segs = path.data(db);
    if segs.is_empty() {
        return None;
    }
    let limit = max_segment.unwrap_or(segs.len() - 1).min(segs.len() - 1);
    let scope = use_item
        .scope()
        .parent(db)
        .unwrap_or_else(|| use_item.scope());
    let mut cur_scope = scope;
    for (idx, seg) in segs.iter().enumerate().take(limit + 1) {
        let is_last = idx + 1 == segs.len();
        let seg_domain = if is_last { domain } else { NameDomain::TYPE };
        match seg {
            Partial::Present(UsePathSegment::Ident(ident)) => {
                let directive = if idx == 0 {
                    QueryDirective::new()
                } else {
                    QueryDirective::new().disallow_lex()
                };
                let query = EarlyNameQueryId::new(db, *ident, cur_scope, directive);
                if let Err(m) =
                    walk_open_visible(db, query, seg_domain, (idx > 0).then_some(scope), cx)
                {
                    return Some(m);
                }
                if idx == limit {
                    return None;
                }
                let Ok(res) = resolve_query(db, query).pick(NameDomain::TYPE) else {
                    return None;
                };
                if !res.is_visible(db, scope) {
                    return None;
                }
                let next_scope = res.scope()?;
                if let ScopeId::Item(ItemKind::Mod(m)) = next_scope
                    && m.is_pending_mod(db)
                {
                    return Some(m);
                }
                cur_scope = next_scope;
            }
            Partial::Present(UsePathSegment::Glob) => {
                return mod_scope_reexport_pending(db, cur_scope, scope, wanted, domain, cx);
            }
            Partial::Absent => return None,
        }
    }
    None
}

fn mod_scope_reexport_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_scope: ScopeId<'db>,
    glob_from: ScopeId<'db>,
    wanted: Option<IdentId<'db>>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
) -> Option<Mod<'db>> {
    // All named re-exports share the same visibility and precedence map.
    let visible = std::cell::LazyCell::new(|| glob_resolutions(db, mod_scope, glob_from));
    cx.pending_import(db, mod_scope, wanted, domain, Some(glob_from), |source| {
        let name = wanted.or_else(|| match source {
            NameDerivation::NamedImported(u) => u.imported_name(db),
            _ => None,
        });
        let Some(name) = name else { return false };
        visible
            .get(&name)
            .into_iter()
            .flatten()
            .any(|r| r.domain.intersects(domain) && r.derivation.cmp_precedence(source).is_gt())
    })
}

fn resolve_use_prefix_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    use_item: Use<'db>,
) -> Option<(ScopeId<'db>, ScopeId<'db>)> {
    let path = use_item.path(db).to_opt()?;
    let segs = path.data(db);
    let (_, prefixes) = segs.split_last()?;
    let scope = use_item
        .scope()
        .parent(db)
        .unwrap_or_else(|| use_item.scope());
    let mut cur_scope = scope;
    for (idx, seg) in prefixes.iter().enumerate() {
        let Partial::Present(UsePathSegment::Ident(ident)) = seg else {
            return None;
        };
        let directive = if idx == 0 {
            QueryDirective::new()
        } else {
            QueryDirective::new().disallow_lex()
        };
        let query = EarlyNameQueryId::new(db, *ident, cur_scope, directive);
        let Ok(res) = resolve_query(db, query).pick(NameDomain::TYPE) else {
            return None;
        };
        if !res.is_visible(db, scope) {
            return None;
        }
        cur_scope = res.scope()?;
    }
    Some((scope, cur_scope))
}

fn named_route_displaceable<'db>(
    db: &'db dyn HirAnalysisDb,
    u: Use<'db>,
    kind: NameResKind<'db>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
    min_dep_depth: &mut usize,
) -> Option<Mod<'db>> {
    let path = u.path(db).to_opt()?;
    let segs = path.data(db);
    let len = segs.len();
    let Partial::Present(UsePathSegment::Ident(tail_ident)) = segs.last()? else {
        return None;
    };
    cx.resolving.insert(u, cx.frame_depth);
    let pending = (|| {
        if len >= 2 {
            let prefix_pending =
                use_path_pending_upto(db, u, Some(len - 2), None, NameDomain::TYPE, cx);
            if prefix_pending.is_some() {
                return prefix_pending;
            }
        }
        let (from, target) = resolve_use_prefix_scope(db, u)?;
        if len >= 2 {
            kind_displaceable_in_scope(
                db,
                target,
                Some(from),
                false,
                kind,
                *tail_ident,
                domain,
                cx,
                min_dep_depth,
            )
        } else {
            kind_displaceable_in_scope(
                db,
                from,
                None,
                true,
                kind,
                *tail_ident,
                domain,
                cx,
                min_dep_depth,
            )
        }
    })();
    cx.resolving.remove(&u);
    pending
}

fn glob_route_displaceable<'db>(
    db: &'db dyn HirAnalysisDb,
    glob_use: Use<'db>,
    kind: NameResKind<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
    min_dep_depth: &mut usize,
) -> Option<Mod<'db>> {
    let path = glob_use.path(db).to_opt()?;
    let len = path.data(db).len();
    cx.resolving.insert(glob_use, cx.frame_depth);
    let pending = (|| {
        if len >= 2 {
            let prefix_pending =
                use_path_pending_upto(db, glob_use, Some(len - 2), None, NameDomain::TYPE, cx);
            if prefix_pending.is_some() {
                return prefix_pending;
            }
        }
        let (from, mod_scope) = resolve_use_prefix_scope(db, glob_use)?;
        kind_displaceable_in_scope(
            db,
            mod_scope,
            Some(from),
            false,
            kind,
            ident,
            domain,
            cx,
            min_dep_depth,
        )
    })();
    cx.resolving.remove(&glob_use);
    pending
}

#[allow(clippy::too_many_arguments)]
fn kind_displaceable_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    visible_from: Option<ScopeId<'db>>,
    allow_lex: bool,
    kind: NameResKind<'db>,
    ident: IdentId<'db>,
    domain: NameDomain,
    cx: &mut CheckCx<'db>,
    min_dep_depth: &mut usize,
) -> Option<Mod<'db>> {
    let key = (scope, visible_from, allow_lex, kind, ident, domain);
    let local_dep_depth = cx
        .resolving
        .iter()
        .filter(|(u, _)| u.scope().parent(db) == Some(scope))
        .map(|(_, &depth)| depth)
        .min();
    if local_dep_depth.is_none()
        && let Some(&cached) = cx.displace_memo.get(&key)
    {
        return cached;
    }
    if let Some(&visited_depth) = cx.displace_visited.get(&key) {
        *min_dep_depth = (*min_dep_depth).min(visited_depth);
        return None;
    }
    #[cfg(test)]
    DISPLACE_EVALS.with(|c| c.set(c.get() + 1));
    let my_depth = cx.frame_depth + 1;
    cx.frame_depth = my_depth;
    cx.displace_visited.insert(key, my_depth);
    let saved_hit = cx.resolving_hit_depth.take();
    let mut sub_dep_depth = local_dep_depth.unwrap_or(usize::MAX);
    let result = (|| {
        // 1. A visible direct definition is irreplaceable and shadows imports.
        for edge in scope.scope_graph(db).edges(scope) {
            if edge.kind.propagate(db, ident, false) == PropagationResult::Terminated
                && NameDomain::from_scope(db, edge.dest).intersects(domain)
                && visible_from.is_none_or(|from| is_scope_visible_from(db, edge.dest, from))
            {
                return None;
            }
        }

        // 2. Named imports: if any visible named import supplies `kind`, every
        //    such supplying route must be displaceable for `kind` to disappear.
        let mut saw_named_supplying_kind = false;
        let mut saw_named_in_domain = false;
        let mut named_displaced_by = None;
        for child in scope.scope_graph(db).child_items(scope) {
            let ItemKind::Use(u) = child else { continue };
            if u.is_glob(db)
                || u.is_unnamed(db)
                || u.imported_name(db) != Some(ident)
                || visible_from.is_some_and(|from| !is_use_visible(db, from, u))
                || cx.resolving.contains_key(&u)
            {
                continue;
            }
            let Some(path) = u.path(db).to_opt() else {
                continue;
            };
            let segs = path.data(db);
            let len = segs.len();
            let Some(Partial::Present(UsePathSegment::Ident(tail_ident))) = segs.last() else {
                continue;
            };
            let Some((from, target)) = resolve_use_prefix_scope(db, u) else {
                continue;
            };
            let directive = if len == 1 {
                QueryDirective::new()
            } else {
                QueryDirective::new().disallow_lex()
            };
            let query = EarlyNameQueryId::new(db, *tail_ident, target, directive);
            let picked = resolve_query(db, query).pick(domain);
            let supplies_domain = match picked {
                Ok(r) => r.is_visible(db, from),
                Err(NameResolutionError::Ambiguous(cands)) => {
                    cands.iter().any(|r| r.is_visible(db, from))
                }
                Err(_) => false,
            };
            if supplies_domain {
                saw_named_in_domain = true;
            }
            let supplies_kind = match picked {
                Ok(r) => r.kind == kind && r.is_visible(db, from),
                Err(NameResolutionError::Ambiguous(cands)) => cands
                    .iter()
                    .any(|r| r.kind == kind && r.is_visible(db, from)),
                Err(_) => false,
            };
            if !supplies_kind {
                continue;
            }
            saw_named_supplying_kind = true;
            match named_route_displaceable(db, u, kind, domain, cx, &mut sub_dep_depth) {
                Some(m) => {
                    named_displaced_by.get_or_insert(m);
                }
                None => return None,
            }
        }
        if saw_named_supplying_kind {
            return named_displaced_by;
        }
        if saw_named_in_domain {
            return None;
        }

        // 3. Glob imports: a strictly higher-precedence visible pending named
        //    import shadows every glob in this scope; otherwise every glob
        //    route supplying `kind` must be displaceable.
        if let Some(m) = cx.pending_import(db, scope, Some(ident), domain, visible_from, |source| {
            matches!(source, NameDerivation::GlobImported(_))
        }) {
            return Some(m);
        }
        let imports = &resolve_imports_raw(db, scope.ingot_view(db)).1;
        let mut saw_glob_supplying_kind = false;
        let mut saw_glob_in_domain = false;
        let mut glob_displaced_by = None;
        if let Some(globs) = imports.glob_resolved.get(&scope) {
            for (&glob_use, names) in globs.iter() {
                if visible_from.is_some_and(|from| !is_use_visible(db, from, glob_use))
                    || cx.resolving.contains_key(&glob_use)
                {
                    continue;
                }
                let Some(rs) = names.get(&ident) else {
                    continue;
                };
                if rs.iter().any(|r| r.domain.intersects(domain)) {
                    saw_glob_in_domain = true;
                }
                let supplies_kind = rs
                    .iter()
                    .any(|r| r.kind == kind && r.domain.intersects(domain));
                if !supplies_kind {
                    continue;
                }
                saw_glob_supplying_kind = true;
                match glob_route_displaceable(
                    db,
                    glob_use,
                    kind,
                    ident,
                    domain,
                    cx,
                    &mut sub_dep_depth,
                ) {
                    Some(m) => {
                        glob_displaced_by.get_or_insert(m);
                    }
                    None => return None,
                }
            }
        }
        if saw_glob_supplying_kind {
            return glob_displaced_by;
        }
        if saw_glob_in_domain {
            return None;
        }

        // 4. Lexical parent (only for 1-segment local lookups).
        if allow_lex {
            if let Some(m) = cx.pending_import(db, scope, Some(ident), domain, None, |_| false) {
                return Some(m);
            }
            if let Some(parent) = scope.lex_parent(db) {
                return kind_displaceable_in_scope(
                    db,
                    parent,
                    None,
                    true,
                    kind,
                    ident,
                    domain,
                    cx,
                    &mut sub_dep_depth,
                );
            }
        }
        None
    })();
    let sub_hit = cx.resolving_hit_depth.take();
    cx.resolving_hit_depth = saved_hit;
    cx.displace_visited.remove(&key);
    cx.frame_depth = my_depth - 1;
    if let Some(hit) = sub_hit {
        sub_dep_depth = sub_dep_depth.min(hit);
    }
    if sub_dep_depth < my_depth {
        *min_dep_depth = (*min_dep_depth).min(sub_dep_depth);
    } else {
        cx.displace_memo.insert(key, result);
    }
    result
}

/// Can an import in this scope add a trait after a pending module is expanded?
pub(crate) fn pending_trait_import<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> bool {
    CheckCx::default()
        .pending_import(db, scope, None, NameDomain::TYPE, None, |_| false)
        .is_some()
}

impl<'db> CheckCx<'db> {
    fn pending_import(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        wanted: Option<IdentId<'db>>,
        domain: NameDomain,
        glob_from: Option<ScopeId<'db>>,
        shadowed: impl Fn(&NameDerivation<'db>) -> bool,
    ) -> Option<Mod<'db>> {
        for child in scope.scope_graph(db).child_items(scope) {
            let ItemKind::Use(u) = child else { continue };
            // A plain let cannot branch on a match. If a completed glob
            // turns the binding into a refutable pattern, the final body
            // check rejects it. A named import still has to be resolved,
            // including any globs along its own path.
            if self.binding_position && self.resolving.is_empty() && u.is_glob(db) {
                continue;
            }
            // A use cannot supply its own prefix, even in another domain.
            if let Some(&depth) = self.resolving.get(&u) {
                self.resolving_hit_depth =
                    Some(self.resolving_hit_depth.map_or(depth, |cur| cur.min(depth)));
                continue;
            }
            if (u.is_unnamed(db) && (wanted.is_some() || glob_from.is_some()))
                || wanted.is_some_and(|id| u.imported_name(db).is_some_and(|name| name != id))
                || glob_from.is_some_and(|from| !is_use_visible(db, from, u))
            {
                continue;
            }
            let source = if u.is_glob(db) {
                NameDerivation::GlobImported(u)
            } else {
                NameDerivation::NamedImported(u)
            };
            if !shadowed(&source)
                && let Some(module) = use_crosses_pending_mod(db, u, wanted, domain, self)
            {
                return Some(module);
            }
        }
        None
    }

    /// Only absence allows a pending import from a parent scope to compete.
    /// An ordinary conflict is conclusive unless a local import can affect it.
    pub(crate) fn layer_absent(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        ident: IdentId<'db>,
        domain: NameDomain,
        bucket: &NameResBucket<'db>,
    ) -> Result<bool, Mod<'db>> {
        let visible_from = self.visible_from.take();
        if let ScopeId::Item(ItemKind::Mod(m)) = scope
            && m.is_pending_mod(db)
        {
            return Err(m);
        }
        let settled = bucket.pick(domain);
        let can_check = matches!(
            scope,
            ScopeId::Block(..) | ScopeId::Item(ItemKind::Mod(_) | ItemKind::TopMod(_))
        );
        if scope.ingot_view(db).stage(db) != common::ingot::Stage::InterfaceInput
            && let Err(NameResolutionError::Ambiguous(candidates)) = settled
        {
            if !can_check {
                return Ok(false);
            }
            if let Some(module) =
                self.pending_import(db, scope, Some(ident), domain, visible_from, |source| {
                    candidates
                        .first()
                        .is_some_and(|res| res.derivation.cmp_precedence(source).is_ge())
                })
            {
                return Err(module);
            }
            let mut seen_kinds = FxHashSet::default();
            let mut survivors = 0usize;
            let mut displaced_by = None;
            let mut nested_dep_depth = usize::MAX;
            for res in candidates {
                if !seen_kinds.insert(res.kind) {
                    continue;
                }
                match kind_displaceable_in_scope(
                    db,
                    scope,
                    visible_from,
                    false,
                    res.kind,
                    ident,
                    domain,
                    self,
                    &mut nested_dep_depth,
                ) {
                    Some(m) => {
                        if displaced_by.is_none() {
                            displaced_by = Some(m);
                        }
                    }
                    None => survivors += 1,
                }
            }
            if nested_dep_depth < usize::MAX {
                self.resolving_hit_depth = Some(
                    self.resolving_hit_depth
                        .map_or(nested_dep_depth, |cur| cur.min(nested_dep_depth)),
                );
            }
            if survivors < 2
                && let Some(m) = displaced_by
            {
                return Err(m);
            }
            return Ok(false);
        }
        // NameResBucket::push keeps only candidates tied at the highest
        // precedence. A weaker import cannot change even an ambiguous result.
        let strongest = match settled {
            Ok(res) => Some(res),
            Err(NameResolutionError::Ambiguous(candidates)) => candidates.first(),
            Err(_) => None,
        };
        if can_check
            && let Some(module) =
                self.pending_import(db, scope, Some(ident), domain, visible_from, |source| {
                    strongest.is_some_and(|res| res.derivation.cmp_precedence(source).is_gt())
                })
        {
            return Err(module);
        }
        Ok(matches!(settled, Err(NameResolutionError::NotFound)))
    }
}

#[salsa::tracked]
fn open_bucket<'db>(
    db: &'db dyn HirAnalysisDb,
    q: EarlyNameQueryId<'db>,
    domain: NameDomain,
    binding_position: bool,
    visible_from: Option<ScopeId<'db>>,
) -> Result<NameResBucket<'db>, Mod<'db>> {
    let mut cx = CheckCx {
        binding_position,
        visible_from,
        ..Default::default()
    };
    walk_open(db, q, domain, &mut cx)
}

pub(crate) fn lookup<'db>(
    db: &'db dyn HirAnalysisDb,
    q: EarlyNameQueryId<'db>,
    domain: NameDomain,
) -> Result<&'db NameResBucket<'db>, Mod<'db>> {
    lookup_in(db, q, domain, false, None)
}

pub(crate) fn lookup_visible<'db>(
    db: &'db dyn HirAnalysisDb,
    q: EarlyNameQueryId<'db>,
    domain: NameDomain,
    visible_from: Option<ScopeId<'db>>,
) -> Result<&'db NameResBucket<'db>, Mod<'db>> {
    lookup_in(db, q, domain, false, visible_from)
}

pub(crate) fn lookup_pattern<'db>(
    db: &'db dyn HirAnalysisDb,
    q: EarlyNameQueryId<'db>,
    refutable: bool,
) -> Result<&'db NameResBucket<'db>, Mod<'db>> {
    lookup_in(db, q, NameDomain::VALUE, !refutable, None)
}

fn lookup_in<'db>(
    db: &'db dyn HirAnalysisDb,
    q: EarlyNameQueryId<'db>,
    domain: NameDomain,
    binding_position: bool,
    visible_from: Option<ScopeId<'db>>,
) -> Result<&'db NameResBucket<'db>, Mod<'db>> {
    let view = q.scope(db).ingot_view(db);
    if !has_pending_mods_in_graph(db, view) {
        return Ok(resolve_query(db, q));
    }
    open_bucket(db, q, domain, binding_position, visible_from)
        .as_ref()
        .map_err(|m| *m)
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

/// Returns `true` if a generated module in `origin` can satisfy
/// `ImplTrait::trait_impl_admissibility` for an `impl` matching `goal`.
pub(crate) fn ingot_may_implement_trait_goal<'db>(
    db: &'db dyn HirAnalysisDb,
    origin: common::ingot::Ingot<'db>,
    goal: crate::analysis::ty::trait_def::TraitInstId<'db>,
) -> bool {
    if goal.def(db).ingot(db) == origin {
        return true;
    }
    let (head, _) = goal.self_ty(db).decompose_ty_app(db);
    match head.data(db) {
        TyData::TyBase(_) | TyData::ConstTy(_) => {
            head.ingot_view(db).map(|view| view.ingot(db)) == Some(origin)
        }
        TyData::TyVar(var) => matches!(var.sort, TyVarSort::General | TyVarSort::Diverging),
        TyData::TyParam(_)
        | TyData::AssocTy(_)
        | TyData::QualifiedTy(_)
        | TyData::TypeEval(_)
        | TyData::Never
        | TyData::Invalid(_) => true,
        TyData::TyApp(..) => unreachable!("decompose_ty_app strips TyApp"),
    }
}

/// Returns `true` if `ty` contains an open inference position that can unify
/// with a rigid occurrence of a nominal declaration owned by a pending module
/// (mirroring `ty_has_rigid_owned_decl`). Reuses `TyVisitor` / `walk_ty` so
/// nested closure components (`parent_args`, `captures`, `params`, `ret_ty`,
/// `effects`), applications, projections, and const types are all inspected.
/// Restricted literal variables (`Integral`, `String`, `StringLen`) and
/// non-`Type` const variables can only bind to primitive/string/const values,
/// never to a nominal declaration emitted by a pending module.
pub(crate) fn ty_may_unify_with_generated_decl<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> bool {
    if !ty.has_var(db) {
        return false;
    }
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        seen: FxHashSet<TyId<'db>>,
        found: bool,
    }
    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.found || !ty.has_var(self.db) || !self.seen.insert(ty) {
                return;
            }
            if matches!(ty.data(self.db), TyData::TypeEval(_)) {
                self.found = true;
                return;
            }
            walk_ty(self, ty);
        }
        fn visit_var(&mut self, var: &TyVar<'db>) {
            if matches!(var.sort, TyVarSort::General | TyVarSort::Diverging) {
                self.found = true;
            }
        }
        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            if self.found {
                return;
            }
            if let ConstTyData::TyVar(_, val_ty) = const_ty.data(self.db) {
                self.visit_ty(*val_ty);
                if val_ty.is_type_val(self.db).is_some() {
                    self.found = true;
                }
                return;
            }
            walk_const_ty(self, const_ty);
        }
    }
    let mut finder = Finder {
        db,
        seen: FxHashSet::default(),
        found: false,
    };
    finder.visit_ty(ty);
    finder.found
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

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;

    use super::*;
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn alias_diamond_displacement_evals_stay_linear() {
        let mut src = String::from(
            r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
mod a { pub const VALUE: usize = 1 }
mod b { pub const VALUE: usize = 2 }
mod d0a {
    use super::a::*
    use super::generated::VALUE
    pub use VALUE as RESULT
}
mod d0b {
    use super::b::*
    use super::generated::VALUE
    pub use VALUE as RESULT
}
"#,
        );
        let layers = 12usize;
        for i in 1..layers {
            let prev = i - 1;
            src.push_str(&format!(
                "mod d{i}a {{\n    pub use super::d{prev}a::*\n    pub use super::d{prev}b::*\n}}\nmod d{i}b {{\n    pub use super::d{prev}a::*\n    pub use super::d{prev}b::*\n}}\n"
            ));
        }
        let last = layers - 1;
        src.push_str(&format!(
            "mod consumer {{\n    use super::d{last}a::*\n    use super::d{last}b::*\n}}\n"
        ));

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(Utf8PathBuf::from("alias_diamond_evals.fe"), &src);
        let (top_mod, _) = db.top_mod(file);

        let mut consumer_scope = None;
        let mut generated_mod = None;
        for child in top_mod.children_non_nested(&db) {
            if let ItemKind::Mod(m) = child {
                match m.name(&db).to_opt().map(|n| n.data(&db).as_str()) {
                    Some("consumer") => consumer_scope = Some(m.scope()),
                    Some("generated") => generated_mod = Some(m),
                    _ => {}
                }
            }
        }
        let consumer_scope = consumer_scope.expect("consumer mod");
        let generated_mod = generated_mod.expect("generated mod");

        DISPLACE_EVALS.with(|c| c.set(0));
        let query = EarlyNameQueryId::new(
            &db,
            IdentId::new(&db, "RESULT".to_string()),
            consumer_scope,
            QueryDirective::new(),
        );
        let result = lookup(&db, query, NameDomain::VALUE);
        let evals = DISPLACE_EVALS.with(|c| c.get());
        assert_eq!(result.err(), Some(generated_mod));
        assert!(
            evals > 0 && evals <= 200,
            "expected linear displacement evals for composed alias diamond, got {evals}"
        );
    }
}
