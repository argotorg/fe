use crate::core::hir_def::{ItemKind, PathId, Trait, WhereClauseOwner, scope_graph::ScopeId};
use common::indexmap::IndexSet;

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        items_in_scope::item_scope,
        path_resolver::{PathResErrorKind, early_type_definition, resolve_trait_path_definition},
        resolve_imports,
    },
};

/// Returns the all traits that are available in the given scope.
pub fn available_traits_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> &'db IndexSet<Trait<'db>> {
    available_traits_in_scope_impl(db, TraitScope::new(db, item_scope(db, scope)))
}

/// The candidates a method call or `Type::Item` path chooses among: a sole
/// candidate wherever its trait is, but among several only those `visible`
/// accepts, the ones whose trait is in scope, so an unrelated trait elsewhere,
/// even in another ingot, cannot make the selection ambiguous. When several
/// candidates are found and none is visible, they are all returned as the
/// error.
pub(crate) fn visible_candidates<T, P: Fn(&T) -> bool>(
    mut candidates: Vec<T>,
    visible: impl FnOnce() -> P,
) -> Result<Vec<T>, Vec<T>> {
    if candidates.len() < 2 {
        return Ok(candidates);
    }
    let visible = visible();
    if !candidates.iter().any(&visible) {
        return Err(candidates);
    }
    candidates.retain(visible);
    Ok(candidates)
}

/// The traits whose items a method call or `Type::Item` path in `scope` may
/// select among several candidates: those in scope, `traits` (such as the
/// traits of the assumptions), and all their super-traits.
///
/// Super-traits are found from their paths alone, as lowering names them.
/// Lowering a super-trait reference could resolve the path being selected
/// again, as `u8::N` in `trait Top: Parent<{ u8::N }>`, where `Top` is itself
/// in scope. Any super-trait missed here would silently make another candidate
/// the only one in scope.
pub(crate) fn traits_available_for_selection<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    traits: impl IntoIterator<Item = Trait<'db>>,
) -> IndexSet<Trait<'db>> {
    let mut pending: Vec<Trait<'db>> = available_traits_in_scope(db, scope)
        .iter()
        .copied()
        .chain(traits)
        .collect();
    let mut available = IndexSet::default();
    while let Some(trait_def) = pending.pop() {
        if !available.insert(trait_def) {
            continue;
        }
        pending.extend(declared_super_traits(db, trait_def));
    }
    available
}

/// The traits that the declaration of `trait_def` names as its super-traits,
/// in `trait_def: Super` and in a `Self: Super` predicate of its `where`
/// clause. They are found from the paths alone: no argument is lowered and no
/// parameter or bound of any trait is evaluated.
pub(crate) fn declared_super_traits<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_def: Trait<'db>,
) -> Vec<Trait<'db>> {
    declared_super_paths(db, trait_def)
        .filter_map(|path| resolve_trait_path_definition(db, path, trait_def.scope()))
        .collect()
}

/// A trait can become visible by any import name, including an alias or
/// an unnamed import, or through a supertrait of a visible declaration.
pub(super) fn trait_visibility_is_pending<'db: 'a, 'a>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    available: impl FnOnce() -> &'a IndexSet<Trait<'db>>,
) -> bool {
    let view = scope.ingot_view(db);
    if view.stage(db) != common::ingot::Stage::InterfaceInput
        || crate::core::meta_pending::collect_pending_mods(db, view).is_empty()
    {
        return false;
    }
    let mut current = Some(item_scope(db, scope));
    while let Some(layer) = current {
        if crate::core::meta_pending::pending_trait_import(db, layer) {
            return true;
        }
        current = layer.parent(db).map(|parent| item_scope(db, parent));
    }
    available().iter().any(|&def| {
        def.scope().ingot_view(db).stage(db) == common::ingot::Stage::InterfaceInput
            && declared_super_paths(db, def).any(|path| {
                matches!(
                    early_type_definition(db, path, def.scope(), true),
                    Err(PathResErrorKind::PendingDependency(_))
                )
            })
    })
}

fn declared_super_paths<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_def: Trait<'db>,
) -> impl Iterator<Item = PathId<'db>> {
    let super_refs = trait_def
        .super_trait_refs(db)
        .map(|super_ref| super_ref.trait_ref(db));
    let self_bounds = WhereClauseOwner::Trait(trait_def)
        .clause(db)
        .predicates(db)
        .filter(|pred| pred.is_self_subject(db))
        .flat_map(|pred| pred.bounds(db).map(|bound| bound.trait_ref(db)));
    super_refs
        .chain(self_bounds)
        .filter_map(|trait_ref| trait_ref.path(db).to_opt())
}

#[salsa::tracked]
pub(crate) fn available_traits_in_scope_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    t_scope: TraitScope<'db>,
) -> IndexSet<Trait<'db>> {
    let mut traits = IndexSet::default();
    let scope = t_scope.scope(db);

    let imports = &resolve_imports(db, scope.ingot_view(db)).1;
    if let Some(named) = imports.named_resolved.get(&scope) {
        named
            .values()
            .flat_map(|bucket| bucket.iter_ok())
            .for_each(|name_res| {
                if let Some(trait_) = name_res.trait_() {
                    traits.insert(trait_);
                }
            })
    }

    if let Some(glob) = imports.glob_resolved.get(&scope) {
        glob.iter()
            .flat_map(|(_, map)| map.values().flat_map(|v| v.iter()))
            .for_each(|name_res| {
                if let Some(trait_) = name_res.trait_() {
                    traits.insert(trait_);
                }
            })
    }

    if let Some(unnamed) = imports.unnamed_resolved.get(&scope) {
        unnamed
            .iter()
            .flat_map(|bucket| bucket.iter_ok())
            .for_each(|name_res| {
                if let Some(trait_) = name_res.trait_() {
                    traits.insert(trait_);
                }
            })
    }

    for child in scope.child_items(db) {
        if let ItemKind::Trait(trait_) = child {
            traits.insert(trait_);
        }
    }

    if let Some(parent) = scope.parent(db) {
        let parent_traits = available_traits_in_scope(db, parent);
        traits.extend(parent_traits.iter().copied());
    }

    traits
}

#[salsa::interned]
#[derive(Debug)]
pub struct TraitScope<'db> {
    #[returns(copy)]
    scope: ScopeId<'db>,
}
