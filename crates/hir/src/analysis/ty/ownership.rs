//! Source defaults are predicates of the declaration. A caller, re-export or
//! later instantiation must never apply the calling ingot's default a second time.

use super::{
    provider::authorized_builtin_ingot_view_in_scope,
    trait_resolution::PredicateListId,
    ty_def::{Kind, TyId},
};
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{PathRes, resolve_path},
    },
    hir_def::{
        GenericParamOwner, IngotView, TopLevelMod, Trait, TraitRefId, TypeBound,
        scope_graph::ScopeId,
    },
    lower::{AttrMisuseError, AttrMisuseErrorKind, DefaultBounds, default_bounds_header},
};
use common::stdlib::BuiltinLibrary;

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

/// Resolve the declaration without proving a goal or collecting its predicates.
/// This also handles checking core itself, before trait solving is available.
#[salsa::tracked(returns(copy))]
fn library_marker<'db>(db: &'db dyn HirAnalysisDb, core: IngotView<'db>) -> Option<Trait<'db>> {
    let module = core_module(db, core, "marker")?;
    let mut markers = module.all_traits(db).iter().copied().filter(|item| {
        item.name(db)
            .to_opt()
            .is_some_and(|n| n.data(db) == "Droppable")
            && item.scope().parent_module(db) == Some(module.scope())
    });
    let item = markers.next()?;
    (markers.next().is_none() && item.is_ownership_marker(db)).then_some(item)
}

pub(crate) fn marker<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> Option<Trait<'db>> {
    library_marker(db, core_view(db, scope)?)
}

fn core_view<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> Option<IngotView<'db>> {
    authorized_builtin_ingot_view_in_scope(db, scope, BuiltinLibrary::Core)
}

/// Keep the defining file alongside the predicate. A diagnostic resolves
/// the header's current location there, even after a whitespace-only edit.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) struct DefaultBound<'db> {
    pub(crate) file: TopLevelMod<'db>,
    pub(crate) marker: Trait<'db>,
}

#[salsa::tracked(returns(copy))]
fn selected_header<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: IngotView<'db>,
) -> Option<(TopLevelMod<'db>, DefaultBounds)> {
    let root = ingot.root_mod_at(db);
    if let Some(header) = default_bounds_header(db, root) {
        return Some((root, header));
    }
    let core = core_view(db, root.scope())?;
    if ingot == core {
        return None;
    }
    let prelude = core_module(db, core, "prelude")?;
    Some((prelude, default_bounds_header(db, prelude)?))
}

/// A miss during bootstrap must not silently weaken an exported signature.
/// Validate the declaration even in an ingot with no generic items.
pub(crate) fn invalid_marker<'db>(
    db: &'db dyn HirAnalysisDb,
    module: TopLevelMod<'db>,
) -> Option<AttrMisuseError> {
    let ingot = module.ingot_view(db);
    if module != ingot.root_mod_at(db) || marker(db, module.scope()).is_some() {
        return None;
    }
    let (file, header) = selected_header(db, ingot)?;
    Some(AttrMisuseError {
        kind: AttrMisuseErrorKind::InvalidForm {
            expected_form: "a public, empty, authored `Droppable` trait in the builtin core marker module",
        },
        file: file.file(db),
        primary_range: header.marker.unwrap_or(header.header),
        attr_name: "default_bounds".into(),
        target: "ingot",
        item_name: None,
    })
}

#[salsa::tracked(returns(copy))]
fn declared_default<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: IngotView<'db>,
) -> Option<DefaultBound<'db>> {
    let (file, header) = selected_header(db, ingot)?;
    header.marker?;
    Some(DefaultBound {
        file,
        marker: marker(db, ingot.root_mod_at(db).scope())?,
    })
}

pub(crate) fn is_marker_ref<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    reference: TraitRefId<'db>,
    marker: Trait<'db>,
) -> bool {
    if !reference
        .generic_args(db)
        .is_some_and(|args| args.is_empty(db))
    {
        return false;
    }
    let Some(path) = reference.path(db).to_opt() else {
        return false;
    };
    matches!(resolve_path(db,path,scope,PredicateListId::empty_list(db),false),
        Ok(PathRes::Trait(t)) if t.def(db)==marker)
}

/// A kind variable that will later be applied to a type is not itself `*`.
/// Only declaration binders of the proper kind receive a default.
pub(crate) fn default_for<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    declared_kind: Kind<'db>,
    bounds: impl IntoIterator<Item = &'db TypeBound<'db>>,
) -> Option<DefaultBound<'db>> {
    if !matches!(declared_kind, Kind::Star) {
        return None;
    }
    let default = declared_default(db, owner.scope().ingot_view(db))?;
    if matches!(owner,GenericParamOwner::Trait(t) if t==default.marker) {
        return None;
    }
    let suppressed = bounds.into_iter().any(|bound| match bound {
        TypeBound::Relaxed(r) => is_marker_ref(db, owner.scope(), *r, default.marker),
        _ => false,
    });
    (!suppressed).then_some(default)
}

/// Only predicates written about this binder can suppress its default.
/// Applied types, projections and inherited contracts are not binders.
pub(crate) fn parameter_default<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    ty: TyId<'db>,
    name: Option<crate::hir_def::IdentId<'db>>,
    inline: &'db [TypeBound<'db>],
) -> Option<DefaultBound<'db>> {
    let written = owner
        .where_clause_owner()
        .into_iter()
        .flat_map(|o| o.where_clause(db).type_predicates(db))
        .filter_map(move |(_, p)| {
            let hir = p.ty.to_opt()?;
            let binder = if ty.is_trait_self(db) {
                hir.is_self_ty(db)
            } else if let crate::hir_def::TypeKind::Path(path) = hir.data(db) {
                name.is_some() && path.to_opt().and_then(|p| p.as_ident(db)) == name
            } else {
                false
            };
            binder.then_some(p.bounds.iter())
        })
        .flatten();
    default_for(db, owner, ty.kind(db).clone(), inline.iter().chain(written))
}
