//! Which implementations a requirement is compared with.
//!
//! This module holds the syntax-only key of an implementation's self type: the
//! one place that says, without lowering a type or evaluating a constant, which
//! implementations can have a given head. The method table, the table of
//! implementation constants and the trait implementation index narrow by it, so
//! asking about one type reads nothing of the implementations written for
//! another.

use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{NameResKind, resolve_type_path_definition},
        ty::{
            provider::AddressSpace,
            trait_lower::ImplSelfKey,
            ty_def::{PrimTy, TyBase},
        },
    },
    core::hir_def::{
        ItemKind, TypeId as HirTyId, TypeKind as HirTyKind, TypeMode, scope_graph::ScopeId,
    },
};

/// How many type aliases the key follows to reach the head that a written type
/// names. Past it the type has no key and is read with every other unkeyed one.
const MAX_ALIAS_DEPTH: u8 = 8;

/// The key of the head that the written type `ty`, in `scope`, names: the
/// struct, enum or contract it resolves to (following type aliases to their
/// written target), or its primitive. `None` when the syntax does not name a
/// head. It never lowers a type and never evaluates a constant.
pub(crate) fn raw_self_key<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
) -> Option<ImplSelfKey<'db>> {
    follow(db, ty, scope, 0)
}

fn follow<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    depth: u8,
) -> Option<ImplSelfKey<'db>> {
    if depth > MAX_ALIAS_DEPTH {
        return None;
    }
    match ty.data(db) {
        HirTyKind::Ptr(_) => Some(ImplSelfKey::Prim(PrimTy::Ptr(AddressSpace::Memory))),
        HirTyKind::Mode(TypeMode::Mut, _) => Some(ImplSelfKey::Prim(PrimTy::BorrowMut)),
        HirTyKind::Mode(TypeMode::Ref, _) => Some(ImplSelfKey::Prim(PrimTy::BorrowRef)),
        HirTyKind::Mode(TypeMode::MaybeMut, _) => None,
        HirTyKind::Mode(TypeMode::Own, inner) => follow(db, inner.to_opt()?, scope, depth),
        HirTyKind::Path(path) => match resolve_type_path_definition(db, path.to_opt()?, scope)? {
            NameResKind::Prim(prim) => match TyBase::from(prim) {
                TyBase::Prim(prim) => Some(ImplSelfKey::Prim(prim)),
                TyBase::Adt(_)
                | TyBase::Contract(_)
                | TyBase::Func(_)
                | TyBase::Closure(_)
                | TyBase::Shape(_) => unreachable!(),
            },
            NameResKind::Scope(
                scope @ ScopeId::Item(
                    ItemKind::Struct(_) | ItemKind::Enum(_) | ItemKind::Contract(_),
                ),
            ) => Some(ImplSelfKey::Item(scope)),
            NameResKind::Scope(ScopeId::Item(ItemKind::TypeAlias(alias))) => {
                let target = crate::core::semantic::type_alias_written_target(db, alias)?;
                follow(db, target, alias.scope(), depth + 1)
            }
            NameResKind::Scope(_) => None,
        },
        HirTyKind::Tuple(tuple) => Some(ImplSelfKey::Prim(PrimTy::Tuple(tuple.data(db).len()))),
        HirTyKind::Array(..) => Some(ImplSelfKey::Prim(PrimTy::Array)),
        HirTyKind::Never => None,
    }
}

/// The key under which a lowered type's head is looked up. `None` for heads
/// that the written key cannot name exactly (pointers and borrows, which the
/// written key keeps coarse, functions, closures and shapes): nothing is
/// narrowed then.
pub(crate) fn self_key_of_base<'db>(
    db: &'db dyn HirAnalysisDb,
    base: &TyBase<'db>,
) -> Option<ImplSelfKey<'db>> {
    match base {
        TyBase::Adt(adt) => Some(ImplSelfKey::Item(adt.scope(db))),
        TyBase::Contract(contract) => Some(ImplSelfKey::Item(contract.scope())),
        TyBase::Prim(PrimTy::Ptr(_) | PrimTy::BorrowMut | PrimTy::BorrowRef) => None,
        TyBase::Prim(prim) => Some(ImplSelfKey::Prim(*prim)),
        TyBase::Func(_) | TyBase::Closure(_) | TyBase::Shape(_) => None,
    }
}

/// Whether an implementation written under `entry` can be one for the head
/// looked up as `lookup`: an unkeyed implementation always can, and nothing is
/// narrowed when the lookup has no key.
pub(crate) fn key_admits<'db>(
    entry: Option<ImplSelfKey<'db>>,
    lookup: Option<ImplSelfKey<'db>>,
) -> bool {
    match (entry, lookup) {
        (_, None) | (None, Some(_)) => true,
        (Some(entry), Some(lookup)) => entry == lookup,
    }
}
