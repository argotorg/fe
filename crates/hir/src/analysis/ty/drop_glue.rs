//! Which values the compiler destroys: a type's drop glue.

use num_traits::ToPrimitive;

use super::{
    adt_def::AdtRef,
    corelib::resolve_core_trait,
    normalize::normalize_ty_preserving_validity,
    trait_def::{ImplementorId, impls_for_trait_def},
    trait_lower::lower_impl_trait,
    trait_resolution::PredicateListId,
    ty_def::{PrimTy, ShapeCon, TyBase, TyData, TyId},
    ty_is_copy,
};
use crate::{
    analysis::HirAnalysisDb,
    hir_def::{Func, scope_graph::ScopeId},
};

/// Whether destroying a value of a type may run a `Drop` implementation, proved
/// structurally and independently of any compilation target.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum DestructorStatus {
    /// Destroying a value of this type is proved to run no `Drop` code
    /// (target-independently, under the given scope and assumptions).
    Trivial,
    /// Whether destruction runs a `Drop` impl cannot yet be determined
    /// (unresolved type parameter, associated/qualified type, type var,
    /// opaque value/carrier shape, or unknown array length on a non-trivial element).
    Unresolved,
    /// Destroying a value of this type is proved to run a `Drop` impl.
    HasDrop,
}

impl DestructorStatus {
    pub fn combine(self, other: Self) -> Self {
        match (self, other) {
            (Self::HasDrop, _) | (_, Self::HasDrop) => Self::HasDrop,
            (Self::Unresolved, _) | (_, Self::Unresolved) => Self::Unresolved,
            (Self::Trivial, Self::Trivial) => Self::Trivial,
        }
    }
}

fn ty_destructor_status_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: ScopeId<'db>,
    _: PredicateListId<'db>,
    _: TyId<'db>,
) -> DestructorStatus {
    DestructorStatus::Trivial
}

fn ty_destructor_status_list<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    tys: &[TyId<'db>],
) -> DestructorStatus {
    let mut status = DestructorStatus::Trivial;
    for &ty in tys {
        status = status.combine(ty_destructor_status(db, scope, assumptions, ty));
        if status == DestructorStatus::HasDrop {
            return DestructorStatus::HasDrop;
        }
    }
    status
}

/// Proves whether destroying `ty` runs a `Drop` implementation in `(scope, assumptions)`.
///
/// Unlike `ty_has_drop_glue`, this normalizes instantiated ADT fields and element
/// types under `(scope, assumptions)`, handles zero-length arrays cleanly, and
/// separates proved `Drop` types from unresolved generic obligations without
/// requiring `Copy`.
#[salsa::tracked(returns(copy), cycle_initial = ty_destructor_status_cycle_initial)]
pub fn ty_destructor_status<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> DestructorStatus {
    if ty.is_view(db) || ty.pinned_part(db).is_some() || ty.as_capability(db).is_some() {
        return DestructorStatus::Trivial;
    }

    let status = match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Adt(adt)) => {
            if adt_drop_impl(db, adt.adt_ref(db)).is_some() {
                DestructorStatus::HasDrop
            } else {
                let args = ty.generic_args(db);
                let mut status = DestructorStatus::Trivial;
                'fields: for variant in adt.fields(db) {
                    for field in variant.iter_types(db) {
                        status = status.combine(ty_destructor_status(
                            db,
                            scope,
                            assumptions,
                            field.instantiate(db, args),
                        ));
                        if status == DestructorStatus::HasDrop {
                            break 'fields;
                        }
                    }
                }
                status
            }
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Array)) => {
            if let Some(&elem) = ty.generic_args(db).first() {
                let elem_status = ty_destructor_status(db, scope, assumptions, elem);
                if elem_status == DestructorStatus::Trivial {
                    DestructorStatus::Trivial
                } else {
                    let len = ty.array_len(db).or_else(|| {
                        let &len_ty = ty.generic_args(db).get(1)?;
                        let norm_len =
                            normalize_ty_preserving_validity(db, len_ty, scope, assumptions);
                        let TyData::ConstTy(const_ty) = norm_len.data(db) else {
                            return None;
                        };
                        const_ty.integer_value(db)?.to_usize()
                    });
                    match len {
                        Some(0) => DestructorStatus::Trivial,
                        Some(_) => elem_status,
                        None => DestructorStatus::Unresolved,
                    }
                }
            } else {
                DestructorStatus::Trivial
            }
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_))) => {
            ty_destructor_status_list(db, scope, assumptions, ty.generic_args(db))
        }
        TyData::TyBase(TyBase::Closure(closure)) => {
            ty_destructor_status_list(db, scope, assumptions, closure.captures(db))
        }
        TyData::TyBase(
            TyBase::Prim(_)
            | TyBase::Contract(_)
            | TyBase::Func(_)
            | TyBase::TraitFamily(_)
            | TyBase::TypeVal(_),
        ) => DestructorStatus::Trivial,
        TyData::TyBase(TyBase::Shape(ShapeCon::Value | ShapeCon::Carrier)) => {
            DestructorStatus::Unresolved
        }
        TyData::TyBase(TyBase::Shape(_)) => DestructorStatus::Trivial,
        TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_) => {
            let normalized = normalize_ty_preserving_validity(db, ty, scope, assumptions);
            if normalized != ty {
                ty_destructor_status(db, scope, assumptions, normalized)
            } else {
                DestructorStatus::Unresolved
            }
        }
        TyData::TyVar(_) | TyData::TyParam(_) => DestructorStatus::Unresolved,
        TyData::TyApp(..) | TyData::ConstTy(_) | TyData::Never | TyData::Invalid(_) => {
            DestructorStatus::Trivial
        }
    };
    if status == DestructorStatus::Unresolved && ty_is_copy(db, scope, ty, assumptions) {
        DestructorStatus::Trivial
    } else {
        status
    }
}

/// Whether `func` is an implementation's `Drop::drop`.
pub fn implements_drop<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>) -> bool {
    func.containing_impl_trait(db).is_some_and(|impl_trait| {
        lower_impl_trait(db, impl_trait).is_some_and(|implementor| {
            Some(implementor.trait_def(db))
                == resolve_core_trait(db, func.scope(), &["ops", "Drop"])
        })
    })
}

/// The `Drop` implementation of a struct or enum. It covers every value of
/// the type, so it lies in the type's own ingot.
#[salsa::tracked(returns(copy))]
pub fn adt_drop_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtRef<'db>,
) -> Option<ImplementorId<'db>> {
    let drop = resolve_core_trait(db, adt.scope(), &["ops", "Drop"])?;
    impls_for_trait_def(db, adt.scope().ingot_view(db), drop)
        .iter()
        .copied()
        .find(|implementor| {
            implementor
                .self_ty(db)
                .adt_def(db)
                .is_some_and(|def| def.adt_ref(db) == adt)
        })
}

fn ty_has_drop_glue_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: TyId<'db>,
) -> bool {
    false
}

/// Whether destroying a value of `ty` may run code: the value is, or holds, a
/// value whose type implements `Drop`. A type not yet known, such as a type
/// parameter, may. A view or a state-only type is never a value to destroy.
#[salsa::tracked(returns(copy), cycle_initial = ty_has_drop_glue_cycle_initial)]
pub fn ty_has_drop_glue<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    if ty.is_view(db) || ty.pinned_part(db).is_some() {
        return false;
    }
    let any = |tys: &[TyId<'db>]| tys.iter().any(|&ty| ty_has_drop_glue(db, ty));
    match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Adt(adt)) => {
            let args = ty.generic_args(db);
            adt_drop_impl(db, adt.adt_ref(db)).is_some()
                || adt
                    .fields(db)
                    .iter()
                    .flat_map(|variant| variant.iter_types(db))
                    .any(|field| ty_has_drop_glue(db, field.instantiate(db, args)))
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Array)) => any(&ty.generic_args(db)[..1]),
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_))) => any(ty.generic_args(db)),
        TyData::TyBase(TyBase::Closure(closure)) => any(closure.captures(db)),
        TyData::TyBase(
            TyBase::Prim(_) | TyBase::Contract(_) | TyBase::Func(_) | TyBase::TypeVal(_),
        ) => false,
        // A goal is no value.
        TyData::TyBase(TyBase::TraitFamily(_)) => false,
        // A value of a shape not yet known may hold anything, as a type
        // parameter may; the other shape constructors are not value types.
        TyData::TyBase(TyBase::Shape(ShapeCon::Value | ShapeCon::Carrier)) => true,
        TyData::TyBase(TyBase::Shape(_)) => false,
        TyData::TyVar(_)
        | TyData::TyParam(_)
        | TyData::AssocTy(_)
        | TyData::QualifiedTy(_)
        | TyData::TypeEval(_) => true,
        TyData::TyApp(..) | TyData::ConstTy(_) | TyData::Never | TyData::Invalid(_) => false,
    }
}
