//! Which implementations a requirement is compared with.
//!
//! This module holds the syntax-only key of an implementation's self type: the
//! one place that says, without lowering a type or evaluating a constant, which
//! implementations can have a given head. The method table, the table of
//! implementation constants and the trait implementation index narrow by it, so
//! asking about one type reads nothing of the implementations written for
//! another.

use super::table_solver::is_shape_eval_head;
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{NameResKind, resolve_type_path_definition},
        ty::{
            provider::AddressSpace,
            trait_def::{ImplementorId, TraitInstId},
            trait_lower::ImplSelfKey,
            ty_def::{PrimTy, TyBase, TyData, TyId},
            unify::UnificationTable,
        },
    },
    core::hir_def::{
        ImplTrait, ItemKind, Trait, TypeId as HirTyId, TypeKind as HirTyKind, TypeMode,
        scope_graph::ScopeId,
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

// The candidate relation ------------------------------------------------------

/// What an implementation is compared with.
pub(crate) enum Pattern<'db> {
    /// A trait goal: every trait argument, the self type first.
    Trait(TraitInstId<'db>),
    /// An implementation of any trait, or of the one trait, for a self type.
    SelfTy {
        ty: TyId<'db>,
        trait_: Option<Trait<'db>>,
    },
    /// The implementations that an implementation is checked against for
    /// overlap: the parameters of both are holes.
    Overlap(ImplementorId<'db>),
}

/// An implementation that the candidate relation admits for a requirement.
/// Built only by [`admit`], so that an implementation header is compared with a
/// requirement only after its shape fits: nothing is lowered or evaluated
/// beyond the header for an implementation that does not fit.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Candidate<'db> {
    implementor: ImplementorId<'db>,
}

impl<'db> Candidate<'db> {
    pub(crate) fn implementor(self) -> ImplementorId<'db> {
        self.implementor
    }

    /// The header with fresh inference variables for its parameters, in `table`.
    pub(crate) fn instantiate(self, table: &mut UnificationTable<'db>) -> ImplementorId<'db> {
        table.instantiate_with_fresh_vars(self.implementor)
    }
}

/// The one gate: whether `implementor` can be compared with `pattern`, decided
/// by shape alone (`shape_admits`). Computed constants, projections and
/// inference variables are holes, so the gate never evaluates or lowers a
/// constant, and a literal constant that differs from the requirement's rules the
/// implementation out before its header is unified.
pub(crate) fn admit<'db>(
    db: &'db dyn HirAnalysisDb,
    pattern: &Pattern<'db>,
    implementor: ImplementorId<'db>,
) -> Option<Candidate<'db>> {
    let admitted = match pattern {
        Pattern::Trait(goal) => {
            let inst = implementor.trait_(db);
            inst.args(db)
                .iter()
                .chain(inst.assoc_type_bindings(db).values())
                .chain(implementor.types(db).values())
                .any(|ty| ty.has_invalid(db))
                || inst
                    .args(db)
                    .iter()
                    .zip(goal.args(db))
                    .all(|(&header, &goal)| shape_admits(db, header, goal, false))
        }
        Pattern::SelfTy { ty, trait_ } => {
            trait_.is_none_or(|trait_| implementor.trait_(db).def(db) == trait_)
                && spine_admits(db, implementor.self_ty(db), *ty)
        }
        Pattern::Overlap(other) => implementor
            .trait_(db)
            .args(db)
            .iter()
            .zip(other.trait_(db).args(db))
            .all(|(&a, &b)| shape_admits(db, a, b, true)),
    };
    admitted.then_some(Candidate { implementor })
}

/// The self-type form of the gate. An implementation for a type constructor
/// applied to fewer arguments than the goal (`impl<E> Functor for Result<E>`
/// against `Result<A, B>`) fits when the constructors are the same and the
/// arguments it gives fit the first arguments of the goal; heads that are not
/// both constructors fit.
fn spine_admits<'db>(db: &'db dyn HirAnalysisDb, header: TyId<'db>, goal: TyId<'db>) -> bool {
    if header.has_invalid(db) || goal.has_invalid(db) {
        return true;
    }
    let (header_head, header_args) = header.decompose_ty_app(db);
    let (goal_head, goal_args) = goal.decompose_ty_app(db);
    match (header_head.data(db), goal_head.data(db)) {
        (TyData::TyBase(_), TyData::TyBase(_)) if header_head != goal_head => false,
        (TyData::TyBase(_), TyData::TyBase(_)) => header_args
            .iter()
            .zip(goal_args)
            .all(|(&header, &goal)| shape_admits(db, header, goal, false)),
        _ => true,
    }
}

/// Whether `header`, a type written in an implementation, can unify with `goal`
/// as far as shape tells. `params_are_holes`: a type parameter on either side
/// is a hole (both sides are implementation headers), else a rigid parameter
/// of the asking item in `goal` does not unify with a concrete header.
pub(crate) fn shape_admits<'db>(
    db: &'db dyn HirAnalysisDb,
    header: TyId<'db>,
    goal: TyId<'db>,
    params_are_holes: bool,
) -> bool {
    if header.has_invalid(db) || goal.has_invalid(db) {
        return true;
    }
    match (header.data(db), goal.data(db)) {
        (TyData::TyApp(header_abs, header_arg), TyData::TyApp(goal_abs, goal_arg)) => {
            shape_admits(db, *header_abs, *goal_abs, params_are_holes)
                && shape_admits(db, *header_arg, *goal_arg, params_are_holes)
        }
        (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyBase(_) | TyData::TyApp(..)) => {
            header == goal
        }
        // Two literal constants unify only when they are the same value; any
        // other constant (computed, a parameter, a variable) is a hole.
        (TyData::ConstTy(header_const), TyData::ConstTy(goal_const)) => {
            match (header_const.literal_int(db), goal_const.literal_int(db)) {
                (Some(a), Some(b)) => a == b,
                _ => true,
            }
        }
        // A concrete header cannot unify with a rigid type parameter of the
        // goal, except shape evaluations whose reduction can yield a parameter
        // or variable, and the `Self` of an implementation.
        (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyParam(param))
            if !params_are_holes
                && !is_shape_eval_head(db, header)
                && (!param.is_trait_self()
                    || param.owner.resolve_to::<ImplTrait>(db).is_none()) =>
        {
            false
        }
        _ => true,
    }
}
