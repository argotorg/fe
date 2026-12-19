//! Which implementations a requirement is compared with.
//!
//! This module holds the syntax-only key of an implementation's self type: the
//! one place that says, without lowering a type or evaluating a constant, which
//! implementations can have a given head. The method table, the table of
//! implementation constants and the trait implementation index narrow by it, so
//! asking about one type reads nothing of the implementations written for
//! another. It also holds the shape-only candidate relation (`admit`,
//! `goal_candidates`, `pin_candidates`, `overlap_candidates`, `admit_inherent`).

use common::ingot::Ingot;
use rustc_hash::{FxHashMap, FxHashSet};

use super::{TraitSolveCx, table_solver::is_shape_eval_head};
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{NameResKind, resolve_type_path_definition},
        ty::{
            adt_def::AdtRef,
            canonical::Canonical,
            const_ty::ConstBodyLowering,
            fold::{TyFoldable, TyFolder},
            provider::AddressSpace,
            trait_def::{
                ImplementorId, ImplementorOrigin, TraitInstId, impls_for_trait_def,
                impls_for_trait_in_ingots,
            },
            trait_lower::{
                ImplSelfKey, complete_candidate_impl_assoc_ty, complete_impl_assoc_ty,
                complete_selected_impl,
            },
            trait_resolution::constraint::collect_candidate_constraints,
            ty_def::{PrimTy, TyBase, TyData, TyId},
            unify::{UnificationStore, UnificationTableBase},
            visitor::{TyVisitable, TyVisitor},
        },
    },
    core::hir_def::{
        IdentId, Impl, ImplTrait, ItemKind, Trait, TypeId as HirTyId, TypeKind as HirTyKind,
        TypeMode, scope_graph::ScopeId,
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
                | TyBase::Shape(_)
                | TyBase::TraitFamily(_) => unreachable!(),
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
        HirTyKind::TraitFamily(_) => None,
        HirTyKind::Tuple(tuple) => Some(ImplSelfKey::Prim(PrimTy::Tuple(tuple.data(db).len()))),
        HirTyKind::Array(..) => Some(ImplSelfKey::Prim(PrimTy::Array)),
        HirTyKind::Never => None,
    }
}

/// The key under which a lowered type's head is looked up. `None` for heads
/// that the written key cannot name exactly (pointers and borrows, which the
/// written key keeps coarse, functions, closures, shapes and trait families):
/// nothing is narrowed then.
pub(crate) fn self_key_of_base<'db>(
    db: &'db dyn HirAnalysisDb,
    base: &TyBase<'db>,
) -> Option<ImplSelfKey<'db>> {
    match base {
        TyBase::Adt(adt) => Some(ImplSelfKey::Item(adt.scope(db))),
        TyBase::Contract(contract) => Some(ImplSelfKey::Item(contract.scope())),
        TyBase::Prim(PrimTy::Ptr(_) | PrimTy::BorrowMut | PrimTy::BorrowRef) => None,
        TyBase::Prim(prim) => Some(ImplSelfKey::Prim(*prim)),
        TyBase::Func(_) | TyBase::Closure(_) | TyBase::Shape(_) | TyBase::TraitFamily(_) => None,
    }
}

/// An index of inherent `impl` blocks grouped by declared member name and
/// syntax-only receiver head key (`ImplSelfKey`), preserving ingot item order
/// across keyed and unkeyed buckets.
#[derive(Debug, Default, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) struct InherentImplIndex<'db> {
    by_name: FxHashMap<IdentId<'db>, Vec<Impl<'db>>>,
    by_head: FxHashMap<(IdentId<'db>, ImplSelfKey<'db>), Vec<(usize, Impl<'db>)>>,
    unkeyed: FxHashMap<IdentId<'db>, Vec<(usize, Impl<'db>)>>,
}

impl<'db> InherentImplIndex<'db> {
    /// Records `(order, impl_)` under `name`, skipping consecutive duplicates
    /// emitted when one `impl` defines overloaded or repeated items.
    pub(crate) fn insert_unique(
        &mut self,
        name: IdentId<'db>,
        key: Option<ImplSelfKey<'db>>,
        order: usize,
        impl_: Impl<'db>,
    ) {
        let all = self.by_name.entry(name).or_default();
        if all.last() == Some(&impl_) {
            return;
        }
        all.push(impl_);
        let bucket = match key {
            Some(head) => self.by_head.entry((name, head)).or_default(),
            None => self.unkeyed.entry(name).or_default(),
        };
        bucket.push((order, impl_));
    }

    /// Records every declaration of `name` at `(order, impl_)` in declaration order.
    pub(crate) fn insert(
        &mut self,
        name: IdentId<'db>,
        key: Option<ImplSelfKey<'db>>,
        order: usize,
        impl_: Impl<'db>,
    ) {
        self.by_name.entry(name).or_default().push(impl_);
        let bucket = match key {
            Some(head) => self.by_head.entry((name, head)).or_default(),
            None => self.unkeyed.entry(name).or_default(),
        };
        bucket.push((order, impl_));
    }

    /// Returns candidate `impl`s declaring `name` that match `lookup`, preserving
    /// their ingot declaration order.
    pub(crate) fn candidates(
        &self,
        name: IdentId<'db>,
        lookup: Option<ImplSelfKey<'db>>,
    ) -> Vec<Impl<'db>> {
        let Some(head) = lookup else {
            return self.by_name.get(&name).cloned().unwrap_or_default();
        };
        let keyed = self
            .by_head
            .get(&(name, head))
            .map(Vec::as_slice)
            .unwrap_or(&[]);
        let unkeyed = self.unkeyed.get(&name).map(Vec::as_slice).unwrap_or(&[]);
        match (keyed.is_empty(), unkeyed.is_empty()) {
            (true, true) => Vec::new(),
            (false, true) => keyed.iter().map(|&(_, impl_)| impl_).collect(),
            (true, false) => unkeyed.iter().map(|&(_, impl_)| impl_).collect(),
            (false, false) => {
                let mut merged = Vec::with_capacity(keyed.len() + unkeyed.len());
                let (mut i, mut j) = (0, 0);
                while i < keyed.len() && j < unkeyed.len() {
                    if keyed[i].0 <= unkeyed[j].0 {
                        merged.push(keyed[i].1);
                        i += 1;
                    } else {
                        merged.push(unkeyed[j].1);
                        j += 1;
                    }
                }
                merged.extend(keyed[i..].iter().map(|&(_, impl_)| impl_));
                merged.extend(unkeyed[j..].iter().map(|&(_, impl_)| impl_));
                merged
            }
        }
    }
}

// The candidate relation ------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum MemberName<'db> {
    Method(IdentId<'db>),
    Callable(IdentId<'db>),
    Const(IdentId<'db>),
}

impl<'db> MemberName<'db> {
    fn in_trait(self, db: &'db dyn HirAnalysisDb, def: Trait<'db>) -> bool {
        match self {
            Self::Method(name) => def.method_defs(db).contains_key(&name),
            Self::Callable(name) => {
                crate::analysis::ty::closure::CallableTrait::of(db, def).is_some()
                    && def.method_defs(db).contains_key(&name)
            }
            Self::Const(name) => def.const_(db, name).is_some(),
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct InherentCandidate<'db> {
    pub(crate) impl_: Impl<'db>,
}

fn deferred_inherent_target<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: Impl<'db>,
) -> Option<(TyId<'db>, super::PredicateListId<'db>)> {
    let assumptions = collect_candidate_constraints(db, impl_.into()).instantiate_identity();
    let target = crate::analysis::ty::ty_lower::lower_hir_ty_deferred(
        db,
        impl_.candidate_target(db)?,
        impl_.scope(),
        assumptions,
    );
    Some((target, assumptions))
}

/// At a declaration both sides' parameters are open. A projection may
/// change the head when normalized, so leave it for the ordinary check.
pub(crate) fn inherent_overlap_target<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: Impl<'db>,
    other: TyId<'db>,
) -> Option<TyId<'db>> {
    let (target, _) = deferred_inherent_target(db, impl_)?;
    if !target.has_projection(db) && !shape_admits(db, target, other, None) {
        return None;
    }
    impl_.admissible_inherent_impl_ty(db)
}

/// Look up the member in syntax before reading even the deferred header.
/// A typed receiver may supply trailing arguments to a partially applied
/// target. Both the target prefix and the actual probe key must fit.
pub(crate) fn admit_inherent<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: Impl<'db>,
    receiver: TyId<'db>,
    member: MemberName<'db>,
) -> Option<InherentCandidate<'db>> {
    let explicit = match member {
        MemberName::Const(name) => {
            impl_.const_(db, name)?;
            None
        }
        MemberName::Method(name) => {
            let func = impl_
                .funcs(db)
                .find(|func| func.name(db).to_opt() == Some(name))?;
            func.params(db)
                .next()
                .and_then(|param| param.hir(db))
                .filter(|param| param.is_self_param(db) && !param.self_ty_fallback)
                .and_then(|param| param.ty.to_opt()?.without_mode(db).to_opt())
                .map(|ty| (func, ty))
        }
        MemberName::Callable(_) => return None,
    };
    let (target, assumptions) = deferred_inherent_target(db, impl_)?;
    if !spine_admits(db, target, receiver) {
        return None;
    }
    if let Some((func, hir_ty)) = explicit
        && !hir_ty.is_self_ty(db)
    {
        let key = crate::analysis::ty::ty_lower::lower_hir_ty_deferred(
            db,
            hir_ty,
            func.scope(),
            assumptions,
        );
        let key = key.as_capability(db).map_or(key, |(_, inner)| inner);
        if !spine_admits(db, key, receiver) {
            return None;
        }
    }
    Some(InherentCandidate { impl_ })
}

/// What an implementation is compared with.
#[derive(Clone, Debug)]
pub(crate) enum Pattern<'db> {
    /// A goal that an implementation's `where` clause poses: the parameters of
    /// that implementation that the requirement did not bind are holes.
    TraitWithHoles(TraitInstId<'db>, Vec<TyId<'db>>),
    /// An implementation of any trait, or of the one trait, for a self type.
    SelfTy {
        ty: TyId<'db>,
        trait_: Option<Trait<'db>>,
        member: Option<MemberName<'db>>,
    },
    /// A possible pin freshens both the header and the queried type.
    PossiblePin(TyId<'db>, Trait<'db>),
    /// The implementations that an implementation is checked against for
    /// overlap: the parameters of both are holes.
    Overlap(ImplementorId<'db>),
}

impl<'db> Pattern<'db> {
    fn holes(&self) -> &[TyId<'db>] {
        match self {
            Self::TraitWithHoles(_, holes) => holes,
            _ => &[],
        }
    }
}

/// An implementation that the candidate relation admits for a requirement.
/// Established by [`admit`], so that an implementation header is compared with a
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

    /// Complete only the requested binding on the already admitted header.
    /// The clause retains the original candidate for the selected identity.
    pub(crate) fn with_binding(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
        mode: ConstBodyLowering,
    ) -> Option<Self> {
        let implementor = match mode {
            ConstBodyLowering::Deferred => {
                complete_candidate_impl_assoc_ty(db, self.implementor, name)
            }
            ConstBodyLowering::Eager => complete_impl_assoc_ty(db, self.implementor, name),
        }?;
        Some(Self { implementor })
    }

    pub(crate) fn complete_selected(self, db: &'db dyn HirAnalysisDb) -> Option<Self> {
        let implementor = complete_selected_impl(db, self.implementor)?;
        Some(Self { implementor })
    }

    /// The header with fresh inference variables for its parameters, in `table`.
    pub(crate) fn instantiate<U: UnificationStore<'db>>(
        self,
        table: &mut UnificationTableBase<'db, U>,
    ) -> ImplementorId<'db> {
        table.instantiate_with_fresh_vars(self.implementor)
    }
}

/// The solver selected either an admitted implementation, an assumption or
/// a builtin. The interned ID already stores which: folding preserves origin,
/// so no additional tag participates in answer identity or ordering.
#[repr(transparent)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, salsa::SalsaValue)]
pub(crate) struct SelectedImpl<'db>(ImplementorId<'db>);

const _: () = assert!(
    std::mem::size_of::<SelectedImpl<'static>>() == std::mem::size_of::<ImplementorId<'static>>()
);

impl<'db> SelectedImpl<'db> {
    pub(super) fn admitted(candidate: Candidate<'db>) -> Self {
        Self(candidate.implementor())
    }

    pub(super) fn assumption(db: &'db dyn HirAnalysisDb, inst: TraitInstId<'db>) -> Self {
        Self(ImplementorId::assumption(db, inst))
    }

    pub(super) fn builtin(db: &'db dyn HirAnalysisDb, id: ImplementorId<'db>) -> Self {
        assert!(matches!(
            id.origin(db),
            ImplementorOrigin::Callable | ImplementorOrigin::Structural
        ));
        Self(id)
    }

    pub(crate) fn id(self) -> ImplementorId<'db> {
        self.0
    }

    /// HIR and virtual contract entries only enter through an admitted
    /// clause. Reuse its proof without matching a normalized goal again.
    pub(crate) fn candidate(self, db: &'db dyn HirAnalysisDb) -> Option<Candidate<'db>> {
        match self.0.origin(db) {
            ImplementorOrigin::Hir(_) | ImplementorOrigin::VirtualContract(_) => Some(Candidate {
                implementor: self.0,
            }),
            ImplementorOrigin::Assumption
            | ImplementorOrigin::Callable
            | ImplementorOrigin::Structural => None,
        }
    }
}

impl<'db> TyFoldable<'db> for SelectedImpl<'db> {
    fn super_fold_with<F: TyFolder<'db>>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self {
        Self(self.0.fold_with(db, folder))
    }
}

impl<'db> TyVisitable<'db> for SelectedImpl<'db> {
    fn visit_with<V: TyVisitor<'db> + ?Sized>(&self, visitor: &mut V) {
        self.0.visit_with(visitor);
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
        Pattern::TraitWithHoles(goal, _) => {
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
                    .all(|(&header, &goal)| shape_admits(db, header, goal, Some(pattern.holes())))
        }
        Pattern::SelfTy { ty, trait_, member } => {
            trait_.is_none_or(|trait_| implementor.trait_(db).def(db) == trait_)
                && member.is_none_or(|m| m.in_trait(db, implementor.trait_def(db)))
                && spine_admits(db, implementor.self_ty(db), *ty)
        }
        Pattern::PossiblePin(ty, pinned) => {
            implementor.trait_(db).def(db) == *pinned
                && shape_admits(db, implementor.self_ty(db), *ty, None)
        }
        Pattern::Overlap(other) => implementor
            .trait_(db)
            .args(db)
            .iter()
            .zip(other.trait_(db).args(db))
            .all(|(&a, &b)| shape_admits(db, a, b, None)),
    };
    admitted.then_some(Candidate { implementor })
}

/// Method lookup completes missing trailing arguments with fresh variables
/// (instantiate_to_term). Only the common prefix of two known constructors
/// can constrain admission.
fn receiver_prefix<'db>(
    db: &'db dyn HirAnalysisDb,
    header: TyId<'db>,
    goal: TyId<'db>,
) -> Option<(TyId<'db>, TyId<'db>)> {
    let (header_head, header_args) = header.decompose_ty_app(db);
    let (goal_head, goal_args) = goal.decompose_ty_app(db);
    if !matches!(
        (header_head.data(db), goal_head.data(db)),
        (TyData::TyBase(_), TyData::TyBase(_))
    ) {
        return None;
    }
    let prefix = header_args.len().min(goal_args.len());
    let trim = |mut ty: TyId<'db>, count: usize| {
        for _ in prefix..count {
            let TyData::TyApp(abs, _) = ty.data(db) else {
                unreachable!()
            };
            ty = *abs;
        }
        ty
    };
    Some((trim(header, header_args.len()), trim(goal, goal_args.len())))
}

fn spine_admits<'db>(db: &'db dyn HirAnalysisDb, header: TyId<'db>, goal: TyId<'db>) -> bool {
    header.has_invalid(db)
        || goal.has_invalid(db)
        || receiver_prefix(db, header, goal)
            .is_none_or(|(header, goal)| shape_admits(db, header, goal, Some(&[])))
}

/// Walk paired applications in constructor-first order. Alias expansion can
/// share both children, so expand each pair at most once per comparison.
/// A leaf is a position where at least one side is no longer an application.
fn all_application_leaves<'db>(
    db: &'db dyn HirAnalysisDb,
    left: TyId<'db>,
    right: TyId<'db>,
    mut visit: impl FnMut(TyId<'db>, TyId<'db>) -> bool,
) -> bool {
    let mut pending = smallvec1::SmallVec::<[_; 8]>::new();
    let mut seen = FxHashSet::default();
    pending.push((left, right));
    while let Some((a, b)) = pending.pop() {
        if let (TyData::TyApp(f, x), TyData::TyApp(g, y)) = (a.data(db), b.data(db)) {
            if seen.insert((a, b)) {
                pending.push((*x, *y));
                pending.push((*f, *g));
            }
        } else if !visit(a, b) {
            return false;
        }
    }
    true
}

/// Whether `header`, a type written in an implementation, can unify with `goal`
/// as far as shape tells. Overlap compares two open headers (`None`).
/// Otherwise only the listed parameters in the goal are holes.
pub(crate) fn shape_admits<'db>(
    db: &'db dyn HirAnalysisDb,
    header: TyId<'db>,
    goal: TyId<'db>,
    holes: Option<&[TyId<'db>]>,
) -> bool {
    if header.has_invalid(db) || goal.has_invalid(db) {
        return true;
    }
    all_application_leaves(db, header, goal, |header, goal| {
        match (header.data(db), goal.data(db)) {
            (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyBase(_) | TyData::TyApp(..)) => {
                header == goal
            }
            // Two literal constants unify only when they are the same value; any
            // other constant (computed, a parameter, a variable) is a hole.
            (TyData::ConstTy(header_const), TyData::ConstTy(goal_const)) => {
                match (
                    header_const.literal_scalar(db),
                    goal_const.literal_scalar(db),
                ) {
                    (Some(a), Some(b)) => a == b,
                    _ => true,
                }
            }
            // A concrete header cannot unify with a rigid type parameter of the
            // goal, except shape evaluations whose reduction can yield a parameter
            // or variable, and the `Self` of an implementation.
            (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyParam(param))
                if holes.is_some_and(|holes| !holes.contains(&goal))
                    && !is_shape_eval_head(db, header)
                    && (!param.is_trait_self()
                        || param.owner.resolve_to::<ImplTrait>(db).is_none()) =>
            {
                false
            }
            _ => true,
        }
    })
}

/// The solver searches the ordered, deduplicated pair of environments.
pub(crate) fn goal_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    origin: Ingot<'db>,
    goal: TraitInstId<'db>,
    holes: Vec<TyId<'db>>,
) -> impl Iterator<Item = Candidate<'db>> + 'db {
    let (primary, secondary) =
        TraitSolveCx::search_ingots_for_trait_inst_with_origin(db, origin, goal);
    let pattern = Pattern::TraitWithHoles(goal, holes);
    impls_for_trait_in_ingots(db, primary, secondary, Canonical::new(db, goal))
        .iter()
        .filter_map(move |&header| admit(db, &pattern, header))
}

/// A pin question searches only the ADT's ingot environment.
pub(crate) fn pin_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    ty: TyId<'db>,
    pinned: Trait<'db>,
) -> impl Iterator<Item = Candidate<'db>> + 'db {
    let pattern = Pattern::PossiblePin(ty, pinned);
    impls_for_trait_def(db, ingot, pinned)
        .iter()
        .filter_map(move |&header| admit(db, &pattern, header))
}

/// A declaration cannot conflict with itself, including when its checked
/// associated types differ from those on the deferred header.
pub(crate) fn overlap_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    current: ImplementorId<'db>,
) -> impl Iterator<Item = (Candidate<'db>, Candidate<'db>)> + 'db {
    let own = current.hir_impl_trait(db);
    let ingot = own.top_mod(db).ingot(db);
    impls_for_trait_def(db, ingot, current.trait_(db).def(db))
        .iter()
        .copied()
        .filter(move |other| other.hir_impl_trait(db) != own)
        .filter_map(move |other| {
            let current = admit(db, &Pattern::Overlap(other), current)?;
            let other = admit(db, &Pattern::Overlap(current.implementor()), other)?;
            Some((other, current))
        })
}

/// Drop covers the whole ADT, regardless of the instantiation being dropped.
pub(crate) fn drop_header<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtRef<'db>,
    drop: Trait<'db>,
) -> Option<ImplementorId<'db>> {
    impls_for_trait_def(db, adt.scope().ingot(db), drop)
        .iter()
        .copied()
        .find(|implementor| {
            implementor
                .self_ty(db)
                .adt_def(db)
                .is_some_and(|def| def.adt_ref(db) == adt)
        })
}

/// A conditional Copy impl also rules out declaring Drop.
pub(crate) fn has_copy_header<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    copy: Trait<'db>,
    adt_ty: TyId<'db>,
) -> bool {
    impls_for_trait_def(db, ingot, copy)
        .iter()
        .any(|implementor| implementor.self_ty(db).base_ty(db) == adt_ty)
}

/// A negative shortcut before solving a concrete Copy goal. Unknown
/// implementation heads must still reach the solver.
pub(crate) fn copy_head_possible<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
    self_base: TyId<'db>,
) -> bool {
    let trait_def = inst.def(db);
    let (primary, secondary) = solve_cx.search_ingots_for_trait_inst(db, inst);
    [Some(primary), secondary]
        .into_iter()
        .flatten()
        .any(|ingot| {
            impls_for_trait_def(db, ingot, trait_def)
                .iter()
                .any(|implementor| copy_impl_self_may_match(db, implementor.self_ty(db), self_base))
        })
}

fn copy_impl_self_may_match<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_self: TyId<'db>,
    target_base: TyId<'db>,
) -> bool {
    let impl_base = impl_self.base_ty(db);
    if impl_base.has_param(db)
        || impl_base.has_var(db)
        || matches!(
            impl_base.data(db),
            TyData::AssocTy(_) | TyData::QualifiedTy(_)
        )
    {
        return true;
    }
    impl_base == target_base
}
