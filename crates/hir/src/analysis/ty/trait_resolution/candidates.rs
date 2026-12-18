//! Which implementations a requirement is compared with.
//!
//! This module holds the syntax-only key of an implementation's self type: the
//! one place that says, without lowering a type or evaluating a constant, which
//! implementations can have a given head. The method table, the table of
//! implementation constants and the trait implementation index narrow by it, so
//! asking about one type reads nothing of the implementations written for
//! another. It also holds the candidate relation (`admit`, `candidates`) and the
//! charge of what the candidates of a requirement make the compiler evaluate
//! (`candidate_charge`).

use std::collections::VecDeque;

use common::ingot::Ingot;
use rustc_hash::{FxHashMap, FxHashSet};

use super::{
    TraitSolveCx,
    table_solver::{is_shape_eval_head, type_depth_growth_exceeded},
};
use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{NameResKind, resolve_type_path_definition},
        semantic::{
            ConstComputationId, EvidenceBuilder, PackageEvidence, SemConstId,
            access::{candidate_binding_evidence, candidate_projection_evidence},
            graph_unsafe_ingots,
        },
        ty::{
            adt_def::AdtRef,
            canonical::Canonical,
            const_ty::{
                ConstBodyLowering, ConstCaptureEnv, ConstTyData, ConstTyId, constant_evidence,
                written_body_closed_parts_evidence,
            },
            corelib::resolve_core_trait,
            fold::{TyFoldable, TyFolder},
            provider::AddressSpace,
            trait_def::{
                ImplementorId, ImplementorOrigin, TraitInstId, impls_for_trait_def,
                impls_for_trait_in_ingots, raw_impls_for_self,
            },
            trait_lower::{
                ImplSelfKey, complete_candidate_impl_assoc_ty, complete_impl_assoc_ty,
                complete_selected_impl,
            },
            trait_resolution::constraint::collect_candidate_constraints,
            ty_check::{candidate_written_terms, where_predicate_bodies},
            ty_def::{PrimTy, TyBase, TyData, TyId},
            unify::{UnificationStore, UnificationTableBase},
            visitor::{TyVisitable, TyVisitor, walk_const_ty, walk_sem_const, walk_ty},
        },
    },
    core::hir_def::{
        Func, GenericParamOwner, HirIngot, IdentId, Impl, ImplTrait, ItemKind, Trait,
        TypeId as HirTyId, TypeKind as HirTyKind, TypeMode, scope_graph::ScopeId,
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
pub enum CandidateOrigin<'db> {
    Trait(ImplTrait<'db>),
    Inherent(Impl<'db>),
}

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
    pub(crate) target: TyId<'db>,
    /// The only part of the method signature compared during lookup.
    explicit_receiver: Option<ExplicitReceiver<'db>>,
}

#[derive(Clone, Copy, Debug)]
struct ExplicitReceiver<'db> {
    key: TyId<'db>,
    function: Func<'db>,
    written: HirTyId<'db>,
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
    let explicit_receiver = if let Some((func, hir_ty)) = explicit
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
        Some(ExplicitReceiver {
            key,
            function: func,
            written: hir_ty,
        })
    } else {
        None
    };
    Some(InherentCandidate {
        impl_,
        target,
        explicit_receiver,
    })
}

/// What an implementation is compared with.
#[derive(Clone, Debug)]
pub(crate) enum Pattern<'db> {
    /// A trait goal: every trait argument, the self type first.
    Trait(TraitInstId<'db>),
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
        Pattern::Trait(goal) | Pattern::TraitWithHoles(goal, _) => {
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
/// can constrain either admission or the bindings used to charge the header.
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

fn bind_receiver<'db>(
    db: &'db dyn HirAnalysisDb,
    header: TyId<'db>,
    goal: TyId<'db>,
    found: &mut Vec<(TyId<'db>, Option<TyId<'db>>)>,
) {
    if header.has_invalid(db) || goal.has_invalid(db) {
        return;
    }
    let (header, goal) = receiver_prefix(db, header, goal).unwrap_or((header, goal));
    bind(db, header, goal, found);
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

// Candidates and their charge --------------------------------------------------

/// The solver and the evidence walk search the same ordered, deduplicated
/// pair of environments. The solver needs no second collection.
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

/// The implementations that `pattern` admits, in the search scope of the
/// requirement: a trait goal searches the environment of its self type's package
/// (or `origin`'s, when it has none) and of the trait's; a self type searches
/// `origin` and the package of the type. Only headers are lowered, and the gate
/// is shape alone, so nothing is evaluated.
pub(crate) fn candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    pattern: &Pattern<'db>,
    origin: Ingot<'db>,
) -> Vec<Candidate<'db>> {
    let raw: Vec<ImplementorId<'db>> = match pattern {
        Pattern::Trait(goal) | Pattern::TraitWithHoles(goal, _) => {
            return goal_candidates(db, origin, *goal, pattern.holes().to_vec()).collect();
        }
        Pattern::SelfTy { ty, trait_, .. } => {
            let mut ingots = vec![origin];
            if let Some(ingot) = ty.ingot(db)
                && ingot != origin
            {
                ingots.push(ingot);
            }
            ingots
                .into_iter()
                .flat_map(|ingot| match trait_ {
                    Some(trait_) => impls_for_trait_def(db, ingot, *trait_).clone(),
                    None => raw_impls_for_self(db, ingot, *ty),
                })
                .collect()
        }
        Pattern::PossiblePin(ty, pinned) => {
            return pin_candidates(db, ty.ingot(db).unwrap_or(origin), *ty, *pinned).collect();
        }
        Pattern::Overlap(implementor) => {
            let ingot = implementor.hir_impl_trait(db).top_mod(db).ingot(db);
            impls_for_trait_def(db, ingot, implementor.trait_(db).def(db))
                .iter()
                .copied()
                .filter(|other| other != implementor)
                .collect()
        }
    };
    let mut seen = FxHashSet::default();
    raw.into_iter()
        .filter(|implementor| seen.insert(*implementor))
        .filter_map(|implementor| admit(db, pattern, implementor))
        .collect()
}

/// What the candidates of a requirement make the compiler evaluate, judged for
/// the package that made it.
#[derive(Clone, Debug, Default)]
pub(crate) struct CandidateCharge<'db> {
    /// The unsafe code used, each entry marked with the implementation whose
    /// header or `where` clause ran it.
    pub(crate) evidence: PackageEvidence<'db>,
    /// The graph-wide guard stopped this charge before candidate discovery.
    pub(crate) graph_is_empty: bool,
}

/// The exact charge keys contain symbolic constant terms as well as types.
/// The solver's ordinary type depth only measures a constant's value type
/// and would miss growth in captured arguments.
struct ChargeDepth<'db> {
    db: &'db dyn HirAnalysisDb,
    depths: FxHashMap<ChargeTerm<'db>, usize>,
    pending: Vec<DepthStep<'db>>,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum ChargeTerm<'db> {
    Type(TyId<'db>),
    Const(ConstTyId<'db>),
    Value(SemConstId<'db>),
    Computation(ConstComputationId<'db>),
}

enum DepthStep<'db> {
    Visit(ChargeTerm<'db>),
    Finish {
        term: ChargeTerm<'db>,
        parent: usize,
    },
}

impl<'db> ChargeDepth<'db> {
    fn new(db: &'db dyn HirAnalysisDb) -> Self {
        Self {
            db,
            depths: FxHashMap::default(),
            pending: Vec::new(),
        }
    }

    fn measure(&mut self, value: impl TyVisitable<'db>) -> usize {
        value.visit_with(self);
        self.pending.reverse();
        let mut maximum = 0;
        while let Some(step) = self.pending.pop() {
            match step {
                DepthStep::Visit(term) => {
                    if let Some(&depth) = self.depths.get(&term) {
                        maximum = maximum.max(depth);
                        continue;
                    }
                    self.pending.push(DepthStep::Finish {
                        term,
                        parent: std::mem::take(&mut maximum),
                    });
                    let first_child = self.pending.len();
                    match term {
                        ChargeTerm::Type(ty) => walk_ty(self, ty),
                        ChargeTerm::Const(constant) => walk_const_ty(self, &constant),
                        ChargeTerm::Value(value) => walk_sem_const(self, value),
                        ChargeTerm::Computation(computation) => computation.walk(self),
                    }
                    // Children are enqueued in visitor order and popped from the end.
                    self.pending[first_child..].reverse();
                }
                DepthStep::Finish { term, parent } => {
                    let increment = match term {
                        ChargeTerm::Type(_) => 1,
                        ChargeTerm::Const(constant) => usize::from(matches!(
                            constant.data(self.db),
                            ConstTyData::Abstract(..)
                                | ConstTyData::Computation { .. }
                                | ConstTyData::UnEvaluated { .. }
                        )),
                        ChargeTerm::Value(_) | ChargeTerm::Computation(_) => 0,
                    };
                    let depth = maximum + increment;
                    self.depths.insert(term, depth);
                    maximum = parent.max(depth);
                }
            }
        }
        maximum
    }
}

impl<'db> TyVisitor<'db> for ChargeDepth<'db> {
    fn db(&self) -> &'db dyn HirAnalysisDb {
        self.db
    }

    fn visit_ty(&mut self, ty: TyId<'db>) {
        match ty.data(self.db) {
            TyData::ConstTy(constant) => self.visit_const_ty(constant),
            _ => self.pending.push(DepthStep::Visit(ChargeTerm::Type(ty))),
        }
    }

    fn visit_const_ty(&mut self, constant: &ConstTyId<'db>) {
        self.pending
            .push(DepthStep::Visit(ChargeTerm::Const(*constant)));
    }

    fn visit_sem_const(&mut self, value: SemConstId<'db>) {
        self.pending
            .push(DepthStep::Visit(ChargeTerm::Value(value)));
    }

    fn visit_const_computation(&mut self, computation: ConstComputationId<'db>) {
        self.pending
            .push(DepthStep::Visit(ChargeTerm::Computation(computation)));
    }
}

/// The constants that the candidates of `pattern` write in their headers and
/// `where` clauses, and of the candidates that those clauses require in turn.
/// Candidacy is decided by shape alone, never by evaluating a constant; the
/// requirement's package answers for the evaluation that the solver would make
/// to rule an implementation in or out. The evaluation of a constant under the
/// bindings that the requirement gives the implementation's parameters is
/// judged as a written use is: whole when it has no parameter left, else its
/// largest parameter-free parts.
pub(crate) fn candidate_charge<'db>(
    db: &'db dyn HirAnalysisDb,
    pattern: Pattern<'db>,
    origin: Ingot<'db>,
) -> CandidateCharge<'db> {
    charge(db, ChargeRoot::Trait(pattern), origin)
}

pub(crate) fn inherent_candidate_charge<'db>(
    db: &'db dyn HirAnalysisDb,
    candidate: InherentCandidate<'db>,
    receiver: TyId<'db>,
    origin: Ingot<'db>,
) -> PackageEvidence<'db> {
    charge(db, ChargeRoot::Inherent(candidate, receiver), origin).evidence
}

enum ChargeRoot<'db> {
    Trait(Pattern<'db>),
    Inherent(InherentCandidate<'db>, TyId<'db>),
}

/// One worklist per root, with the table solver's resource limits.
/// Depth alone permits exponentially many siblings. A repeated edge
/// still takes a step, even if the candidate key has already been seen.
/// Exhaustion is a failed check, never a completed generic proof.
struct ChargeQueue<T> {
    pending: VecDeque<T>,
    limits: tablesolve::Limits,
    exhausted: bool,
}

impl<T> ChargeQueue<T> {
    fn new(limits: tablesolve::Limits) -> Self {
        Self {
            limits,
            pending: VecDeque::new(),
            exhausted: false,
        }
    }

    fn step(&mut self) -> bool {
        if let Some(remaining) = &mut self.limits.max_steps {
            if *remaining == 0 {
                self.exhausted = true;
                return false;
            }
            *remaining -= 1;
        }
        !self.exhausted
    }

    // A nested projection reads one selected implementation. Replacing
    // that selection by the generic header could lose concrete evidence.
    fn projection_step(&mut self, exceeds_growth: bool) -> bool {
        self.exhausted |= exceeds_growth;
        self.step()
    }

    fn admit(&mut self, distinct: usize) -> bool {
        self.exhausted |= self.limits.max_tables.is_some_and(|limit| distinct > limit);
        !self.exhausted
    }

    fn push(&mut self, item: T) {
        if self
            .limits
            .max_pending_work
            .is_some_and(|limit| self.pending.len() >= limit)
        {
            self.exhausted = true;
        } else if self.step() {
            self.pending.push_back(item);
        }
    }

    fn pop(&mut self) -> Option<T> {
        if self.exhausted {
            None
        } else {
            self.pending.pop_front()
        }
    }
}

fn charge<'db>(
    db: &'db dyn HirAnalysisDb,
    root: ChargeRoot<'db>,
    origin: Ingot<'db>,
) -> CandidateCharge<'db> {
    if graph_unsafe_ingots(db, db.dependency_graph()).is_empty() {
        return CandidateCharge {
            graph_is_empty: true,
            ..CandidateCharge::default()
        };
    }
    let mut total = EvidenceBuilder::default();
    let mut seen = FxHashMap::default();
    let mut read_members = FxHashSet::default();
    let mut depth = ChargeDepth::new(db);
    let mut initial_depth = None;
    let mut exceeds_growth = |goal: TraitInstId<'db>| {
        // Measure the original request only when an exact successor needs
        // the growth comparison, whether the request was trait or inherent.
        let initial_depth = *initial_depth.get_or_insert_with(|| match &root {
            ChargeRoot::Trait(Pattern::Trait(goal) | Pattern::TraitWithHoles(goal, _)) => {
                depth.measure(*goal)
            }
            ChargeRoot::Trait(Pattern::SelfTy { ty, .. } | Pattern::PossiblePin(ty, _))
            | ChargeRoot::Inherent(_, ty) => depth.measure(*ty),
            ChargeRoot::Trait(Pattern::Overlap(implementor)) => {
                depth.measure(implementor.trait_(db))
            }
        });
        type_depth_growth_exceeded(initial_depth, depth.measure(goal))
    };
    let mut pending = ChargeQueue::new(tablesolve::Limits::default());
    match &root {
        ChargeRoot::Inherent(candidate, receiver) => {
            let receiver = *receiver;
            let mut found = Vec::new();
            let headers = [
                Some(candidate.target),
                candidate.explicit_receiver.map(|receiver| receiver.key),
            ];
            for header in headers.into_iter().flatten() {
                bind_receiver(db, header, receiver, &mut found);
            }
            let mut substitution = ParamSubstitution {
                bindings: found
                    .into_iter()
                    .filter_map(|(p, t)| Some((p, t?)))
                    .collect(),
                ..Default::default()
            };
            let mut used = EvidenceBuilder::default();
            for header in headers.into_iter().flatten() {
                substitution.collect_constants(db, header, &mut used);
            }
            total.union(
                db,
                charge_predicates(
                    db,
                    CandidateOrigin::Inherent(candidate.impl_),
                    candidate.explicit_receiver,
                    used,
                    &mut substitution,
                    &mut pending,
                    &mut exceeds_growth,
                    false,
                ),
            );
        }
        ChargeRoot::Trait(pattern) => {
            pending.push((pattern.clone(), false));
        }
    }
    while let Some((pattern, generic)) = pending.pop() {
        for candidate in candidates(db, &pattern, origin) {
            if !pending.step() {
                break;
            }
            let implementor = candidate.implementor();
            let ImplementorOrigin::Hir(impl_trait) = implementor.origin(db) else {
                continue;
            };
            let (bindings, holes) = if generic {
                (Vec::new(), Vec::new())
            } else {
                let bindings = bind_parameters(db, &pattern, implementor);
                // A term can reach this implementation both as a rigid
                // request and as an unbound parameter of a prior candidate.
                let holes = inherited_holes(db, &bindings, &pattern);
                (bindings, holes)
            };
            // An admission has one predicate expansion and at most one
            // expansion per requested name, even on cyclic projection paths.
            let next = seen.len();
            let admission = *seen
                .entry((implementor, generic, bindings.clone(), holes.clone()))
                .or_insert(next);
            if !pending.admit(seen.len()) {
                break;
            }
            let mut substitution = ParamSubstitution {
                bindings: bindings.into_iter().collect(),
                holes,
                ..Default::default()
            };
            let mut used = EvidenceBuilder::default();
            let header = implementor.trait_(db);
            // A previous edge to this header may have requested different
            // bindings. Compare the same names as the solver's with_binding
            // loop, even when the header's predicates were already charged.
            if let Pattern::Trait(goal) | Pattern::TraitWithHoles(goal, _) = &pattern
                && !goal.assoc_type_bindings(db).is_empty()
            {
                let args: Vec<_> = implementor
                    .params(db)
                    .iter()
                    .map(|arg| arg.fold_with(db, &mut substitution))
                    .collect();
                let applied = header.fold_with(db, &mut substitution);
                for binding in goal.assoc_type_bindings(db).keys() {
                    if !pending.step() {
                        break;
                    }
                    if !read_members.insert((admission, binding.name)) {
                        continue;
                    }
                    used.union(
                        db,
                        candidate_binding_evidence(
                            db,
                            impl_trait,
                            applied,
                            binding.name,
                            &args,
                            projection_successor(
                                db,
                                impl_trait.into(),
                                &substitution,
                                &mut pending,
                                &mut exceeds_growth,
                                generic,
                            ),
                        ),
                    );
                }
            }
            if admission != next {
                total.union(
                    db,
                    used.finish(db)
                        .through(db, CandidateOrigin::Trait(impl_trait)),
                );
                continue;
            }
            for &arg in header
                .args(db)
                .iter()
                .chain(header.assoc_type_bindings(db).values())
            {
                substitution.collect_constants(db, arg, &mut used);
            }
            total.union(
                db,
                charge_predicates(
                    db,
                    CandidateOrigin::Trait(impl_trait),
                    None,
                    used,
                    &mut substitution,
                    &mut pending,
                    &mut exceeds_growth,
                    generic,
                ),
            );
        }
    }
    if pending.exhausted {
        total.mark_incomplete_charge();
    }
    CandidateCharge {
        evidence: total.finish(db),
        graph_is_empty: false,
    }
}

#[allow(clippy::too_many_arguments)]
fn charge_predicates<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: CandidateOrigin<'db>,
    receiver: Option<ExplicitReceiver<'db>>,
    mut used: EvidenceBuilder<'db>,
    substitution: &mut ParamSubstitution<'db>,
    pending: &mut ChargeQueue<(Pattern<'db>, bool)>,
    exceeds_growth: &mut impl FnMut(TraitInstId<'db>) -> bool,
    generic: bool,
) -> PackageEvidence<'db> {
    let owner: GenericParamOwner<'db> = match implementation {
        CandidateOrigin::Trait(i) => i.into(),
        CandidateOrigin::Inherent(i) => i.into(),
    };
    let predicates = collect_candidate_constraints(db, owner).instantiate_identity();
    let (terms, projections, applied) =
        candidate_written_terms(db, owner, receiver.map(|r| (r.function, r.written)));
    if !projections.is_empty() {
        let projections = projections
            .iter()
            .map(|&(goal, name)| (goal.fold_with(db, substitution), name))
            .collect();
        used.union(
            db,
            candidate_projection_evidence(
                db,
                owner,
                projections,
                projection_successor(db, owner, substitution, pending, exceeds_growth, generic),
            ),
        );
    }
    used.union(db, *applied);
    for &term in terms {
        substitution.collect_constants(db, term, &mut used);
    }
    for body in where_predicate_bodies(db, owner.into()) {
        used.union(
            db,
            written_body_closed_parts_evidence(db, body, TyId::bool(db)),
        );
    }
    for &predicate in predicates.list(db) {
        if pending.exhausted {
            break;
        }
        for &arg in predicate
            .args(db)
            .iter()
            .chain(predicate.assoc_type_bindings(db).values())
        {
            substitution.collect_constants(db, arg, &mut used);
        }
        let (goal, generic) = if generic {
            (predicate, true)
        } else {
            let goal = predicate.fold_with(db, substitution);
            if exceeds_growth(goal) {
                (predicate, true)
            } else {
                (goal, false)
            }
        };
        pending.push((
            successor_pattern(db, goal, owner, substitution, generic),
            generic,
        ));
    }
    used.finish(db).through(db, implementation)
}

/// Selection reads one member. The comparison also consults the other
/// admitted headers and predicates, on the same budget as the outer goal.
fn projection_successor<'a, 'db: 'a>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    substitution: &'a ParamSubstitution<'db>,
    pending: &'a mut ChargeQueue<(Pattern<'db>, bool)>,
    exceeds_growth: &'a mut impl FnMut(TraitInstId<'db>) -> bool,
    generic: bool,
) -> impl FnMut(TraitInstId<'db>) -> bool + 'a {
    move |goal| {
        if !pending.projection_step(exceeds_growth(goal)) {
            return false;
        }
        pending.push((
            successor_pattern(db, goal, owner, substitution, generic),
            generic,
        ));
        !pending.exhausted
    }
}

fn successor_pattern<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
    owner: GenericParamOwner<'db>,
    substitution: &ParamSubstitution<'db>,
    generic: bool,
) -> Pattern<'db> {
    let mut holes = if generic {
        Vec::new()
    } else {
        substitution.holes.clone()
    };
    for &param in crate::analysis::ty::ty_lower::collect_generic_params(db, owner).params(db) {
        if matches!(param.data(db), TyData::TyParam(_))
            && (generic || !substitution.bindings.contains_key(&param))
            && !holes.contains(&param)
        {
            holes.push(param);
        }
    }
    Pattern::TraitWithHoles(goal, holes)
}

/// Repeated bindings must agree, even if equal literal leaves came from
/// distinct anonymous bodies. Other computations remain opaque.
fn same_binding<'db>(db: &'db dyn HirAnalysisDb, a: TyId<'db>, b: TyId<'db>) -> bool {
    if a == b {
        return true;
    }
    all_application_leaves(db, a, b, |a, b| {
        a == b
            || match (a.data(db), b.data(db)) {
                (TyData::ConstTy(x), TyData::ConstTy(y)) => {
                    matches!((x.literal_scalar(db), y.literal_scalar(db)), (Some(a), Some(b)) if a == b)
                }
                _ => false,
            }
    })
}

fn bind<'db>(
    db: &'db dyn HirAnalysisDb,
    header: TyId<'db>,
    goal: TyId<'db>,
    found: &mut Vec<(TyId<'db>, Option<TyId<'db>>)>,
) {
    if goal.has_invalid(db) || header.has_invalid(db) {
        return;
    }
    all_application_leaves(db, header, goal, |header, goal| {
        let is_param = match header.data(db) {
            TyData::TyParam(_) => true,
            TyData::ConstTy(const_ty) => matches!(const_ty.data(db), ConstTyData::TyParam(..)),
            _ => false,
        };
        if is_param {
            match found.iter_mut().find(|(param, _)| *param == header) {
                Some((_, bound))
                    if bound.is_some_and(|previous| !same_binding(db, previous, goal)) =>
                {
                    *bound = None
                }
                Some(_) => {}
                None => found.push((header, Some(goal))),
            }
        }
        true
    });
}

/// The parameters of `implementor` that `pattern` binds to a subterm of the
/// requirement, by shape: a parameter that stands alone where the requirement
/// has a term. A parameter bound to two different terms stays unbound.
fn bind_parameters<'db>(
    db: &'db dyn HirAnalysisDb,
    pattern: &Pattern<'db>,
    implementor: ImplementorId<'db>,
) -> Vec<(TyId<'db>, TyId<'db>)> {
    let mut found = Vec::new();
    let mut bind_args = |goal: TraitInstId<'db>| {
        for (&header, &goal) in implementor.trait_(db).args(db).iter().zip(goal.args(db)) {
            bind(db, header, goal, &mut found);
        }
    };
    match pattern {
        Pattern::Trait(goal) | Pattern::TraitWithHoles(goal, _) => bind_args(*goal),
        Pattern::SelfTy { ty, .. } => bind_receiver(db, implementor.self_ty(db), *ty, &mut found),
        Pattern::PossiblePin(ty, _) => bind(db, implementor.self_ty(db), *ty, &mut found),
        Pattern::Overlap(other) => bind_args(other.trait_(db)),
    }
    found
        .into_iter()
        .filter_map(|(param, bound)| Some((param, bound?)))
        .collect()
}

/// Only a hole passed on through a binding can affect later admission.
/// Follow just the application nodes that shape matching can inspect.
fn inherited_holes<'db>(
    db: &'db dyn HirAnalysisDb,
    bindings: &[(TyId<'db>, TyId<'db>)],
    pattern: &Pattern<'db>,
) -> Vec<TyId<'db>> {
    // Both comparisons freshen the asking side too. A binding can carry
    // one of its parameters into a successor, where it must remain open.
    let open = matches!(pattern, Pattern::PossiblePin(..) | Pattern::Overlap(_));
    let holes = pattern.holes();
    if !open && holes.is_empty() {
        return Vec::new();
    }
    let mut pending: Vec<_> = bindings.iter().map(|&(_, ty)| ty).collect();
    let mut seen = FxHashSet::default();
    let mut inherited = Vec::new();
    while let Some(ty) = pending.pop() {
        if ty.has_param(db) && seen.insert(ty) {
            match ty.data(db) {
                TyData::TyApp(head, arg) => pending.extend([*head, *arg]),
                TyData::TyParam(_) if open || holes.contains(&ty) => inherited.push(ty),
                _ => {}
            }
        }
    }
    inherited
}

/// Replaces implementation parameters by the terms a requirement binds them to.
#[derive(Default)]
struct ParamSubstitution<'db> {
    #[cfg(test)]
    visits: usize,
    visited: FxHashSet<TyId<'db>>,
    folded: FxHashMap<TyId<'db>, TyId<'db>>,
    holes: Vec<TyId<'db>>,
    bindings: FxHashMap<TyId<'db>, TyId<'db>>,
}

// The header, erased terms and predicates all contribute to one union
// under fixed bindings. An alias can share a subtree within and across
// these roots. Only its first occurrence contributes to that union.
impl<'db> ParamSubstitution<'db> {
    fn collect_constants(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        used: &mut EvidenceBuilder<'db>,
    ) {
        struct Constants<'a, 'db> {
            db: &'db dyn HirAnalysisDb,
            substitution: &'a mut ParamSubstitution<'db>,
            used: &'a mut EvidenceBuilder<'db>,
        }

        impl<'db> TyVisitor<'db> for Constants<'_, 'db> {
            fn db(&self) -> &'db dyn HirAnalysisDb {
                self.db
            }

            fn visit_ty(&mut self, ty: TyId<'db>) {
                #[cfg(test)]
                {
                    self.substitution.visits += 1;
                }
                if self.substitution.visited.insert(ty) {
                    walk_ty(self, ty);
                }
            }

            fn visit_const_ty(&mut self, part: &ConstTyId<'db>) {
                let db = self.db;
                // A bare parameter contributes no computation of its own.
                if matches!(part.data(db), ConstTyData::TyParam(..)) {
                    return;
                }
                let instantiated = TyId::const_ty(db, *part).fold_with(db, self.substitution);
                if let TyData::ConstTy(constant) = instantiated.data(db) {
                    self.used.union(db, constant_evidence(db, *constant));
                }
            }
        }

        ty.visit_with(&mut Constants {
            db,
            substitution: self,
            used,
        });
    }
}

impl<'db> TyFolder<'db> for ParamSubstitution<'db> {
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        if !ty.has_param(db) {
            return ty;
        }
        let is_param = match ty.data(db) {
            TyData::TyParam(_) => true,
            TyData::ConstTy(const_ty) => matches!(const_ty.data(db), ConstTyData::TyParam(..)),
            _ => false,
        };
        if is_param {
            return self.bindings.get(&ty).copied().unwrap_or(ty);
        }
        if let Some(&result) = self.folded.get(&ty) {
            return result;
        }
        let result = ty.super_fold_with(db, self);
        self.folded.insert(ty, result);
        result
    }

    fn fold_const_capture(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        capture: &ConstCaptureEnv<'db>,
    ) -> ConstCaptureEnv<'db> {
        if let ConstCaptureEnv::Identity(_) = capture
            && let Some(identity) = capture.complete(db)
        {
            return ConstCaptureEnv::from_subst(
                db,
                identity.map_values(|formal| self.fold_ty(db, formal)),
            );
        }
        capture.fold_ranges(db, self)
    }
}

/// What the implementations of `Pinned` that fit the type `ty` make the compiler
/// evaluate: whether `ty` may be pinned is decided by comparing it with them.
pub(crate) fn pin_charge<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    origin: Ingot<'db>,
) -> CandidateCharge<'db> {
    let Some(pinned) = resolve_core_trait(db, origin.root_mod(db).scope(), &["marker", "Pinned"])
    else {
        return CandidateCharge::default();
    };
    candidate_charge(db, Pattern::PossiblePin(ty, pinned), origin)
}

/// The full and partial struct and enum applications that `ty` holds,
/// itself included. Stop at subtrees already owned by child occurrences.
pub(crate) fn adt_types_in<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    children: FxHashSet<TyId<'db>>,
    substitution: Option<&super::super::ty_lower::CompleteSubst<'db>>,
    member: Option<&super::super::ty_lower::CompleteSubst<'db>>,
) -> Vec<TyId<'db>> {
    struct Found<'a, 'db> {
        substitution: Option<&'a super::super::ty_lower::CompleteSubst<'db>>,
        member: Option<&'a super::super::ty_lower::CompleteSubst<'db>>,
        db: &'db dyn HirAnalysisDb,
        found: Vec<TyId<'db>>,
        walked: FxHashSet<TyId<'db>>,
    }
    impl<'db> TyVisitor<'db> for Found<'_, 'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            // A completed walk already reported this term and its descendants
            // in their first-occurrence order.
            if self.walked.contains(&ty) {
                return;
            }
            // An alias can introduce the application even when the
            // caller supplied its constructor, as in Apply<F, T> = F<T>.
            if ty.adt_def(self.db).is_some()
                || (ty.is_param(self.db) && matches!(ty.data(self.db), TyData::TyApp(..)))
            {
                let applied = self.substitution.map_or(Some(ty), |subst| {
                    super::super::subst::substitute_complete(self.db, ty, subst).ok()
                });
                // The alias template may yield F<X>. Apply the selected member
                // before deciding whether F is an ADT constructor. Child ownership
                // still uses the original written types above.
                let applied = applied.map(|ty| match self.member {
                    Some(member) => {
                        super::super::subst::substitute_complete(self.db, ty, member).unwrap_or(ty)
                    }
                    None => ty,
                });
                if let Some(applied) = applied
                    && applied.adt_def(self.db).is_some()
                {
                    self.found.push(applied);
                }
            }
            // An application supplies one argument list. Its intermediate
            // constructor prefixes are not separate partial applications.
            let (base, args) = ty.decompose_ty_app(self.db);
            walk_ty(self, base);
            args.visit_with(self);
            self.walked.insert(ty);
        }
    }
    let mut found = Found {
        db,
        found: Vec::new(),
        walked: children,
        substitution,
        member,
    };
    found.visit_ty(ty);
    found.found
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        analysis::{
            semantic::{BinaryOp, Overflow, SemConstValue},
            ty::const_expr::{ConstExpr, ConstExprId},
        },
        test_db::HirAnalysisTestDb,
    };

    #[test]
    fn charge_limits_bound_branching_and_repeated_work_per_root() {
        use tablesolve::Limits;
        let binary = |limit| {
            let mut work = ChargeQueue::new(Limits {
                max_tables: Some(limit),
                ..Limits::UNBOUNDED
            });
            work.push(1usize);
            let mut seen = FxHashSet::default();
            let mut charged = 0;
            while let Some(key) = work.pop() {
                assert!(seen.insert(key));
                if !work.admit(seen.len()) {
                    break;
                }
                charged += 1;
                if key < 256 {
                    work.push(key * 2);
                    work.push(key * 2 + 1);
                }
            }
            (charged, work.exhausted)
        };
        assert_eq!(binary(32), (32, true));
        assert_eq!(binary(511), (511, false));

        let mut repeated = ChargeQueue::new(Limits {
            max_steps: Some(3),
            ..Limits::UNBOUNDED
        });
        for _ in 0..3 {
            repeated.push(());
            assert_eq!(repeated.pop(), Some(()));
        }
        repeated.push(());
        assert!(repeated.exhausted);

        let mut projections = ChargeQueue::new(Limits::UNBOUNDED);
        projections.push(());
        assert!(projections.projection_step(false));
        assert!(!projections.projection_step(true));
        assert!(projections.exhausted);
        assert!(projections.pop().is_none());

        let mut wide = ChargeQueue::new(Limits {
            max_pending_work: Some(1),
            ..Limits::UNBOUNDED
        });
        wide.push(());
        wide.push(());
        assert!(wide.exhausted);
        assert_eq!(wide.pending.len(), 1);
    }

    #[test]
    fn candidate_constants_visit_shared_terms_once_per_substitution() {
        use crate::test_db::find_func;
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("shared.fe".into(), "fn f<T>() {}");
        let (module, _) = db.top_mod(file);
        let func = find_func(&db, module, "f");
        let param =
            crate::analysis::ty::ty_lower::collect_generic_params(&db, func.into()).params(&db)[0];
        let usize_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));
        let three = TyId::const_ty(&db, ConstTyId::integer(&db, usize_ty, 3.into()));
        let array = |element| TyId::app_structural(&db, TyId::array(&db, element), three);
        let twice = |ty| TyId::tuple_with_elems(&db, &[ty, ty]);
        for argument in [TyId::bool(&db), TyId::u8(&db)] {
            let mut written = array(param);
            let mut expected = array(argument);
            let mut substitution = ParamSubstitution::default();
            substitution.bindings.insert(param, argument);
            let mut used = EvidenceBuilder::default();
            for depth in 1..=8 {
                written = twice(written);
                expected = twice(expected);
                substitution.collect_constants(&db, written, &mut used);
                assert_eq!(written.fold_with(&db, &mut substitution), expected);
                // The first root sees [T; 3] and the tuple constructor.
                // Each layer adds two applications, with one shared argument.
                assert_eq!(substitution.visited.len(), 6 + 2 * depth);
                assert_eq!(substitution.folded.len(), 2 + 2 * depth);
                assert_eq!(substitution.visits, 4 + 5 * depth);
            }
            substitution.collect_constants(&db, written, &mut used);
            assert_eq!(substitution.visits, 45);
            assert!(used.finish(&db).is_empty());
        }
    }

    #[test]
    fn charge_depth_walks_deep_shared_terms() {
        let db = HirAnalysisTestDb::default();
        let scalar = TyId::u256(&db);
        let mut constant = ConstTyId::integer(&db, scalar, 1.into());
        for _ in 0..16_384 {
            let child = TyId::const_ty(&db, constant);
            let expr = ConstExprId::new(
                &db,
                ConstExpr::ArithBinOp {
                    op: BinaryOp::Add(Overflow::Checked),
                    lhs: child,
                    rhs: child,
                },
            );
            constant = ConstTyId::new(&db, ConstTyData::Abstract(expr, scalar));
        }

        let mut depth = ChargeDepth::new(&db);
        assert_eq!(depth.measure(TyId::const_ty(&db, constant)), 16_385);

        let mut value = SemConstId::new(&db, SemConstValue::Description(constant));
        let mut tuple_ty = scalar;
        let tuple = TyId::tuple(&db, 1);
        for _ in 0..8_192 {
            tuple_ty = TyId::app_structural(&db, tuple, tuple_ty);
            value = SemConstId::new(
                &db,
                SemConstValue::Tuple {
                    ty: tuple_ty,
                    elems: Box::new([value]),
                },
            );
        }
        let aggregate = ConstTyId::new(&db, ConstTyData::Description(value));
        assert_eq!(depth.measure(TyId::const_ty(&db, aggregate)), 16_385);
    }
}
