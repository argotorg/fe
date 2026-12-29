//! Fe's adapter for the reusable [`tablesolve`] proof-forest engine.
//!
//! The external crate owns table creation, scheduling, consumer replay, and
//! answer deduplication. This module keeps the language-specific parts:
//! canonicalization, candidate lookup, projection normalization (`NormalizesTo`),
//! unification, evidence construction, and the small amount of diagnostic state
//! needed for an unsatisfied subgoal.

use std::convert::Infallible;

use common::indexmap::IndexSet;
use rustc_hash::{FxHashMap, FxHashSet};
use tablesolve::{
    AnswerlessMode, CallbackOutcome, Canonical as TabledCanonical, CanonicalizeOutcome, Completion,
    Config, ConsumerId, ContextTransition, Event, Limits, Observer, ReportOptions,
    ResolutionContext, ResumeProvenance, Scheduling, Transition, solve_with_observer_and_options,
    solve_with_options,
};

use super::{
    CanonicalSolverGoal, EitherNormalizeAnswer, EitherSide, GoalSatisfiability, NormalizeAnswer,
    NormalizeQuery, NormalizeSource, PredicateListId, ProjectionStep, SolverGoal,
    TRAIT_SOLVER_ROOT_ANSWER_LIMIT, TraitGoalSolution, TraitSolveCompletion, TraitSolveCx,
    TraitSolverQuery, assoc_type_implied_supertrait_bounds_with_observations,
    normalize_trait_inst_preserving_validity_with_observations,
};
use crate::analysis::{
    HirAnalysisDb,
    ty::{
        binder::Binder,
        canonical::{Canonical, Solution},
        clearable::clearable_implementor,
        closure::{
            CallableTrait, CallableValue, callable_implementor, callable_out_ty, out_ident,
            structural_copy_implementor,
        },
        const_expr::ConstExpr,
        const_ty::{ConstTyData, ConstTyId, abstract_const_ty_from_assoc_const_use},
        fold::{TyFoldable, TyFolder},
        normalize::PROJECTION_WORK_LIMIT,
        shape::Shape,
        sol_codec::{sol_codec_elem, sol_codec_implementor},
        trait_def::{
            AssocBinding, ImplementorId, ImplementorOrigin, TraitInstId, TraitRefId,
            impls_for_trait_in_ingots_with_evidence,
        },
        trait_lower::{
            complete_candidate_impl_assoc_ty_with_observations,
            complete_impl_assoc_ty_with_observations,
        },
        ty_def::{
            AssocTy, BorrowKind, ClosureTy, ShapeCon, ShapeMode, TyBase, TyData, TyFlags, TyId,
            TyParam, collect_variables,
        },
        unify::{PersistentUnificationTable, TypePairs, UnificationError, UnificationResult},
        visitor::{
            TyVisitable, TyVisitor, collect_flags, walk_assoc_ty, walk_closure_ty, walk_const_ty,
            walk_ty, walk_ty_base,
        },
    },
};
use crate::hir_def::{ImplTrait, scope_graph::ScopeId};

/// Temporary bounded-term-size guard for non-regular recursive goals.
///
/// The initial query may itself contain a legitimately deep finite type, so
/// bound growth relative to that query instead of imposing an absolute depth.
const MAXIMUM_TYPE_GROWTH: usize = 256;

/// Bounded tree-size growth guard so doubling/DAG types abort in O(limit) visits
/// before exponential blowup occurs in unmemoized folders or depth checks.
const MAXIMUM_TYPE_SIZE_GROWTH: usize = 8192;

/// Maximum nested depth for `header_answer` single-subgoal satisfiability
/// checks before falling back to suspending in the active `tablesolve` session.
const MAX_HEADER_SUBGOAL_CHECK_DEPTH: usize = 1;

/// Maximum number of `header_answer` single-subgoal checks per solver context.
const MAX_HEADER_SUBGOAL_CHECKS: usize = 16;

type Key<'db> = Canonical<SolverGoal<'db>>;
type TraitQuery<'db> = Canonical<TraitSolverQuery<'db>>;
type GoalSolution<'db> = Solution<'db, TraitGoalSolution<'db>>;
type UnsatSubgoal<'db> = Solution<'db, TraitInstId<'db>>;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum TraitAnswer<'db> {
    Solved(GoalSolution<'db>),
    UndecidedProjection(UnsatSubgoal<'db>),
}

/// A fixed proof excludes rival implementations of the same application.
/// It does not settle an inference choice made while proving a premise.
/// Preserve that distinction through all the enclosing subgoals.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, salsa::SalsaValue)]
pub(crate) enum BlockedProof {
    Alternative(super::PendingReason),
    Inference(super::PendingReason),
}

impl BlockedProof {
    // Inspect the premise before applying a candidate's bindings. A different
    // witness can change which arguments or mutability mode are inferred.
    fn through<'db>(self, db: &'db dyn HirAnalysisDb, premise: SolverGoal<'db>) -> Self {
        let Self::Alternative(reason) = self else {
            return self;
        };
        let open = |goal: TraitInstId<'db>| {
            goal.mode(db) == crate::hir_def::ModeMarker::MaybeMut
                || collect_flags(db, goal).intersects(TyFlags::HAS_VAR | TyFlags::HAS_NEVER)
        };
        let infers = match premise {
            SolverGoal::Trait(query) => open(query.goal),
            SolverGoal::NormalizesTo(query) => open(query.trait_ref.as_predicate(db)),
            SolverGoal::NormalizeEither(a, b) => {
                open(a.trait_ref.as_predicate(db)) || open(b.trait_ref.as_predicate(db))
            }
        };
        if infers {
            Self::Inference(reason)
        } else {
            self
        }
    }

    fn record(self, target: &mut Option<Self>) {
        // An inference dependency survives even if a rival can be ignored.
        *target = (*target).max(Some(self));
    }

    fn required(self, fixed: bool) -> Option<super::PendingReason> {
        match self {
            Self::Alternative(_) if fixed => None,
            Self::Alternative(reason) | Self::Inference(reason) => Some(reason),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum SolverAnswer<'db> {
    /// No witness or substitutions. Only independent obligations can still
    /// decide whether this branch matters.
    Blocked(BlockedProof),
    Trait(TraitAnswer<'db>),
    NormalizesTo(Solution<'db, NormalizeAnswer<'db>>),
    NormalizeEither(Solution<'db, EitherNormalizeAnswer<'db>>),
}

/// The predicate's trait and arguments, without its associated equalities
/// and mode, which unification compares on their own.
fn trait_inst_head<'db>(db: &'db dyn HirAnalysisDb, inst: TraitInstId<'db>) -> TraitInstId<'db> {
    TraitInstId::new_simple(db, inst.def(db), inst.args(db).to_vec())
}

fn assoc_ty_id<'db>(db: &'db dyn HirAnalysisDb, assoc: AssocTy<'db>) -> TyId<'db> {
    let ty = TyId::assoc_ty(db, assoc.trait_, assoc.name);
    match assoc.mode {
        Some(mode) => ty.with_shape_mode(db, mode),
        None => ty,
    }
}

fn is_normalizable_assoc<'db>(db: &'db dyn HirAnalysisDb, assoc: &AssocTy<'db>) -> bool {
    !(assoc.mode.is_none() && assoc.is_shape(db))
}

fn is_shape_eval_head<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    matches!(
        ty.decompose_ty_app(db).0.data(db),
        TyData::TyBase(TyBase::Shape(ShapeCon::Value | ShapeCon::Carrier))
    )
}

pub(crate) fn header_ty_may_unify<'db>(
    db: &'db dyn HirAnalysisDb,
    header: TyId<'db>,
    goal: TyId<'db>,
) -> bool {
    let mut pairs = TypePairs::new(header, goal);
    while let Some((header, goal)) = pairs.next(db, TyFlags::empty(), std::convert::identity) {
        if header == goal {
            continue;
        }
        match (header.data(db), goal.data(db)) {
            (TyData::ConstTy(a), TyData::ConstTy(b))
                if matches!(a.data(db), ConstTyData::Value(_))
                    && matches!(b.data(db), ConstTyData::Value(_))
                    && a != b =>
            {
                return false;
            }
            (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyBase(_) | TyData::TyApp(..)) => {
                return false;
            }
            // A shape evaluation may reduce to a parameter or variable.
            (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyParam(param))
                if !is_shape_eval_head(db, header)
                    && (!param.is_trait_self()
                        || param.owner.resolve_to::<ImplTrait>(db).is_none()) =>
            {
                return false;
            }
            _ => {}
        }
    }
    true
}

/// Compare the written arguments before freshening. A generic alias can
/// repeat the same subtree many times even when its outer type cannot match.
/// A pending default can leave only a prefix of the arguments available.
fn header_args_may_unify<'db>(
    db: &'db dyn HirAnalysisDb,
    header: &[TyId<'db>],
    goal: &[TyId<'db>],
) -> bool {
    header
        .iter()
        .zip(goal)
        .all(|(&a, &b)| header_ty_may_unify(db, a, b))
}

/// Probe a candidate that cannot be selected yet. Share one table across
/// all rigid arguments so repeated parameters must agree. The caller
/// discards the probe and never uses it as evidence for an answer.
fn pending_header_may_match<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    lhs: TyId<'db>,
    rhs: TyId<'db>,
) -> bool {
    let mut pairs = TypePairs::new(lhs, rhs);
    while let Some((lhs, rhs)) = pairs.next(db, TyFlags::empty(), |ty| ty.fold_with(db, table)) {
        if lhs == rhs {
            continue;
        }
        if let (TyData::ConstTy(c), _) | (_, TyData::ConstTy(c)) = (lhs.data(db), rhs.data(db))
            && !matches!(c.data(db), ConstTyData::Value(_) | ConstTyData::TyVar(..))
        {
            continue;
        }
        // Pending const domains cannot change nominal identity.
        if let (TyData::TyBase(TyBase::Adt(a)), TyData::TyBase(TyBase::Adt(b))) =
            (lhs.data(db), rhs.data(db))
        {
            if a != b {
                return false;
            }
            continue;
        }
        if lhs.has_invalid(db)
            || rhs.has_invalid(db)
            || lhs.contains_type_eval(db)
            || rhs.contains_type_eval(db)
        {
            if !header_ty_may_unify(db, lhs, rhs) {
                return false;
            }
        } else if matches!(
            unify_non_projection_parts(db, table, lhs, rhs),
            Err(UnificationError::TypeMismatch | UnificationError::OccursCheckFailed)
        ) {
            return false;
        }
    }
    true
}
/// Whether the impl `header` can match the `goal`, checked before the header
/// is instantiated and normalized.
fn impl_header_may_match<'db>(
    db: &'db dyn HirAnalysisDb,
    header: ImplementorId<'db>,
    goal: TraitInstId<'db>,
) -> bool {
    let inst = header.trait_(db);
    inst.args(db)
        .iter()
        .chain(inst.assoc_type_bindings(db).values())
        .chain(header.types(db).values())
        .any(|ty| ty.has_invalid(db) && !ty.has_pending(db))
        || header_args_may_unify(db, inst.args(db), goal.args(db))
}

/// Lightweight structural pre-normalization for use inside `tablesolve`.
///
/// Reduces `TyParam::is_trait_self`, `ShapeCon::Value`/`Carrier` when the
/// underlying shape is already concrete, and `ConstExpr::TraitConst`, without
/// ever calling external `AssocTy` normalization.
struct StructuralNormalizer<'db> {
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
    in_progress: FxHashSet<TyId<'db>>,
    cache: FxHashMap<TyId<'db>, TyId<'db>>,
    observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
}

impl<'db> StructuralNormalizer<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        resolve_impls: bool,
    ) -> Self {
        Self {
            db,
            scope,
            assumptions,
            resolve_impls,
            in_progress: FxHashSet::default(),
            cache: FxHashMap::default(),
            observations: crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        }
    }

    fn normalize_trait_consts(&mut self, ty: TyId<'db>) -> TyId<'db> {
        if let Some(&cached) = self.cache.get(&ty) {
            return cached;
        }
        if !self.in_progress.insert(ty) {
            return ty;
        }
        let folded = ty.super_fold_with(self.db, self);
        let resolved = if let TyData::ConstTy(const_ty) = folded.data(self.db)
            && let ConstTyData::Abstract(expr, expected_ty) = const_ty.data(self.db)
            && let ConstExpr::TraitConst(use_) = expr.data(self.db)
            && !collect_flags(self.db, use_.inst()).contains(TyFlags::HAS_VAR)
            && !expected_ty.has_var(self.db)
        {
            let use_ = use_.with_env(self.scope, self.assumptions);
            let unresolved = abstract_const_ty_from_assoc_const_use(self.db, use_, *expected_ty);
            let (resolved, obs) =
                crate::analysis::ty::const_ty::const_ty_or_abstract_from_assoc_const_use_with_observations(
                    self.db,
                    use_,
                    *expected_ty,
                );
            self.observations = self.observations.union(self.db, obs);
            resolved.filter(|&resolved| resolved != unresolved)
        } else {
            None
        };
        let normalized = resolved.map_or(folded, |resolved| {
            self.fold_ty(self.db, TyId::const_ty(self.db, resolved))
        });
        self.in_progress.remove(&ty);
        self.cache.insert(ty, normalized);
        normalized
    }
}

impl<'db> TyFolder<'db> for StructuralNormalizer<'db> {
    fn fold_ty_app(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        abs: TyId<'db>,
        arg: TyId<'db>,
    ) -> TyId<'db> {
        if self.resolve_impls {
            TyId::app_with_observations(db, abs, arg, &mut self.observations)
        } else {
            TyId::app_structural(db, abs, arg)
        }
    }

    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        match ty.data(db) {
            TyData::TyBase(
                TyBase::Prim(_)
                | TyBase::Adt(_)
                | TyBase::Contract(_)
                | TyBase::Func(_)
                | TyBase::Shape(_)
                | TyBase::TraitFamily(_),
            )
            | TyData::TyVar(_)
            | TyData::Invalid(_)
            | TyData::Never => ty,
            TyData::TyParam(p @ TyParam { owner, .. }) if p.is_trait_self() => {
                if let Some(impl_) = owner.resolve_to::<ImplTrait>(db) {
                    if !self.in_progress.insert(ty) {
                        return ty;
                    }
                    let lowered = impl_.ty(db);
                    let folded = self.fold_ty(db, lowered);
                    self.in_progress.remove(&ty);
                    return folded;
                }
                ty
            }
            TyData::TyParam(_) => ty,
            TyData::TyApp(..)
                if let (base, &[shape]) = ty.decompose_ty_app(db)
                    && let TyData::TyBase(TyBase::Shape(
                        con @ (ShapeCon::Value | ShapeCon::Carrier),
                    )) = base.data(db) =>
            {
                let shape = match shape.data(db) {
                    TyData::AssocTy(assoc) if assoc.mode.is_none() && *con == ShapeCon::Value => {
                        shape.with_shape_mode(db, ShapeMode::Ref)
                    }
                    _ => shape,
                };
                match self.fold_ty(db, shape).as_shape_part(db) {
                    Shape::Opaque(term) => TyId::shape_part(db, *con, term),
                    shape if *con == ShapeCon::Value => self.fold_ty(db, shape.erased_ty(db)),
                    shape => self.fold_ty(db, shape.carrier_ty(db)),
                }
            }
            TyData::ConstTy(const_ty)
                if self.resolve_impls
                    && let ConstTyData::Abstract(expr, _) = const_ty.data(db)
                    && matches!(expr.data(db), ConstExpr::TraitConst(_)) =>
            {
                self.normalize_trait_consts(ty)
            }
            TyData::ConstTy(c)
                if self.resolve_impls
                    && (matches!(
                        c.data(db),
                        ConstTyData::UnEvaluated { ty: Some(_), .. }
                            | ConstTyData::Computation { .. }
                    ) || matches!(c.data(db), ConstTyData::Abstract(expr, _) if matches!(expr.data(db), ConstExpr::Invocation(_)))) =>
            {
                let folded = ty.super_fold_with(db, self);
                let (normalized, obs) =
                    crate::analysis::ty::const_ty::normalize_const_tys_for_comparison_with_observations(
                        db, folded,
                    );
                self.observations = self.observations.union(db, obs);
                normalized
            }
            TyData::ConstTy(const_ty) if matches!(const_ty.data(db), ConstTyData::TyParam(..)) => {
                let canon = crate::analysis::ty::ty_check::canonical_size_equality_const(
                    db, self.scope, *const_ty,
                );
                TyId::const_ty(db, canon)
            }
            TyData::TypeEval(eval) => {
                use crate::analysis::ty::ty_def::{TypeEvalArg, TypeEvalData, TypeEvalId};
                let kind = eval.kind(db).clone();
                let data = match eval.data(db) {
                    TypeEvalData::Call {
                        callee,
                        generic_args,
                        args,
                    } => TypeEvalData::Call {
                        callee: *callee,
                        generic_args: generic_args
                            .iter()
                            .map(|&ty| self.fold_ty(db, ty))
                            .collect(),
                        args: args
                            .iter()
                            .map(|arg| match arg {
                                TypeEvalArg::Type(ty) => TypeEvalArg::Type(self.fold_ty(db, *ty)),
                                TypeEvalArg::Const(c) => {
                                    let folded = self.fold_ty(db, TyId::const_ty(db, *c));
                                    let c = match folded.data(db) {
                                        TyData::ConstTy(c) => *c,
                                        _ => ConstTyId::new(db, ConstTyData::Invalid(folded)),
                                    };
                                    TypeEvalArg::Const(c)
                                }
                            })
                            .collect(),
                    },
                    TypeEvalData::Expr { body, capture } => TypeEvalData::Expr {
                        body: *body,
                        capture: self.fold_const_capture(db, capture),
                    },
                };
                let folded_eval = TypeEvalId::new(db, data, kind, eval.profile(db));
                if self.resolve_impls
                    && let Some(reduced) = {
                        let (reduced, obs) =
                            crate::analysis::ty::normalize::eval_type_eval_with_evidence(
                                db,
                                folded_eval,
                                self.scope,
                                self.assumptions,
                            );
                        self.observations = self.observations.union(db, obs);
                        reduced
                    }
                {
                    return self.fold_ty(db, reduced);
                }
                TyId::new(db, TyData::TypeEval(folded_eval))
            }
            _ => ty.super_fold_with(db, self),
        }
    }
}

fn structural_normalize_ty_with_observations<'db, T: TyFoldable<'db>>(
    db: &'db dyn HirAnalysisDb,
    value: T,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> (
    T,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut normalizer = StructuralNormalizer::new(db, scope, assumptions, resolve_impls);
    let folded = value.fold_with(db, &mut normalizer);
    (folded, normalizer.observations)
}

fn structural_normalize_trait_inst_preserving_validity_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> (
    TraitInstId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (normalized, obs) =
        structural_normalize_ty_with_observations(db, inst, scope, assumptions, resolve_impls);
    if normalized == inst {
        return (inst, obs);
    }
    let original_has_invalid = collect_flags(db, inst).contains(TyFlags::HAS_INVALID);
    let res = if !original_has_invalid
        && collect_flags(db, normalized).intersection(TyFlags::HAS_INVALID | TyFlags::HAS_PENDING)
            == TyFlags::HAS_INVALID
    {
        inst
    } else {
        normalized
    };
    (res, obs)
}

fn structural_normalize_trait_ref_preserving_validity_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_ref: TraitRefId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> (
    TraitRefId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (normalized, obs) =
        structural_normalize_ty_with_observations(db, trait_ref, scope, assumptions, resolve_impls);
    if normalized == trait_ref {
        return (trait_ref, obs);
    }
    let original_has_invalid = collect_flags(db, trait_ref).contains(TyFlags::HAS_INVALID);
    let res = if !original_has_invalid
        && collect_flags(db, normalized).intersection(TyFlags::HAS_INVALID | TyFlags::HAS_PENDING)
            == TyFlags::HAS_INVALID
    {
        trait_ref
    } else {
        normalized
    };
    (res, obs)
}

fn visit_folded_const_ty<'db, V: TyVisitor<'db> + ?Sized>(
    visitor: &mut V,
    const_ty: &ConstTyId<'db>,
) {
    let db = visitor.db();
    match &const_ty.data(db) {
        ConstTyData::Abstract(expr, expected_ty) => {
            expected_ty.visit_with(visitor);
            match expr.data(db) {
                ConstExpr::TraitConst(assoc) => assoc.inst().visit_with(visitor),
                _ => walk_const_ty(visitor, const_ty),
            }
        }
        ConstTyData::UnEvaluated { ty, .. } => {
            if let Some(ty) = ty {
                ty.visit_with(visitor);
            }
        }
        ConstTyData::Computation { description, .. } => {
            const_ty.ty(db).visit_with(visitor);
            description.visit_with(visitor);
        }
        _ => walk_const_ty(visitor, const_ty),
    }
}

fn head_normalizable_assoc_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<AssocTy<'db>> {
    let (base, args) = ty.decompose_ty_app(db);
    match base.data(db) {
        TyData::AssocTy(assoc) => is_normalizable_assoc(db, assoc).then_some(*assoc),
        TyData::TyBase(TyBase::Shape(ShapeCon::Value | ShapeCon::Carrier)) => {
            let [inner] = args else {
                return None;
            };
            head_normalizable_assoc_ty(db, *inner)
        }
        _ => None,
    }
}

fn first_outermost_normalizable_assoc_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    value: impl TyVisitable<'db>,
) -> Option<AssocTy<'db>> {
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        found: Option<AssocTy<'db>>,
    }

    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.found.is_none() && ty.has_projection(self.db) {
                walk_ty(self, ty);
            }
        }

        fn visit_assoc_ty(&mut self, assoc: &AssocTy<'db>) {
            if self.found.is_some() {
                return;
            }
            if is_normalizable_assoc(self.db, assoc) {
                self.found = Some(*assoc);
            } else {
                walk_assoc_ty(self, assoc);
            }
        }

        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            if self.found.is_none() {
                visit_folded_const_ty(self, const_ty);
            }
        }
    }

    let mut finder = Finder { db, found: None };
    value.visit_with(&mut finder);
    finder.found
}

fn has_normalizable_assoc_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    value: impl TyVisitable<'db>,
) -> bool {
    first_outermost_normalizable_assoc_ty(db, value).is_some()
}

fn replace_assoc_ty<'db, T: TyFoldable<'db>>(
    db: &'db dyn HirAnalysisDb,
    value: T,
    target: AssocTy<'db>,
    replacement: TyId<'db>,
) -> T {
    struct Replacer<'db> {
        target: TyId<'db>,
        replacement: TyId<'db>,
    }

    impl<'db> TyFolder<'db> for Replacer<'db> {
        fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
            if ty == self.target {
                return self.replacement;
            }
            ty.super_fold_with(db, self)
        }
    }

    let replacement = target
        .mode
        .map_or(replacement, |mode| replacement.at_shape_mode(db, mode));
    value.fold_with(
        db,
        &mut Replacer {
            target: assoc_ty_id(db, target),
            replacement,
        },
    )
}

fn projection_traits<'db>(
    db: &'db dyn HirAnalysisDb,
    value: impl TyVisitable<'db>,
) -> IndexSet<TraitInstId<'db>> {
    struct ProjectionTraits<'db> {
        db: &'db dyn HirAnalysisDb,
        traits: IndexSet<TraitInstId<'db>>,
    }

    impl<'db> TyVisitor<'db> for ProjectionTraits<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if ty.has_projection(self.db) {
                walk_ty(self, ty);
            }
        }

        fn visit_assoc_ty(&mut self, assoc: &AssocTy<'db>) {
            self.traits.insert(assoc.trait_.as_predicate(self.db));
            walk_assoc_ty(self, assoc);
        }

        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            visit_folded_const_ty(self, const_ty);
        }
    }

    let mut visitor = ProjectionTraits {
        db,
        traits: IndexSet::default(),
    };
    value.visit_with(&mut visitor);
    visitor.traits
}

fn binds_query_var<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    orig_trait_ref: TraitRefId<'db>,
) -> bool {
    let orig_vars = collect_variables(db, &orig_trait_ref);
    let mut seen_reps = FxHashSet::default();
    for var in orig_vars {
        let var_ty = TyId::ty_var(db, var.sort, var.kind.clone(), var.key);
        let folded = var_ty.fold_with(db, table);
        let TyData::TyVar(rep) = folded.data(db) else {
            return true;
        };
        if rep.sort != var.sort || !seen_reps.insert(rep.key) {
            return true;
        }
    }
    false
}

fn unbound_query_var_tys<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    parent: &Key<'db>,
) -> Vec<TyId<'db>> {
    struct VarCollector<'db> {
        db: &'db dyn HirAnalysisDb,
        tys: IndexSet<TyId<'db>>,
    }

    impl<'db> TyVisitor<'db> for VarCollector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if !ty.has_var(self.db) {
                return;
            }
            match ty.data(self.db) {
                TyData::TyVar(_) => {
                    self.tys.insert(ty);
                }
                TyData::ConstTy(cty) if matches!(cty.data(self.db), ConstTyData::TyVar(..)) => {
                    self.tys.insert(ty);
                    walk_ty(self, ty);
                }
                _ => walk_ty(self, ty),
            }
        }
    }

    let mut parent_vars = VarCollector {
        db,
        tys: IndexSet::default(),
    };
    parent.value().visit_with(&mut parent_vars);

    let mut folded_vars = VarCollector {
        db,
        tys: IndexSet::default(),
    };
    for ty in parent_vars.tys {
        let folded = ty.fold_with(db, table);
        folded.visit_with(&mut folded_vars);
    }

    let mut seen_reps = FxHashSet::default();
    let mut out = Vec::new();
    for var_ty in folded_vars.tys {
        let rep_key = match var_ty.data(db) {
            TyData::TyVar(rep) => Some(rep.key),
            TyData::ConstTy(cty) => match cty.data(db) {
                ConstTyData::TyVar(rep, _) => Some(rep.key),
                _ => None,
            },
            _ => None,
        };
        if let Some(key) = rep_key
            && seen_reps.insert(key)
        {
            out.push(var_ty);
        }
    }
    out
}

fn any_var_bound_or_aliased<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    vars: &[TyId<'db>],
) -> bool {
    let mut seen_reps = FxHashSet::default();
    for &var_ty in vars {
        let orig_sort = match var_ty.data(db) {
            TyData::TyVar(v) => v.sort,
            TyData::ConstTy(cty) => match cty.data(db) {
                ConstTyData::TyVar(v, _) => v.sort,
                _ => return true,
            },
            _ => return true,
        };
        let folded = var_ty.fold_with(db, table);
        let rep = match folded.data(db) {
            TyData::TyVar(v) => Some((v.sort, v.key)),
            TyData::ConstTy(cty) => match cty.data(db) {
                ConstTyData::TyVar(v, _) => Some((v.sort, v.key)),
                _ => None,
            },
            _ => None,
        };
        let Some((rep_sort, rep_key)) = rep else {
            return true;
        };
        if rep_sort != orig_sort || !seen_reps.insert(rep_key) {
            return true;
        }
    }
    false
}

fn materialize_goal_assoc_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
) -> TraitInstId<'db> {
    if goal.assoc_type_bindings(db).is_empty() {
        return candidate;
    }
    let mut bindings = common::indexmap::IndexMap::new();
    for (&binding, _) in goal.assoc_type_bindings(db) {
        let Some(ty) = candidate.bound_assoc_ty(db, binding) else {
            return candidate;
        };
        bindings.insert(binding, ty);
    }
    TraitInstId::new(
        db,
        candidate.def(db),
        candidate.args(db).to_vec(),
        bindings,
        candidate.mode(db),
    )
}

fn unify_trait_inst_parts<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
) -> UnificationResult {
    table.unify(trait_inst_head(db, candidate), trait_inst_head(db, goal))?;
    for (&binding, &goal_assoc_ty) in goal.assoc_type_bindings(db) {
        let candidate_assoc_ty = candidate
            .bound_assoc_ty(db, binding)
            .ok_or(UnificationError::TypeMismatch)?;
        let c_ty = candidate_assoc_ty.fold_with(db, table);
        let g_ty = goal_assoc_ty.fold_with(db, table);
        table.unify(c_ty, g_ty)?;
    }
    Ok(())
}

fn is_shape_eval_with_normalizable_assoc<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    let (base, args) = ty.decompose_ty_app(db);
    matches!(
        base.data(db),
        TyData::TyBase(TyBase::Shape(ShapeCon::Value | ShapeCon::Carrier))
    ) && args.len() == 1
        && has_normalizable_assoc_ty(db, args[0])
}

fn has_distinct_projection_pair_in_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    lhs: TyId<'db>,
    rhs: TyId<'db>,
) -> bool {
    let lhs = lhs.fold_with(db, table);
    let rhs = rhs.fold_with(db, table);
    if lhs == rhs || !lhs.has_projection(db) || !rhs.has_projection(db) {
        return false;
    }
    if has_normalizable_assoc_ty(db, lhs)
        && has_normalizable_assoc_ty(db, rhs)
        && (is_shape_eval_with_normalizable_assoc(db, lhs)
            || is_shape_eval_with_normalizable_assoc(db, rhs))
    {
        return true;
    }
    match (lhs.data(db), rhs.data(db)) {
        (TyData::AssocTy(l), TyData::AssocTy(r)) => {
            is_normalizable_assoc(db, l) && is_normalizable_assoc(db, r)
        }
        (TyData::TyApp(l_abs, l_arg), TyData::TyApp(r_abs, r_arg)) => {
            has_distinct_projection_pair_in_ty(db, table, *l_abs, *r_abs)
                || has_distinct_projection_pair_in_ty(db, table, *l_arg, *r_arg)
        }
        _ => false,
    }
}

fn has_distinct_projection_pair<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
) -> bool {
    if candidate.def(db) != goal.def(db) || candidate.args(db).len() != goal.args(db).len() {
        return false;
    }
    for (&c_arg, &g_arg) in candidate.args(db).iter().zip(goal.args(db)) {
        if has_distinct_projection_pair_in_ty(db, table, c_arg, g_arg) {
            return true;
        }
    }
    for (&binding, &g_assoc_ty) in goal.assoc_type_bindings(db) {
        let Some(c_assoc_ty) = candidate.bound_assoc_ty(db, binding) else {
            return false;
        };
        if has_distinct_projection_pair_in_ty(db, table, c_assoc_ty, g_assoc_ty) {
            return true;
        }
    }
    false
}

/// Unifies all pairs of `(lhs, rhs)` that do not involve normalizable `AssocTy`s,
/// rejecting immediately if any non-projection part cannot unify.
fn unify_non_projection_parts<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    lhs: TyId<'db>,
    rhs: TyId<'db>,
) -> UnificationResult {
    let lhs = lhs.fold_with(db, table);
    let rhs = rhs.fold_with(db, table);
    if lhs == rhs {
        return Ok(());
    }
    if !lhs.has_projection(db) && !rhs.has_projection(db) {
        return table.unify(lhs, rhs);
    }
    if is_shape_eval_with_normalizable_assoc(db, lhs)
        || is_shape_eval_with_normalizable_assoc(db, rhs)
    {
        return Ok(());
    }
    match (lhs.data(db), rhs.data(db)) {
        (TyData::TyApp(l_abs, l_arg), TyData::TyApp(r_abs, r_arg)) => {
            unify_non_projection_parts(db, table, *l_abs, *r_abs)?;
            unify_non_projection_parts(db, table, *l_arg, *r_arg)
        }
        (TyData::TyVar(_), _) if has_normalizable_assoc_ty(db, rhs) => Ok(()),
        (_, TyData::TyVar(_)) if has_normalizable_assoc_ty(db, lhs) => Ok(()),
        _ if !has_normalizable_assoc_ty(db, lhs) && !has_normalizable_assoc_ty(db, rhs) => {
            table.unify(lhs, rhs)
        }
        _ => Ok(()),
    }
}

#[derive(Clone, Copy)]
enum MismatchingProjection<'db> {
    Single(AssocTy<'db>),
    Pair(AssocTy<'db>, AssocTy<'db>),
}

fn find_mismatching_projection_in_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    lhs: TyId<'db>,
    rhs: TyId<'db>,
) -> Result<Option<MismatchingProjection<'db>>, UnificationError> {
    let lhs = lhs.fold_with(db, table);
    let rhs = rhs.fold_with(db, table);
    if lhs == rhs {
        return Ok(None);
    }
    if !(has_normalizable_assoc_ty(db, lhs) && has_normalizable_assoc_ty(db, rhs)) {
        let snapshot = table.snapshot();
        if table.unify(lhs, rhs).is_ok() {
            table.commit(snapshot);
            return Ok(None);
        }
        table.rollback_to(snapshot);
    }

    let mismatch_from_pair = |lhs: TyId<'db>, rhs: TyId<'db>| match (
        first_outermost_normalizable_assoc_ty(db, lhs),
        first_outermost_normalizable_assoc_ty(db, rhs),
    ) {
        (Some(l), Some(r)) if l != r => Ok(Some(MismatchingProjection::Pair(l, r))),
        (Some(p), _) | (_, Some(p)) => Ok(Some(MismatchingProjection::Single(p))),
        (None, None) => Err(UnificationError::TypeMismatch),
    };

    if is_shape_eval_with_normalizable_assoc(db, lhs)
        || is_shape_eval_with_normalizable_assoc(db, rhs)
    {
        return mismatch_from_pair(lhs, rhs);
    }

    match (lhs.data(db), rhs.data(db)) {
        (TyData::TyApp(l_abs, l_arg), TyData::TyApp(r_abs, r_arg)) => {
            if let Some(found) = find_mismatching_projection_in_ty(db, table, *l_abs, *r_abs)? {
                return Ok(Some(found));
            }
            find_mismatching_projection_in_ty(db, table, *l_arg, *r_arg)
        }
        _ => mismatch_from_pair(lhs, rhs),
    }
}

/// After direct unification of `candidate` and `goal` fails, unifies any
/// non-projection parts in `table` and finds the first mismatching normalizable
/// projection(s). Returns `Err(TypeMismatch)` if a non-projection mismatch
/// already rules out `candidate`.
fn first_mismatching_projection<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
) -> Result<Option<MismatchingProjection<'db>>, UnificationError> {
    if candidate.def(db) != goal.def(db) || candidate.args(db).len() != goal.args(db).len() {
        return Err(UnificationError::TypeMismatch);
    }

    for (&c_arg, &g_arg) in candidate.args(db).iter().zip(goal.args(db)) {
        unify_non_projection_parts(db, table, c_arg, g_arg)?;
    }

    let mut binding_pairs = Vec::new();
    for (&binding, &g_assoc_ty) in goal.assoc_type_bindings(db) {
        let c_assoc_ty = candidate
            .bound_assoc_ty(db, binding)
            .ok_or(UnificationError::TypeMismatch)?;
        unify_non_projection_parts(db, table, c_assoc_ty, g_assoc_ty)?;
        binding_pairs.push((c_assoc_ty, g_assoc_ty));
    }

    for (&c_arg, &g_arg) in candidate.args(db).iter().zip(goal.args(db)) {
        if let Some(found) = find_mismatching_projection_in_ty(db, table, c_arg, g_arg)? {
            return Ok(Some(found));
        }
    }
    for (c_assoc_ty, g_assoc_ty) in binding_pairs {
        if let Some(found) = find_mismatching_projection_in_ty(db, table, c_assoc_ty, g_assoc_ty)? {
            return Ok(Some(found));
        }
    }
    Ok(None)
}

fn normalize_assoc_binding_external<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> TyId<'db> {
    let ty = ty.fold_with(db, table);
    let (normalized, norm_obs) =
        crate::analysis::ty::normalize::normalize_ty_with_observations(db, ty, scope, assumptions);
    *observations = observations.union(db, norm_obs);
    normalized
}

fn unify_trait_inst_for_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> UnificationResult {
    table.unify(trait_inst_head(db, candidate), trait_inst_head(db, goal))?;
    for (&binding, &goal_assoc_ty) in goal.assoc_type_bindings(db) {
        let candidate_assoc_ty = candidate
            .bound_assoc_ty(db, binding)
            .ok_or(UnificationError::TypeMismatch)?;
        let candidate_assoc_ty = normalize_assoc_binding_external(
            db,
            table,
            candidate_assoc_ty,
            scope,
            assumptions,
            observations,
        );
        let goal_assoc_ty = normalize_assoc_binding_external(
            db,
            table,
            goal_assoc_ty,
            scope,
            assumptions,
            observations,
        );
        table.unify(candidate_assoc_ty, goal_assoc_ty)?;
    }
    Ok(())
}

/// The position, in `solve_cx`'s extended assumption list, of the first
/// assumption that answers `goal`, in the order the solver tries them,
/// together with any evaluation observations gathered during matching.
pub(crate) fn answering_assumption_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> (
    Option<usize>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let scope = solve_cx.normalization_scope_for_trait_inst(db, goal);
    let (assumptions, mut obs) = solve_cx
        .assumptions()
        .extend_all_bounds_with_observations(db);
    let (goal, goal_obs) =
        normalize_trait_inst_preserving_validity_with_observations(db, goal, scope, assumptions);
    obs = obs.union(db, goal_obs);
    for (idx, &assumption) in assumptions.list(db).iter().enumerate() {
        if assumption.def(db) != goal.def(db) || (goal.is_mut(db) && !assumption.is_mut(db)) {
            continue;
        }
        let mut scratch = PersistentUnificationTable::new(db);
        let matched = unify_trait_inst_for_evidence(
            db,
            &mut scratch,
            assumption,
            goal,
            scope,
            assumptions,
            &mut obs,
        )
        .is_ok()
            && goal.fold_with(db, &mut scratch) == goal;
        obs = obs.union(db, scratch.take_observations());
        if matched {
            return (Some(idx), obs);
        }
        let (normalized_assumption, norm_obs) =
            normalize_trait_inst_preserving_validity_with_observations(
                db,
                assumption,
                scope,
                assumptions,
            );
        obs = obs.union(db, norm_obs);
        if normalized_assumption == assumption {
            continue;
        }
        let mut scratch = PersistentUnificationTable::new(db);
        let matched = unify_trait_inst_for_evidence(
            db,
            &mut scratch,
            normalized_assumption,
            goal,
            scope,
            assumptions,
            &mut obs,
        )
        .is_ok()
            && goal.fold_with(db, &mut scratch) == goal;
        obs = obs.union(db, scratch.take_observations());
        if matched {
            return (Some(idx), obs);
        }
    }
    (None, obs)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StopReason {
    MaximumTypeDepth,
    TargetFound,
    NormalizeDecided,
    NestedCycle,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) enum TargetSolutionStatus {
    Found,
    NotFound,
    Incomplete,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum TargetSolutionMatch<'db> {
    Equal,
    NotEqual(Option<super::super::canonical::KindRefinements<'db>>),
}

#[derive(Clone, Copy)]
enum Clause<'db> {
    Blocked(super::PendingReason),
    PendingTraitImpl(ImplTrait<'db>),
    NormalizeGoalProjection(AssocTy<'db>),
    Implementor(ImplementorId<'db>),
    Assumption(usize),
    /// The builtin implementation of the callable value, a closure or a
    /// function item, that is the goal's self type (`ty::closure`), built
    /// from the goal in its own table.
    Callable,
    /// The compiler's `Clearable` implementation for the goal's self type
    /// (`ty::clearable`), proved through its component types.
    Clearable,
    /// Structural Copy for callable values and type values.
    StructuralCopy,
    /// The compiler's `LaneCodec<T>` implementation for std's Solidity codec
    /// and a `T` without a `SolPacked` encoding (`ty::sol_codec`).
    SolCodec,
    AssocTyBound(TraitInstId<'db>),

    NormalizeInner(AssocTy<'db>),
    NormalizeAssumption(usize),
    NormalizeAssocTyBound(TraitInstId<'db>),
    NormalizeCallable,
    NormalizeImpl(ImplementorId<'db>, bool),
    NormalizeEitherSide(EitherSide),
}

#[derive(Clone)]
struct DeferredHeader<'db> {
    candidate_inst: TraitInstId<'db>,
    target_inst: TraitInstId<'db>,
    scope: ScopeId<'db>,
    resolve_impls: bool,
    visited: Vec<(TraitInstId<'db>, TraitInstId<'db>)>,
    unbound_query_vars: Vec<TyId<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
struct CandidateStateKey<'db> {
    parent: Key<'db>,
    finished: bool,
    state: Solution<'db, CandidateStatePayload<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
struct CandidateStatePayload<'db> {
    kind: CandidateStateKind<'db>,
    candidate_inst: TraitInstId<'db>,
    target_inst: TraitInstId<'db>,
    assumptions: PredicateListId<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
enum CandidateStateKind<'db> {
    TraitImpl {
        root_goal: TraitInstId<'db>,
        selected_impl: ImplementorId<'db>,
        constraints: PredicateListId<'db>,
        goal_mode: Option<BorrowKind>,
    },
    TraitImplRecheck {
        root_goal: TraitInstId<'db>,
        selected_impl: ImplementorId<'db>,
        saw_undecided: bool,
    },
    TraitAssumption {
        root_goal: TraitInstId<'db>,
    },
    TraitAssocTyBound {
        root_goal: TraitInstId<'db>,
        owner_goal: TraitInstId<'db>,
    },
    NormalizeAssumption {
        orig_trait_ref: TraitRefId<'db>,
        orig_assoc_ty: TyId<'db>,
        bound: TyId<'db>,
        bound_query_var: bool,
    },
    NormalizeAssocTyBound {
        orig_trait_ref: TraitRefId<'db>,
        orig_assoc_ty: TyId<'db>,
        bound: TyId<'db>,
        owner_goal: TraitInstId<'db>,
        bound_query_var: bool,
    },
    NormalizeImpl {
        orig_trait_ref: TraitRefId<'db>,
        mode: Option<ShapeMode>,
        selected_impl: ImplementorId<'db>,
        assoc_ty: TyId<'db>,
        constraints: PredicateListId<'db>,
        sole_impl_candidate: bool,
        bound_query_var: bool,
    },
    NormalizeImplRecheck {
        orig_trait_ref: TraitRefId<'db>,
        mode: Option<ShapeMode>,
        origin: Option<ImplTrait<'db>>,
        assoc_ty: TyId<'db>,
        force_binds_query_var: bool,
        bound_query_var: bool,
    },
}

impl<'db> TyVisitable<'db> for CandidateStateKind<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        match self {
            Self::TraitImpl {
                root_goal,
                constraints,
                ..
            } => {
                root_goal.visit_with(visitor);
                constraints.visit_with(visitor);
            }
            Self::TraitImplRecheck { root_goal, .. } | Self::TraitAssumption { root_goal } => {
                root_goal.visit_with(visitor);
            }
            Self::TraitAssocTyBound {
                root_goal,
                owner_goal,
            } => {
                root_goal.visit_with(visitor);
                owner_goal.visit_with(visitor);
            }
            Self::NormalizeAssumption {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                ..
            } => {
                orig_trait_ref.visit_with(visitor);
                orig_assoc_ty.visit_with(visitor);
                bound.visit_with(visitor);
            }
            Self::NormalizeAssocTyBound {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                owner_goal,
                ..
            } => {
                orig_trait_ref.visit_with(visitor);
                orig_assoc_ty.visit_with(visitor);
                bound.visit_with(visitor);
                owner_goal.visit_with(visitor);
            }
            Self::NormalizeImpl {
                orig_trait_ref,
                assoc_ty,
                constraints,
                ..
            } => {
                orig_trait_ref.visit_with(visitor);
                assoc_ty.visit_with(visitor);
                constraints.visit_with(visitor);
            }
            Self::NormalizeImplRecheck {
                orig_trait_ref,
                assoc_ty,
                ..
            } => {
                orig_trait_ref.visit_with(visitor);
                assoc_ty.visit_with(visitor);
            }
        }
    }
}

impl<'db> TyFoldable<'db> for CandidateStateKind<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            Self::TraitImpl {
                root_goal,
                selected_impl,
                constraints,
                goal_mode,
            } => Self::TraitImpl {
                root_goal: root_goal.fold_with(db, folder),
                selected_impl,
                constraints: constraints.fold_with(db, folder),
                goal_mode,
            },
            Self::TraitImplRecheck {
                root_goal,
                selected_impl,
                saw_undecided,
            } => Self::TraitImplRecheck {
                root_goal: root_goal.fold_with(db, folder),
                selected_impl,
                saw_undecided,
            },
            Self::TraitAssumption { root_goal } => Self::TraitAssumption {
                root_goal: root_goal.fold_with(db, folder),
            },
            Self::TraitAssocTyBound {
                root_goal,
                owner_goal,
            } => Self::TraitAssocTyBound {
                root_goal: root_goal.fold_with(db, folder),
                owner_goal: owner_goal.fold_with(db, folder),
            },
            Self::NormalizeAssumption {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                bound_query_var,
            } => Self::NormalizeAssumption {
                orig_trait_ref: orig_trait_ref.fold_with(db, folder),
                orig_assoc_ty: orig_assoc_ty.fold_with(db, folder),
                bound: bound.fold_with(db, folder),
                bound_query_var,
            },
            Self::NormalizeAssocTyBound {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                owner_goal,
                bound_query_var,
            } => Self::NormalizeAssocTyBound {
                orig_trait_ref: orig_trait_ref.fold_with(db, folder),
                orig_assoc_ty: orig_assoc_ty.fold_with(db, folder),
                bound: bound.fold_with(db, folder),
                owner_goal: owner_goal.fold_with(db, folder),
                bound_query_var,
            },
            Self::NormalizeImpl {
                orig_trait_ref,
                mode,
                selected_impl,
                assoc_ty,
                constraints,
                sole_impl_candidate,
                bound_query_var,
            } => Self::NormalizeImpl {
                orig_trait_ref: orig_trait_ref.fold_with(db, folder),
                mode,
                selected_impl,
                assoc_ty: assoc_ty.fold_with(db, folder),
                constraints: constraints.fold_with(db, folder),
                sole_impl_candidate,
                bound_query_var,
            },
            Self::NormalizeImplRecheck {
                orig_trait_ref,
                mode,
                origin,
                assoc_ty,
                force_binds_query_var,
                bound_query_var,
            } => Self::NormalizeImplRecheck {
                orig_trait_ref: orig_trait_ref.fold_with(db, folder),
                mode,
                origin,
                assoc_ty: assoc_ty.fold_with(db, folder),
                force_binds_query_var,
                bound_query_var,
            },
        }
    }
}

impl<'db> TyVisitable<'db> for CandidateStatePayload<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.kind.visit_with(visitor);
        self.candidate_inst.visit_with(visitor);
        self.target_inst.visit_with(visitor);
        self.assumptions.visit_with(visitor);
    }
}

impl<'db> TyFoldable<'db> for CandidateStatePayload<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            kind: self.kind.fold_with(db, folder),
            candidate_inst: self.candidate_inst.fold_with(db, folder),
            target_inst: self.target_inst.fold_with(db, folder),
            assumptions: self.assumptions.fold_with(db, folder),
        }
    }
}

#[derive(Clone)]
enum CandidateKind<'db> {
    TraitImpl {
        root_goal: TraitInstId<'db>,
        selected_impl: ImplementorId<'db>,
        constraints: PredicateListId<'db>,
        goal_mode: Option<BorrowKind>,
    },
    TraitImplRecheck {
        root_goal: TraitInstId<'db>,
        selected_impl: ImplementorId<'db>,
        saw_undecided: bool,
    },
    TraitAssumption {
        root_goal: TraitInstId<'db>,
    },
    TraitAssocTyBound {
        root_goal: TraitInstId<'db>,
        owner_goal: TraitInstId<'db>,
    },
    NormalizeAssumption {
        orig_trait_ref: TraitRefId<'db>,
        orig_assoc_ty: TyId<'db>,
        bound: TyId<'db>,
    },
    NormalizeAssocTyBound {
        orig_trait_ref: TraitRefId<'db>,
        orig_assoc_ty: TyId<'db>,
        bound: TyId<'db>,
        owner_goal: TraitInstId<'db>,
    },
    NormalizeImpl {
        query: NormalizeQuery<'db>,
        selected_impl: ImplementorId<'db>,
        assoc_ty: TyId<'db>,
        constraints: PredicateListId<'db>,
        sole_impl_candidate: bool,
    },
    NormalizeImplRecheck {
        orig_trait_ref: TraitRefId<'db>,
        assoc_ty: TyId<'db>,
        mode: Option<ShapeMode>,
        origin: Option<ImplTrait<'db>>,
        force_binds_query_var: bool,
    },
}

/// An impl requires every premise. A known failure rules it out even if
/// another premise is unsettled. Keep that uncertainty local to this
/// branch until the remaining premises have been checked.
#[derive(Clone)]
struct ImplPremises<'db> {
    remaining: Vec<TraitInstId<'db>>,
    pending: Option<BlockedProof>,
}

#[derive(Clone)]
enum Branch<'db> {
    TraitSubgoals {
        table: PersistentUnificationTable<'db>,
        root_goal: TraitInstId<'db>,
        premises: ImplPremises<'db>,
        // An unresolved trait path has premises but cannot supply a witness.
        selected_impl: Option<ImplementorId<'db>>,
        saw_undecided: bool,
        deferred_header: Option<DeferredHeader<'db>>,
    },
    AssocTyBoundSubgoal {
        table: PersistentUnificationTable<'db>,
        root_goal: TraitInstId<'db>,
        saw_undecided: bool,
    },
    NormalizeAssocTyBoundSubgoal {
        table: PersistentUnificationTable<'db>,
        orig_trait_ref: TraitRefId<'db>,
        orig_assoc_ty: TyId<'db>,
        bound: TyId<'db>,
        saw_undecided: bool,
    },
    NormalizingGoalProjection {
        table: PersistentUnificationTable<'db>,
        root_goal: TraitInstId<'db>,
        projection: AssocTy<'db>,
        structural_goal: TraitInstId<'db>,
        assumptions: PredicateListId<'db>,
        require_impl: bool,
        updated_goal: Option<TraitInstId<'db>>,
    },
    NormalizingCandidate {
        table: PersistentUnificationTable<'db>,
        kind: CandidateKind<'db>,
        candidate_inst: TraitInstId<'db>,
        target_inst: TraitInstId<'db>,
        projection: MismatchingProjection<'db>,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        resolve_impls: bool,
        visited: Vec<(TraitInstId<'db>, TraitInstId<'db>)>,
    },
    NormalizeEitherSide {
        table: PersistentUnificationTable<'db>,
        side: EitherSide,
    },
    NormalizingInner {
        table: PersistentUnificationTable<'db>,
        query: NormalizeQuery<'db>,
        inner: AssocTy<'db>,
        structural_trait_ref: TraitRefId<'db>,
        forwarding: bool,
    },
    NormalizeImplSubgoals {
        table: PersistentUnificationTable<'db>,
        orig_trait_ref: TraitRefId<'db>,
        assoc_ty: TyId<'db>,
        mode: Option<ShapeMode>,
        origin: Option<ImplTrait<'db>>,
        header_answer: Option<Solution<'db, NormalizeAnswer<'db>>>,
        force_binds_query_var: bool,
        premises: ImplPremises<'db>,
        assumptions: PredicateListId<'db>,
        deferred_header: Option<DeferredHeader<'db>>,
    },
}

impl<'db> Branch<'db> {
    fn trait_table(&self) -> Option<&PersistentUnificationTable<'db>> {
        match self {
            Self::TraitSubgoals { table, .. } | Self::AssocTyBoundSubgoal { table, .. } => {
                Some(table)
            }
            _ => None,
        }
    }
}

#[derive(Clone)]
enum PreparedQuery<'db> {
    Trait {
        table: PersistentUnificationTable<'db>,
        query: TraitSolverQuery<'db>,
        scope: ScopeId<'db>,
        structural_goal: TraitInstId<'db>,
    },
    NormalizesTo {
        table: PersistentUnificationTable<'db>,
        query: NormalizeQuery<'db>,
        structural_trait_ref: TraitRefId<'db>,
    },
    NormalizeEither {
        table: PersistentUnificationTable<'db>,
        left: NormalizeQuery<'db>,
        right: NormalizeQuery<'db>,
    },
}

#[derive(Clone, Copy)]
struct TargetAnswer<'db> {
    root: Key<'db>,
    inst: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch<'db>,
}

#[derive(Debug, Clone, Copy)]
struct TypeDepthBudget<'db> {
    initial_max_depth: usize,
    max_tree_size: usize,
    root_assumptions: Option<(PredicateListId<'db>, usize)>,
}

impl<'db> TypeDepthBudget<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        root: SolverGoal<'db>,
        target: Option<TargetAnswer<'db>>,
    ) -> Self {
        let root_assumptions_id = match root {
            SolverGoal::Trait(q) => Some(q.assumptions),
            SolverGoal::NormalizesTo(q) => Some(q.assumptions),
            SolverGoal::NormalizeEither(l, r) if l.assumptions == r.assumptions => {
                Some(l.assumptions)
            }
            SolverGoal::NormalizeEither(..) => None,
        };
        let (assumptions_size, assumptions_depth) = match root_assumptions_id {
            Some(assumptions) => (
                visitable_size_within(db, &assumptions, PROJECTION_WORK_LIMIT),
                maximum_ty_depth(db, &assumptions),
            ),
            None => (None, 0),
        };
        let (mut initial_max_depth, root_size) = match (root, assumptions_size) {
            (SolverGoal::Trait(q), Some(ra_size)) => {
                let goal_depth = maximum_ty_depth(db, &q.goal);
                let goal_size = visitable_size_within(
                    db,
                    &q.goal,
                    PROJECTION_WORK_LIMIT.saturating_sub(ra_size),
                )
                .map(|s| s + ra_size)
                .unwrap_or(PROJECTION_WORK_LIMIT);
                (goal_depth.max(assumptions_depth), goal_size)
            }
            (SolverGoal::NormalizesTo(q), Some(ra_size)) => {
                let ref_depth = maximum_ty_depth(db, &q.trait_ref);
                let ref_size = visitable_size_within(
                    db,
                    &q.trait_ref,
                    PROJECTION_WORK_LIMIT.saturating_sub(ra_size),
                )
                .map(|s| s + ra_size)
                .unwrap_or(PROJECTION_WORK_LIMIT);
                (ref_depth.max(assumptions_depth), ref_size)
            }
            _ => (
                maximum_ty_depth(db, &root),
                visitable_size_within(db, &root, PROJECTION_WORK_LIMIT)
                    .unwrap_or(PROJECTION_WORK_LIMIT),
            ),
        };
        let mut target_size = 0;
        if let Some(target) = target {
            let target_inst = target.inst.value();
            initial_max_depth = initial_max_depth.max(maximum_ty_depth(db, &target_inst));
            target_size = visitable_size_within(db, &target_inst, PROJECTION_WORK_LIMIT)
                .unwrap_or(PROJECTION_WORK_LIMIT);
        }
        let max_tree_size = root_size
            .max(target_size)
            .saturating_add(MAXIMUM_TYPE_SIZE_GROWTH);
        let root_assumptions = root_assumptions_id
            .zip(assumptions_size)
            .filter(|&(_, ra_size)| ra_size <= max_tree_size);
        Self {
            initial_max_depth,
            max_tree_size,
            root_assumptions,
        }
    }

    fn exceeded<V>(self, db: &'db dyn HirAnalysisDb, value: V) -> bool
    where
        V: TyVisitable<'db>,
    {
        visitable_size_within(db, &value, self.max_tree_size).is_none()
            || type_depth_growth_exceeded(self.initial_max_depth, maximum_ty_depth(db, &value))
    }

    fn exceeded_goal(self, db: &'db dyn HirAnalysisDb, goal: SolverGoal<'db>) -> bool {
        if let Some((ra, ra_size)) = self.root_assumptions {
            match goal {
                SolverGoal::Trait(q) if q.assumptions == ra => {
                    return visitable_size_within(db, &q.goal, self.max_tree_size - ra_size)
                        .is_none()
                        || type_depth_growth_exceeded(
                            self.initial_max_depth,
                            maximum_ty_depth(db, &q.goal),
                        );
                }
                SolverGoal::NormalizesTo(q) if q.assumptions == ra => {
                    return visitable_size_within(db, &q.trait_ref, self.max_tree_size - ra_size)
                        .is_none()
                        || type_depth_growth_exceeded(
                            self.initial_max_depth,
                            maximum_ty_depth(db, &q.trait_ref),
                        );
                }
                SolverGoal::NormalizeEither(l, r) if l.assumptions == ra && r.assumptions == ra => {
                    let Some(rem) = self.max_tree_size.checked_sub(ra_size.saturating_mul(2))
                    else {
                        return true;
                    };
                    let Some(s1) = visitable_size_within(db, &l.trait_ref, rem) else {
                        return true;
                    };
                    return visitable_size_within(db, &r.trait_ref, rem - s1).is_none()
                        || type_depth_growth_exceeded(
                            self.initial_max_depth,
                            maximum_ty_depth(db, &l.trait_ref)
                                .max(maximum_ty_depth(db, &r.trait_ref)),
                        );
                }
                _ => {}
            }
        }
        self.exceeded(db, goal)
    }
}

fn type_depth_growth_exceeded(initial_depth: usize, current_depth: usize) -> bool {
    current_depth.saturating_sub(initial_depth) > MAXIMUM_TYPE_GROWTH
}

fn normalize_for_comparison<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (normalized, obs) = if resolve_impls {
        crate::analysis::ty::normalize::normalize_ty_with_observations(db, ty, scope, assumptions)
    } else {
        crate::analysis::ty::normalize::normalize_from_assumptions_with_observations(
            db,
            ty,
            scope,
            assumptions,
        )
    };
    if !ty.has_invalid(db) && normalized.has_invalid(db) {
        (ty, obs)
    } else {
        (normalized, obs)
    }
}

fn dedup_normalized_answers<'db>(
    db: &'db dyn HirAnalysisDb,
    raw: &[(TyId<'db>, Option<ImplTrait<'db>>)],
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> (
    Vec<(TyId<'db>, Option<ImplTrait<'db>>)>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    if raw.len() <= 1 {
        return (raw.to_vec(), obs);
    }
    let mut dedup: FxHashMap<TyId<'db>, usize> = FxHashMap::default();
    let mut result: Vec<(TyId<'db>, Option<ImplTrait<'db>>)> = Vec::new();
    for &(ty, origin) in raw {
        let (norm, norm_obs) = normalize_for_comparison(db, ty, scope, assumptions, resolve_impls);
        obs = obs.union(db, norm_obs);
        if let Some(&idx) = dedup.get(&norm) {
            if result[idx].1.is_none() {
                result[idx].1 = origin;
            }
        } else {
            let idx = result.len();
            dedup.insert(norm, idx);
            result.push((norm, origin));
        }
    }
    (result, obs)
}

struct RootNormalizeStop<'db> {
    root: Key<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
    unstarted_non_impl_clauses: usize,
    suspended_root_non_impl: bool,
    unstarted_impl_clauses: usize,
    has_non_fixed_impl_branch: bool,
    suspended_fixed_impl_answers: IndexSet<TyId<'db>>,
    assumption_answers: IndexSet<TyId<'db>>,
    callable_answers: IndexSet<TyId<'db>>,
    impl_answers: IndexSet<TyId<'db>>,
    saw_binds_query_var: bool,
    decided: bool,
}

impl<'db> RootNormalizeStop<'db> {
    fn new(db: &'db dyn HirAnalysisDb, q: NormalizeQuery<'db>) -> Self {
        Self {
            root: Canonical::new(db, SolverGoal::NormalizesTo(q)),
            scope: q.scope,
            assumptions: q.assumptions,
            resolve_impls: q.resolve_impls,
            unstarted_non_impl_clauses: 0,
            suspended_root_non_impl: false,
            unstarted_impl_clauses: 0,
            has_non_fixed_impl_branch: false,
            suspended_fixed_impl_answers: IndexSet::default(),
            assumption_answers: IndexSet::default(),
            callable_answers: IndexSet::default(),
            impl_answers: IndexSet::default(),
            saw_binds_query_var: false,
            decided: false,
        }
    }

    fn record_answer_value(&mut self, ans: NormalizeAnswer<'db>) {
        match ans {
            NormalizeAnswer::BindsQueryVar => {
                self.saw_binds_query_var = true;
            }
            NormalizeAnswer::Resolved { ty, source } => match source {
                NormalizeSource::Assumption => {
                    self.assumption_answers.insert(ty);
                }
                NormalizeSource::Callable => {
                    self.callable_answers.insert(ty);
                }
                NormalizeSource::Impl(_) => {
                    self.impl_answers.insert(ty);
                }
            },
        }
    }

    fn record_answer(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        ans: NormalizeAnswer<'db>,
    ) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
        self.record_answer_value(ans);
        self.recompute_decided(db)
    }

    fn record_clause_outcome(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        clause: Clause<'db>,
        transition: &ContextTransition<TraitResolutionContext<'db>>,
    ) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
        if matches!(
            clause,
            Clause::NormalizeInner(_)
                | Clause::NormalizeAssumption(_)
                | Clause::NormalizeAssocTyBound(_)
                | Clause::NormalizeCallable
        ) {
            self.unstarted_non_impl_clauses = self.unstarted_non_impl_clauses.saturating_sub(1);
            if matches!(transition, Transition::Suspend { .. }) {
                self.suspended_root_non_impl = true;
            }
        } else if matches!(clause, Clause::NormalizeImpl(..)) {
            self.unstarted_impl_clauses = self.unstarted_impl_clauses.saturating_sub(1);
            match transition {
                Transition::Suspend {
                    state:
                        Branch::NormalizeImplSubgoals {
                            header_answer: Some(sol),
                            ..
                        },
                    ..
                } => {
                    if let NormalizeAnswer::Resolved { ty, .. } = sol.value {
                        self.suspended_fixed_impl_answers.insert(ty);
                    } else {
                        self.has_non_fixed_impl_branch = true;
                    }
                }
                Transition::Suspend { .. } => {
                    self.has_non_fixed_impl_branch = true;
                }
                _ => {}
            }
        }
        if let Transition::Answer(SolverAnswer::NormalizesTo(sol)) = transition {
            self.record_answer_value(sol.value);
        }
        self.recompute_decided(db)
    }

    fn recompute_decided(
        &mut self,
        db: &'db dyn HirAnalysisDb,
    ) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        if self.decided {
            return obs;
        }
        let non_impl_done = self.unstarted_non_impl_clauses == 0 && !self.suspended_root_non_impl;
        if !self.assumption_answers.is_empty() {
            if non_impl_done {
                self.decided = true;
                return obs;
            }
            if self.assumption_answers.len() >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT {
                let raw: Vec<_> = self
                    .assumption_answers
                    .iter()
                    .map(|&ty| (ty, None))
                    .collect();
                let (dedup, dedup_obs) = dedup_normalized_answers(
                    db,
                    &raw,
                    self.scope,
                    self.assumptions,
                    self.resolve_impls,
                );
                obs = obs.union(db, dedup_obs);
                if dedup.len() >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT {
                    self.decided = true;
                }
            }
            return obs;
        }
        if non_impl_done && !self.callable_answers.is_empty() {
            self.decided = true;
            return obs;
        }
        if non_impl_done {
            if self.saw_binds_query_var {
                self.decided = true;
                return obs;
            }
            if self.unstarted_impl_clauses == 0
                && !self.has_non_fixed_impl_branch
                && self.impl_answers.len() == 1
                && self
                    .suspended_fixed_impl_answers
                    .iter()
                    .all(|ty| self.impl_answers.contains(ty))
            {
                self.decided = true;
                return obs;
            }
            if self.impl_answers.len() >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT {
                let raw: Vec<_> = self.impl_answers.iter().map(|&ty| (ty, None)).collect();
                let (dedup, dedup_obs) = dedup_normalized_answers(
                    db,
                    &raw,
                    self.scope,
                    self.assumptions,
                    self.resolve_impls,
                );
                obs = obs.union(db, dedup_obs);
                if dedup.len() >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT {
                    self.decided = true;
                }
            }
        }
        obs
    }
}

struct TraitResolutionContext<'db> {
    root: SolverGoal<'db>,
    pending: Option<BlockedProof>,
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    prepared_queries: FxHashMap<Key<'db>, PreparedQuery<'db>>,
    target: Option<TargetAnswer<'db>>,
    type_depth_budget: TypeDepthBudget<'db>,
    normalize_work_remaining: usize,
    root_normalize_stop: Option<Box<RootNormalizeStop<'db>>>,
    nested_depth: usize,
    header_checks_remaining: usize,
    active_keys: FxHashSet<Key<'db>>,
    seen_candidate_states: FxHashSet<CandidateStateKey<'db>>,
    observations: std::cell::Cell<crate::analysis::semantic::access::trust::EvalObservations<'db>>,
}

impl<'db> TraitResolutionContext<'db> {
    fn record_observations(
        &self,
        observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        if !observations.is_empty() {
            self.observations
                .set(self.observations.get().union(self.db, observations));
        }
    }

    fn record_implementor_constraints(&self, impl_: ImplementorId<'db>) {
        if let ImplementorOrigin::Hir(impl_trait) = impl_.origin(self.db) {
            self.record_observations(super::constraint::candidate_bounds_observations(
                self.db,
                impl_trait.into(),
            ));
        }
    }

    fn structural_normalize_trait_inst_preserving_validity(
        &self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        resolve_impls: bool,
    ) -> TraitInstId<'db> {
        let (res, obs) = structural_normalize_trait_inst_preserving_validity_with_observations(
            db,
            inst,
            scope,
            assumptions,
            resolve_impls,
        );
        self.record_observations(obs);
        res
    }

    fn structural_normalize_trait_ref_preserving_validity(
        &self,
        db: &'db dyn HirAnalysisDb,
        trait_ref: TraitRefId<'db>,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        resolve_impls: bool,
    ) -> TraitRefId<'db> {
        let (res, obs) = structural_normalize_trait_ref_preserving_validity_with_observations(
            db,
            trait_ref,
            scope,
            assumptions,
            resolve_impls,
        );
        self.record_observations(obs);
        res
    }

    fn new(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: crate::hir_def::IngotView<'db>,
        root: SolverGoal<'db>,
        target: Option<TargetAnswer<'db>>,
    ) -> Self {
        Self {
            db,
            origin_ingot,
            root,
            pending: None,
            prepared_queries: FxHashMap::default(),
            target,
            type_depth_budget: TypeDepthBudget::new(db, root, target),
            normalize_work_remaining: PROJECTION_WORK_LIMIT,
            root_normalize_stop: None,
            nested_depth: 0,
            header_checks_remaining: MAX_HEADER_SUBGOAL_CHECKS,
            active_keys: FxHashSet::default(),
            seen_candidate_states: FxHashSet::default(),
            observations: std::cell::Cell::new(
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            ),
        }
    }

    fn new_normalize(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: crate::hir_def::IngotView<'db>,
        root: SolverGoal<'db>,
        canonical_query: Canonical<NormalizeQuery<'db>>,
    ) -> Self {
        Self {
            db,
            origin_ingot,
            root,
            pending: None,
            prepared_queries: FxHashMap::default(),
            target: None,
            type_depth_budget: TypeDepthBudget::new(db, root, None),
            normalize_work_remaining: PROJECTION_WORK_LIMIT,
            root_normalize_stop: Some(Box::new(RootNormalizeStop::new(
                db,
                canonical_query.value(),
            ))),
            nested_depth: 0,
            header_checks_remaining: MAX_HEADER_SUBGOAL_CHECKS,
            active_keys: FxHashSet::default(),
            seen_candidate_states: FxHashSet::default(),
            observations: std::cell::Cell::new(
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            ),
        }
    }

    fn drain_table_observations(&self, table: &PersistentUnificationTable<'db>) {
        self.record_observations(table.take_observations());
    }

    fn observe_unification<T>(
        &mut self,
        result: Result<T, UnificationError>,
    ) -> Result<T, UnificationError> {
        if matches!(result, Err(UnificationError::PendingDependency)) {
            BlockedProof::Alternative(super::PendingReason::Input).record(&mut self.pending);
        }
        result
    }

    /// An unavailable premise may still be refuted by another premise of
    /// the same branch. Forward only the reason, never a possible solution.
    /// At the root, keep it out of the solver's answer and uniqueness budget.
    fn blocked(&mut self, key: &Key<'db>, reason: BlockedProof) -> ContextTransition<Self> {
        if key.value() == self.root {
            reason.record(&mut self.pending);
            Transition::Reject
        } else {
            Transition::Answer(SolverAnswer::Blocked(reason))
        }
    }

    /// An open question cannot be settled by the first implementation
    /// that fills in its inputs. Check this on every subgoal, before
    /// looking up candidates. A pending trait path is only an alternative.
    fn initial_clauses(
        &self,
        goal: TraitInstId<'db>,
    ) -> Result<Vec<Clause<'db>>, super::PendingReason> {
        let db = self.db;
        let mut clauses = Vec::new();
        if self.origin_ingot.stage(db) != common::ingot::Stage::InterfaceInput {
            return Ok(clauses);
        }
        if let Some(reason) = super::super::visitor::pending_reason(db, goal) {
            return Err(reason);
        }
        let modules = crate::core::meta_pending::collect_pending_mods(db, self.origin_ingot);
        if modules.is_empty() {
            return Ok(clauses);
        }
        if modules
            .iter()
            .any(|&m| crate::core::meta_pending::owns_trait_goal(db, m, goal))
            || goal.args(db).iter().any(|ty| ty.has_var(db))
        {
            return Err(super::PendingReason::GeneratedModule);
        }
        if goal
            .args(db)
            .iter()
            .any(|ty| ty.flags(db).contains(TyFlags::HAS_NEVER))
        {
            // An output may supply a fresh type matching ! even without
            // an authored pending path. A covering impl precludes both.
            return if self.covers_open_goal(goal) {
                Ok(clauses)
            } else {
                Err(super::PendingReason::GeneratedModule)
            };
        }
        let env = crate::analysis::ty::trait_def::ingot_trait_env(db, self.origin_ingot);
        clauses.extend(
            env.pending_trait_impls
                .iter()
                .copied()
                .map(Clause::PendingTraitImpl),
        );
        Ok(clauses)
    }

    /// Match the written arguments and the impl's own bounds in the same
    /// table. Only a branch whose premises survive can delay a proof.
    fn probe_pending_impl(
        &mut self,
        key: &Key<'db>,
        mut table: PersistentUnificationTable<'db>,
        item: ImplTrait<'db>,
        goal: TraitInstId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> ContextTransition<Self> {
        let db = self.db;
        let (args, args_obs) = super::super::trait_lower::pending_trait_args_with_observations(
            db,
            item,
            goal.def(db),
            None,
        );
        self.record_observations(args_obs);
        let Some(args) = args else {
            return Transition::Reject;
        };
        if !header_args_may_unify(db, &args, goal.args(db)) {
            return Transition::Reject;
        }
        let owner = item.into();
        let params = super::super::ty_lower::collect_generic_params(db, owner).params(db);
        let fresh = table.instantiate_with_fresh_vars(params.to_vec());
        let args = Binder::bind(owner, args).instantiate(db, &fresh);
        let header_matched = args
            .into_iter()
            .zip(goal.args(db))
            .all(|(a, &b)| pending_header_may_match(db, &mut table, a, b));
        self.drain_table_observations(&table);
        if !header_matched {
            return Transition::Reject;
        }
        self.record_observations(super::constraint::candidate_bounds_observations(db, owner));
        let constraints =
            super::constraint::collect_candidate_constraints(db, owner).instantiate(db, &fresh);
        let mode = if goal.is_mut(db) {
            BorrowKind::Mut
        } else {
            BorrowKind::Ref
        };
        let remaining = constraints
            .list(db)
            .iter()
            .map(|c| c.at_mode(db, Some(mode)))
            .collect();
        let branch = Branch::TraitSubgoals {
            table,
            root_goal: goal,
            premises: ImplPremises {
                remaining,
                pending: None,
            },
            selected_impl: None,
            saw_undecided: false,
            deferred_header: None,
        };
        self.continue_trait_branch(key, branch, assumptions)
    }

    /// Is every completion of the wildcard inputs already covered? Use
    /// the declared header, before unification. An unconstrained parameter
    /// can cover one position, but (T, T) cannot cover two independent !s.
    /// Actual evidence and associated definitions still come from solving.
    fn covers_open_goal(&self, goal: TraitInstId<'db>) -> bool {
        let db = self.db;
        if goal.mode(db) == crate::hir_def::ModeMarker::MaybeMut
            || collect_flags(db, goal).intersects(
                TyFlags::HAS_VAR
                    | TyFlags::HAS_PARAM
                    | TyFlags::HAS_INVALID
                    | TyFlags::HAS_PROJECTION,
            )
        {
            return false;
        }
        let (primary, secondary) =
            TraitSolveCx::search_ingots_for_trait_inst_with_origin(db, self.origin_ingot, goal);
        let (impls, obs) = impls_for_trait_in_ingots_with_evidence(
            db,
            primary,
            secondary,
            Canonical::new(db, goal),
        );
        self.record_observations(*obs);
        impls.iter().any(|&impl_| {
            self.record_implementor_constraints(impl_);
            let header = impl_.trait_(db);
            if impl_.pending_dependency(db).is_some()
                || !impl_.constraints(db).is_empty(db)
                || (goal.is_mut(db) && !impl_.gives_mut(db))
                || header.args(db).len() != goal.args(db).len()
            {
                return false;
            }
            let mut bound = FxHashSet::default();
            for (&pattern, &arg) in header.args(db).iter().zip(goal.args(db)) {
                let mut pairs = TypePairs::new(pattern, arg);
                while let Some((part, input)) =
                    pairs.next(db, TyFlags::HAS_PARAM, std::convert::identity)
                {
                    if part == input || part.is_never(db) {
                        continue;
                    }
                    if !matches!(part.data(db), TyData::TyParam(_))
                        || !impl_.params(db).contains(&part)
                        || !bound.insert(part)
                    {
                        return false;
                    }
                }
            }
            true
        })
    }

    fn prepare_query(&mut self, key: Key<'db>) -> PreparedQuery<'db> {
        if let Some(prepared) = self.prepared_queries.get(&key) {
            return prepared.clone();
        }

        let mut table = PersistentUnificationTable::new(self.db);
        let prepared = match key.extract_identity(&mut table) {
            SolverGoal::Trait(query) => {
                let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    query.goal,
                );
                let structural_goal = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    query.goal,
                    scope,
                    query.assumptions,
                    true,
                );
                PreparedQuery::Trait {
                    table,
                    query,
                    scope,
                    structural_goal,
                }
            }
            SolverGoal::NormalizesTo(query) => {
                let structural_trait_ref = self.structural_normalize_trait_ref_preserving_validity(
                    self.db,
                    query.trait_ref,
                    query.scope,
                    query.assumptions,
                    query.resolve_impls,
                );
                PreparedQuery::NormalizesTo {
                    table,
                    query,
                    structural_trait_ref,
                }
            }
            SolverGoal::NormalizeEither(left, right) => {
                PreparedQuery::NormalizeEither { table, left, right }
            }
        };
        self.prepared_queries.insert(key, prepared.clone());
        prepared
    }

    fn goal_can_use_assumptions(&self, goal: TraitInstId<'db>) -> bool {
        goal.args(self.db).iter().copied().any(|ty| {
            ty.has_param(self.db)
                || ty.has_var(self.db)
                || matches!(
                    ty.data(self.db),
                    TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_)
                )
        })
    }

    fn direct_or_owner_assoc_ty_has_binding(
        &self,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        assoc_ty: &AssocTy<'db>,
        self_ty: TyId<'db>,
    ) -> bool {
        let norm_ty = |ty: TyId<'db>| {
            if ty.has_projection(self.db) {
                let (normalized, norm_obs) =
                    crate::analysis::ty::normalize::normalize_from_assumptions_with_observations(
                        self.db,
                        ty,
                        scope,
                        assumptions,
                    );
                self.record_observations(norm_obs);
                normalized
            } else {
                ty
            }
        };
        let args_eq = |lhs: &[TyId<'db>], rhs: &[TyId<'db>]| {
            lhs.len() == rhs.len()
                && lhs
                    .iter()
                    .zip(rhs.iter())
                    .all(|(&a, &b)| a == b || norm_ty(a) == norm_ty(b))
        };
        let binding = AssocBinding {
            name: assoc_ty.name,
            mode: assoc_ty.mode,
        };
        if assumptions.list(self.db).iter().any(|&pred| {
            pred.def(self.db) == assoc_ty.trait_.def(self.db)
                && args_eq(pred.args(self.db), assoc_ty.trait_.args(self.db))
                && pred
                    .bound_assoc_ty(self.db, binding)
                    .is_some_and(|bound_ty| bound_ty != self_ty)
        }) {
            return true;
        }
        let TyData::AssocTy(owner_assoc) = assoc_ty.trait_.self_ty(self.db).data(self.db) else {
            return false;
        };
        let owner_trait = owner_assoc.trait_.def(self.db);
        let (implied_bounds, imp_obs) = assoc_type_implied_supertrait_bounds_with_observations(
            self.db,
            owner_trait,
            owner_assoc.name,
        );
        self.record_observations(imp_obs);
        implied_bounds.list(self.db).iter().copied().any(|bound| {
            if bound.def(self.db) != assoc_ty.trait_.def(self.db)
                || bound.bound_assoc_ty(self.db, binding).is_none()
            {
                return false;
            }
            let inst = Binder::bind(owner_trait.into(), bound)
                .instantiate(self.db, owner_assoc.trait_.args(self.db));
            args_eq(inst.args(self.db), assoc_ty.trait_.args(self.db))
                && inst
                    .bound_assoc_ty(self.db, binding)
                    .is_some_and(|bound_ty| bound_ty != self_ty)
        })
    }

    fn assoc_ty_has_implied_equality_binding(
        &self,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        mut assoc_ty: &AssocTy<'db>,
        mut self_ty: TyId<'db>,
    ) -> bool {
        loop {
            if self.direct_or_owner_assoc_ty_has_binding(scope, assumptions, assoc_ty, self_ty) {
                return true;
            }
            let owner_self = assoc_ty.trait_.self_ty(self.db);
            let TyData::AssocTy(inner) = owner_self.data(self.db) else {
                return false;
            };
            assoc_ty = inner;
            self_ty = owner_self;
        }
    }

    fn unify_assoc_bound_owner_answer(
        &self,
        table: &mut PersistentUnificationTable<'db>,
        answer: SolverAnswer<'db>,
        rebase: &CanonicalSolverGoal<'db>,
    ) -> Result<(bool, PredicateListId<'db>), ()> {
        let SolverGoal::Trait(pending_query) = rebase.goal() else {
            unreachable!("assoc-bound subgoal only suspends on Trait");
        };
        let SolverAnswer::Trait(sub_answer) = answer else {
            unreachable!("Trait goal only produces Trait answer");
        };
        let (solution, is_undecided) = match sub_answer {
            TraitAnswer::Solved(sol) => {
                let sub = rebase.extract_solution(table, sol);
                if !matches!(
                    sub.implementor.origin(self.db),
                    ImplementorOrigin::Assumption
                ) {
                    return Err(());
                }
                (sub.inst, false)
            }
            TraitAnswer::UndecidedProjection(sol) => (rebase.extract_solution(table, sol), true),
        };
        let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
            self.db,
            self.origin_ingot,
            pending_query.goal,
        );
        let pending_folded = self.structural_normalize_trait_inst_preserving_validity(
            self.db,
            pending_query.goal.fold_with(self.db, table),
            scope,
            pending_query.assumptions,
            true,
        );
        let solution_folded = self.structural_normalize_trait_inst_preserving_validity(
            self.db,
            solution.fold_with(self.db, table),
            scope,
            pending_query.assumptions,
            true,
        );
        let unify_res = table.unify(pending_folded, solution_folded);
        self.drain_table_observations(table);
        unify_res.map_err(|_| ())?;
        Ok((is_undecided, pending_query.assumptions))
    }

    fn answer_trait(
        &self,
        parent: &Key<'db>,
        table: &mut PersistentUnificationTable<'db>,
        goal: TraitInstId<'db>,
        implementor: ImplementorId<'db>,
    ) -> GoalSolution<'db> {
        parent.canonicalize_solution(
            self.db,
            table,
            TraitGoalSolution {
                inst: goal,
                implementor,
            },
        )
    }

    fn finish_trait_branch(
        &self,
        parent: &Key<'db>,
        mut table: PersistentUnificationTable<'db>,
        root_goal: TraitInstId<'db>,
        selected_impl: ImplementorId<'db>,
    ) -> ContextTransition<Self> {
        let answer = self.answer_trait(parent, &mut table, root_goal, selected_impl);
        if self.target.is_some_and(|target| {
            if target.root != *parent {
                return false;
            }
            let equal = Canonical::new(self.db, answer.value.inst) == target.inst;
            match target.relation {
                TargetSolutionMatch::Equal => equal,
                TargetSolutionMatch::NotEqual(refinements) => {
                    !equal || answer.refinements != refinements
                }
            }
        }) {
            Transition::Stop(StopReason::TargetFound)
        } else {
            Transition::Answer(SolverAnswer::Trait(TraitAnswer::Solved(answer)))
        }
    }

    fn answer_trait_undecided(
        &self,
        parent: &Key<'db>,
        table: &mut PersistentUnificationTable<'db>,
        root_goal: TraitInstId<'db>,
    ) -> ContextTransition<Self> {
        let inst = root_goal.fold_with(self.db, table);
        let sol = parent.canonicalize_solution(self.db, table, inst);
        Transition::Answer(SolverAnswer::Trait(TraitAnswer::UndecidedProjection(sol)))
    }

    fn prepare_deferred_header_recheck(
        &self,
        table: &mut PersistentUnificationTable<'db>,
        deferred: &DeferredHeader<'db>,
        assumptions: PredicateListId<'db>,
    ) -> Result<Option<(TraitInstId<'db>, TraitInstId<'db>)>, StopReason> {
        let folded_candidate = deferred.candidate_inst.fold_with(self.db, table);
        let folded_target = deferred.target_inst.fold_with(self.db, table);
        if folded_candidate == deferred.candidate_inst && folded_target == deferred.target_inst {
            return Ok(None);
        }
        if self.type_depth_budget.exceeded(self.db, folded_candidate)
            || self.type_depth_budget.exceeded(self.db, folded_target)
        {
            return Err(StopReason::MaximumTypeDepth);
        }
        let folded_candidate = self.structural_normalize_trait_inst_preserving_validity(
            self.db,
            folded_candidate,
            deferred.scope,
            assumptions,
            deferred.resolve_impls,
        );
        let folded_target = self.structural_normalize_trait_inst_preserving_validity(
            self.db,
            folded_target,
            deferred.scope,
            assumptions,
            deferred.resolve_impls,
        );
        if self.type_depth_budget.exceeded(self.db, folded_candidate)
            || self.type_depth_budget.exceeded(self.db, folded_target)
        {
            return Err(StopReason::MaximumTypeDepth);
        }
        Ok(Some((folded_candidate, folded_target)))
    }

    fn continue_trait_branch(
        &mut self,
        parent: &Key<'db>,
        mut branch: Branch<'db>,
        assumptions: PredicateListId<'db>,
    ) -> ContextTransition<Self> {
        let Branch::TraitSubgoals {
            ref mut table,
            ref mut premises,
            ..
        } = branch
        else {
            unreachable!("continue_trait_branch requires TraitSubgoals");
        };

        let Some(next_goal) = premises.remaining.pop() else {
            if let Some(reason) = premises.pending {
                return self.blocked(parent, reason);
            }
            let Branch::TraitSubgoals {
                mut table,
                root_goal,
                selected_impl,
                saw_undecided,
                deferred_header,
                ..
            } = branch
            else {
                unreachable!();
            };
            let Some(selected_impl) = selected_impl else {
                return self.blocked(
                    parent,
                    BlockedProof::Alternative(super::PendingReason::PendingTraitPath),
                );
            };
            if let Some(deferred) = deferred_header {
                let (folded_candidate, folded_target) = match self.prepare_deferred_header_recheck(
                    &mut table,
                    &deferred,
                    assumptions,
                ) {
                    Ok(Some(pair)) => pair,
                    Ok(None) => {
                        return self.answer_trait_undecided(parent, &mut table, root_goal);
                    }
                    Err(reason) => return Transition::Stop(reason),
                };
                let saw_undecided = saw_undecided
                    || any_var_bound_or_aliased(self.db, &mut table, &deferred.unbound_query_vars);
                let mut visited = deferred.visited;
                visited.push((folded_candidate, folded_target));
                return self.unify_or_normalize_candidate(
                    parent,
                    table,
                    CandidateKind::TraitImplRecheck {
                        root_goal,
                        selected_impl,
                        saw_undecided,
                    },
                    folded_candidate,
                    folded_target,
                    deferred.scope,
                    assumptions,
                    deferred.resolve_impls,
                    visited,
                );
            }
            if saw_undecided {
                return self.answer_trait_undecided(parent, &mut table, root_goal);
            }
            return self.finish_trait_branch(parent, table, root_goal, selected_impl);
        };

        let next_goal = next_goal.fold_with(self.db, table);
        let assumptions = assumptions.fold_with(self.db, table);
        Transition::Suspend {
            goal: SolverGoal::Trait(TraitSolverQuery {
                goal: next_goal,
                assumptions,
                require_impl: false,
            }),
            state: branch,
        }
    }

    fn answer_normalize_resolved(
        &self,
        parent: &Key<'db>,
        table: &mut PersistentUnificationTable<'db>,
        ty: TyId<'db>,
        source: NormalizeSource<'db>,
    ) -> ContextTransition<Self> {
        let query_var_count = collect_variables(self.db, &parent.value()).len() as u32;
        let sol =
            parent.canonicalize_solution(self.db, table, NormalizeAnswer::Resolved { ty, source });
        if collect_variables(self.db, &sol.value)
            .into_iter()
            .any(|var| var.key.0 >= query_var_count)
        {
            return Transition::Reject;
        }
        Transition::Answer(SolverAnswer::NormalizesTo(sol))
    }

    fn continue_normalize_impl_branch(
        &mut self,
        parent: &Key<'db>,
        mut branch: Branch<'db>,
    ) -> ContextTransition<Self> {
        let Branch::NormalizeImplSubgoals {
            ref mut table,
            header_answer,
            ref mut premises,
            assumptions,
            ..
        } = branch
        else {
            unreachable!("continue_normalize_impl_branch requires NormalizeImplSubgoals");
        };

        if premises.pending.is_none()
            && premises.remaining.len() == 1
            && let Some(sol) = header_answer
            && self.nested_depth < MAX_HEADER_SUBGOAL_CHECK_DEPTH
            && self.header_checks_remaining > 0
        {
            let goal = premises.remaining[0].fold_with(self.db, table);
            if collect_flags(self.db, goal).contains(TyFlags::HAS_VAR)
                && !has_normalizable_assoc_ty(self.db, goal)
            {
                self.header_checks_remaining -= 1;
                let assumptions = assumptions.fold_with(self.db, table);
                let goal_query = Canonical::new(
                    self.db,
                    TraitSolverQuery {
                        goal,
                        assumptions,
                        require_impl: false,
                    },
                );
                let mut active_keys = self.active_keys.clone();
                active_keys.insert(*parent);
                let (sat, obs) = solve_with_budget(
                    self.db,
                    self.origin_ingot,
                    goal_query,
                    self.type_depth_budget,
                    self.nested_depth + 1,
                    active_keys,
                );
                self.record_observations(obs);
                match sat {
                    GoalSatisfiability::PendingDependency(reason) => {
                        return self.blocked(parent, BlockedProof::Inference(reason));
                    }
                    GoalSatisfiability::Satisfied(_) => {
                        return Transition::Answer(SolverAnswer::NormalizesTo(sol));
                    }
                    GoalSatisfiability::NeedsConfirmation {
                        solutions,
                        completion,
                    } if !matches!(
                        completion,
                        TraitSolveCompletion::Cycle | TraitSolveCompletion::MaximumTypeDepth
                    ) && !solutions.is_empty() =>
                    {
                        return Transition::Answer(SolverAnswer::NormalizesTo(sol));
                    }
                    GoalSatisfiability::NeedsConfirmation {
                        solutions,
                        completion: TraitSolveCompletion::MaximumTypeDepth,
                    } if solutions.is_empty() => {
                        return Transition::Stop(StopReason::MaximumTypeDepth);
                    }
                    GoalSatisfiability::UnSat(_) | GoalSatisfiability::ContainsInvalid => {
                        return Transition::Reject;
                    }
                    GoalSatisfiability::NeedsConfirmation { .. } => {}
                }
            }
        }

        if let Some(next_goal) = premises.remaining.pop() {
            let next_goal = next_goal.fold_with(self.db, table);
            let assumptions = assumptions.fold_with(self.db, table);
            return Transition::Suspend {
                goal: SolverGoal::Trait(TraitSolverQuery {
                    goal: next_goal,
                    assumptions,
                    require_impl: false,
                }),
                state: branch,
            };
        }

        if let Some(reason) = premises.pending {
            return self.blocked(parent, reason);
        }
        let Branch::NormalizeImplSubgoals {
            mut table,
            orig_trait_ref,
            assoc_ty,
            mode,
            origin,
            header_answer,
            force_binds_query_var,
            assumptions,
            deferred_header,
            ..
        } = branch
        else {
            unreachable!();
        };

        if let Some(deferred) = deferred_header {
            let (folded_candidate, folded_target) =
                match self.prepare_deferred_header_recheck(&mut table, &deferred, assumptions) {
                    Ok(Some(pair)) => pair,
                    Ok(None) => {
                        return Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                            refinements: None,
                            value: NormalizeAnswer::BindsQueryVar,
                        }));
                    }
                    Err(reason) => return Transition::Stop(reason),
                };
            let mut visited = deferred.visited;
            visited.push((folded_candidate, folded_target));
            return self.unify_or_normalize_candidate(
                parent,
                table,
                CandidateKind::NormalizeImplRecheck {
                    orig_trait_ref,
                    assoc_ty,
                    mode,
                    origin,
                    force_binds_query_var,
                },
                folded_candidate,
                folded_target,
                deferred.scope,
                assumptions,
                deferred.resolve_impls,
                visited,
            );
        }

        if force_binds_query_var || binds_query_var(self.db, &mut table, orig_trait_ref) {
            if let Some(sol) = header_answer {
                return Transition::Answer(SolverAnswer::NormalizesTo(sol));
            }
            return Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                refinements: None,
                value: NormalizeAnswer::BindsQueryVar,
            }));
        }

        let resolved = assoc_ty.fold_with(self.db, &mut table);
        let resolved = mode.map_or(resolved, |mode| resolved.at_shape_mode(self.db, mode));
        self.answer_normalize_resolved(parent, &mut table, resolved, NormalizeSource::Impl(origin))
    }

    #[allow(clippy::too_many_arguments)]
    fn record_candidate_state(
        &mut self,
        parent: &Key<'db>,
        table: &mut PersistentUnificationTable<'db>,
        kind: &CandidateKind<'db>,
        candidate_inst: TraitInstId<'db>,
        target_inst: TraitInstId<'db>,
        assumptions: PredicateListId<'db>,
        finished: bool,
    ) -> bool {
        let state_kind = match *kind {
            CandidateKind::TraitImpl {
                root_goal,
                selected_impl,
                constraints,
                goal_mode,
            } => CandidateStateKind::TraitImpl {
                root_goal,
                selected_impl,
                constraints,
                goal_mode,
            },
            CandidateKind::TraitImplRecheck {
                root_goal,
                selected_impl,
                saw_undecided,
            } => CandidateStateKind::TraitImplRecheck {
                root_goal,
                selected_impl,
                saw_undecided,
            },
            CandidateKind::TraitAssumption { root_goal } => {
                CandidateStateKind::TraitAssumption { root_goal }
            }
            CandidateKind::TraitAssocTyBound {
                root_goal,
                owner_goal,
            } => CandidateStateKind::TraitAssocTyBound {
                root_goal,
                owner_goal,
            },
            CandidateKind::NormalizeAssumption {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
            } => CandidateStateKind::NormalizeAssumption {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                bound_query_var: binds_query_var(self.db, table, orig_trait_ref),
            },
            CandidateKind::NormalizeAssocTyBound {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                owner_goal,
            } => CandidateStateKind::NormalizeAssocTyBound {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                owner_goal,
                bound_query_var: binds_query_var(self.db, table, orig_trait_ref),
            },
            CandidateKind::NormalizeImpl {
                query,
                selected_impl,
                assoc_ty,
                constraints,
                sole_impl_candidate,
            } => CandidateStateKind::NormalizeImpl {
                orig_trait_ref: query.trait_ref,
                mode: query.mode,
                selected_impl,
                assoc_ty,
                constraints,
                sole_impl_candidate,
                bound_query_var: binds_query_var(self.db, table, query.trait_ref),
            },
            CandidateKind::NormalizeImplRecheck {
                orig_trait_ref,
                assoc_ty,
                mode,
                origin,
                force_binds_query_var,
            } => CandidateStateKind::NormalizeImplRecheck {
                orig_trait_ref,
                mode,
                origin,
                assoc_ty,
                force_binds_query_var,
                bound_query_var: binds_query_var(self.db, table, orig_trait_ref),
            },
        };
        let payload = CandidateStatePayload {
            kind: state_kind,
            candidate_inst,
            target_inst,
            assumptions,
        };
        let state = parent.canonicalize_solution(self.db, table, payload);
        self.seen_candidate_states.insert(CandidateStateKey {
            parent: *parent,
            finished,
            state,
        })
    }

    #[allow(clippy::too_many_arguments)]
    fn unify_or_normalize_candidate(
        &mut self,
        parent: &Key<'db>,
        mut table: PersistentUnificationTable<'db>,
        kind: CandidateKind<'db>,
        candidate_inst: TraitInstId<'db>,
        target_inst: TraitInstId<'db>,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        resolve_impls: bool,
        visited: Vec<(TraitInstId<'db>, TraitInstId<'db>)>,
    ) -> ContextTransition<Self> {
        let candidate_flags = collect_flags(self.db, candidate_inst);
        let target_flags = collect_flags(self.db, target_inst);
        if (candidate_flags | target_flags).contains(TyFlags::HAS_PENDING) {
            if !candidate_inst
                .args(self.db)
                .iter()
                .zip(target_inst.args(self.db))
                .all(|(&candidate, &target)| {
                    pending_header_may_match(self.db, &mut table, candidate, target)
                })
            {
                return Transition::Reject;
            }
            // Requested bindings share the substitutions from the positional
            // arguments, just as in unify_trait_inst_parts.
            for (&binding, &target) in target_inst.assoc_type_bindings(self.db) {
                if let Some(candidate) = candidate_inst.bound_assoc_ty(self.db, binding)
                    && !pending_header_may_match(self.db, &mut table, candidate, target)
                {
                    return Transition::Reject;
                }
            }
            let reason = match super::super::visitor::pending_reason(self.db, candidate_inst) {
                Some(super::PendingReason::GeneratedModule) => super::PendingReason::AuthoredImpl,
                Some(other) => other,
                None => super::PendingReason::Input,
            };
            let reason = super::super::visitor::pending_reason(self.db, target_inst)
                .map_or(reason, |input| input.max(reason));
            return self.blocked(parent, BlockedProof::Alternative(reason));
        }
        let can_skip_projection_scan = !candidate_flags.contains(TyFlags::HAS_PROJECTION)
            && !target_flags.contains(TyFlags::HAS_PROJECTION)
            && (visited.len() == 1
                || (!candidate_flags.contains(TyFlags::HAS_VAR)
                    && !target_flags.contains(TyFlags::HAS_VAR)));
        if can_skip_projection_scan {
            let unify_res =
                unify_trait_inst_parts(self.db, &mut table, candidate_inst, target_inst);
            self.drain_table_observations(&table);
            if self.observe_unification(unify_res).is_ok() {
                if visited.len() > 1
                    && !self.record_candidate_state(
                        parent,
                        &mut table,
                        &kind,
                        candidate_inst,
                        target_inst,
                        assumptions,
                        true,
                    )
                {
                    return Transition::Reject;
                }
                return self.finish_candidate_unification(
                    parent,
                    table,
                    kind,
                    assumptions,
                    false,
                    None,
                );
            }
            return Transition::Reject;
        }

        let distinct_projection_pair =
            has_distinct_projection_pair(self.db, &mut table, candidate_inst, target_inst);
        if !distinct_projection_pair {
            let snapshot = table.snapshot();
            let unify_res =
                unify_trait_inst_parts(self.db, &mut table, candidate_inst, target_inst);
            self.drain_table_observations(&table);
            if self.observe_unification(unify_res).is_ok() {
                table.commit(snapshot);
                if visited.len() > 1
                    && !self.record_candidate_state(
                        parent,
                        &mut table,
                        &kind,
                        candidate_inst,
                        target_inst,
                        assumptions,
                        true,
                    )
                {
                    return Transition::Reject;
                }
                return self.finish_candidate_unification(
                    parent,
                    table,
                    kind,
                    assumptions,
                    false,
                    None,
                );
            }
            table.rollback_to(snapshot);
        }

        let mismatch_snapshot = table.snapshot();
        let mismatch_res =
            first_mismatching_projection(self.db, &mut table, candidate_inst, target_inst);
        self.drain_table_observations(&table);
        match self.observe_unification(mismatch_res) {
            Ok(Some(projection)) => {
                table.commit(mismatch_snapshot);
                let candidate_inst = candidate_inst.fold_with(self.db, &mut table);
                let target_inst = target_inst.fold_with(self.db, &mut table);
                let folded_assumptions = assumptions.fold_with(self.db, &mut table);
                if !self.record_candidate_state(
                    parent,
                    &mut table,
                    &kind,
                    candidate_inst,
                    target_inst,
                    folded_assumptions,
                    false,
                ) {
                    return Transition::Reject;
                }
                let make_norm_query = |proj: AssocTy<'db>| NormalizeQuery {
                    trait_ref: proj.trait_,
                    name: proj.name,
                    mode: proj.mode,
                    scope,
                    assumptions: folded_assumptions,
                    resolve_impls,
                };
                let goal = match projection {
                    MismatchingProjection::Single(proj) => {
                        SolverGoal::NormalizesTo(make_norm_query(proj))
                    }
                    MismatchingProjection::Pair(left_proj, right_proj) => {
                        SolverGoal::NormalizeEither(
                            make_norm_query(left_proj),
                            make_norm_query(right_proj),
                        )
                    }
                };
                if self.type_depth_budget.exceeded_goal(self.db, goal) {
                    return Transition::Stop(StopReason::MaximumTypeDepth);
                }
                Transition::Suspend {
                    goal,
                    state: Branch::NormalizingCandidate {
                        table,
                        kind,
                        candidate_inst,
                        target_inst,
                        projection,
                        scope,
                        assumptions,
                        resolve_impls,
                        visited,
                    },
                }
            }
            Ok(None) if distinct_projection_pair => {
                let unify_res =
                    unify_trait_inst_parts(self.db, &mut table, candidate_inst, target_inst);
                self.drain_table_observations(&table);
                if self.observe_unification(unify_res).is_ok() {
                    table.commit(mismatch_snapshot);
                    if visited.len() > 1
                        && !self.record_candidate_state(
                            parent,
                            &mut table,
                            &kind,
                            candidate_inst,
                            target_inst,
                            assumptions,
                            true,
                        )
                    {
                        return Transition::Reject;
                    }
                    self.finish_candidate_unification(parent, table, kind, assumptions, false, None)
                } else {
                    table.rollback_to(mismatch_snapshot);
                    Transition::Reject
                }
            }
            Ok(None) | Err(_) => {
                table.rollback_to(mismatch_snapshot);
                Transition::Reject
            }
        }
    }

    fn finish_candidate_unification(
        &mut self,
        parent: &Key<'db>,
        mut table: PersistentUnificationTable<'db>,
        kind: CandidateKind<'db>,
        assumptions: PredicateListId<'db>,
        saw_undecided: bool,
        deferred_header: Option<DeferredHeader<'db>>,
    ) -> ContextTransition<Self> {
        // Derivation preserves the written bounds. Check them before
        // reporting a dependency on the remaining requirements.
        let pending = match &kind {
            CandidateKind::TraitImpl { selected_impl, .. }
            | CandidateKind::NormalizeImpl { selected_impl, .. } => selected_impl
                .pending_dependency(self.db)
                .map(BlockedProof::Alternative),
            _ => None,
        };
        match kind {
            CandidateKind::TraitImpl {
                root_goal,
                selected_impl,
                constraints,
                goal_mode,
            } => {
                let mut remaining_goals: Vec<_> = constraints
                    .list(self.db)
                    .iter()
                    .map(|constraint| {
                        constraint
                            .at_mode(self.db, goal_mode)
                            .fold_with(self.db, &mut table)
                    })
                    .collect();
                let assumptions_list = assumptions.list(self.db);
                let root_inst = root_goal.fold_with(self.db, &mut table);
                remaining_goals.extend(projection_traits(self.db, root_inst).into_iter().filter(
                    |inst| {
                        !self.goal_can_use_assumptions(*inst) || !assumptions_list.contains(inst)
                    },
                ));
                remaining_goals.sort_by_key(|goal| !has_normalizable_assoc_ty(self.db, *goal));
                let branch = Branch::TraitSubgoals {
                    table,
                    root_goal,
                    premises: ImplPremises {
                        remaining: remaining_goals,
                        pending,
                    },
                    selected_impl: Some(selected_impl),
                    saw_undecided,
                    deferred_header,
                };
                self.continue_trait_branch(parent, branch, assumptions)
            }
            CandidateKind::TraitImplRecheck {
                root_goal,
                selected_impl,
                saw_undecided: prev_undecided,
            } => {
                let saw_undecided = saw_undecided || prev_undecided;
                let assumptions_list = assumptions.list(self.db);
                let root_inst = root_goal.fold_with(self.db, &mut table);
                let remaining_goals: Vec<_> = projection_traits(self.db, root_inst)
                    .into_iter()
                    .filter(|inst| {
                        !self.goal_can_use_assumptions(*inst) || !assumptions_list.contains(inst)
                    })
                    .collect();
                if remaining_goals.is_empty() {
                    if saw_undecided {
                        return self.answer_trait_undecided(parent, &mut table, root_goal);
                    }
                    return self.finish_trait_branch(parent, table, root_goal, selected_impl);
                }
                let branch = Branch::TraitSubgoals {
                    table,
                    root_goal,
                    premises: ImplPremises {
                        remaining: remaining_goals,
                        pending,
                    },
                    selected_impl: Some(selected_impl),
                    saw_undecided,
                    deferred_header: None,
                };
                self.continue_trait_branch(parent, branch, assumptions)
            }
            CandidateKind::TraitAssumption { root_goal } => {
                if saw_undecided {
                    return self.answer_trait_undecided(parent, &mut table, root_goal);
                }
                let selected_impl =
                    ImplementorId::assumption(self.db, root_goal.fold_with(self.db, &mut table));
                self.finish_trait_branch(parent, table, root_goal, selected_impl)
            }
            CandidateKind::TraitAssocTyBound {
                root_goal,
                owner_goal,
            } => {
                let next_query = TraitSolverQuery {
                    goal: owner_goal.fold_with(self.db, &mut table),
                    assumptions: assumptions.fold_with(self.db, &mut table),
                    require_impl: false,
                };
                if self
                    .type_depth_budget
                    .exceeded_goal(self.db, SolverGoal::Trait(next_query))
                {
                    return Transition::Stop(StopReason::MaximumTypeDepth);
                }
                Transition::Suspend {
                    goal: SolverGoal::Trait(next_query),
                    state: Branch::AssocTyBoundSubgoal {
                        table,
                        root_goal,
                        saw_undecided,
                    },
                }
            }
            CandidateKind::NormalizeAssumption {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
            } => {
                if saw_undecided || binds_query_var(self.db, &mut table, orig_trait_ref) {
                    return Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                        refinements: None,
                        value: NormalizeAnswer::BindsQueryVar,
                    }));
                }
                let resolved = bound.fold_with(self.db, &mut table);
                if resolved == orig_assoc_ty {
                    return Transition::Reject;
                }
                self.answer_normalize_resolved(
                    parent,
                    &mut table,
                    resolved,
                    NormalizeSource::Assumption,
                )
            }
            CandidateKind::NormalizeAssocTyBound {
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                owner_goal,
            } => {
                if saw_undecided || binds_query_var(self.db, &mut table, orig_trait_ref) {
                    return Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                        refinements: None,
                        value: NormalizeAnswer::BindsQueryVar,
                    }));
                }
                if bound.fold_with(self.db, &mut table) == orig_assoc_ty {
                    return Transition::Reject;
                }
                let next_query = TraitSolverQuery {
                    goal: owner_goal.fold_with(self.db, &mut table),
                    assumptions: assumptions.fold_with(self.db, &mut table),
                    require_impl: false,
                };
                if self
                    .type_depth_budget
                    .exceeded_goal(self.db, SolverGoal::Trait(next_query))
                {
                    return Transition::Stop(StopReason::MaximumTypeDepth);
                }
                Transition::Suspend {
                    goal: SolverGoal::Trait(next_query),
                    state: Branch::NormalizeAssocTyBoundSubgoal {
                        table,
                        orig_trait_ref,
                        orig_assoc_ty,
                        bound,
                        saw_undecided,
                    },
                }
            }
            CandidateKind::NormalizeImpl {
                query,
                selected_impl,
                assoc_ty,
                constraints,
                sole_impl_candidate,
            } => {
                let origin = match selected_impl.origin(self.db) {
                    ImplementorOrigin::Hir(impl_) => Some(impl_),
                    _ => None,
                };
                let mut header_table = table.clone();
                let header_bound_query_var =
                    binds_query_var(self.db, &mut header_table, query.trait_ref);
                let header_answer = if pending.is_none()
                    && sole_impl_candidate
                    && !saw_undecided
                    && deferred_header.is_none()
                    && !header_bound_query_var
                {
                    let resolved = assoc_ty.fold_with(self.db, &mut header_table);
                    let resolved = query
                        .mode
                        .map_or(resolved, |mode| resolved.at_shape_mode(self.db, mode));
                    let query_var_count = collect_variables(self.db, &parent.value()).len() as u32;
                    let sol = parent.canonicalize_solution(
                        self.db,
                        &mut header_table,
                        NormalizeAnswer::Resolved {
                            ty: resolved,
                            source: NormalizeSource::Impl(origin),
                        },
                    );
                    (!collect_variables(self.db, &sol.value)
                        .into_iter()
                        .any(|var| var.key.0 >= query_var_count))
                    .then_some(sol)
                } else {
                    None
                };

                let mut remaining_goals: Vec<_> = constraints
                    .list(self.db)
                    .iter()
                    .map(|constraint| constraint.fold_with(self.db, &mut table))
                    .collect();
                let assumptions_list = assumptions.list(self.db);
                let orig_args = query.trait_ref.fold_with(self.db, &mut table);
                remaining_goals.extend(
                    projection_traits(self.db, orig_args.args(self.db).as_slice())
                        .into_iter()
                        .filter(|inst| {
                            !self.goal_can_use_assumptions(*inst)
                                || !assumptions_list.contains(inst)
                        }),
                );
                remaining_goals.sort_by_key(|goal| !has_normalizable_assoc_ty(self.db, *goal));
                let branch = Branch::NormalizeImplSubgoals {
                    table,
                    orig_trait_ref: query.trait_ref,
                    assoc_ty,
                    mode: query.mode,
                    origin,
                    header_answer,
                    force_binds_query_var: saw_undecided,
                    premises: ImplPremises {
                        remaining: remaining_goals,
                        pending,
                    },
                    assumptions,
                    deferred_header,
                };
                self.continue_normalize_impl_branch(parent, branch)
            }
            CandidateKind::NormalizeImplRecheck {
                orig_trait_ref,
                assoc_ty,
                mode,
                origin,
                force_binds_query_var,
            } => {
                if saw_undecided
                    || force_binds_query_var
                    || binds_query_var(self.db, &mut table, orig_trait_ref)
                {
                    return Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                        refinements: None,
                        value: NormalizeAnswer::BindsQueryVar,
                    }));
                }
                let resolved = assoc_ty.fold_with(self.db, &mut table);
                let resolved = mode.map_or(resolved, |mode| resolved.at_shape_mode(self.db, mode));
                self.answer_normalize_resolved(
                    parent,
                    &mut table,
                    resolved,
                    NormalizeSource::Impl(origin),
                )
            }
        }
    }
}

impl<'db> ResolutionContext for TraitResolutionContext<'db> {
    type Goal = SolverGoal<'db>;
    type Key = Key<'db>;
    type Clause = Clause<'db>;
    type Answer = SolverAnswer<'db>;
    type AnswerKey = SolverAnswer<'db>;
    type Output = SolverAnswer<'db>;
    type State = Branch<'db>;
    type Rebase = CanonicalSolverGoal<'db>;
    type Error = Infallible;
    type StopReason = StopReason;

    fn canonicalize(
        &mut self,
        goal: Self::Goal,
    ) -> Result<CanonicalizeOutcome<Self::Key, Self::Rebase, Self::StopReason>, Self::Error> {
        let exceeds_type_depth = self.type_depth_budget.exceeded_goal(self.db, goal);
        let exceeds_normalize_work = !exceeds_type_depth
            && match goal {
                SolverGoal::NormalizesTo(q) => {
                    match visitable_size_within(
                        self.db,
                        &q.trait_ref,
                        self.normalize_work_remaining,
                    ) {
                        Some(size) => {
                            self.normalize_work_remaining -= size;
                            false
                        }
                        None => true,
                    }
                }
                SolverGoal::NormalizeEither(q1, q2) => {
                    match visitable_size_within(
                        self.db,
                        &q1.trait_ref,
                        self.normalize_work_remaining,
                    )
                    .and_then(|s1| {
                        visitable_size_within(
                            self.db,
                            &q2.trait_ref,
                            self.normalize_work_remaining - s1,
                        )
                        .map(|s2| s1 + s2)
                    }) {
                        Some(size) => {
                            self.normalize_work_remaining -= size;
                            false
                        }
                        None => true,
                    }
                }
                SolverGoal::Trait(_) => false,
            };
        let query = CanonicalSolverGoal::from_goal(self.db, goal);
        let canonical = TabledCanonical::new(query.canonical(), query);
        if exceeds_type_depth || exceeds_normalize_work {
            Ok(CanonicalizeOutcome::Stop {
                canonical,
                reason: StopReason::MaximumTypeDepth,
            })
        } else if self.active_keys.contains(&canonical.key) {
            Ok(CanonicalizeOutcome::Stop {
                canonical,
                reason: StopReason::NestedCycle,
            })
        } else {
            Ok(CanonicalizeOutcome::Continue(canonical))
        }
    }

    fn clauses(
        &mut self,
        key: &Self::Key,
    ) -> Result<CallbackOutcome<Vec<Self::Clause>, Self::StopReason>, Self::Error> {
        match self.prepare_query(*key) {
            PreparedQuery::Trait {
                query,
                scope,
                structural_goal,
                ..
            } => {
                let mut clauses = match self.initial_clauses(structural_goal) {
                    Ok(clauses) => clauses,
                    Err(reason) => {
                        return Ok(CallbackOutcome::Continue(vec![Clause::Blocked(reason)]));
                    }
                };
                let head_self =
                    head_normalizable_assoc_ty(self.db, structural_goal.self_ty(self.db));
                if let Some(assoc) = head_self {
                    clauses.push(Clause::NormalizeGoalProjection(assoc));
                }
                if (CallableTrait::of(self.db, structural_goal.def(self.db)).is_some()
                    || sol_codec_elem(self.db, structural_goal).is_some())
                    && let Some(&arg1) = structural_goal.args(self.db).get(1)
                    && let Some(assoc) = head_normalizable_assoc_ty(self.db, arg1)
                    && Some(assoc) != head_self
                {
                    clauses.push(Clause::NormalizeGoalProjection(assoc));
                }

                let (primary, secondary) = TraitSolveCx::search_ingots_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    structural_goal,
                );
                let (implementors, obs) = impls_for_trait_in_ingots_with_evidence(
                    self.db,
                    primary,
                    secondary,
                    Canonical::new(self.db, structural_goal),
                );
                self.record_observations(*obs);
                let goal_is_mut = structural_goal.is_mut(self.db);
                clauses.extend(
                    implementors
                        .iter()
                        .copied()
                        .filter(|&impl_| {
                            impl_header_may_match(self.db, impl_, structural_goal)
                                && (!goal_is_mut || impl_.gives_mut(self.db))
                        })
                        .map(Clause::Implementor),
                );
                if callable_implementor(self.db, structural_goal).is_some() {
                    clauses.push(Clause::Callable);
                }
                if clearable_implementor(self.db, structural_goal).is_some() {
                    clauses.push(Clause::Clearable);
                }
                if structural_copy_implementor(self.db, structural_goal).is_some() {
                    clauses.push(Clause::StructuralCopy);
                }
                if sol_codec_implementor(self.db, structural_goal, scope, query.assumptions)
                    .is_some()
                {
                    clauses.push(Clause::SolCodec);
                }
                if !query.require_impl && self.goal_can_use_assumptions(structural_goal) {
                    let goal_def = structural_goal.def(self.db);
                    clauses.extend(
                        query
                            .assumptions
                            .list(self.db)
                            .iter()
                            .enumerate()
                            .filter(|&(_, &assumption)| {
                                assumption.def(self.db) == goal_def
                                    && (!goal_is_mut || assumption.is_mut(self.db))
                            })
                            .map(|(idx, _)| Clause::Assumption(idx)),
                    );
                    if let TyData::AssocTy(assoc_ty) =
                        structural_goal.self_ty(self.db).data(self.db)
                        && !self.assoc_ty_has_implied_equality_binding(
                            scope,
                            query.assumptions,
                            assoc_ty,
                            structural_goal.self_ty(self.db),
                        )
                    {
                        let owner_trait = assoc_ty.trait_.def(self.db);
                        let (implied_bounds, imp_obs) =
                            assoc_type_implied_supertrait_bounds_with_observations(
                                self.db,
                                owner_trait,
                                assoc_ty.name,
                            );
                        self.record_observations(imp_obs);
                        for &bound in implied_bounds.list(self.db) {
                            if bound.def(self.db) == goal_def
                                && (!goal_is_mut || bound.is_mut(self.db))
                            {
                                let candidate = Binder::bind(owner_trait.into(), bound)
                                    .instantiate(self.db, assoc_ty.trait_.args(self.db));
                                clauses.push(Clause::AssocTyBound(candidate));
                            }
                        }
                    }
                }
                Ok(CallbackOutcome::Continue(clauses))
            }
            PreparedQuery::NormalizesTo {
                query,
                structural_trait_ref,
                ..
            } => {
                let mut clauses =
                    match self.initial_clauses(structural_trait_ref.as_predicate(self.db)) {
                        Ok(clauses) => clauses,
                        Err(reason) => {
                            return Ok(CallbackOutcome::Continue(vec![Clause::Blocked(reason)]));
                        }
                    };
                let orig_assoc = AssocTy {
                    trait_: query.trait_ref,
                    name: query.name,
                    mode: query.mode,
                };
                if query.mode.is_none() && orig_assoc.is_shape(self.db) {
                    return Ok(CallbackOutcome::Continue(Vec::new()));
                }

                let head_self =
                    head_normalizable_assoc_ty(self.db, structural_trait_ref.self_ty(self.db));
                if let Some(inner) = head_self {
                    clauses.push(Clause::NormalizeInner(inner));
                }
                let mut head_arg1 = None;
                if CallableTrait::of(self.db, structural_trait_ref.def(self.db)).is_some()
                    && let Some(&arg1) = structural_trait_ref.args(self.db).get(1)
                    && let Some(inner) = head_normalizable_assoc_ty(self.db, arg1)
                    && Some(inner) != head_self
                {
                    head_arg1 = Some(inner);
                    clauses.push(Clause::NormalizeInner(inner));
                }

                let binding = AssocBinding {
                    name: query.name,
                    mode: query.mode,
                };
                for (idx, &pred) in query.assumptions.list(self.db).iter().enumerate() {
                    if pred.def(self.db) == structural_trait_ref.def(self.db)
                        && pred.bound_assoc_ty(self.db, binding).is_some()
                    {
                        clauses.push(Clause::NormalizeAssumption(idx));
                    }
                }
                if let TyData::AssocTy(assoc_ty) =
                    structural_trait_ref.self_ty(self.db).data(self.db)
                    && !self.assoc_ty_has_implied_equality_binding(
                        query.scope,
                        query.assumptions,
                        assoc_ty,
                        structural_trait_ref.self_ty(self.db),
                    )
                {
                    let owner_trait = assoc_ty.trait_.def(self.db);
                    let (implied_bounds, imp_obs) =
                        assoc_type_implied_supertrait_bounds_with_observations(
                            self.db,
                            owner_trait,
                            assoc_ty.name,
                        );
                    self.record_observations(imp_obs);
                    for &bound in implied_bounds.list(self.db) {
                        if bound.def(self.db) == structural_trait_ref.def(self.db)
                            && bound.bound_assoc_ty(self.db, binding).is_some()
                        {
                            let candidate = Binder::bind(owner_trait.into(), bound)
                                .instantiate(self.db, assoc_ty.trait_.args(self.db));
                            clauses.push(Clause::NormalizeAssocTyBound(candidate));
                        }
                    }
                }

                if query.resolve_impls {
                    if let Some(&shape) = structural_trait_ref.args(self.db).get(1) {
                        if callable_out_ty(
                            self.db,
                            structural_trait_ref.self_ty(self.db),
                            structural_trait_ref.def(self.db),
                            shape,
                            query.name,
                        )
                        .is_some()
                        {
                            clauses.push(Clause::NormalizeCallable);
                        } else if CallableTrait::of(self.db, structural_trait_ref.def(self.db))
                            .is_some()
                            && CallableValue::of(self.db, structural_trait_ref.self_ty(self.db))
                                .is_some()
                            && query.name == out_ident(self.db)
                            && let Some(inner) =
                                first_outermost_normalizable_assoc_ty(self.db, shape)
                            && Some(inner) != head_self
                            && Some(inner) != head_arg1
                        {
                            clauses.push(Clause::NormalizeInner(inner));
                        }
                    }

                    let has_non_impl_clauses = !clauses.is_empty();
                    let trait_inst = structural_trait_ref.as_predicate(self.db);
                    let (primary, secondary) =
                        TraitSolveCx::search_ingots_for_trait_inst_with_origin(
                            self.db,
                            self.origin_ingot,
                            trait_inst,
                        );
                    let (implementors, obs) = impls_for_trait_in_ingots_with_evidence(
                        self.db,
                        primary,
                        secondary,
                        Canonical::new(self.db, trait_inst),
                    );
                    self.record_observations(*obs);
                    let matching_impls: Vec<_> = implementors
                        .iter()
                        .copied()
                        .filter(|&impl_| impl_header_may_match(self.db, impl_, trait_inst))
                        .collect();
                    let sole_impl_candidate = matching_impls.len() == 1 && !has_non_impl_clauses;
                    clauses.extend(
                        matching_impls
                            .into_iter()
                            .map(|impl_| Clause::NormalizeImpl(impl_, sole_impl_candidate)),
                    );
                }

                if let Some(stop) = &mut self.root_normalize_stop
                    && *key == stop.root
                {
                    stop.unstarted_non_impl_clauses = clauses
                        .iter()
                        .filter(|clause| {
                            matches!(
                                clause,
                                Clause::NormalizeInner(_)
                                    | Clause::NormalizeAssumption(_)
                                    | Clause::NormalizeAssocTyBound(_)
                                    | Clause::NormalizeCallable
                            )
                        })
                        .count();
                    stop.unstarted_impl_clauses = clauses
                        .iter()
                        .filter(|clause| matches!(clause, Clause::NormalizeImpl(..)))
                        .count();
                }

                Ok(CallbackOutcome::Continue(clauses))
            }
            PreparedQuery::NormalizeEither { .. } => Ok(CallbackOutcome::Continue(vec![
                Clause::NormalizeEitherSide(EitherSide::Left),
                Clause::NormalizeEitherSide(EitherSide::Right),
            ])),
        }
    }

    fn check_stop(&mut self) -> Option<Self::StopReason> {
        self.root_normalize_stop
            .as_ref()
            .is_some_and(|stop| stop.decided)
            .then_some(StopReason::NormalizeDecided)
    }

    fn apply_clause(
        &mut self,
        key: &Self::Key,
        clause: Self::Clause,
    ) -> Result<ContextTransition<Self>, Self::Error> {
        match self.prepare_query(*key) {
            PreparedQuery::Trait {
                mut table,
                query,
                scope,
                structural_goal,
            } => {
                let goal_mode = Some(if structural_goal.is_mut(self.db) {
                    BorrowKind::Mut
                } else {
                    BorrowKind::Ref
                });
                match clause {
                    Clause::Blocked(reason) => {
                        Ok(self.blocked(key, BlockedProof::Alternative(reason)))
                    }
                    Clause::PendingTraitImpl(item) => Ok(self.probe_pending_impl(
                        key,
                        table,
                        item,
                        structural_goal,
                        query.assumptions,
                    )),
                    Clause::NormalizeGoalProjection(assoc) => {
                        let norm_query = NormalizeQuery {
                            trait_ref: assoc.trait_,
                            name: assoc.name,
                            mode: assoc.mode,
                            scope,
                            assumptions: query.assumptions,
                            resolve_impls: true,
                        };
                        if self
                            .type_depth_budget
                            .exceeded_goal(self.db, SolverGoal::NormalizesTo(norm_query))
                        {
                            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                        }
                        Ok(Transition::Suspend {
                            goal: SolverGoal::NormalizesTo(norm_query),
                            state: Branch::NormalizingGoalProjection {
                                table,
                                root_goal: query.goal,
                                projection: assoc,
                                structural_goal,
                                assumptions: query.assumptions,
                                require_impl: query.require_impl,
                                updated_goal: None,
                            },
                        })
                    }
                    Clause::Implementor(selected_impl) => {
                        let mut candidate = selected_impl;
                        for binding in structural_goal.assoc_type_bindings(self.db).keys() {
                            let (completed, assoc_obs) =
                                complete_candidate_impl_assoc_ty_with_observations(
                                    self.db,
                                    candidate,
                                    binding.name,
                                );
                            self.record_observations(assoc_obs);
                            let Some(completed) = completed else {
                                return Ok(Transition::Reject);
                            };
                            candidate = completed;
                        }
                        let candidate = table.instantiate_with_fresh_vars(candidate);
                        let candidate_inst = materialize_goal_assoc_bindings(
                            self.db,
                            candidate.trait_inst(self.db),
                            structural_goal,
                        );
                        let candidate_inst = self
                            .structural_normalize_trait_inst_preserving_validity(
                                self.db,
                                candidate_inst,
                                scope,
                                query.assumptions,
                                true,
                            );
                        self.record_implementor_constraints(selected_impl);
                        let constraints = candidate.constraints(self.db);
                        Ok(self.unify_or_normalize_candidate(
                            key,
                            table,
                            CandidateKind::TraitImpl {
                                root_goal: query.goal,
                                selected_impl,
                                constraints,
                                goal_mode,
                            },
                            candidate_inst,
                            structural_goal,
                            scope,
                            query.assumptions,
                            true,
                            vec![(candidate_inst, structural_goal)],
                        ))
                    }
                    Clause::Assumption(index) => {
                        let Some(&assumption) = query.assumptions.list(self.db).get(index) else {
                            return Ok(Transition::Reject);
                        };
                        let assumption =
                            materialize_goal_assoc_bindings(self.db, assumption, structural_goal);
                        let assumption = self.structural_normalize_trait_inst_preserving_validity(
                            self.db,
                            assumption,
                            scope,
                            query.assumptions,
                            true,
                        );
                        Ok(self.unify_or_normalize_candidate(
                            key,
                            table,
                            CandidateKind::TraitAssumption {
                                root_goal: query.goal,
                            },
                            assumption,
                            structural_goal,
                            scope,
                            query.assumptions,
                            true,
                            vec![(assumption, structural_goal)],
                        ))
                    }
                    Clause::AssocTyBound(candidate) => {
                        let TyData::AssocTy(assoc_ty) =
                            structural_goal.self_ty(self.db).data(self.db)
                        else {
                            return Ok(Transition::Reject);
                        };
                        let owner_goal = assoc_ty.trait_.as_predicate(self.db);
                        let candidate =
                            materialize_goal_assoc_bindings(self.db, candidate, structural_goal);
                        let candidate = self.structural_normalize_trait_inst_preserving_validity(
                            self.db,
                            candidate,
                            scope,
                            query.assumptions,
                            true,
                        );
                        Ok(self.unify_or_normalize_candidate(
                            key,
                            table,
                            CandidateKind::TraitAssocTyBound {
                                root_goal: query.goal,
                                owner_goal,
                            },
                            candidate,
                            structural_goal,
                            scope,
                            query.assumptions,
                            true,
                            vec![(candidate, structural_goal)],
                        ))
                    }
                    Clause::Clearable | Clause::StructuralCopy => {
                        let implementor = if matches!(clause, Clause::Clearable) {
                            clearable_implementor(self.db, structural_goal)
                        } else {
                            structural_copy_implementor(self.db, structural_goal)
                        };
                        let Some((selected_impl, remaining_goals)) = implementor else {
                            return Ok(Transition::Reject);
                        };
                        let branch = Branch::TraitSubgoals {
                            table,
                            root_goal: query.goal,
                            premises: ImplPremises {
                                remaining: remaining_goals,
                                pending: None,
                            },
                            selected_impl: Some(selected_impl),
                            saw_undecided: false,
                            deferred_header: None,
                        };
                        Ok(self.continue_trait_branch(key, branch, query.assumptions))
                    }
                    Clause::SolCodec => {
                        let Some(implementor) = sol_codec_implementor(
                            self.db,
                            structural_goal,
                            scope,
                            query.assumptions,
                        ) else {
                            return Ok(Transition::Reject);
                        };
                        Ok(self.finish_trait_branch(key, table, query.goal, implementor))
                    }
                    Clause::Callable => {
                        let Some(implementor) = callable_implementor(self.db, structural_goal)
                        else {
                            return Ok(Transition::Reject);
                        };
                        let candidate_inst = implementor.trait_inst(self.db);
                        Ok(self.unify_or_normalize_candidate(
                            key,
                            table,
                            CandidateKind::TraitImpl {
                                root_goal: query.goal,
                                selected_impl: implementor,
                                constraints: PredicateListId::empty_list(self.db),
                                goal_mode,
                            },
                            candidate_inst,
                            structural_goal,
                            scope,
                            query.assumptions,
                            true,
                            vec![(candidate_inst, structural_goal)],
                        ))
                    }
                    Clause::NormalizeInner(_)
                    | Clause::NormalizeAssumption(_)
                    | Clause::NormalizeAssocTyBound(_)
                    | Clause::NormalizeCallable
                    | Clause::NormalizeImpl(..)
                    | Clause::NormalizeEitherSide(_) => unreachable!(),
                }
            }
            PreparedQuery::NormalizesTo {
                mut table,
                query,
                structural_trait_ref,
            } => {
                let orig_assoc_ty = assoc_ty_id(
                    self.db,
                    AssocTy {
                        trait_: query.trait_ref,
                        name: query.name,
                        mode: query.mode,
                    },
                );
                let transition = match clause {
                    Clause::Blocked(reason) => self.blocked(key, BlockedProof::Alternative(reason)),
                    Clause::PendingTraitImpl(item) => self.probe_pending_impl(
                        key,
                        table,
                        item,
                        structural_trait_ref.as_predicate(self.db),
                        query.assumptions,
                    ),
                    Clause::NormalizeInner(inner) => {
                        let norm_query = NormalizeQuery {
                            trait_ref: inner.trait_,
                            name: inner.name,
                            mode: inner.mode,
                            scope: query.scope,
                            assumptions: query.assumptions,
                            resolve_impls: query.resolve_impls,
                        };
                        if self
                            .type_depth_budget
                            .exceeded_goal(self.db, SolverGoal::NormalizesTo(norm_query))
                        {
                            Transition::Stop(StopReason::MaximumTypeDepth)
                        } else {
                            Transition::Suspend {
                                goal: SolverGoal::NormalizesTo(norm_query),
                                state: Branch::NormalizingInner {
                                    table,
                                    query,
                                    inner,
                                    structural_trait_ref,
                                    forwarding: false,
                                },
                            }
                        }
                    }
                    Clause::NormalizeAssumption(index) => {
                        if let Some(&assumption) = query.assumptions.list(self.db).get(index)
                            && let Some(bound) = assumption.bound_assoc_ty(
                                self.db,
                                AssocBinding {
                                    name: query.name,
                                    mode: query.mode,
                                },
                            )
                        {
                            let assumption_inst = self
                                .structural_normalize_trait_inst_preserving_validity(
                                    self.db,
                                    assumption.trait_ref(self.db).as_predicate(self.db),
                                    query.scope,
                                    query.assumptions,
                                    query.resolve_impls,
                                );
                            let target_inst = structural_trait_ref.as_predicate(self.db);
                            self.unify_or_normalize_candidate(
                                key,
                                table,
                                CandidateKind::NormalizeAssumption {
                                    orig_trait_ref: query.trait_ref,
                                    orig_assoc_ty,
                                    bound,
                                },
                                assumption_inst,
                                target_inst,
                                query.scope,
                                query.assumptions,
                                query.resolve_impls,
                                vec![(assumption_inst, target_inst)],
                            )
                        } else {
                            Transition::Reject
                        }
                    }
                    Clause::NormalizeAssocTyBound(candidate) => {
                        if let TyData::AssocTy(assoc_ty) =
                            structural_trait_ref.self_ty(self.db).data(self.db)
                            && let Some(bound) = candidate.bound_assoc_ty(
                                self.db,
                                AssocBinding {
                                    name: query.name,
                                    mode: query.mode,
                                },
                            )
                        {
                            let candidate_inst = self
                                .structural_normalize_trait_inst_preserving_validity(
                                    self.db,
                                    candidate.trait_ref(self.db).as_predicate(self.db),
                                    query.scope,
                                    query.assumptions,
                                    query.resolve_impls,
                                );
                            let target_inst = structural_trait_ref.as_predicate(self.db);
                            let owner_goal = assoc_ty.trait_.as_predicate(self.db);
                            self.unify_or_normalize_candidate(
                                key,
                                table,
                                CandidateKind::NormalizeAssocTyBound {
                                    orig_trait_ref: query.trait_ref,
                                    orig_assoc_ty,
                                    bound,
                                    owner_goal,
                                },
                                candidate_inst,
                                target_inst,
                                query.scope,
                                query.assumptions,
                                query.resolve_impls,
                                vec![(candidate_inst, target_inst)],
                            )
                        } else {
                            Transition::Reject
                        }
                    }
                    Clause::NormalizeCallable => {
                        if let Some(&shape) = structural_trait_ref.args(self.db).get(1)
                            && let Some(out) = callable_out_ty(
                                self.db,
                                structural_trait_ref.self_ty(self.db),
                                structural_trait_ref.def(self.db),
                                shape,
                                query.name,
                            )
                        {
                            let out = query.mode.map_or(out, |m| out.at_shape_mode(self.db, m));
                            self.answer_normalize_resolved(
                                key,
                                &mut table,
                                out,
                                NormalizeSource::Callable,
                            )
                        } else {
                            Transition::Reject
                        }
                    }
                    Clause::NormalizeImpl(selected_impl, sole_impl_candidate) => {
                        let (completed, assoc_obs) = complete_impl_assoc_ty_with_observations(
                            self.db,
                            selected_impl,
                            query.name,
                        );
                        self.record_observations(assoc_obs);
                        if let Some(candidate) = completed {
                            let candidate = table.instantiate_with_fresh_vars(candidate);
                            if let Some(assoc_ty) = candidate.assoc_ty(self.db, query.name) {
                                let candidate_inst = self
                                    .structural_normalize_trait_inst_preserving_validity(
                                        self.db,
                                        candidate.trait_(self.db),
                                        query.scope,
                                        query.assumptions,
                                        query.resolve_impls,
                                    );
                                self.record_implementor_constraints(selected_impl);
                                let constraints = candidate.constraints(self.db);
                                let target_inst = structural_trait_ref.as_predicate(self.db);
                                self.unify_or_normalize_candidate(
                                    key,
                                    table,
                                    CandidateKind::NormalizeImpl {
                                        query,
                                        selected_impl,
                                        assoc_ty,
                                        constraints,
                                        sole_impl_candidate,
                                    },
                                    candidate_inst,
                                    target_inst,
                                    query.scope,
                                    query.assumptions,
                                    query.resolve_impls,
                                    vec![(candidate_inst, target_inst)],
                                )
                            } else {
                                Transition::Reject
                            }
                        } else {
                            Transition::Reject
                        }
                    }
                    Clause::NormalizeGoalProjection(_)
                    | Clause::Implementor(_)
                    | Clause::Assumption(_)
                    | Clause::AssocTyBound(_)
                    | Clause::Callable
                    | Clause::Clearable
                    | Clause::StructuralCopy
                    | Clause::SolCodec
                    | Clause::NormalizeEitherSide(_) => unreachable!(),
                };
                let stop_obs = if let Some(stop) = &mut self.root_normalize_stop
                    && *key == stop.root
                {
                    stop.record_clause_outcome(self.db, clause, &transition)
                } else {
                    crate::analysis::semantic::access::trust::EvalObservations::EMPTY
                };
                self.record_observations(stop_obs);
                Ok(transition)
            }
            PreparedQuery::NormalizeEither { table, left, right } => match clause {
                Clause::NormalizeEitherSide(side) => {
                    let selected_query = match side {
                        EitherSide::Left => left,
                        EitherSide::Right => right,
                    };
                    if self
                        .type_depth_budget
                        .exceeded_goal(self.db, SolverGoal::NormalizesTo(selected_query))
                    {
                        return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                    }
                    Ok(Transition::Suspend {
                        goal: SolverGoal::NormalizesTo(selected_query),
                        state: Branch::NormalizeEitherSide { table, side },
                    })
                }
                _ => unreachable!(),
            },
        }
    }

    fn resume(
        &mut self,
        parent: &Self::Key,
        mut branch: Self::State,
        answer: Self::Answer,
        rebase: Self::Rebase,
    ) -> Result<ContextTransition<Self>, Self::Error> {
        if let SolverAnswer::Blocked(reason) = answer {
            let reason = reason.through(self.db, rebase.goal());
            return Ok(match &mut branch {
                Branch::TraitSubgoals { premises, .. } => {
                    let SolverGoal::Trait(query) = rebase.goal() else {
                        unreachable!("TraitSubgoals only suspends on Trait");
                    };
                    reason.record(&mut premises.pending);
                    self.continue_trait_branch(parent, branch, query.assumptions)
                }
                Branch::NormalizeImplSubgoals { premises, .. } => {
                    reason.record(&mut premises.pending);
                    self.continue_normalize_impl_branch(parent, branch)
                }
                _ => self.blocked(parent, reason),
            });
        }
        let transition = match branch {
            Branch::TraitSubgoals {
                mut table,
                root_goal,
                premises,
                selected_impl,
                saw_undecided,
                deferred_header,
            } => {
                let SolverGoal::Trait(pending_query) = rebase.goal() else {
                    unreachable!("TraitSubgoals only suspends on Trait");
                };
                let SolverAnswer::Trait(sub_answer) = answer else {
                    unreachable!("Trait goal only produces Trait answer");
                };
                let (solution, is_undecided) = match sub_answer {
                    TraitAnswer::Solved(sol) => {
                        (rebase.extract_solution(&mut table, sol).inst, false)
                    }
                    TraitAnswer::UndecidedProjection(sol) => {
                        (rebase.extract_solution(&mut table, sol), true)
                    }
                };
                let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    pending_query.goal,
                );
                let pending_folded = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    pending_query.goal.fold_with(self.db, &mut table),
                    scope,
                    pending_query.assumptions,
                    true,
                );
                let solution_folded = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    solution.fold_with(self.db, &mut table),
                    scope,
                    pending_query.assumptions,
                    true,
                );
                let unify_res = table.unify(pending_folded, solution_folded);
                self.drain_table_observations(&table);
                if self.observe_unification(unify_res).is_err() {
                    return Ok(Transition::Reject);
                }
                let resumed_root = root_goal.fold_with(self.db, &mut table);
                let resumed_assumptions = pending_query.assumptions.fold_with(self.db, &mut table);
                if self.type_depth_budget.exceeded_goal(
                    self.db,
                    SolverGoal::Trait(TraitSolverQuery {
                        goal: resumed_root,
                        assumptions: resumed_assumptions,
                        require_impl: match parent.value() {
                            SolverGoal::Trait(q) => q.require_impl,
                            _ => false,
                        },
                    }),
                ) {
                    return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                }

                let branch = Branch::TraitSubgoals {
                    table,
                    root_goal,
                    premises,
                    selected_impl,
                    saw_undecided: saw_undecided || is_undecided,
                    deferred_header,
                };
                self.continue_trait_branch(parent, branch, pending_query.assumptions)
            }
            Branch::NormalizingGoalProjection {
                mut table,
                root_goal,
                projection,
                structural_goal,
                assumptions,
                require_impl,
                updated_goal: None,
            } => {
                let SolverAnswer::NormalizesTo(sol) = answer else {
                    unreachable!("NormalizingGoalProjection phase 1 only produces NormalizesTo");
                };
                let ty = match rebase.extract_solution(&mut table, sol) {
                    NormalizeAnswer::Resolved { ty, .. } => ty,
                    NormalizeAnswer::BindsQueryVar => {
                        return Ok(self.answer_trait_undecided(parent, &mut table, root_goal));
                    }
                };
                let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    structural_goal,
                );
                let updated = replace_assoc_ty(self.db, structural_goal, projection, ty);
                if self.type_depth_budget.exceeded(self.db, updated) {
                    return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                }
                let updated = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    updated,
                    scope,
                    assumptions,
                    true,
                );
                if updated == structural_goal {
                    return Ok(Transition::Reject);
                }
                let next_query = TraitSolverQuery {
                    goal: updated,
                    assumptions: assumptions.fold_with(self.db, &mut table),
                    require_impl,
                };
                if self
                    .type_depth_budget
                    .exceeded_goal(self.db, SolverGoal::Trait(next_query))
                {
                    return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                }
                Transition::Suspend {
                    goal: SolverGoal::Trait(next_query),
                    state: Branch::NormalizingGoalProjection {
                        table,
                        root_goal,
                        projection,
                        structural_goal,
                        assumptions,
                        require_impl,
                        updated_goal: Some(updated),
                    },
                }
            }
            Branch::NormalizingGoalProjection {
                mut table,
                root_goal,
                assumptions,
                updated_goal: Some(updated),
                ..
            } => {
                let SolverAnswer::Trait(sub_answer) = answer else {
                    unreachable!("NormalizingGoalProjection phase 2 only produces Trait");
                };
                let (sub_inst, sub_implementor) = match sub_answer {
                    TraitAnswer::Solved(sub_solution) => {
                        let sub = rebase.extract_solution(&mut table, sub_solution);
                        (sub.inst, Some(sub.implementor))
                    }
                    TraitAnswer::UndecidedProjection(sub_solution) => {
                        (rebase.extract_solution(&mut table, sub_solution), None)
                    }
                };
                let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    updated,
                );
                let updated_folded = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    updated.fold_with(self.db, &mut table),
                    scope,
                    assumptions,
                    true,
                );
                let sub_inst_folded = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    sub_inst.fold_with(self.db, &mut table),
                    scope,
                    assumptions,
                    true,
                );
                let unify_res = table.unify(updated_folded, sub_inst_folded);
                self.drain_table_observations(&table);
                if self.observe_unification(unify_res).is_err() {
                    return Ok(Transition::Reject);
                }
                let root_goal = root_goal.fold_with(self.db, &mut table);
                if let Some(implementor) = sub_implementor {
                    self.finish_trait_branch(parent, table, root_goal, implementor)
                } else {
                    self.answer_trait_undecided(parent, &mut table, root_goal)
                }
            }
            Branch::NormalizingCandidate {
                mut table,
                kind,
                candidate_inst,
                target_inst,
                projection,
                scope,
                assumptions,
                resolve_impls,
                mut visited,
            } => {
                let (selected_proj, norm_answer) = match (projection, answer) {
                    (MismatchingProjection::Single(proj), SolverAnswer::NormalizesTo(sol)) => {
                        (proj, rebase.extract_solution(&mut table, sol))
                    }
                    (
                        MismatchingProjection::Pair(left_proj, right_proj),
                        SolverAnswer::NormalizeEither(sol),
                    ) => {
                        let either = rebase.extract_solution(&mut table, sol);
                        let proj = match either.side {
                            EitherSide::Left => left_proj,
                            EitherSide::Right => right_proj,
                        };
                        (proj, either.answer)
                    }
                    _ => unreachable!(
                        "NormalizingCandidate projection kind must match suspended solver answer"
                    ),
                };
                match norm_answer {
                    NormalizeAnswer::BindsQueryVar => {
                        let deferred = match &kind {
                            CandidateKind::TraitImpl { .. }
                            | CandidateKind::NormalizeImpl { .. } => {
                                let unbound_query_vars = match &kind {
                                    CandidateKind::TraitImpl { .. } => {
                                        unbound_query_var_tys(self.db, &mut table, parent)
                                    }
                                    CandidateKind::NormalizeImpl { .. } => Vec::new(),
                                    _ => unreachable!(),
                                };
                                Some(DeferredHeader {
                                    candidate_inst,
                                    target_inst,
                                    scope,
                                    resolve_impls,
                                    visited,
                                    unbound_query_vars,
                                })
                            }
                            CandidateKind::TraitImplRecheck { .. }
                            | CandidateKind::TraitAssumption { .. }
                            | CandidateKind::TraitAssocTyBound { .. }
                            | CandidateKind::NormalizeAssumption { .. }
                            | CandidateKind::NormalizeAssocTyBound { .. }
                            | CandidateKind::NormalizeImplRecheck { .. } => None,
                        };
                        let saw_undecided = deferred.is_none();
                        self.finish_candidate_unification(
                            parent,
                            table,
                            kind,
                            assumptions,
                            saw_undecided,
                            deferred,
                        )
                    }
                    NormalizeAnswer::Resolved { ty, .. } => {
                        let updated_candidate =
                            replace_assoc_ty(self.db, candidate_inst, selected_proj, ty);
                        if self.type_depth_budget.exceeded(self.db, updated_candidate) {
                            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                        }
                        let updated_candidate = self
                            .structural_normalize_trait_inst_preserving_validity(
                                self.db,
                                updated_candidate,
                                scope,
                                assumptions,
                                resolve_impls,
                            );
                        let updated_target =
                            replace_assoc_ty(self.db, target_inst, selected_proj, ty);
                        if self.type_depth_budget.exceeded(self.db, updated_target) {
                            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                        }
                        let updated_target = self
                            .structural_normalize_trait_inst_preserving_validity(
                                self.db,
                                updated_target,
                                scope,
                                assumptions,
                                resolve_impls,
                            );
                        if visited.contains(&(updated_candidate, updated_target)) {
                            return Ok(Transition::Reject);
                        }
                        if self.type_depth_budget.exceeded(self.db, updated_candidate)
                            || self.type_depth_budget.exceeded(self.db, updated_target)
                        {
                            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                        }
                        visited.push((updated_candidate, updated_target));
                        self.unify_or_normalize_candidate(
                            parent,
                            table,
                            kind,
                            updated_candidate,
                            updated_target,
                            scope,
                            assumptions,
                            resolve_impls,
                            visited,
                        )
                    }
                }
            }
            Branch::NormalizeEitherSide { mut table, side } => {
                let SolverAnswer::NormalizesTo(sol) = answer else {
                    unreachable!("NormalizeEitherSide only suspends on NormalizesTo");
                };
                let extracted = rebase.extract_solution(&mut table, sol);
                let sol = parent.canonicalize_solution(
                    self.db,
                    &mut table,
                    EitherNormalizeAnswer {
                        side,
                        answer: extracted,
                    },
                );
                Transition::Answer(SolverAnswer::NormalizeEither(sol))
            }
            Branch::NormalizingInner {
                mut table,
                query,
                inner,
                structural_trait_ref,
                forwarding: false,
            } => {
                let SolverAnswer::NormalizesTo(sol) = answer else {
                    unreachable!("NormalizingInner phase 1 only produces NormalizesTo");
                };
                match rebase.extract_solution(&mut table, sol) {
                    NormalizeAnswer::BindsQueryVar => {
                        Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                            refinements: None,
                            value: NormalizeAnswer::BindsQueryVar,
                        }))
                    }
                    NormalizeAnswer::Resolved { ty, .. } => {
                        let updated_ref =
                            replace_assoc_ty(self.db, structural_trait_ref, inner, ty);
                        if self.type_depth_budget.exceeded(self.db, updated_ref) {
                            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                        }
                        let updated_ref = self.structural_normalize_trait_ref_preserving_validity(
                            self.db,
                            updated_ref,
                            query.scope,
                            query.assumptions,
                            query.resolve_impls,
                        );
                        if updated_ref == structural_trait_ref {
                            return Ok(Transition::Reject);
                        }
                        let next_query = NormalizeQuery {
                            trait_ref: updated_ref,
                            assumptions: query.assumptions.fold_with(self.db, &mut table),
                            ..query
                        };
                        if self
                            .type_depth_budget
                            .exceeded_goal(self.db, SolverGoal::NormalizesTo(next_query))
                        {
                            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                        }
                        Transition::Suspend {
                            goal: SolverGoal::NormalizesTo(next_query),
                            state: Branch::NormalizingInner {
                                table,
                                query,
                                inner,
                                structural_trait_ref,
                                forwarding: true,
                            },
                        }
                    }
                }
            }
            Branch::NormalizingInner {
                mut table,
                forwarding: true,
                ..
            } => {
                let SolverAnswer::NormalizesTo(sol) = answer else {
                    unreachable!("NormalizingInner phase 2 only produces NormalizesTo");
                };
                match rebase.extract_solution(&mut table, sol) {
                    NormalizeAnswer::BindsQueryVar => {
                        Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                            refinements: None,
                            value: NormalizeAnswer::BindsQueryVar,
                        }))
                    }
                    NormalizeAnswer::Resolved { ty, source } => {
                        self.answer_normalize_resolved(parent, &mut table, ty, source)
                    }
                }
            }
            Branch::NormalizeImplSubgoals {
                mut table,
                orig_trait_ref,
                assoc_ty,
                mode,
                origin,
                header_answer,
                force_binds_query_var,
                premises,
                assumptions: _,
                deferred_header,
            } => {
                let SolverGoal::Trait(pending_query) = rebase.goal() else {
                    unreachable!("NormalizeImplSubgoals only suspends on Trait");
                };
                let SolverAnswer::Trait(sub_answer) = answer else {
                    unreachable!("Trait goal only produces Trait answer");
                };
                let (solution, is_undecided) = match sub_answer {
                    TraitAnswer::Solved(sol) => {
                        (rebase.extract_solution(&mut table, sol).inst, false)
                    }
                    TraitAnswer::UndecidedProjection(sol) => {
                        (rebase.extract_solution(&mut table, sol), true)
                    }
                };
                let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    pending_query.goal,
                );
                let pending_folded = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    pending_query.goal.fold_with(self.db, &mut table),
                    scope,
                    pending_query.assumptions,
                    true,
                );
                let solution_folded = self.structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    solution.fold_with(self.db, &mut table),
                    scope,
                    pending_query.assumptions,
                    true,
                );
                let unify_res = table.unify(pending_folded, solution_folded);
                self.drain_table_observations(&table);
                if self.observe_unification(unify_res).is_err() {
                    return Ok(Transition::Reject);
                }
                let force_binds_query_var = force_binds_query_var || is_undecided;
                let header_answer = if force_binds_query_var {
                    None
                } else {
                    header_answer
                };
                let branch = Branch::NormalizeImplSubgoals {
                    table,
                    orig_trait_ref,
                    assoc_ty,
                    mode,
                    origin,
                    header_answer,
                    force_binds_query_var,
                    premises,
                    assumptions: pending_query.assumptions,
                    deferred_header,
                };
                self.continue_normalize_impl_branch(parent, branch)
            }
            Branch::AssocTyBoundSubgoal {
                mut table,
                root_goal,
                saw_undecided,
            } => {
                let Ok((is_undecided, pending_assumptions)) =
                    self.unify_assoc_bound_owner_answer(&mut table, answer, &rebase)
                else {
                    return Ok(Transition::Reject);
                };
                if saw_undecided || is_undecided {
                    return Ok(self.answer_trait_undecided(parent, &mut table, root_goal));
                }
                let root_goal = root_goal.fold_with(self.db, &mut table);
                let folded_assumptions = pending_assumptions.fold_with(self.db, &mut table);
                let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    root_goal,
                );
                if let TyData::AssocTy(folded_assoc) = root_goal.self_ty(self.db).data(self.db)
                    && self.assoc_ty_has_implied_equality_binding(
                        scope,
                        folded_assumptions,
                        folded_assoc,
                        root_goal.self_ty(self.db),
                    )
                {
                    return Ok(Transition::Reject);
                }
                let selected_impl = ImplementorId::assumption(self.db, root_goal);
                self.finish_trait_branch(parent, table, root_goal, selected_impl)
            }
            Branch::NormalizeAssocTyBoundSubgoal {
                mut table,
                orig_trait_ref,
                orig_assoc_ty,
                bound,
                saw_undecided,
            } => match self.unify_assoc_bound_owner_answer(&mut table, answer, &rebase) {
                Err(()) => Transition::Reject,
                Ok((is_undecided, _)) => {
                    if saw_undecided
                        || is_undecided
                        || binds_query_var(self.db, &mut table, orig_trait_ref)
                    {
                        Transition::Answer(SolverAnswer::NormalizesTo(Solution {
                            refinements: None,
                            value: NormalizeAnswer::BindsQueryVar,
                        }))
                    } else {
                        let resolved = bound.fold_with(self.db, &mut table);
                        if resolved == orig_assoc_ty {
                            Transition::Reject
                        } else {
                            self.answer_normalize_resolved(
                                parent,
                                &mut table,
                                resolved,
                                NormalizeSource::Assumption,
                            )
                        }
                    }
                }
            },
        };
        let stop_obs = if let Some(stop) = &mut self.root_normalize_stop
            && *parent == stop.root
            && let Transition::Answer(SolverAnswer::NormalizesTo(sol)) = &transition
        {
            stop.record_answer(self.db, sol.value)
        } else {
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY
        };
        self.record_observations(stop_obs);
        Ok(transition)
    }

    fn rebase_answer(
        &mut self,
        answer: &Self::Answer,
        _rebase: &Self::Rebase,
    ) -> Result<Self::Output, Self::Error> {
        // Solver entry points materialize an already-canonical query as the
        // root goal. Root answers therefore stay in that canonical coordinate
        // system until the outer canonical wrapper extracts them.
        Ok(*answer)
    }

    fn answer_key(&self, _key: &Self::Key, answer: &Self::Answer) -> Self::AnswerKey {
        *answer
    }
}

struct SuspendedGoal<'db> {
    goal: TraitInstId<'db>,
    table: PersistentUnificationTable<'db>,
    children: Vec<ConsumerId>,
}

#[derive(Default)]
struct UnresolvedGoalObserver<'db> {
    root_table: Option<tablesolve::TableId>,
    root_children: Vec<ConsumerId>,
    suspended: Vec<Option<SuspendedGoal<'db>>>,
}

impl<'db> UnresolvedGoalObserver<'db> {
    fn record_suspension(
        &mut self,
        consumer: ConsumerId,
        predecessor: Option<ResumeProvenance>,
        parent_table: tablesolve::TableId,
        state: &Branch<'db>,
        rebase: &CanonicalSolverGoal<'db>,
    ) {
        let SolverGoal::Trait(trait_query) = rebase.goal() else {
            return;
        };
        let Some(table) = state.trait_table() else {
            return;
        };

        let index = consumer.index();
        if self.suspended.len() <= index {
            self.suspended.resize_with(index + 1, || None);
        }
        self.suspended[index] = Some(SuspendedGoal {
            goal: trait_query.goal,
            table: table.clone(),
            children: Vec::new(),
        });

        if let Some(predecessor) = predecessor {
            if let Some(parent) = self
                .suspended
                .get_mut(predecessor.consumer.index())
                .and_then(Option::as_mut)
            {
                parent.children.push(consumer);
            }
        } else if self.root_table == Some(parent_table) {
            self.root_children.push(consumer);
        }
    }

    fn unresolved_subgoal(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        root: Key<'db>,
    ) -> Option<UnsatSubgoal<'db>> {
        let [consumer] = self.root_children.as_slice() else {
            return None;
        };
        let mut consumer = *consumer;

        loop {
            let suspended = self
                .suspended
                .get_mut(consumer.index())
                .and_then(Option::as_mut)?;
            let [child] = suspended.children.as_slice() else {
                return Some(root.canonicalize_solution(db, &mut suspended.table, suspended.goal));
            };
            consumer = *child;
        }
    }
}

impl<'db> Observer<TraitResolutionContext<'db>> for UnresolvedGoalObserver<'db> {
    fn observe(&mut self, event: Event<'_, TraitResolutionContext<'db>>) {
        match event {
            Event::TableCreated { table_id, .. } if self.root_table.is_none() => {
                self.root_table = Some(table_id);
            }
            Event::Suspended {
                consumer_id,
                predecessor,
                parent_table_id,
                state,
                rebase,
                ..
            } => self.record_suspension(consumer_id, predecessor, parent_table_id, state, rebase),
            _ => {}
        }
    }
}

fn map_completion(completion: Completion<StopReason>) -> TraitSolveCompletion {
    match completion {
        Completion::Saturated => TraitSolveCompletion::Saturated,
        Completion::RootAnswerLimit { limit } => TraitSolveCompletion::RootAnswerLimit { limit },
        Completion::StepLimit { limit } => TraitSolveCompletion::StepLimit { limit },
        Completion::TableLimit { limit } => TraitSolveCompletion::TableLimit { limit },
        Completion::PendingWorkLimit { limit } => TraitSolveCompletion::PendingWorkLimit { limit },
        Completion::Adapter(StopReason::MaximumTypeDepth) => TraitSolveCompletion::MaximumTypeDepth,
        Completion::Adapter(StopReason::TargetFound) => {
            unreachable!("ordinary trait solving never installs a target")
        }
        Completion::Adapter(StopReason::NormalizeDecided) => {
            unreachable!("ordinary trait solving never enables RootNormalizeStop")
        }
        Completion::Adapter(StopReason::NestedCycle) => TraitSolveCompletion::Cycle,
    }
}

pub(super) fn solve<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    query: TraitQuery<'db>,
) -> (
    GoalSatisfiability<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = SolverGoal::Trait(query.extract_identity(&mut root_table));
    let budget = TypeDepthBudget::new(db, root_goal, None);
    solve_with_budget(db, origin_ingot, query, budget, 0, FxHashSet::default())
}

fn solve_with_budget<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    query: TraitQuery<'db>,
    type_depth_budget: TypeDepthBudget<'db>,
    nested_depth: usize,
    active_keys: FxHashSet<Key<'db>>,
) -> (
    GoalSatisfiability<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = SolverGoal::Trait(query.extract_identity(&mut root_table));
    let mut context = TraitResolutionContext {
        db,
        origin_ingot,
        root: root_goal,
        pending: None,
        prepared_queries: FxHashMap::default(),
        target: None,
        type_depth_budget,
        normalize_work_remaining: PROJECTION_WORK_LIMIT,
        root_normalize_stop: None,
        nested_depth,
        header_checks_remaining: if nested_depth == 0 {
            MAX_HEADER_SUBGOAL_CHECKS
        } else {
            0
        },
        active_keys,
        seen_candidate_states: FxHashSet::default(),
        observations: std::cell::Cell::new(
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        ),
    };
    let mut observer = UnresolvedGoalObserver::default();
    let config = Config {
        scheduling: if nested_depth > 0 {
            Scheduling::Fair
        } else {
            Scheduling::DepthFirst
        },
        limits: Limits {
            max_root_answers: Some(TRAIT_SOLVER_ROOT_ANSWER_LIMIT),
            ..Limits::default()
        },
    };
    let options = ReportOptions::default().with_answerless(AnswerlessMode::Omit);
    let report = match solve_with_observer_and_options(
        &mut context,
        root_goal,
        config,
        options,
        &mut observer,
    ) {
        Ok(report) => report,
        Err(never) => match never {},
    };
    let root = report.root;
    let mut solutions = IndexSet::new();
    let mut saw_undecided = false;
    for ans in report.answers {
        match ans {
            SolverAnswer::Trait(TraitAnswer::Solved(sol)) => {
                solutions.insert(sol);
            }
            SolverAnswer::Trait(TraitAnswer::UndecidedProjection(_)) => {
                saw_undecided = true;
            }
            SolverAnswer::Blocked(_)
            | SolverAnswer::NormalizesTo(_)
            | SolverAnswer::NormalizeEither(..) => {
                unreachable!("Trait query only produces Trait answers")
            }
        }
    }
    let completion = match map_completion(report.completion) {
        TraitSolveCompletion::Saturated if saw_undecided => {
            TraitSolveCompletion::UndecidedProjection
        }
        completion => completion,
    };

    // Inspect the question as asked. Inference can yield a concrete answer
    // even though a different implementation could supply other arguments.
    let fixed_proof = matches!(completion, TraitSolveCompletion::Saturated)
        && solutions.len() == 1
        && query.value().goal.has_fixed_inputs(db);
    if let Some(reason) = context.pending.and_then(|p| p.required(fixed_proof)) {
        return (
            GoalSatisfiability::PendingDependency(reason),
            context.observations.get(),
        );
    }

    let result = match (completion, solutions.len()) {
        (TraitSolveCompletion::Saturated, 1) => {
            GoalSatisfiability::Satisfied(solutions.into_iter().next().unwrap())
        }
        (TraitSolveCompletion::Saturated, 0) => {
            GoalSatisfiability::UnSat(observer.unresolved_subgoal(db, root))
        }
        _ => GoalSatisfiability::NeedsConfirmation {
            solutions,
            completion,
        },
    };
    (result, context.observations.get())
}

pub(super) fn solve_normalize<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    query: Canonical<NormalizeQuery<'db>>,
) -> (
    Solution<'db, ProjectionStep<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = SolverGoal::NormalizesTo(query.extract_identity(&mut root_table));
    let mut context = TraitResolutionContext::new_normalize(db, origin_ingot, root_goal, query);
    let options = ReportOptions::default().with_answerless(AnswerlessMode::Omit);
    let config = Config {
        scheduling: Scheduling::Fair,
        ..Config::default()
    };
    let report = match solve_with_options(&mut context, root_goal, config, options) {
        Ok(report) => report,
        Err(never) => match never {},
    };

    let fixed_projection = matches!(
        report.completion,
        Completion::Saturated | Completion::Adapter(StopReason::NormalizeDecided)
    ) && query
        .value()
        .trait_ref
        .as_predicate(db)
        .has_fixed_inputs(db)
        && matches!(report.answers.as_slice(),
            [SolverAnswer::NormalizesTo(Solution {
                refinements: None,
                value: NormalizeAnswer::Resolved { ty, .. }
            })] if !ty.has_invalid(db) && !ty.has_var(db)
        );
    if let Some(reason) = context.pending.and_then(|p| p.required(fixed_projection)) {
        return (
            Solution {
                refinements: None,
                value: ProjectionStep::Resolved {
                    ty: TyId::invalid(
                        db,
                        crate::analysis::ty::ty_def::InvalidCause::PendingDependency(reason, None),
                    ),
                    origin: None,
                },
            },
            context.observations.get(),
        );
    }
    let hit_limit = matches!(
        report.completion,
        Completion::StepLimit { .. }
            | Completion::TableLimit { .. }
            | Completion::PendingWorkLimit { .. }
            | Completion::Adapter(StopReason::MaximumTypeDepth)
    );
    let has_var = query.flags(db).contains(TyFlags::HAS_VAR);

    let mut assumptions = Vec::new();
    let mut callables = Vec::new();
    let mut impls = Vec::new();
    let mut saw_binds_query_var = false;

    for ans in report.answers {
        let SolverAnswer::NormalizesTo(sol) = ans else {
            unreachable!("NormalizesTo query only produces NormalizesTo answers");
        };
        // A standalone projection has no caller table in which to commit
        // narrowing. Nested solver queries can still replay their equations.
        if sol.refinements.is_some() {
            saw_binds_query_var = true;
            continue;
        }
        match sol.value {
            NormalizeAnswer::BindsQueryVar => saw_binds_query_var = true,
            NormalizeAnswer::Resolved { ty, source } => {
                let (group, origin) = match source {
                    NormalizeSource::Assumption => (&mut assumptions, None),
                    NormalizeSource::Callable => (&mut callables, None),
                    NormalizeSource::Impl(origin) => (&mut impls, origin),
                };
                group.push((ty, origin));
            }
        }
    }

    let q = query.value();
    let unresolved = Solution {
        refinements: None,
        value: ProjectionStep::Unresolved,
    };
    let project = |raw: Vec<_>| {
        let (dedup, dedup_obs) =
            dedup_normalized_answers(db, &raw, q.scope, q.assumptions, q.resolve_impls);
        context.record_observations(dedup_obs);
        match dedup.as_slice() {
            &[(ty, origin)] => Solution {
                refinements: None,
                value: ProjectionStep::Resolved { ty, origin },
            },
            _ => unresolved,
        }
    };
    if !assumptions.is_empty() {
        return (project(assumptions), context.observations.get());
    }
    if !callables.is_empty() {
        return (project(callables), context.observations.get());
    }

    if saw_binds_query_var {
        return (unresolved, context.observations.get());
    }
    if hit_limit {
        let sol = if impls.is_empty() && !has_var {
            Solution {
                refinements: None,
                value: ProjectionStep::Limit,
            }
        } else {
            unresolved
        };
        return (sol, context.observations.get());
    }
    (project(impls), context.observations.get())
}

pub(super) fn has_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    query: TraitQuery<'db>,
    target: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch<'db>,
) -> (
    TargetSolutionStatus,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = SolverGoal::Trait(query.extract_identity(&mut root_table));
    let target = TargetAnswer {
        root: Canonical::new(db, SolverGoal::Trait(query.value())),
        inst: target,
        relation,
    };
    let mut context = TraitResolutionContext::new(db, origin_ingot, root_goal, Some(target));
    let options = ReportOptions::default().with_answerless(AnswerlessMode::Omit);
    // A target can occur after a non-regular recursive clause. Fair scheduling
    // keeps that branch from starving later root clauses before the type-depth
    // guard makes the search incomplete.
    let config = Config {
        scheduling: Scheduling::Fair,
        ..Config::default()
    };
    let report = match solve_with_options(&mut context, root_goal, config, options) {
        Ok(report) => report,
        Err(never) => match never {},
    };
    let fixed_proof = matches!(
        report.completion,
        Completion::Adapter(StopReason::TargetFound)
    ) && query.value().goal.has_fixed_inputs(db);
    if context
        .pending
        .and_then(|p| p.required(fixed_proof))
        .is_some()
    {
        return (TargetSolutionStatus::Incomplete, context.observations.get());
    }
    let saw_undecided = report.answers.iter().any(|ans| {
        matches!(
            ans,
            SolverAnswer::Trait(TraitAnswer::UndecidedProjection(_))
        )
    });
    let status = match report.completion {
        Completion::Adapter(StopReason::TargetFound) => TargetSolutionStatus::Found,
        Completion::Saturated if saw_undecided => TargetSolutionStatus::Incomplete,
        Completion::Saturated => TargetSolutionStatus::NotFound,
        Completion::RootAnswerLimit { .. }
        | Completion::StepLimit { .. }
        | Completion::TableLimit { .. }
        | Completion::PendingWorkLimit { .. }
        | Completion::Adapter(
            StopReason::MaximumTypeDepth | StopReason::NormalizeDecided | StopReason::NestedCycle,
        ) => TargetSolutionStatus::Incomplete,
    };
    (status, context.observations.get())
}

#[salsa::tracked(returns(copy))]
pub(crate) fn ty_depth_impl<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> usize {
    match ty.data(db) {
        TyData::ConstTy(cty) => ty_depth_impl(db, cty.ty(db)),
        TyData::Invalid(_)
        | TyData::Never
        | TyData::TyBase(_)
        | TyData::TyParam(_)
        | TyData::TyVar(_) => 1,
        TyData::AssocTy(assoc) => {
            assoc
                .trait_
                .args(db)
                .iter()
                .copied()
                .map(|arg| ty_depth_impl(db, arg))
                .max()
                .unwrap_or(0)
                + 1
        }
        TyData::QualifiedTy(trait_inst) => {
            trait_inst
                .args(db)
                .iter()
                .copied()
                .chain(trait_inst.assoc_type_bindings(db).values().copied())
                .map(|arg| ty_depth_impl(db, arg))
                .max()
                .unwrap_or(0)
                + 1
        }
        TyData::TyApp(lhs, rhs) => {
            let lhs_depth = ty_depth_impl(db, *lhs);
            let rhs_depth = ty_depth_impl(db, *rhs);
            std::cmp::max(lhs_depth, rhs_depth) + 1
        }
        TyData::TypeEval(eval) => {
            let max_child = match eval.data(db) {
                crate::analysis::ty::ty_def::TypeEvalData::Call {
                    generic_args, args, ..
                } => generic_args
                    .iter()
                    .copied()
                    .chain(args.iter().map(|arg| match arg {
                        crate::analysis::ty::ty_def::TypeEvalArg::Type(t) => *t,
                        crate::analysis::ty::ty_def::TypeEvalArg::Const(c) => c.ty(db),
                    }))
                    .map(|arg| ty_depth_impl(db, arg))
                    .max()
                    .unwrap_or(0),
                crate::analysis::ty::ty_def::TypeEvalData::Expr { capture, .. } => capture
                    .complete(db)
                    .map(|s| {
                        s.values()
                            .iter()
                            .copied()
                            .map(|arg| ty_depth_impl(db, arg))
                            .max()
                            .unwrap_or(0)
                    })
                    .unwrap_or(0),
            };
            max_child + 1
        }
    }
}

fn visitable_size_within<'db, V: TyVisitable<'db>>(
    db: &'db dyn HirAnalysisDb,
    value: &V,
    limit: usize,
) -> Option<usize> {
    struct SizeCounter<'db> {
        db: &'db dyn HirAnalysisDb,
        count: usize,
        limit: usize,
        exceeded: bool,
    }

    impl<'db> TyVisitor<'db> for SizeCounter<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.exceeded {
                return;
            }
            self.count += 1;
            if self.count > self.limit {
                self.exceeded = true;
                return;
            }
            walk_ty(self, ty);
        }

        fn visit_assoc_ty(&mut self, assoc_ty: &AssocTy<'db>) {
            if !self.exceeded {
                walk_assoc_ty(self, assoc_ty);
            }
        }

        fn visit_app(&mut self, abs: TyId<'db>, arg: TyId<'db>) {
            if !self.exceeded {
                self.visit_ty(abs);
                self.visit_ty(arg);
            }
        }

        fn visit_ty_base(&mut self, ty_base: &TyBase<'db>) {
            if !self.exceeded {
                walk_ty_base(self, ty_base);
            }
        }

        fn visit_closure(&mut self, closure: ClosureTy<'db>) {
            if !self.exceeded {
                walk_closure_ty(self, closure);
            }
        }

        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            if !self.exceeded {
                walk_const_ty(self, const_ty);
            }
        }
    }

    let mut counter = SizeCounter {
        db,
        count: 0,
        limit,
        exceeded: false,
    };
    value.visit_with(&mut counter);
    (!counter.exceeded).then_some(counter.count)
}

fn maximum_ty_depth<'db, V>(db: &'db dyn HirAnalysisDb, value: &V) -> usize
where
    V: TyVisitable<'db>,
{
    struct DepthVisitor<'db> {
        db: &'db dyn HirAnalysisDb,
        max_depth: usize,
    }

    impl<'db> TyVisitor<'db> for DepthVisitor<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId) {
            self.max_depth = self.max_depth.max(ty_depth_impl(self.db, ty));
        }
    }

    let mut visitor = DepthVisitor { db, max_depth: 0 };
    value.visit_with(&mut visitor);
    visitor.max_depth
}

#[cfg(test)]
mod tests {
    use super::{
        Completion, MAXIMUM_TYPE_GROWTH, StopReason, TraitSolveCompletion, map_completion,
        type_depth_growth_exceeded,
    };

    #[test]
    fn shared_header_inputs_preserve_pending_dependencies() {
        use super::{
            PersistentUnificationTable, TyId, UnificationError, header_args_may_unify,
            header_ty_may_unify, pending_header_may_match,
        };
        use crate::{
            analysis::ty::{
                fold::TyFoldable, trait_resolution::PendingReason, ty_def::InvalidCause,
            },
            hir_def::CallableDef,
            test_db::{HirAnalysisTestDb, find_func},
        };
        use camino::Utf8PathBuf;

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(Utf8PathBuf::from("shared.fe"), "fn f<T>() {}");
        let (module, _) = db.top_mod(file);
        let param = CallableDef::Func(find_func(&db, module, "f")).params(&db)[0];
        let mut table = PersistentUnificationTable::new(&db);
        let nested = |mut ty| {
            for _ in 0..32 {
                ty = TyId::tuple_with_elems(&db, &[ty, ty]);
            }
            ty
        };
        let closed = nested(TyId::bool(&db));
        let generic = nested(param);
        assert!(header_args_may_unify(&db, &[generic], &[closed]));
        assert!(!header_args_may_unify(&db, &[generic], &[TyId::bool(&db)]));
        let open = nested(TyId::invalid(
            &db,
            InvalidCause::PendingDependency(PendingReason::Input, None),
        ));
        // Repeated open pairs must neither expand the entire tree nor
        // prevent a later binding from changing the result.
        let fresh = table.instantiate_with_fresh_vars(generic);
        assert_eq!(table.len(), 1);
        assert!(pending_header_may_match(&db, &mut table, fresh, open));
        assert_eq!(
            table.probe_partial_match(fresh, open),
            Err(UnificationError::PendingDependency)
        );
        let snapshot = table.snapshot();
        assert!(pending_header_may_match(&db, &mut table, fresh, closed));
        assert_eq!(fresh.fold_with(&db, &mut table), closed);
        let bytes = nested(TyId::u8(&db));
        assert!(!pending_header_may_match(&db, &mut table, fresh, bytes));
        table.rollback_to(snapshot);
        assert!(table.probe_partial_match(fresh, bytes).is_ok());
        assert_eq!(fresh.fold_with(&db, &mut table), bytes);

        assert!(table.probe_partial_match(closed, closed).is_ok());
        for other in [open, closed] {
            assert!(header_ty_may_unify(&db, open, other));
            assert!(pending_header_may_match(&db, &mut table, open, other));
            assert_eq!(
                table.probe_partial_match(open, other),
                Err(UnificationError::PendingDependency)
            );
        }
        // The pending part cannot hide an independent contradiction.
        let left = TyId::tuple_with_elems(&db, &[open, TyId::bool(&db)]);
        let right = TyId::tuple_with_elems(&db, &[closed, TyId::u8(&db)]);
        assert!(!header_ty_may_unify(&db, left, right));
        assert!(!pending_header_may_match(&db, &mut table, left, right));
        assert_eq!(
            table.probe_partial_match(left, right),
            Err(UnificationError::TypeMismatch)
        );
    }
    #[test]
    fn completion_mapping_preserves_engine_stop_reasons() {
        assert_eq!(
            map_completion(Completion::Saturated),
            TraitSolveCompletion::Saturated
        );
        assert_eq!(
            map_completion(Completion::RootAnswerLimit { limit: 2 }),
            TraitSolveCompletion::RootAnswerLimit { limit: 2 }
        );
        assert_eq!(
            map_completion(Completion::StepLimit { limit: 3 }),
            TraitSolveCompletion::StepLimit { limit: 3 }
        );
        assert_eq!(
            map_completion(Completion::TableLimit { limit: 4 }),
            TraitSolveCompletion::TableLimit { limit: 4 }
        );
        assert_eq!(
            map_completion(Completion::PendingWorkLimit { limit: 5 }),
            TraitSolveCompletion::PendingWorkLimit { limit: 5 }
        );
        assert_eq!(
            map_completion(Completion::Adapter(StopReason::MaximumTypeDepth)),
            TraitSolveCompletion::MaximumTypeDepth
        );
    }

    #[test]
    fn type_depth_growth_budget_includes_its_boundary() {
        let initial_depth = 300;
        assert!(!type_depth_growth_exceeded(
            initial_depth,
            initial_depth + MAXIMUM_TYPE_GROWTH,
        ));
        assert!(type_depth_growth_exceeded(
            initial_depth,
            initial_depth + MAXIMUM_TYPE_GROWTH + 1,
        ));
        assert!(!type_depth_growth_exceeded(initial_depth, 1));
    }

    #[test]
    fn answering_assumption_retains_assoc_binding_normalization_observations() {
        use super::{TraitInstId, answering_assumption_with_observations};
        use crate::{
            analysis::ty::trait_def::AssocBinding,
            analysis::ty::trait_resolution::{PredicateListId, TraitSolveCx},
            core::semantic::constraints_for,
            hir_def::{IdentId, ItemKind},
            test_db::HirAnalysisTestDb,
        };
        use common::{
            InputDb,
            indexmap::IndexMap,
            stdlib::{HasBuiltinCore, HasBuiltinStd},
        };
        use url::Url;

        let mut db = HirAnalysisTestDb::default();
        db.initialize_builtin_core();
        db.initialize_builtin_std();
        db.workspace().touch(
            &mut db,
            Url::parse("file:///app/fe.toml").unwrap(),
            Some("[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n".to_string()),
        );
        let file = db.workspace().touch(
            &mut db,
            Url::parse("file:///app/src/lib.fe").unwrap(),
            Some(
                r#"
unsafe const fn raw() -> usize { 1 }
const fn peek() -> usize { unsafe { raw() } }

trait Value {
    type Out
}

struct Tag {}

impl Value for Tag {
    type Out = [u8; peek()]
}

trait Consumer {
    type Item
}

fn with_proj<T: Consumer<Item = <Tag as Value>::Out>>() {}
fn with_two<T: Consumer<Item = [u8; 2]>>() {}
fn goal_types(_ one: [u8; 1], _ two: [u8; 2]) {}
"#
                .to_string(),
            ),
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let find_func = |name: &str| {
            top_mod
                .children_non_nested(&db)
                .find_map(|item| match item {
                    ItemKind::Func(func)
                        if func.name(&db).to_opt().is_some_and(|n| n.data(&db) == name) =>
                    {
                        Some(func)
                    }
                    _ => None,
                })
                .expect("missing func")
        };
        let consumer = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Trait(t)
                    if t.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "Consumer") =>
                {
                    Some(t)
                }
                _ => None,
            })
            .expect("missing Consumer trait");
        let item_binding = AssocBinding {
            name: IdentId::new(&db, "Item"),
            mode: None,
        };

        let with_proj = find_func("with_proj");
        let with_two = find_func("with_two");
        let goal_types = find_func("goal_types");
        let mut param_tys = goal_types.params(&db).map(|p| p.ty(&db));
        let arr_one = param_tys.next().expect("missing [u8; 1]");
        let arr_two = param_tys.next().expect("missing [u8; 2]");

        let proj_assumptions = constraints_for(&db, with_proj.into());
        let proj_pred = proj_assumptions.list(&db)[0];
        let proj_assoc_ty = proj_pred
            .bound_assoc_ty(&db, item_binding)
            .expect("missing Item binding");
        let self_ty_proj = proj_pred.self_ty(&db);

        let two_assumptions = constraints_for(&db, with_two.into());
        let two_pred = two_assumptions.list(&db)[0];
        let self_ty_two = two_pred.self_ty(&db);

        let make_goal = |self_ty, item_ty| {
            let mut bindings = IndexMap::new();
            bindings.insert(item_binding, item_ty);
            TraitInstId::new(
                &db,
                consumer,
                vec![self_ty],
                bindings,
                crate::hir_def::ModeMarker::None,
            )
        };

        let solve_proj = TraitSolveCx::new(&db, with_proj.scope())
            .with_assumptions(PredicateListId::new(&db, vec![proj_pred]));
        let (matched, match_obs) = answering_assumption_with_observations(
            &db,
            solve_proj,
            make_goal(self_ty_proj, arr_one),
        );
        assert!(matched.is_some(), "expected matching assumption");
        assert!(
            !match_obs.unsafe_consts.is_empty(),
            "matching assoc binding normalization must retain observations"
        );

        let (mismatched, mismatch_obs) = answering_assumption_with_observations(
            &db,
            solve_proj,
            make_goal(self_ty_proj, arr_two),
        );
        assert!(mismatched.is_none(), "expected mismatching assumption");
        assert!(
            !mismatch_obs.unsafe_consts.is_empty(),
            "failed candidate assoc binding normalization must retain observations"
        );

        let solve_two = TraitSolveCx::new(&db, with_two.scope())
            .with_assumptions(PredicateListId::new(&db, vec![two_pred]));
        let (goal_miss, goal_obs) = answering_assumption_with_observations(
            &db,
            solve_two,
            make_goal(self_ty_two, proj_assoc_ty),
        );
        assert!(goal_miss.is_none(), "expected goal mismatch");
        assert!(
            !goal_obs.unsafe_consts.is_empty(),
            "goal assoc binding normalization must retain observations"
        );
    }
}
