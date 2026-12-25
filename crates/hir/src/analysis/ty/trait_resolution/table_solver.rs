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
    TraitSolverQuery, assoc_type_implied_supertrait_bounds,
    normalize_trait_inst_preserving_validity,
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
        const_ty::{
            ConstTyData, ConstTyId, abstract_const_ty_from_assoc_const_use,
            const_ty_or_abstract_from_assoc_const_use,
        },
        fold::{TyFoldable, TyFolder},
        normalize::PROJECTION_WORK_LIMIT,
        shape::Shape,
        sol_codec::{sol_codec_elem, sol_codec_implementor},
        trait_def::{
            AssocBinding, ImplementorId, ImplementorOrigin, TraitInstId, TraitRefId,
            impls_for_trait_in_ingots,
        },
        trait_lower::{complete_candidate_impl_assoc_ty, complete_impl_assoc_ty},
        ty_def::{
            AssocTy, BorrowKind, ClosureTy, ShapeCon, ShapeMode, TyBase, TyData, TyFlags, TyId,
            TyParam, collect_variables,
        },
        unify::{
            PersistentUnificationTable, UnificationError, UnificationResult, UnificationStore,
            UnificationTableBase,
        },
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
type GoalSolution<'db> = Solution<TraitGoalSolution<'db>>;
type UnsatSubgoal<'db> = Solution<TraitInstId<'db>>;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum TraitAnswer<'db> {
    Solved(GoalSolution<'db>),
    UndecidedProjection(UnsatSubgoal<'db>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum SolverAnswer<'db> {
    /// A viable alternative without a proven substitution. Consumers must
    /// still discharge the other obligations on their own branch.
    Pending(super::PendingReason),
    Trait(TraitAnswer<'db>),
    NormalizesTo(Solution<NormalizeAnswer<'db>>),
    NormalizeEither(Solution<EitherNormalizeAnswer<'db>>),
}

impl SolverAnswer<'_> {
    fn pending_reason(self) -> Option<super::PendingReason> {
        match self {
            Self::Pending(reason) => Some(reason),
            _ => None,
        }
    }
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
    match (header.data(db), goal.data(db)) {
        (TyData::ConstTy(a), TyData::ConstTy(b))
            if matches!(a.data(db), ConstTyData::Value(_))
                && matches!(b.data(db), ConstTyData::Value(_)) =>
        {
            a == b
        }
        (TyData::TyApp(header_abs, header_arg), TyData::TyApp(goal_abs, goal_arg)) => {
            header_ty_may_unify(db, *header_abs, *goal_abs)
                && header_ty_may_unify(db, *header_arg, *goal_arg)
        }
        (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyBase(_) | TyData::TyApp(..)) => {
            header == goal
        }
        // Concrete impl headers cannot unify with a rigid type parameter
        // in the goal, except shape evaluations whose reduction can yield
        // a parameter or variable.
        (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyParam(param))
            if !is_shape_eval_head(db, header)
                && (!param.is_trait_self()
                    || param.owner.resolve_to::<ImplTrait>(db).is_none()) =>
        {
            false
        }
        _ => true,
    }
}

/// Probe a candidate that cannot be selected yet. Share one table across
/// all rigid arguments so repeated parameters must agree. The caller
/// discards the probe and never uses it as evidence for an answer.
pub(crate) fn pending_header_may_match<'db, S: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, S>,
    lhs: TyId<'db>,
    rhs: TyId<'db>,
) -> bool {
    let mut operand = |ty: TyId<'db>| {
        super::super::const_ty::normalize_const_tys_for_comparison(db, ty.fold_with(db, table))
    };
    let lhs = operand(lhs);
    let rhs = operand(rhs);
    match (lhs.data(db), rhs.data(db)) {
        (TyData::TyApp(lf, lx), TyData::TyApp(rf, rx)) => {
            pending_header_may_match(db, table, *lf, *rf)
                && pending_header_may_match(db, table, *lx, *rx)
        }
        (TyData::ConstTy(c), _) | (_, TyData::ConstTy(c))
            if !matches!(c.data(db), ConstTyData::Value(_) | ConstTyData::TyVar(..)) =>
        {
            true
        }
        _ if lhs.has_invalid(db)
            || rhs.has_invalid(db)
            || lhs.contains_type_eval(db)
            || rhs.contains_type_eval(db) =>
        {
            header_ty_may_unify(db, lhs, rhs)
        }
        _ => !matches!(
            unify_non_projection_parts(db, table, lhs, rhs),
            Err(UnificationError::TypeMismatch | UnificationError::OccursCheckFailed)
        ),
    }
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
        || inst
            .args(db)
            .iter()
            .zip(goal.args(db))
            .all(|(&header, &goal)| header_ty_may_unify(db, header, goal))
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
            const_ty_or_abstract_from_assoc_const_use(self.db, use_, *expected_ty)
                .filter(|&resolved| resolved != unresolved)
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
            TyId::app(db, abs, arg)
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
                crate::analysis::ty::const_ty::normalize_const_tys_for_comparison(db, folded)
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
                    && let Some(reduced) = crate::analysis::ty::normalize::eval_type_eval(
                        db,
                        folded_eval,
                        self.scope,
                        self.assumptions,
                    )
                {
                    return self.fold_ty(db, reduced);
                }
                TyId::new(db, TyData::TypeEval(folded_eval))
            }
            _ => ty.super_fold_with(db, self),
        }
    }
}

fn structural_normalize_ty<'db, T: TyFoldable<'db>>(
    db: &'db dyn HirAnalysisDb,
    value: T,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> T {
    let mut normalizer = StructuralNormalizer::new(db, scope, assumptions, resolve_impls);
    value.fold_with(db, &mut normalizer)
}

fn structural_normalize_trait_inst_preserving_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> TraitInstId<'db> {
    let normalized = structural_normalize_ty(db, inst, scope, assumptions, resolve_impls);
    if normalized == inst {
        return inst;
    }
    let original_has_invalid = collect_flags(db, inst).contains(TyFlags::HAS_INVALID);
    if !original_has_invalid
        && collect_flags(db, normalized).intersection(TyFlags::HAS_INVALID | TyFlags::HAS_PENDING)
            == TyFlags::HAS_INVALID
    {
        inst
    } else {
        normalized
    }
}

fn structural_normalize_trait_ref_preserving_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_ref: TraitRefId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> TraitRefId<'db> {
    let normalized = structural_normalize_ty(db, trait_ref, scope, assumptions, resolve_impls);
    if normalized == trait_ref {
        return trait_ref;
    }
    let original_has_invalid = collect_flags(db, trait_ref).contains(TyFlags::HAS_INVALID);
    if !original_has_invalid
        && collect_flags(db, normalized).intersection(TyFlags::HAS_INVALID | TyFlags::HAS_PENDING)
            == TyFlags::HAS_INVALID
    {
        trait_ref
    } else {
        normalized
    }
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
fn unify_non_projection_parts<'db, S: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, S>,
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
) -> TyId<'db> {
    let ty = ty.fold_with(db, table);
    crate::analysis::ty::normalize::normalize_ty(db, ty, scope, assumptions)
}

fn unify_trait_inst_for_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> UnificationResult {
    table.unify(trait_inst_head(db, candidate), trait_inst_head(db, goal))?;
    for (&binding, &goal_assoc_ty) in goal.assoc_type_bindings(db) {
        let candidate_assoc_ty = candidate
            .bound_assoc_ty(db, binding)
            .ok_or(UnificationError::TypeMismatch)?;
        let candidate_assoc_ty =
            normalize_assoc_binding_external(db, table, candidate_assoc_ty, scope, assumptions);
        let goal_assoc_ty =
            normalize_assoc_binding_external(db, table, goal_assoc_ty, scope, assumptions);
        table.unify(candidate_assoc_ty, goal_assoc_ty)?;
    }
    Ok(())
}

/// The position, in `solve_cx`'s extended assumption list, of the first
/// assumption that answers `goal`, in the order the solver tries them.
pub(crate) fn answering_assumption<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> Option<usize> {
    let scope = solve_cx.normalization_scope_for_trait_inst(db, goal);
    let assumptions = solve_cx.assumptions().extend_all_bounds(db);
    let goal = normalize_trait_inst_preserving_validity(db, goal, scope, assumptions);
    assumptions.list(db).iter().position(|&assumption| {
        if assumption.def(db) != goal.def(db) || (goal.is_mut(db) && !assumption.is_mut(db)) {
            return false;
        }
        let mut scratch = PersistentUnificationTable::new(db);
        if unify_trait_inst_for_evidence(db, &mut scratch, assumption, goal, scope, assumptions)
            .is_ok()
            && goal.fold_with(db, &mut scratch) == goal
        {
            return true;
        }
        let normalized_assumption =
            normalize_trait_inst_preserving_validity(db, assumption, scope, assumptions);
        if normalized_assumption == assumption {
            return false;
        }
        let mut scratch = PersistentUnificationTable::new(db);
        unify_trait_inst_for_evidence(
            db,
            &mut scratch,
            normalized_assumption,
            goal,
            scope,
            assumptions,
        )
        .is_ok()
            && goal.fold_with(db, &mut scratch) == goal
    })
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
pub(crate) enum TargetSolutionMatch {
    Equal,
    NotEqual,
}

#[derive(Clone, Copy)]
enum Clause<'db> {
    Pending(super::PendingReason),
    PendingImpl(ImplTrait<'db>),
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
    state: Solution<CandidateStatePayload<'db>>,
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

/// An open goal can be pending solely because its subject is unknown.
/// Retain the form last submitted and retry only after a substitution changes it.
#[derive(Clone)]
pub(crate) struct Subgoals<'db, R = super::PendingReason> {
    // Projection comparisons skipped during rigid header matching need
    // the substitutions established by the rest of this branch.
    header: Option<(TraitInstId<'db>, TraitInstId<'db>)>,
    pub(crate) ready: Vec<TraitInstId<'db>>,
    pub(crate) delayed: Vec<(TraitInstId<'db>, R)>,
}

impl<'db, R: Ord + Copy> From<Vec<TraitInstId<'db>>> for Subgoals<'db, R> {
    fn from(ready: Vec<TraitInstId<'db>>) -> Self {
        Self {
            ready,
            delayed: Vec::new(),
            header: None,
        }
    }
}

impl<'db, R: Ord + Copy> Subgoals<'db, R> {
    pub(crate) fn wake<S: UnificationStore<'db>>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        table: &mut UnificationTableBase<'db, S>,
    ) -> Option<R> {
        self.delayed.retain(|&(goal, _)| {
            if goal.fold_with(db, table) == goal {
                return true;
            }
            self.ready.push(goal);
            false
        });
        if self.ready.is_empty() {
            self.delayed.iter().map(|&(_, reason)| reason).max()
        } else {
            None
        }
    }
}

#[derive(Clone)]
enum Branch<'db> {
    Pending {
        table: PersistentUnificationTable<'db>,
        remaining_goals: Subgoals<'db>,
        reason: super::PendingReason,
    },
    TraitSubgoals {
        table: PersistentUnificationTable<'db>,
        root_goal: TraitInstId<'db>,
        remaining_goals: Subgoals<'db>,
        selected_impl: ImplementorId<'db>,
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
        pending: Option<super::PendingReason>,
        header_answer: Option<Solution<NormalizeAnswer<'db>>>,
        force_binds_query_var: bool,
        remaining_goals: Subgoals<'db>,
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
    relation: TargetSolutionMatch,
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
) -> TyId<'db> {
    let normalized = if resolve_impls {
        crate::analysis::ty::normalize::normalize_ty(db, ty, scope, assumptions)
    } else {
        crate::analysis::ty::normalize::normalize_from_assumptions(db, ty, scope, assumptions)
    };
    if !ty.has_invalid(db) && normalized.has_invalid(db) {
        ty
    } else {
        normalized
    }
}

fn dedup_normalized_answers<'db>(
    db: &'db dyn HirAnalysisDb,
    raw: &[(TyId<'db>, Option<ImplTrait<'db>>)],
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
) -> Vec<(TyId<'db>, Option<ImplTrait<'db>>)> {
    if raw.len() <= 1 {
        return raw.to_vec();
    }
    let mut dedup: FxHashMap<TyId<'db>, usize> = FxHashMap::default();
    let mut result: Vec<(TyId<'db>, Option<ImplTrait<'db>>)> = Vec::new();
    for &(ty, origin) in raw {
        let norm = normalize_for_comparison(db, ty, scope, assumptions, resolve_impls);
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
    result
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

    fn record_answer(&mut self, db: &'db dyn HirAnalysisDb, ans: NormalizeAnswer<'db>) {
        self.record_answer_value(ans);
        self.recompute_decided(db);
    }

    fn record_clause_outcome(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        clause: Clause<'db>,
        transition: &ContextTransition<TraitResolutionContext<'db>>,
    ) {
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
        } else if matches!(clause, Clause::NormalizeImpl(..) | Clause::PendingImpl(_)) {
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
        self.recompute_decided(db);
    }

    fn recompute_decided(&mut self, db: &'db dyn HirAnalysisDb) {
        if self.decided {
            return;
        }
        let non_impl_done = self.unstarted_non_impl_clauses == 0 && !self.suspended_root_non_impl;
        if !self.assumption_answers.is_empty() {
            if non_impl_done {
                self.decided = true;
                return;
            }
            if self.assumption_answers.len() >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT {
                let raw: Vec<_> = self
                    .assumption_answers
                    .iter()
                    .map(|&ty| (ty, None))
                    .collect();
                if dedup_normalized_answers(
                    db,
                    &raw,
                    self.scope,
                    self.assumptions,
                    self.resolve_impls,
                )
                .len()
                    >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT
                {
                    self.decided = true;
                }
            }
            return;
        }
        if non_impl_done && !self.callable_answers.is_empty() {
            self.decided = true;
            return;
        }
        if non_impl_done {
            if self.saw_binds_query_var {
                self.decided = true;
                return;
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
                return;
            }
            if self.impl_answers.len() >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT {
                let raw: Vec<_> = self.impl_answers.iter().map(|&ty| (ty, None)).collect();
                if dedup_normalized_answers(
                    db,
                    &raw,
                    self.scope,
                    self.assumptions,
                    self.resolve_impls,
                )
                .len()
                    >= TRAIT_SOLVER_ROOT_ANSWER_LIMIT
                {
                    self.decided = true;
                }
            }
        }
    }
}

#[derive(Default)]
struct NestedEvidence<'db> {
    witnesses: FxHashMap<(SolverGoal<'db>, SolverAnswer<'db>), IndexSet<ImplTrait<'db>>>,
}

struct TraitResolutionContext<'db> {
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    prepared_queries: FxHashMap<Key<'db>, PreparedQuery<'db>>,
    target: Option<TargetAnswer<'db>>,
    type_depth_budget: TypeDepthBudget<'db>,
    normalize_work_remaining: usize,
    root_normalize_stop: Option<Box<RootNormalizeStop<'db>>>,
    nested_depth: usize,
    nested_dependencies: Option<NestedEvidence<'db>>,
    header_checks_remaining: usize,
    active_keys: FxHashSet<Key<'db>>,
    seen_candidate_states: FxHashSet<CandidateStateKey<'db>>,
}

impl<'db> TraitResolutionContext<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: crate::hir_def::IngotView<'db>,
        root: SolverGoal<'db>,
        target: Option<TargetAnswer<'db>>,
    ) -> Self {
        Self {
            db,
            origin_ingot,
            prepared_queries: FxHashMap::default(),
            target,
            type_depth_budget: TypeDepthBudget::new(db, root, target),
            normalize_work_remaining: PROJECTION_WORK_LIMIT,
            root_normalize_stop: None,
            nested_depth: 0,
            nested_dependencies: None,
            header_checks_remaining: MAX_HEADER_SUBGOAL_CHECKS,
            active_keys: FxHashSet::default(),
            seen_candidate_states: FxHashSet::default(),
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
            prepared_queries: FxHashMap::default(),
            target: None,
            type_depth_budget: TypeDepthBudget::new(db, root, None),
            normalize_work_remaining: PROJECTION_WORK_LIMIT,
            root_normalize_stop: Some(Box::new(RootNormalizeStop::new(
                db,
                canonical_query.value(),
            ))),
            nested_depth: 0,
            nested_dependencies: None,
            header_checks_remaining: MAX_HEADER_SUBGOAL_CHECKS,
            active_keys: FxHashSet::default(),
            seen_candidate_states: FxHashSet::default(),
        }
    }

    fn pending_clauses(&self, goal: TraitInstId<'db>, clauses: &mut Vec<Clause<'db>>) {
        let db = self.db;
        if self.origin_ingot.stage(db) != common::ingot::Stage::InterfaceInput {
            return;
        }
        if let Some(reason) = super::super::visitor::pending_reason(db, goal) {
            clauses.push(Clause::Pending(reason));
        }
        let modules = crate::core::meta_pending::collect_pending_mods(db, self.origin_ingot);
        if modules.is_empty() {
            return;
        }
        if modules
            .iter()
            .any(|&m| crate::core::meta_pending::owns_trait_goal(db, m, goal))
            || goal.args(db).iter().any(|ty| ty.has_var(db))
        {
            clauses.push(Clause::Pending(super::PendingReason::GeneratedModule));
        }
        let env = crate::analysis::ty::trait_def::ingot_trait_env(db, self.origin_ingot);
        clauses.extend(
            env.pending_trait_impls
                .iter()
                .copied()
                .map(Clause::PendingImpl),
        );
    }

    fn probe_pending_impl(
        &self,
        item: ImplTrait<'db>,
        goal: TraitInstId<'db>,
        mut table: PersistentUnificationTable<'db>,
        assumptions: PredicateListId<'db>,
    ) -> ContextTransition<Self> {
        let db = self.db;
        let Some((args, constraints)) =
            super::super::trait_lower::pending_impl_args(db, item, goal.def(db))
        else {
            return Transition::Reject;
        };
        let mut bindings = common::indexmap::IndexMap::new();
        for binding in goal.assoc_type_bindings(db).keys() {
            if let Some(ty) =
                super::super::trait_lower::candidate_binding(db, item, binding.name, || {
                    (args.len() == goal.args(db).len())
                        .then(|| TraitInstId::new_simple(db, goal.def(db), args.clone()))
                })
            {
                bindings.insert(AssocBinding::of(binding.name), ty);
            }
        }
        // Freshen the written header and bounds together so rigid receiver
        // components constrain the same variables in the prerequisites.
        let probe = table.instantiate_with_fresh_vars(TraitSolverQuery {
            goal: TraitInstId::new(db, goal.def(db), args, bindings, goal.mode(db)),
            assumptions: constraints,
            require_impl: false,
        });
        let mut goals = Subgoals::from(probe.assumptions.list(db).to_vec());
        goals.header = Some((probe.goal, goal));
        self.continue_pending(
            table,
            goals,
            assumptions,
            super::PendingReason::PendingTraitPath,
        )
    }

    fn match_pending_header(
        &self,
        table: &mut PersistentUnificationTable<'db>,
        candidate: TraitInstId<'db>,
        goal: TraitInstId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> bool {
        let db = self.db;
        let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
            db,
            self.origin_ingot,
            goal,
        );
        let args = candidate
            .args(db)
            .iter()
            .copied()
            .zip(goal.args(db).iter().copied());
        let bindings = goal
            .assoc_type_bindings(db)
            .iter()
            .filter_map(|(&key, &expected)| Some((candidate.bound_assoc_ty(db, key)?, expected)));
        let mut deferred = Vec::new();
        for (a, b) in args.chain(bindings) {
            if !pending_header_may_match(db, table, a, b) {
                return false;
            }
            if a.has_projection(db) || b.has_projection(db) {
                deferred.push((a, b));
            }
        }
        deferred.into_iter().all(|(a, b)| {
            let a = normalize_for_comparison(db, a.fold_with(db, table), scope, assumptions, true);
            let b = normalize_for_comparison(db, b.fold_with(db, table), scope, assumptions, true);
            pending_header_may_match(db, table, a, b)
        })
    }

    fn continue_pending(
        &self,
        mut table: PersistentUnificationTable<'db>,
        mut remaining_goals: Subgoals<'db>,
        assumptions: PredicateListId<'db>,
        reason: super::PendingReason,
    ) -> ContextTransition<Self> {
        if let Some((candidate, goal)) = remaining_goals.header
            && !self.match_pending_header(&mut table, candidate, goal, assumptions)
        {
            return Transition::Reject;
        }
        if let Some(other) = remaining_goals.wake(self.db, &mut table) {
            return Transition::Answer(SolverAnswer::Pending(reason.max(other)));
        }
        let Some(goal) = remaining_goals.ready.pop() else {
            return Transition::Answer(SolverAnswer::Pending(reason));
        };
        Transition::Suspend {
            goal: SolverGoal::Trait(TraitSolverQuery {
                goal: goal.fold_with(self.db, &mut table),
                assumptions: assumptions.fold_with(self.db, &mut table),
                require_impl: false,
            }),
            state: Branch::Pending {
                table,
                remaining_goals,
                reason,
            },
        }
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
                let structural_goal = structural_normalize_trait_inst_preserving_validity(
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
                let structural_trait_ref = structural_normalize_trait_ref_preserving_validity(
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
                crate::analysis::ty::normalize::normalize_from_assumptions(
                    self.db,
                    ty,
                    scope,
                    assumptions,
                )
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
        assoc_type_implied_supertrait_bounds(self.db, owner_trait, owner_assoc.name)
            .list(self.db)
            .iter()
            .copied()
            .any(|bound| {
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

    fn unify_subgoal_answer(
        &self,
        table: &mut PersistentUnificationTable<'db>,
        answer: SolverAnswer<'db>,
        rebase: &CanonicalSolverGoal<'db>,
        assumption_only: bool,
    ) -> Result<(bool, PredicateListId<'db>), UnificationError> {
        let SolverGoal::Trait(pending_query) = rebase.goal() else {
            unreachable!("trait subgoal only suspends on Trait");
        };
        let SolverAnswer::Trait(sub_answer) = answer else {
            unreachable!("Trait goal only produces Trait answer");
        };
        let (solution, is_undecided) = match sub_answer {
            TraitAnswer::Solved(sol) => {
                let sub = rebase.extract_solution(table, sol);
                if assumption_only
                    && !matches!(
                        sub.implementor.origin(self.db),
                        ImplementorOrigin::Assumption
                    )
                {
                    return Err(UnificationError::TypeMismatch);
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
        let pending_folded = structural_normalize_trait_inst_preserving_validity(
            self.db,
            pending_query.goal.fold_with(self.db, table),
            scope,
            pending_query.assumptions,
            true,
        );
        let solution_folded = structural_normalize_trait_inst_preserving_validity(
            self.db,
            solution.fold_with(self.db, table),
            scope,
            pending_query.assumptions,
            true,
        );
        table.unify(pending_folded, solution_folded)?;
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
                TargetSolutionMatch::NotEqual => !equal,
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
        let folded_candidate = structural_normalize_trait_inst_preserving_validity(
            self.db,
            folded_candidate,
            deferred.scope,
            assumptions,
            deferred.resolve_impls,
        );
        let folded_target = structural_normalize_trait_inst_preserving_validity(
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
            root_goal: _,
            ref mut remaining_goals,
            selected_impl,
            saw_undecided: _,
            deferred_header: _,
        } = branch
        else {
            unreachable!("continue_trait_branch requires TraitSubgoals");
        };

        if let Some(reason) = remaining_goals.wake(self.db, table) {
            return Transition::Answer(SolverAnswer::Pending(
                reason.max(selected_impl.pending_dependency(self.db).unwrap_or(reason)),
            ));
        }
        let Some(next_goal) = remaining_goals.ready.pop() else {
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
            // Only a viable branch depends on the missing bounds. Let the
            // ordinary subgoal machinery reject impossible candidates first.
            if let Some(reason) = selected_impl.pending_dependency(self.db) {
                return Transition::Answer(SolverAnswer::Pending(reason));
            }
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
            pending,
            ref mut remaining_goals,
            assumptions,
            ..
        } = branch
        else {
            unreachable!("continue_normalize_impl_branch requires NormalizeImplSubgoals");
        };

        if let Some(reason) = remaining_goals.wake(self.db, table) {
            return Transition::Answer(SolverAnswer::Pending(
                reason.max(pending.unwrap_or(reason)),
            ));
        }
        if remaining_goals.delayed.is_empty()
            && remaining_goals.ready.len() == 1
            && let Some(sol) = header_answer
            && self.nested_depth < MAX_HEADER_SUBGOAL_CHECK_DEPTH
            && self.header_checks_remaining > 0
        {
            let goal = remaining_goals.ready[0].fold_with(self.db, table);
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
                let mut trace = self
                    .nested_dependencies
                    .as_ref()
                    .map(|_| super::ProofEvidence::default());
                let result = solve_with_budget(
                    self.db,
                    self.origin_ingot,
                    goal_query,
                    self.type_depth_budget,
                    self.nested_depth + 1,
                    active_keys,
                    trace.as_mut(),
                );
                let accepted = match result {
                    GoalSatisfiability::PendingDependency(reason) => {
                        return Transition::Answer(SolverAnswer::Pending(reason));
                    }
                    GoalSatisfiability::Satisfied(_) => true,
                    GoalSatisfiability::NeedsConfirmation {
                        solutions,
                        completion,
                    } if !matches!(
                        completion,
                        TraitSolveCompletion::Cycle | TraitSolveCompletion::MaximumTypeDepth
                    ) && !solutions.is_empty() =>
                    {
                        true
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
                    GoalSatisfiability::NeedsConfirmation { .. } => false,
                };
                if accepted {
                    if let (Some(nested), Some(trace)) = (&mut self.nested_dependencies, trace) {
                        nested
                            .witnesses
                            .entry((parent.value(), SolverAnswer::NormalizesTo(sol)))
                            .or_insert(trace.witnesses);
                    }
                    return Transition::Answer(SolverAnswer::NormalizesTo(sol));
                }
            }
        }

        if let Some(next_goal) = remaining_goals.ready.pop() {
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

        let Branch::NormalizeImplSubgoals {
            mut table,
            orig_trait_ref,
            assoc_ty,
            mode,
            origin,
            pending,
            header_answer,
            force_binds_query_var,
            assumptions,
            deferred_header,
            ..
        } = branch
        else {
            unreachable!();
        };

        if let Some(reason) = pending {
            return Transition::Answer(SolverAnswer::Pending(reason));
        }

        if let Some(deferred) = deferred_header {
            let (folded_candidate, folded_target) =
                match self.prepare_deferred_header_recheck(&mut table, &deferred, assumptions) {
                    Ok(Some(pair)) => pair,
                    Ok(None) => {
                        return Transition::Answer(SolverAnswer::NormalizesTo(Solution {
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

    fn pending_candidate(
        &self,
        table: PersistentUnificationTable<'db>,
        kind: CandidateKind<'db>,
        assumptions: PredicateListId<'db>,
        reason: super::PendingReason,
    ) -> ContextTransition<Self> {
        self.continue_pending(table, self.pending_goals(kind), assumptions, reason)
    }

    fn pending_goals(&self, kind: CandidateKind<'db>) -> Subgoals<'db> {
        let goals = match kind {
            CandidateKind::TraitImpl {
                constraints,
                goal_mode,
                ..
            } => constraints
                .list(self.db)
                .iter()
                .map(|goal| goal.at_mode(self.db, goal_mode))
                .collect(),
            CandidateKind::NormalizeImpl { constraints, .. } => constraints.list(self.db).to_vec(),
            _ => Vec::new(),
        };
        goals.into()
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
            let reason = match super::super::visitor::pending_reason(self.db, candidate_inst) {
                Some(super::PendingReason::GeneratedModule) => super::PendingReason::AuthoredImpl,
                Some(other) => other,
                None => super::PendingReason::Input,
            };
            let reason = super::super::visitor::pending_reason(self.db, target_inst)
                .map_or(reason, |other| reason.max(other));
            let mut goals = self.pending_goals(kind);
            goals.header = Some((candidate_inst, target_inst));
            return self.continue_pending(table, goals, assumptions, reason);
        }
        let can_skip_projection_scan = !candidate_flags.contains(TyFlags::HAS_PROJECTION)
            && !target_flags.contains(TyFlags::HAS_PROJECTION)
            && (visited.len() == 1
                || (!candidate_flags.contains(TyFlags::HAS_VAR)
                    && !target_flags.contains(TyFlags::HAS_VAR)));
        if can_skip_projection_scan {
            let result = unify_trait_inst_parts(self.db, &mut table, candidate_inst, target_inst);
            if matches!(result, Err(UnificationError::PendingDependency)) {
                return self.pending_candidate(
                    table,
                    kind,
                    assumptions,
                    super::PendingReason::Input,
                );
            }
            if result.is_ok() {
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
            let result = unify_trait_inst_parts(self.db, &mut table, candidate_inst, target_inst);
            if matches!(result, Err(UnificationError::PendingDependency)) {
                return self.pending_candidate(
                    table,
                    kind,
                    assumptions,
                    super::PendingReason::Input,
                );
            }
            if result.is_ok() {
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
        match first_mismatching_projection(self.db, &mut table, candidate_inst, target_inst) {
            Err(UnificationError::PendingDependency) => {
                self.pending_candidate(table, kind, assumptions, super::PendingReason::Input)
            }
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
                let result =
                    unify_trait_inst_parts(self.db, &mut table, candidate_inst, target_inst);
                if matches!(result, Err(UnificationError::PendingDependency)) {
                    return self.pending_candidate(
                        table,
                        kind,
                        assumptions,
                        super::PendingReason::Input,
                    );
                }
                if result.is_ok() {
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
                    remaining_goals: remaining_goals.into(),
                    selected_impl,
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
                    remaining_goals: remaining_goals.into(),
                    selected_impl,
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
                let pending = selected_impl.pending_dependency(self.db);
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
                    pending,
                    header_answer,
                    force_binds_query_var: saw_undecided,
                    remaining_goals: remaining_goals.into(),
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
                let mut clauses = Vec::new();
                self.pending_clauses(structural_goal, &mut clauses);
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
                let implementors = impls_for_trait_in_ingots(
                    self.db,
                    primary,
                    secondary,
                    Canonical::new(self.db, structural_goal),
                );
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
                        for &bound in assoc_type_implied_supertrait_bounds(
                            self.db,
                            owner_trait,
                            assoc_ty.name,
                        )
                        .list(self.db)
                        {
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
                let orig_assoc = AssocTy {
                    trait_: query.trait_ref,
                    name: query.name,
                    mode: query.mode,
                };
                if query.mode.is_none() && orig_assoc.is_shape(self.db) {
                    return Ok(CallbackOutcome::Continue(Vec::new()));
                }

                let mut clauses = Vec::new();
                self.pending_clauses(structural_trait_ref.as_predicate(self.db), &mut clauses);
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
                    for &bound in
                        assoc_type_implied_supertrait_bounds(self.db, owner_trait, assoc_ty.name)
                            .list(self.db)
                    {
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
                    let implementors = impls_for_trait_in_ingots(
                        self.db,
                        primary,
                        secondary,
                        Canonical::new(self.db, trait_inst),
                    );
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
                        .filter(|clause| {
                            matches!(clause, Clause::NormalizeImpl(..) | Clause::PendingImpl(_))
                        })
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
                    Clause::Pending(reason) => {
                        Ok(Transition::Answer(SolverAnswer::Pending(reason)))
                    }
                    Clause::PendingImpl(item) => Ok(self.probe_pending_impl(
                        item,
                        structural_goal,
                        table,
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
                        let Some(candidate) = structural_goal
                            .assoc_type_bindings(self.db)
                            .keys()
                            .try_fold(selected_impl, |implementor, binding| {
                                complete_candidate_impl_assoc_ty(self.db, implementor, binding.name)
                            })
                        else {
                            return Ok(Transition::Reject);
                        };
                        let candidate = table.instantiate_with_fresh_vars(candidate);
                        let candidate_inst = materialize_goal_assoc_bindings(
                            self.db,
                            candidate.trait_inst(self.db),
                            structural_goal,
                        );
                        let candidate_inst = structural_normalize_trait_inst_preserving_validity(
                            self.db,
                            candidate_inst,
                            scope,
                            query.assumptions,
                            true,
                        );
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
                        let assumption = structural_normalize_trait_inst_preserving_validity(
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
                        let candidate = structural_normalize_trait_inst_preserving_validity(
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
                            remaining_goals: remaining_goals.into(),
                            selected_impl,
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
                    Clause::Pending(reason) => Transition::Answer(SolverAnswer::Pending(reason)),
                    Clause::PendingImpl(item) => self.probe_pending_impl(
                        item,
                        structural_trait_ref.as_predicate(self.db),
                        table,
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
                            let assumption_inst =
                                structural_normalize_trait_inst_preserving_validity(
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
                            let candidate_inst =
                                structural_normalize_trait_inst_preserving_validity(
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
                        if let Some(candidate) =
                            complete_impl_assoc_ty(self.db, selected_impl, query.name)
                        {
                            let candidate = table.instantiate_with_fresh_vars(candidate);
                            if let Some(assoc_ty) = candidate.assoc_ty(self.db, query.name) {
                                let candidate_inst =
                                    structural_normalize_trait_inst_preserving_validity(
                                        self.db,
                                        candidate.trait_(self.db),
                                        query.scope,
                                        query.assumptions,
                                        query.resolve_impls,
                                    );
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
                if let Some(stop) = &mut self.root_normalize_stop
                    && *key == stop.root
                {
                    stop.record_clause_outcome(self.db, clause, &transition);
                }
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
        branch: Self::State,
        answer: Self::Answer,
        rebase: Self::Rebase,
    ) -> Result<ContextTransition<Self>, Self::Error> {
        if let SolverAnswer::Pending(reason) = answer {
            let SolverGoal::Trait(query) = rebase.goal() else {
                if let Branch::NormalizingCandidate {
                    table,
                    kind,
                    assumptions,
                    ..
                } = branch
                {
                    return Ok(self.pending_candidate(table, kind, assumptions, reason));
                }
                return Ok(Transition::Answer(answer));
            };
            let mut branch = branch;
            match &mut branch {
                Branch::Pending {
                    remaining_goals, ..
                }
                | Branch::TraitSubgoals {
                    remaining_goals, ..
                }
                | Branch::NormalizeImplSubgoals {
                    remaining_goals, ..
                } => {
                    remaining_goals.delayed.push((query.goal, reason));
                }
                _ => return Ok(Transition::Answer(answer)),
            }
            return Ok(match branch {
                Branch::Pending {
                    table,
                    remaining_goals,
                    reason,
                } => self.continue_pending(table, remaining_goals, query.assumptions, reason),
                Branch::TraitSubgoals { .. } => {
                    self.continue_trait_branch(parent, branch, query.assumptions)
                }
                Branch::NormalizeImplSubgoals { .. } => {
                    self.continue_normalize_impl_branch(parent, branch)
                }
                _ => unreachable!(),
            });
        }
        let transition = match branch {
            Branch::Pending {
                mut table,
                remaining_goals,
                reason,
            } => {
                let assumptions =
                    match self.unify_subgoal_answer(&mut table, answer, &rebase, false) {
                        Ok((_, assumptions)) => assumptions,
                        Err(UnificationError::PendingDependency) => {
                            let SolverGoal::Trait(query) = rebase.goal() else {
                                unreachable!()
                            };
                            query.assumptions
                        }
                        Err(_) => return Ok(Transition::Reject),
                    };
                self.continue_pending(table, remaining_goals, assumptions, reason)
            }
            Branch::TraitSubgoals {
                mut table,
                root_goal,
                remaining_goals,
                selected_impl,
                saw_undecided,
                deferred_header,
            } => {
                let (is_undecided, assumptions) =
                    match self.unify_subgoal_answer(&mut table, answer, &rebase, false) {
                        Ok(result) => result,
                        Err(UnificationError::PendingDependency) => {
                            let SolverGoal::Trait(query) = rebase.goal() else {
                                unreachable!()
                            };
                            return Ok(self.continue_pending(
                                table,
                                remaining_goals,
                                query.assumptions,
                                super::PendingReason::Input,
                            ));
                        }
                        Err(_) => return Ok(Transition::Reject),
                    };
                let resumed_root = root_goal.fold_with(self.db, &mut table);
                let resumed_assumptions = assumptions.fold_with(self.db, &mut table);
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
                    remaining_goals,
                    selected_impl,
                    saw_undecided: saw_undecided || is_undecided,
                    deferred_header,
                };
                self.continue_trait_branch(parent, branch, assumptions)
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
                let updated = structural_normalize_trait_inst_preserving_validity(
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
                let updated_folded = structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    updated.fold_with(self.db, &mut table),
                    scope,
                    assumptions,
                    true,
                );
                let sub_inst_folded = structural_normalize_trait_inst_preserving_validity(
                    self.db,
                    sub_inst.fold_with(self.db, &mut table),
                    scope,
                    assumptions,
                    true,
                );
                if let Err(error) = table.unify(updated_folded, sub_inst_folded) {
                    return Ok(match error {
                        UnificationError::PendingDependency => {
                            Transition::Answer(SolverAnswer::Pending(super::PendingReason::Input))
                        }
                        _ => Transition::Reject,
                    });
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
                        let updated_candidate = structural_normalize_trait_inst_preserving_validity(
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
                        let updated_target = structural_normalize_trait_inst_preserving_validity(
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
                            value: NormalizeAnswer::BindsQueryVar,
                        }))
                    }
                    NormalizeAnswer::Resolved { ty, .. } => {
                        let updated_ref =
                            replace_assoc_ty(self.db, structural_trait_ref, inner, ty);
                        if self.type_depth_budget.exceeded(self.db, updated_ref) {
                            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
                        }
                        let updated_ref = structural_normalize_trait_ref_preserving_validity(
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
                pending,
                header_answer,
                force_binds_query_var,
                remaining_goals,
                assumptions: _,
                deferred_header,
            } => {
                let (is_undecided, assumptions) =
                    match self.unify_subgoal_answer(&mut table, answer, &rebase, false) {
                        Ok(result) => result,
                        Err(UnificationError::PendingDependency) => {
                            let SolverGoal::Trait(query) = rebase.goal() else {
                                unreachable!()
                            };
                            return Ok(self.continue_pending(
                                table,
                                remaining_goals,
                                query.assumptions,
                                super::PendingReason::Input,
                            ));
                        }
                        Err(_) => return Ok(Transition::Reject),
                    };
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
                    pending,
                    header_answer,
                    force_binds_query_var,
                    remaining_goals,
                    assumptions,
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
                    self.unify_subgoal_answer(&mut table, answer, &rebase, true)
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
            } => match self.unify_subgoal_answer(&mut table, answer, &rebase, true) {
                Err(_) => Transition::Reject,
                Ok((is_undecided, _)) => {
                    if saw_undecided
                        || is_undecided
                        || binds_query_var(self.db, &mut table, orig_trait_ref)
                    {
                        Transition::Answer(SolverAnswer::NormalizesTo(Solution {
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
        if let Some(stop) = &mut self.root_normalize_stop
            && *parent == stop.root
            && let Transition::Answer(SolverAnswer::NormalizesTo(sol)) = &transition
        {
            stop.record_answer(self.db, sol.value);
        }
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
    dependencies: Option<Vec<SolverGoal<'db>>>,
    answers: Vec<(
        tablesolve::TableId,
        SolverAnswer<'db>,
        Option<ResumeProvenance>,
    )>,
    predecessors: Vec<Option<ResumeProvenance>>,
    root_answer: Option<tablesolve::AnswerId>,
    root_table: Option<tablesolve::TableId>,
    root_children: Vec<ConsumerId>,
    suspended: Vec<Option<SuspendedGoal<'db>>>,
}

impl<'db> UnresolvedGoalObserver<'db> {
    /// Follow the admitted root answer back through the exact consumer
    /// resumptions that produced it, excluding rejected candidates.
    fn collect_witnesses(
        &self,
        root_answer: usize,
        nested: &NestedEvidence<'db>,
        db: &'db dyn HirAnalysisDb,
        out: &mut super::ProofEvidence<'db>,
    ) {
        let mut work = vec![root_answer];
        let mut seen = FxHashSet::default();
        while let Some(id) = work.pop() {
            if !seen.insert(id) {
                continue;
            }
            let (table, answer, mut step) = self.answers[id];
            let goal = self.dependencies.as_ref().expect("traced solve")[table.index()];
            if let Some(items) = nested.witnesses.get(&(goal, answer)) {
                out.witnesses.extend(items);
            }
            let normalization = |answer| match answer {
                NormalizeAnswer::Resolved {
                    source: NormalizeSource::Impl(item),
                    ..
                } => item,
                _ => None,
            };
            let item = match answer {
                SolverAnswer::Trait(TraitAnswer::Solved(sol)) => {
                    match sol.value.implementor.origin(db) {
                        ImplementorOrigin::Hir(item) => Some(item),
                        _ => None,
                    }
                }
                SolverAnswer::NormalizesTo(sol) => normalization(sol.value),
                SolverAnswer::NormalizeEither(sol) => normalization(sol.value.answer),
                SolverAnswer::Pending(_)
                | SolverAnswer::Trait(TraitAnswer::UndecidedProjection(_)) => None,
            };
            if let Some(item) = item {
                let mut bindings = Vec::new();
                let inst = match goal {
                    SolverGoal::Trait(q) => {
                        bindings.extend(
                            q.goal
                                .assoc_type_bindings(db)
                                .keys()
                                .map(|binding| binding.name),
                        );
                        let SolverAnswer::Trait(TraitAnswer::Solved(sol)) = answer else {
                            unreachable!()
                        };
                        sol.value.inst
                    }
                    SolverGoal::NormalizesTo(q) => {
                        bindings.push(q.name);
                        q.trait_ref.as_predicate(db)
                    }
                    SolverGoal::NormalizeEither(left, right) => {
                        let SolverAnswer::NormalizeEither(sol) = answer else {
                            unreachable!()
                        };
                        let q = match sol.value.side {
                            EitherSide::Left => left,
                            EitherSide::Right => right,
                        };
                        bindings.push(q.name);
                        q.trait_ref.as_predicate(db)
                    }
                };
                out.admit(db, item, inst, bindings);
            }
            while let Some(provenance) = step {
                work.push(provenance.answer.index());
                step = self.predecessors[provenance.consumer.index()];
            }
        }
    }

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
            Event::TableCreated { table_id, key, .. } => {
                self.root_table.get_or_insert(table_id);
                if let Some(goals) = &mut self.dependencies {
                    goals.push(key.value());
                }
            }
            Event::AnswerAdded {
                table_id,
                answer_id,
                answer,
                produced_by,
                ..
            } if self.dependencies.is_some() => {
                if self.root_table == Some(table_id)
                    && matches!(answer, SolverAnswer::Trait(TraitAnswer::Solved(_)))
                {
                    self.root_answer.get_or_insert(answer_id);
                }
                debug_assert_eq!(self.answers.len(), answer_id.index());
                self.answers.push((table_id, *answer, produced_by));
            }
            Event::Suspended {
                consumer_id,
                predecessor,
                parent_table_id,
                state,
                rebase,
                ..
            } => {
                if self.dependencies.is_some() {
                    debug_assert_eq!(self.predecessors.len(), consumer_id.index());
                    self.predecessors.push(predecessor);
                }
                self.record_suspension(consumer_id, predecessor, parent_table_id, state, rebase)
            }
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
    dependencies: Option<&mut super::ProofEvidence<'db>>,
) -> GoalSatisfiability<'db> {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = SolverGoal::Trait(query.extract_identity(&mut root_table));
    let budget = TypeDepthBudget::new(db, root_goal, None);
    solve_with_budget(
        db,
        origin_ingot,
        query,
        budget,
        0,
        FxHashSet::default(),
        dependencies,
    )
}

fn solve_with_budget<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    query: TraitQuery<'db>,
    type_depth_budget: TypeDepthBudget<'db>,
    nested_depth: usize,
    active_keys: FxHashSet<Key<'db>>,
    dependencies: Option<&mut super::ProofEvidence<'db>>,
) -> GoalSatisfiability<'db> {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = SolverGoal::Trait(query.extract_identity(&mut root_table));
    let mut context = TraitResolutionContext {
        db,
        origin_ingot,
        prepared_queries: FxHashMap::default(),
        target: None,
        type_depth_budget,
        normalize_work_remaining: PROJECTION_WORK_LIMIT,
        root_normalize_stop: None,
        nested_depth,
        nested_dependencies: dependencies.as_ref().map(|_| Default::default()),
        header_checks_remaining: if nested_depth == 0 {
            MAX_HEADER_SUBGOAL_CHECKS
        } else {
            0
        },
        active_keys,
        seen_candidate_states: FxHashSet::default(),
    };
    let mut observer = UnresolvedGoalObserver {
        dependencies: dependencies.as_ref().map(|_| Vec::new()),
        ..Default::default()
    };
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
    if let Some(reason) = report
        .answers
        .iter()
        .filter_map(|ans| ans.pending_reason())
        .max()
    {
        return GoalSatisfiability::PendingDependency(reason);
    }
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
            SolverAnswer::Pending(_) => unreachable!("pending answers handled above"),
            SolverAnswer::NormalizesTo(_) | SolverAnswer::NormalizeEither(..) => {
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

    // An open header check accepts any solved witness, even when several
    // substitutions are possible. Retain one complete proof for that case.
    if !solutions.is_empty()
        && let Some(out) = dependencies
    {
        observer.collect_witnesses(
            observer.root_answer.expect("solved root answer").index(),
            context.nested_dependencies.as_ref().expect("traced solve"),
            db,
            out,
        );
    }
    match (completion, solutions.len()) {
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
    }
}

pub(super) fn solve_normalize<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    query: Canonical<NormalizeQuery<'db>>,
    proof: Option<&mut super::ProofEvidence<'db>>,
) -> Solution<ProjectionStep<'db>> {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = SolverGoal::NormalizesTo(query.extract_identity(&mut root_table));
    let mut context = TraitResolutionContext::new_normalize(db, origin_ingot, root_goal, query);
    let options = ReportOptions::default().with_answerless(AnswerlessMode::Omit);
    let config = Config {
        scheduling: Scheduling::Fair,
        ..Config::default()
    };
    let mut observer = UnresolvedGoalObserver {
        dependencies: proof.as_ref().map(|_| Vec::new()),
        ..Default::default()
    };
    context.nested_dependencies = proof.as_ref().map(|_| Default::default());
    let report = match if proof.is_some() {
        solve_with_observer_and_options(&mut context, root_goal, config, options, &mut observer)
    } else {
        solve_with_options(&mut context, root_goal, config, options)
    } {
        Ok(report) => report,
        Err(never) => match never {},
    };

    if let Some(reason) = report
        .answers
        .iter()
        .filter_map(|ans| ans.pending_reason())
        .max()
    {
        return Solution {
            value: ProjectionStep::Resolved {
                ty: TyId::invalid(
                    db,
                    crate::analysis::ty::ty_def::InvalidCause::PendingDependency(reason, None),
                ),
                origin: None,
            },
        };
    }
    let hit_limit = matches!(
        report.completion,
        Completion::StepLimit { .. }
            | Completion::TableLimit { .. }
            | Completion::PendingWorkLimit { .. }
            | Completion::Adapter(StopReason::MaximumTypeDepth)
    );
    let has_var = query.flags(db).contains(TyFlags::HAS_VAR);

    let mut assumption_raw: Vec<(TyId<'db>, Option<ImplTrait<'db>>)> = Vec::new();
    let mut assumption_seen: FxHashSet<TyId<'db>> = FxHashSet::default();
    let mut callable_raw: Vec<(TyId<'db>, Option<ImplTrait<'db>>)> = Vec::new();
    let mut callable_seen: FxHashSet<TyId<'db>> = FxHashSet::default();
    let mut impl_dedup: FxHashMap<TyId<'db>, usize> = FxHashMap::default();
    let mut impl_raw: Vec<(TyId<'db>, Option<ImplTrait<'db>>)> = Vec::new();
    let mut saw_binds_query_var = false;

    for ans in report.answers {
        let SolverAnswer::NormalizesTo(sol) = ans else {
            unreachable!("NormalizesTo query only produces NormalizesTo answers");
        };
        match sol.value {
            NormalizeAnswer::BindsQueryVar => {
                saw_binds_query_var = true;
            }
            NormalizeAnswer::Resolved { ty, source } => match source {
                NormalizeSource::Assumption => {
                    if assumption_seen.insert(ty) {
                        assumption_raw.push((ty, None));
                    }
                }
                NormalizeSource::Callable => {
                    if callable_seen.insert(ty) {
                        callable_raw.push((ty, None));
                    }
                }
                NormalizeSource::Impl(origin) => {
                    if let Some(&idx) = impl_dedup.get(&ty) {
                        if impl_raw[idx].1.is_none() {
                            impl_raw[idx].1 = origin;
                        }
                    } else {
                        let idx = impl_raw.len();
                        impl_dedup.insert(ty, idx);
                        impl_raw.push((ty, origin));
                    }
                }
            },
        }
    }

    let q = query.value();
    if !assumption_raw.is_empty() {
        let dedup =
            dedup_normalized_answers(db, &assumption_raw, q.scope, q.assumptions, q.resolve_impls);
        return if dedup.len() == 1 {
            Solution {
                value: ProjectionStep::Resolved {
                    ty: dedup[0].0,
                    origin: None,
                },
            }
        } else {
            Solution {
                value: ProjectionStep::Unresolved,
            }
        };
    }

    if !callable_raw.is_empty() {
        let dedup =
            dedup_normalized_answers(db, &callable_raw, q.scope, q.assumptions, q.resolve_impls);
        return if dedup.len() == 1 {
            Solution {
                value: ProjectionStep::Resolved {
                    ty: dedup[0].0,
                    origin: None,
                },
            }
        } else {
            Solution {
                value: ProjectionStep::Unresolved,
            }
        };
    }

    if saw_binds_query_var {
        return Solution {
            value: ProjectionStep::Unresolved,
        };
    }

    if hit_limit {
        return Solution {
            value: if impl_raw.is_empty() && !has_var {
                ProjectionStep::Limit
            } else {
                ProjectionStep::Unresolved
            },
        };
    }

    let dedup = dedup_normalized_answers(db, &impl_raw, q.scope, q.assumptions, q.resolve_impls);
    if dedup.len() == 1 {
        if let Some(proof) = proof {
            // Equal normalized types can have different proofs. Follow one
            // admitted answer for the chosen origin, never a rejected branch.
            let index = observer
                .answers
                .iter()
                .position(|(table, answer, _)| {
                    let SolverAnswer::NormalizesTo(sol) = answer else {
                        return false;
                    };
                    Some(*table) == observer.root_table
                        && matches!(
                            sol.value,
                            NormalizeAnswer::Resolved { source: NormalizeSource::Impl(origin), .. }
                                if origin == dedup[0].1
                        )
                })
                .expect("selected normalization answer");
            observer.collect_witnesses(
                index,
                context.nested_dependencies.as_ref().expect("traced solve"),
                db,
                proof,
            );
        }
        Solution {
            value: ProjectionStep::Resolved {
                ty: dedup[0].0,
                origin: dedup[0].1,
            },
        }
    } else {
        Solution {
            value: ProjectionStep::Unresolved,
        }
    }
}

pub(super) fn has_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::hir_def::IngotView<'db>,
    query: TraitQuery<'db>,
    target: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch,
) -> TargetSolutionStatus {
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
    if report
        .answers
        .iter()
        .any(|ans| ans.pending_reason().is_some())
    {
        return TargetSolutionStatus::Incomplete;
    }
    let saw_undecided = report.answers.iter().any(|ans| {
        matches!(
            ans,
            SolverAnswer::Trait(TraitAnswer::UndecidedProjection(_))
        )
    });
    match report.completion {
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
    }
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
}
