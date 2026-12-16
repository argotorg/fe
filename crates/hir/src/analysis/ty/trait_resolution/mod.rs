use super::{
    binder::Binder,
    canonical::{Canonical, Canonicalized, Solution},
    const_expr::ConstExpr,
    const_ty::ConstTyData,
    fold::TyFoldable,
    normalize::{normalize_from_assumptions, normalize_ty},
    trait_def::{TraitInstId, TraitRefId},
    ty_def::{AssocTy, BorrowKind, Kind, ShapeMode, TyData, TyFlags, TyId},
    visitor::{TyVisitable, TyVisitor, collect_flags, walk_ty},
};
use crate::analysis::semantic::{Escape, EvidenceSink};
use crate::analysis::{
    HirAnalysisDb,
    semantic::{ConstRepr, SemConstId, SemConstValue, sem_const_ty},
    ty::{
        trait_resolution::{
            constraint::ty_constraints,
            table_solver::{
                TargetSolutionMatch, TargetSolutionStatus, has_solution, solve, solve_normalize,
            },
        },
        unify::UnificationTable,
    },
};
use crate::{
    Ingot,
    hir_def::{
        GenericArg, HirIngot, IdentId, ImplTrait, ModeMarker, PathId, TraitRefId as HirTraitRefId,
        TypeId, TypeKind, scope_graph::ScopeId,
    },
};
use candidates::SelectedImpl;
use common::indexmap::IndexSet;
use constraint::collect_constraints;
use rustc_hash::FxHashSet;
use salsa::SalsaValue;

pub(crate) mod candidates;
pub(crate) mod constraint;
mod table_solver;

pub(crate) use table_solver::answering_assumption;

pub(crate) const TRAIT_SOLVER_ROOT_ANSWER_LIMIT: usize = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct TraitSolverQuery<'db> {
    pub goal: TraitInstId<'db>,
    pub assumptions: PredicateListId<'db>,
    /// Select an implementation at this goal; obligations still use assumptions.
    pub require_impl: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct NormalizeQuery<'db> {
    pub trait_ref: TraitRefId<'db>,
    pub name: IdentId<'db>,
    pub mode: Option<ShapeMode>,
    pub scope: ScopeId<'db>,
    pub assumptions: PredicateListId<'db>,
    pub resolve_impls: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum EitherSide {
    Left,
    Right,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct EitherNormalizeAnswer<'db> {
    pub side: EitherSide,
    pub answer: NormalizeAnswer<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum SolverGoal<'db> {
    Trait(TraitSolverQuery<'db>),
    NormalizesTo(NormalizeQuery<'db>),
    NormalizeEither(NormalizeQuery<'db>, NormalizeQuery<'db>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum NormalizeSource<'db> {
    Assumption,
    Callable,
    Impl(Option<ImplTrait<'db>>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum NormalizeAnswer<'db> {
    Resolved {
        ty: TyId<'db>,
        source: NormalizeSource<'db>,
    },
    BindsQueryVar,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum ProjectionStep<'db> {
    Resolved {
        ty: TyId<'db>,
        origin: Option<ImplTrait<'db>>,
    },
    Unresolved,
    Limit,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct CanonicalSolverGoal<'db> {
    raw: SolverGoal<'db>,
    canonical: Canonical<SolverGoal<'db>>,
    original: Canonicalized<'db, SolverGoal<'db>>,
}

impl<'db> CanonicalSolverGoal<'db> {
    pub(crate) fn from_goal(db: &'db dyn HirAnalysisDb, raw: SolverGoal<'db>) -> Self {
        let original = Canonicalized::new(db, raw);
        Self {
            raw,
            canonical: original.canonical(),
            original,
        }
    }

    pub(crate) fn goal(&self) -> SolverGoal<'db> {
        self.raw
    }

    pub(crate) fn canonical(&self) -> Canonical<SolverGoal<'db>> {
        self.canonical
    }

    pub(crate) fn extract_solution<S, U>(
        &self,
        table: &mut crate::analysis::ty::unify::UnificationTableBase<'db, S>,
        solution: Solution<U>,
    ) -> U
    where
        S: crate::analysis::ty::unify::UnificationStore<'db>,
        U: TyFoldable<'db> + SalsaValue,
    {
        self.original.extract_solution(table, solution)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CanonicalGoalQuery<'db> {
    raw: TraitSolverQuery<'db>,
    canonical: Canonical<TraitSolverQuery<'db>>,
    original: Canonicalized<'db, TraitSolverQuery<'db>>,
}

impl<'db> CanonicalGoalQuery<'db> {
    pub fn new(
        db: &'db dyn HirAnalysisDb,
        goal: TraitInstId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> Self {
        Self::from_query(
            db,
            TraitSolverQuery {
                goal,
                assumptions: assumptions.extend_all_bounds(db),
                require_impl: false,
            },
        )
    }

    pub fn from_query(db: &'db dyn HirAnalysisDb, raw: TraitSolverQuery<'db>) -> Self {
        let original = Canonicalized::new(db, raw);
        Self {
            raw,
            canonical: original.canonical(),
            original,
        }
    }

    pub fn goal(&self) -> TraitInstId<'db> {
        self.raw.goal
    }

    pub fn assumptions(&self) -> PredicateListId<'db> {
        self.raw.assumptions
    }

    pub fn canonical(&self) -> Canonical<TraitSolverQuery<'db>> {
        self.canonical
    }

    pub fn extract_solution<S, U>(
        &self,
        table: &mut crate::analysis::ty::unify::UnificationTableBase<'db, S>,
        solution: Solution<U>,
    ) -> U
    where
        S: crate::analysis::ty::unify::UnificationStore<'db>,
        U: TyFoldable<'db> + SalsaValue,
    {
        self.original.extract_solution(table, solution)
    }

    pub fn extract_subgoal<S>(
        &self,
        table: &mut crate::analysis::ty::unify::UnificationTableBase<'db, S>,
        solution: Solution<TraitInstId<'db>>,
    ) -> TraitInstId<'db>
    where
        S: crate::analysis::ty::unify::UnificationStore<'db>,
    {
        self.extract_solution(table, solution)
    }
}

#[derive(Debug, Clone)]
pub enum Selection<T> {
    Unique(T),
    Ambiguous(IndexSet<T>),
    NotFound,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct TraitSolveCx<'db> {
    origin_ingot: Ingot<'db>,
    assumptions: PredicateListId<'db>,
}

impl<'db> TraitSolveCx<'db> {
    pub fn new(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> Self {
        Self {
            origin_ingot: scope.ingot(db),
            assumptions: PredicateListId::empty_list(db),
        }
    }

    pub fn with_assumptions(self, assumptions: PredicateListId<'db>) -> Self {
        Self {
            assumptions,
            ..self
        }
    }

    pub fn assumptions(self) -> PredicateListId<'db> {
        self.assumptions
    }

    pub(crate) fn origin_ingot(self) -> Ingot<'db> {
        self.origin_ingot
    }

    pub(crate) fn select_impl(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> Selection<SelectedImpl<'db>> {
        let scope = self.normalization_scope_for_trait_inst(db, inst);
        let inst = normalize_trait_inst_preserving_validity(db, inst, scope, self.assumptions);
        // An assumption proves a bound; it is not a second implementation.
        // Keep inference goals on the ordinary proof query: an assumption may
        // select a different substitution from the implementations in scope.
        let result = if inst.args(db).iter().any(|ty| ty.has_var(db))
            || inst
                .assoc_type_bindings(db)
                .values()
                .any(|ty| ty.has_var(db))
        {
            is_goal_satisfiable(db, self, inst)
        } else {
            let query = CanonicalGoalQuery::from_query(
                db,
                TraitSolverQuery {
                    goal: inst,
                    assumptions: self.assumptions.extend_all_bounds(db),
                    require_impl: true,
                },
            );
            match is_goal_query_satisfiable(db, self, &query) {
                // A bound with no provable implementation can still be supplied
                // by the caller. Incomplete searches cannot establish this.
                GoalSatisfiability::UnSat(_) => is_goal_satisfiable(db, self, inst),
                result => result,
            }
        };
        match result {
            GoalSatisfiability::Satisfied(solution) => {
                Selection::Unique(solution.value.implementor)
            }
            GoalSatisfiability::NeedsConfirmation { solutions, .. } => {
                Selection::Ambiguous(solutions.iter().map(|s| s.value.implementor).collect())
            }
            GoalSatisfiability::ContainsInvalid | GoalSatisfiability::UnSat(_) => {
                Selection::NotFound
            }
        }
    }

    pub(crate) fn search_ingots_for_trait_inst(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> (Ingot<'db>, Option<Ingot<'db>>) {
        Self::search_ingots_for_trait_inst_with_origin(db, self.origin_ingot, inst)
    }

    pub(crate) fn search_ingots_for_trait_inst_with_origin(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: Ingot<'db>,
        inst: TraitInstId<'db>,
    ) -> (Ingot<'db>, Option<Ingot<'db>>) {
        let trait_ingot = inst.def(db).ingot(db);
        let self_ty = inst.self_ty(db);
        let self_ingot = self_ty.ingot(db).or_else(|| {
            // For projection `Self` types that still don't yield an ingot (e.g. all-trait-param
            // args), fall back to other trait arguments as a best-effort proxy.
            match self_ty.data(db) {
                TyData::AssocTy(_) | TyData::QualifiedTy(_) => {
                    inst.args(db).iter().skip(1).find_map(|ty| ty.ingot(db))
                }
                _ => None,
            }
        });

        let primary = self_ingot.unwrap_or(origin_ingot);
        if primary == trait_ingot {
            (primary, None)
        } else {
            (primary, Some(trait_ingot))
        }
    }

    pub(crate) fn normalization_scope_for_trait_inst(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> ScopeId<'db> {
        Self::normalization_scope_for_trait_inst_with_origin(db, self.origin_ingot, inst)
    }

    pub(crate) fn normalization_scope_for_trait_inst_with_origin(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: Ingot<'db>,
        inst: TraitInstId<'db>,
    ) -> ScopeId<'db> {
        let norm_ingot = inst
            .self_ty(db)
            .ingot(db)
            .or_else(|| inst.args(db).iter().find_map(|ty| ty.ingot(db)))
            .unwrap_or(origin_ingot);
        norm_ingot.root_mod(db).scope()
    }

    pub(crate) fn origin_scope(self, db: &'db dyn HirAnalysisDb) -> ScopeId<'db> {
        self.origin_ingot.root_mod(db).scope()
    }
}

pub(crate) fn normalize_trait_inst_preserving_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> TraitInstId<'db> {
    let normalized = inst.normalize(db, scope, assumptions);
    let original_has_invalid = inst.args(db).iter().copied().any(|ty| ty.has_invalid(db))
        || inst
            .assoc_type_bindings(db)
            .values()
            .copied()
            .any(|ty| ty.has_invalid(db));
    let normalized_has_invalid = normalized
        .args(db)
        .iter()
        .copied()
        .any(|ty| ty.has_invalid(db))
        || normalized
            .assoc_type_bindings(db)
            .values()
            .copied()
            .any(|ty| ty.has_invalid(db));
    if !original_has_invalid && normalized_has_invalid {
        inst
    } else {
        normalized
    }
}

#[salsa::tracked(
    cycle_initial = is_query_satisfiable_cycle_initial,
    cycle_fn = is_query_satisfiable_cycle_fn
)]
fn is_query_satisfiable<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: Ingot<'db>,
    query: Canonical<TraitSolverQuery<'db>>,
) -> GoalSatisfiability<'db> {
    if query.flags(db).contains(TyFlags::HAS_INVALID) {
        return GoalSatisfiability::ContainsInvalid;
    };

    solve(db, origin_ingot, query)
}

fn is_query_satisfiable_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _origin_ingot: Ingot<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
) -> GoalSatisfiability<'db> {
    // A cycle can arise while collecting an impl whose constraints contain an associated-type
    // projection: resolving the projection needs the trait environment that is currently being
    // assembled for the outer goal. Treat the incomplete pass as ambiguous so callers keep the
    // candidate alive; the next fixpoint iteration can decide it once impl collection converges.
    GoalSatisfiability::NeedsConfirmation {
        solutions: IndexSet::default(),
        completion: TraitSolveCompletion::Cycle,
    }
}

fn is_query_satisfiable_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &GoalSatisfiability<'db>,
    value: GoalSatisfiability<'db>,
    _origin_ingot: Ingot<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
) -> GoalSatisfiability<'db> {
    if cycle.iteration() >= 8
        && matches!(
            last,
            GoalSatisfiability::UnSat(_) | GoalSatisfiability::NeedsConfirmation { .. }
        )
    {
        last.clone()
    } else {
        value
    }
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = normalize_projection_step_cycle_initial,
    cycle_fn = normalize_projection_step_cycle_fn
)]
fn normalize_projection_step_query<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: Ingot<'db>,
    query: Canonical<NormalizeQuery<'db>>,
) -> Solution<ProjectionStep<'db>> {
    if collect_flags(db, query.value().trait_ref).contains(TyFlags::HAS_INVALID) {
        return Solution {
            value: ProjectionStep::Unresolved,
        };
    }

    solve_normalize(db, origin_ingot, query)
}

fn normalize_projection_step_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _origin_ingot: Ingot<'db>,
    _query: Canonical<NormalizeQuery<'db>>,
) -> Solution<ProjectionStep<'db>> {
    Solution {
        value: ProjectionStep::Unresolved,
    }
}

fn normalize_projection_step_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &Solution<ProjectionStep<'db>>,
    value: Solution<ProjectionStep<'db>>,
    _origin_ingot: Ingot<'db>,
    _query: Canonical<NormalizeQuery<'db>>,
) -> Solution<ProjectionStep<'db>> {
    if cycle.iteration() >= 8 && matches!(last.value, ProjectionStep::Unresolved) {
        Solution {
            value: ProjectionStep::Unresolved,
        }
    } else {
        value
    }
}

pub(crate) fn normalize_projection_step<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    assoc: &AssocTy<'db>,
    scope: ScopeId<'db>,
    resolve_impls: bool,
) -> ProjectionStep<'db> {
    let assumptions = if resolve_impls {
        solve_cx.assumptions().extend_all_bounds(db)
    } else {
        solve_cx.assumptions()
    };
    let query = NormalizeQuery {
        trait_ref: assoc.trait_,
        name: assoc.name,
        mode: assoc.mode,
        scope: scope.ingot(db).root_mod(db).scope(),
        assumptions,
        resolve_impls,
    };
    let canonicalized = Canonicalized::new(db, query);
    let sol =
        normalize_projection_step_query(db, solve_cx.origin_ingot(), canonicalized.canonical());
    let mut table = UnificationTable::new(db);
    canonicalized.extract_solution(&mut table, sol)
}

#[salsa::tracked(
    returns(copy),
    cycle_initial=query_has_solution_cycle_initial,
    cycle_fn=query_has_solution_cycle_fn
)]
fn query_has_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: Ingot<'db>,
    query: Canonical<TraitSolverQuery<'db>>,
    target: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch,
) -> TargetSolutionStatus {
    if query.flags(db).contains(TyFlags::HAS_INVALID) {
        return TargetSolutionStatus::NotFound;
    }
    has_solution(db, origin_ingot, query, target, relation)
}

fn query_has_solution_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _origin_ingot: Ingot<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
    _target: Canonical<TraitInstId<'db>>,
    _relation: TargetSolutionMatch,
) -> TargetSolutionStatus {
    TargetSolutionStatus::Incomplete
}

#[allow(clippy::too_many_arguments)]
fn query_has_solution_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &TargetSolutionStatus,
    value: TargetSolutionStatus,
    _origin_ingot: Ingot<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
    _target: Canonical<TraitInstId<'db>>,
    _relation: TargetSolutionMatch,
) -> TargetSolutionStatus {
    if cycle.iteration() >= 8 && *last != value {
        TargetSolutionStatus::Incomplete
    } else {
        value
    }
}

pub(crate) fn goal_query_has_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
    target: Canonical<TraitInstId<'db>>,
) -> bool {
    matches!(
        query_has_solution(
            db,
            solve_cx.origin_ingot(),
            query.canonical(),
            target,
            TargetSolutionMatch::Equal,
        ),
        TargetSolutionStatus::Found
    )
}

pub(crate) fn goal_query_has_no_distinct_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
    target: Canonical<TraitInstId<'db>>,
) -> bool {
    matches!(
        query_has_solution(
            db,
            solve_cx.origin_ingot(),
            query.canonical(),
            target,
            TargetSolutionMatch::NotEqual,
        ),
        TargetSolutionStatus::NotFound
    )
}

pub fn is_goal_query_satisfiable<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
) -> GoalSatisfiability<'db> {
    is_query_satisfiable(db, solve_cx.origin_ingot(), query.canonical()).clone()
}

pub fn is_goal_satisfiable<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> GoalSatisfiability<'db> {
    let query = CanonicalGoalQuery::new(db, goal, solve_cx.assumptions());
    is_goal_query_satisfiable(db, solve_cx, &query)
}

/// Whether `goal` holds. Answers to a goal without inference variables are
/// proofs of the one instance, so several of them, as an impl and an
/// assumption restating its bound give, still decide it; with variables they
/// may be different instances.
pub fn goal_holds<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> bool {
    match is_goal_satisfiable(db, solve_cx, goal) {
        GoalSatisfiability::Satisfied(_) => true,
        GoalSatisfiability::NeedsConfirmation { solutions, .. } => {
            !solutions.is_empty() && !goal.args(db).iter().any(|ty| ty.has_var(db))
        }
        GoalSatisfiability::ContainsInvalid | GoalSatisfiability::UnSat(_) => false,
    }
}

/// Checks if the given type is well-formed, i.e., the arguments of the given
/// type applications satisfies the constraints under the given assumptions.
#[salsa::tracked(
    returns(copy),
    cycle_initial = check_ty_wf_cycle_initial,
    cycle_fn = check_ty_wf_cycle_fn
)]
pub(crate) fn check_ty_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    ty: TyId<'db>,
) -> WellFormedness<'db> {
    // Check the arguments and the structural content of the application base
    // (projections and const expressions).
    let (base, args) = ty.decompose_ty_app(db);
    for &arg in args {
        let wf = check_ty_wf(db, solve_cx, arg);
        if !wf.is_wf() {
            return wf;
        }
    }
    match base.data(db) {
        TyData::AssocTy(assoc) => {
            let wf = check_projected_trait_use_wf(db, solve_cx, assoc.trait_.as_predicate(db));
            if !wf.is_wf() {
                return wf;
            }
        }
        TyData::QualifiedTy(inst) => {
            let wf = check_projected_trait_use_wf(db, solve_cx, *inst);
            if !wf.is_wf() {
                return wf;
            }
        }
        TyData::ConstTy(const_ty) => {
            let wf = check_const_ty_wf(db, solve_cx, *const_ty);
            if !wf.is_wf() {
                return wf;
            }
        }
        TyData::TyApp(..)
        | TyData::TyVar(_)
        | TyData::TyParam(_)
        | TyData::TyBase(_)
        | TyData::Never
        | TyData::Invalid(_) => {}
    }

    if ty.is_star_kind(db) && matches!(base.data(db), TyData::AssocTy(_)) {
        let normalized = normalize_ty(
            db,
            ty,
            solve_cx.origin_scope(db),
            solve_cx.assumptions().extend_all_bounds(db),
        );
        return check_goals_wf(db, solve_cx, ty_constraints(db, normalized).list(db));
    }

    check_goals_wf(db, solve_cx, type_requirement_goals(db, ty).list(db))
}

/// The constraints a type application can already prove, before any
/// missing arguments are supplied. Used by both checking and charging.
pub(crate) fn type_requirement_goals<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> PredicateListId<'db> {
    let constraints = ty_constraints(db, ty);
    if matches!(ty.kind(db), Kind::Abs(_) | Kind::ConstAbs(_)) {
        // `ty_constraints` fills missing parameters of a partial application
        // with inference variables; skip goals mentioning an inference var
        // and check the concrete goals for the supplied arguments.
        let goals: Vec<_> = constraints
            .list(db)
            .iter()
            .copied()
            .filter(|&goal| !collect_flags(db, goal).contains(TyFlags::HAS_VAR))
            .collect();
        PredicateListId::new(db, goals)
    } else {
        constraints
    }
}

/// A well-formedness check that re-enters itself (for example through an
/// impl or constraint whose own header mentions the same type) is
/// provisionally well formed until the fixpoint settles.
fn check_ty_wf_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _solve_cx: TraitSolveCx<'db>,
    _ty: TyId<'db>,
) -> WellFormedness<'db> {
    WellFormedness::WellFormed
}

/// Keeps an oscillating ill-formed cycle from toggling back to `WellFormed`
/// past the bounded fixpoint window, while leaving normal multi-round
/// convergence (such as impl-env assembly) unconstrained on early iterations.
fn wf_cycle_fn<'db>(
    cycle: &salsa::Cycle,
    last: &WellFormedness<'db>,
    value: WellFormedness<'db>,
) -> WellFormedness<'db> {
    if cycle.iteration() >= 8 && !last.is_wf() {
        *last
    } else {
        value
    }
}

fn check_ty_wf_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &WellFormedness<'db>,
    value: WellFormedness<'db>,
    _solve_cx: TraitSolveCx<'db>,
    _ty: TyId<'db>,
) -> WellFormedness<'db> {
    wf_cycle_fn(cycle, last, value)
}

/// Whether `goals`, the bounds that a use of a declaration instantiates, hold
/// under the assumptions of `solve_cx`: the first that does not, with its
/// associated types normalized, makes the use ill-formed.
pub(crate) fn check_goals_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goals: &[TraitInstId<'db>],
) -> WellFormedness<'db> {
    let scope = solve_cx.origin_scope(db);
    goals
        .iter()
        .find_map(|&goal| {
            unsatisfied_goal(
                db,
                solve_cx,
                goal.normalize(db, scope, solve_cx.assumptions()),
            )
        })
        .unwrap_or(WellFormedness::WellFormed)
}

fn check_const_ty_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    const_ty: super::const_ty::ConstTyId<'db>,
) -> WellFormedness<'db> {
    let wf = check_ty_wf(db, solve_cx, const_ty.ty(db));
    if !wf.is_wf() {
        return wf;
    }

    match const_ty.data(db) {
        ConstTyData::Computation { description, .. } => {
            // TODO(S7): thread to the result of this query
            let mut sink = EvidenceSink::escape(Escape::Unthreaded);
            let evaluated = const_ty.evaluate_into(db, &mut sink, Some(description.ty()));
            if evaluated != const_ty {
                return check_ty_wf(db, solve_cx, TyId::const_ty(db, evaluated));
            }
            if let ConstRepr::Term(term) = description.repr() {
                return check_ty_wf(db, solve_cx, TyId::const_ty(db, *term));
            }
        }
        ConstTyData::Value(value) => return check_sem_const_wf(db, solve_cx, value.value()),
        ConstTyData::Description(value) => return check_sem_const_wf(db, solve_cx, *value),
        ConstTyData::Abstract(expr, _) => {
            let wf = check_const_expr_wf(db, solve_cx, *expr);
            if !wf.is_wf() {
                return wf;
            }
        }
        ConstTyData::TyVar(..)
        | ConstTyData::TyParam(..)
        | ConstTyData::Invalid(..)
        | ConstTyData::UnEvaluated { .. } => {}
    }

    WellFormedness::WellFormed
}

fn check_sem_const_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    value: SemConstId<'db>,
) -> WellFormedness<'db> {
    match value.value(db) {
        SemConstValue::Description(term) => check_ty_wf(db, solve_cx, TyId::const_ty(db, *term)),
        SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => {
            for child in elems.iter().copied() {
                let wf = check_ty_wf(db, solve_cx, sem_const_ty(db, child));
                if !wf.is_wf() {
                    return wf;
                }
                let wf = check_sem_const_wf(db, solve_cx, child);
                if !wf.is_wf() {
                    return wf;
                }
            }
            WellFormedness::WellFormed
        }
        SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => {
            for child in fields.iter().copied() {
                let wf = check_ty_wf(db, solve_cx, sem_const_ty(db, child));
                if !wf.is_wf() {
                    return wf;
                }
                let wf = check_sem_const_wf(db, solve_cx, child);
                if !wf.is_wf() {
                    return wf;
                }
            }
            WellFormedness::WellFormed
        }
        SemConstValue::Unit | SemConstValue::Scalar { .. } => WellFormedness::WellFormed,
    }
}

fn check_const_expr_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    expr: super::const_expr::ConstExprId<'db>,
) -> WellFormedness<'db> {
    struct TyCollector<'db> {
        db: &'db dyn HirAnalysisDb,
        tys: Vec<TyId<'db>>,
    }

    impl<'db> TyVisitor<'db> for TyCollector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            self.tys.push(ty);
        }
    }

    match expr.data(db) {
        ConstExpr::Invocation(invocation) => {
            let mut collector = TyCollector {
                db,
                tys: Vec::new(),
            };
            invocation.key.visit_with(&mut collector);
            invocation.args.visit_with(&mut collector);
            for ty in collector.tys {
                let wf = check_ty_wf(db, solve_cx, ty);
                if !wf.is_wf() {
                    return wf;
                }
            }
        }
        ConstExpr::ArithBinOp { lhs, rhs, .. }
        | ConstExpr::Compare { lhs, rhs, .. }
        | ConstExpr::ArrayRepeat {
            value: lhs,
            len: rhs,
        }
        | ConstExpr::ArrayIndex {
            array: lhs,
            index: rhs,
        } => {
            for ty in [*lhs, *rhs] {
                let wf = check_ty_wf(db, solve_cx, ty);
                if !wf.is_wf() {
                    return wf;
                }
            }
        }
        ConstExpr::Select {
            cond,
            then,
            otherwise,
        } => {
            for ty in [*cond, *then, *otherwise] {
                let wf = check_ty_wf(db, solve_cx, ty);
                if !wf.is_wf() {
                    return wf;
                }
            }
        }
        ConstExpr::UnOp { expr, .. } | ConstExpr::Field { value: expr, .. } => {
            let wf = check_ty_wf(db, solve_cx, *expr);
            if !wf.is_wf() {
                return wf;
            }
        }
        ConstExpr::Cast { expr, to } => {
            for ty in [*expr, *to] {
                let wf = check_ty_wf(db, solve_cx, ty);
                if !wf.is_wf() {
                    return wf;
                }
            }
        }
        ConstExpr::TraitConst(assoc) => {
            let wf = check_projected_trait_use_wf(db, solve_cx, assoc.inst());
            if !wf.is_wf() {
                return wf;
            }
        }
        ConstExpr::InherentConst(use_) => {
            let wf = check_ty_wf(db, solve_cx, use_.receiver_ty());
            if !wf.is_wf() {
                return wf;
            }
        }
    }

    WellFormedness::WellFormed
}

fn check_projected_trait_use_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
) -> WellFormedness<'db> {
    for &arg in inst.args(db) {
        let wf = check_ty_wf(db, solve_cx, arg);
        if !wf.is_wf() {
            return wf;
        }
    }
    for &ty in inst.assoc_type_bindings(db).values() {
        let wf = check_ty_wf(db, solve_cx, ty);
        if !wf.is_wf() {
            return wf;
        }
    }

    unsatisfied_goal(db, solve_cx, inst).unwrap_or(WellFormedness::WellFormed)
}

fn unsatisfied_goal<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> Option<WellFormedness<'db>> {
    let assumptions = solve_cx.assumptions();
    let mut table = UnificationTable::new(db);
    let query = CanonicalGoalQuery::new(db, goal, assumptions);
    if let GoalSatisfiability::UnSat(subgoal) = is_goal_query_satisfiable(db, solve_cx, &query) {
        let subgoal = subgoal.map(|subgoal| query.extract_subgoal(&mut table, subgoal));
        Some(WellFormedness::IllFormed { goal, subgoal })
    } else {
        None
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, SalsaValue)]
pub(crate) enum WellFormedness<'db> {
    WellFormed,
    IllFormed {
        goal: TraitInstId<'db>,
        subgoal: Option<TraitInstId<'db>>,
    },
}

impl<'db> WellFormedness<'db> {
    pub(crate) fn is_wf(self) -> bool {
        matches!(self, WellFormedness::WellFormed)
    }

    /// The diagnostic that reports an ill-formed use at `span`: an unsatisfied
    /// bound, with the unsatisfied subgoal if `with_subgoal`.
    pub(crate) fn diag(
        self,
        span: crate::span::DynLazySpan<'db>,
        with_subgoal: bool,
    ) -> Option<super::diagnostics::TyDiagCollection<'db>> {
        match self {
            WellFormedness::WellFormed => None,
            WellFormedness::IllFormed { goal, subgoal } => Some(
                super::diagnostics::TraitConstraintDiag::TraitBoundNotSat {
                    span,
                    primary_goal: goal,
                    unsat_subgoal: subgoal.filter(|_| with_subgoal),
                    required_by: None,
                }
                .into(),
            ),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(super) enum TraitInstWfMode {
    All,
    Requirements { explicit_args: usize },
    RequirementsWithoutSelf { explicit_args: usize },
}

impl TraitInstWfMode {
    /// Source parameter index and argument, in checking order. The subject
    /// and associated bindings have no positional source parameter.
    pub(super) fn arguments<'db>(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> impl Iterator<Item = (Option<usize>, TyId<'db>)> {
        let positional = inst
            .args(db)
            .iter()
            .enumerate()
            .filter_map(move |(idx, &ty)| {
                let required = match self {
                    Self::All => true,
                    Self::Requirements { explicit_args }
                    | Self::RequirementsWithoutSelf { explicit_args } => {
                        (idx > 0 || self.with_self()) && (idx > explicit_args || ty.is_const_ty(db))
                    }
                };
                required.then_some((idx.checked_sub(1), ty))
            });
        positional.chain(
            inst.assoc_type_bindings(db)
                .values()
                .copied()
                .filter(move |ty| self.with_args() || ty.is_const_ty(db))
                .map(|ty| (None, ty)),
        )
    }

    pub(super) fn with_self(self) -> bool {
        matches!(self, Self::All | Self::Requirements { .. })
    }

    fn with_args(self) -> bool {
        matches!(self, Self::All)
    }
}

pub(crate) fn explicit_trait_path_arg_count<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
) -> usize {
    path.generic_args(db)
        .data(db)
        .iter()
        .filter(|arg| matches!(arg, GenericArg::Type(_) | GenericArg::Const(_)))
        .count()
}

pub(crate) fn explicit_trait_ref_arg_count<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_ref: HirTraitRefId<'db>,
) -> usize {
    trait_ref
        .path(db)
        .to_opt()
        .map_or(0, |path| explicit_trait_path_arg_count(db, path))
}

pub(crate) fn explicit_trait_ty_arg_count<'db>(
    db: &'db dyn HirAnalysisDb,
    mut ty: TypeId<'db>,
) -> usize {
    while let TypeKind::Mode(_, inner) = ty.data(db) {
        let Some(inner) = inner.to_opt() else {
            return 0;
        };
        ty = inner;
    }
    match ty.data(db) {
        TypeKind::Path(path) => path
            .to_opt()
            .map_or(0, |path| explicit_trait_path_arg_count(db, path)),
        _ => 0,
    }
}

/// Checks if the given trait instance are well-formed, i.e., the arguments of
/// the trait satisfies all constraints under the given assumptions.
pub(crate) fn check_trait_inst_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    trait_inst: TraitInstId<'db>,
) -> WellFormedness<'db> {
    trait_inst_wf(db, solve_cx, trait_inst, TraitInstWfMode::All)
}

/// What a written bound's trait requires of its arguments. An explicitly
/// written type argument's own bounds are checked where it is written
/// (`written_type_bounds`), as any written type's are; defaulted type
/// arguments (which are completed only at this use site) and const arguments
/// are checked here.
pub(crate) fn check_trait_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    trait_inst: TraitInstId<'db>,
    explicit_args: usize,
) -> WellFormedness<'db> {
    trait_inst_wf(
        db,
        solve_cx,
        trait_inst,
        TraitInstWfMode::Requirements { explicit_args },
    )
}

/// [`check_trait_requirements`] for a bound whose `Self` stands for a type not
/// known where it is written, as an associated type's bound, an effect key's
/// trait or a trait's own `where Self:` bound: the trait's requirements that
/// mention that `Self`, once instantiated, fall to what provides it.
pub(crate) fn check_trait_requirements_without_self<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    trait_inst: TraitInstId<'db>,
    explicit_args: usize,
) -> WellFormedness<'db> {
    trait_inst_wf(
        db,
        solve_cx,
        trait_inst,
        TraitInstWfMode::RequirementsWithoutSelf { explicit_args },
    )
}

/// A trait-instance well-formedness check that re-enters itself is
/// provisionally well formed until the fixpoint settles, matching
/// [`check_ty_wf_cycle_initial`].
fn trait_inst_wf_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _solve_cx: TraitSolveCx<'db>,
    _trait_inst: TraitInstId<'db>,
    _mode: TraitInstWfMode,
) -> WellFormedness<'db> {
    WellFormedness::WellFormed
}

fn trait_inst_wf_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &WellFormedness<'db>,
    value: WellFormedness<'db>,
    _solve_cx: TraitSolveCx<'db>,
    _trait_inst: TraitInstId<'db>,
    _mode: TraitInstWfMode,
) -> WellFormedness<'db> {
    wf_cycle_fn(cycle, last, value)
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = trait_inst_wf_cycle_initial,
    cycle_fn = trait_inst_wf_cycle_fn
)]
fn trait_inst_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    trait_inst: TraitInstId<'db>,
    mode: TraitInstWfMode,
) -> WellFormedness<'db> {
    for (_, ty) in mode.arguments(db, trait_inst) {
        let wf = check_ty_wf(db, solve_cx, ty);
        if !wf.is_wf() {
            return wf;
        }
    }

    let assumptions = solve_cx.assumptions();
    let normalized_constraints =
        trait_requirement_goals(db, solve_cx, trait_inst, mode.with_self());

    for &goal in normalized_constraints.list(db) {
        let mut table = UnificationTable::new(db);
        let query = CanonicalGoalQuery::new(db, goal, assumptions);
        if let GoalSatisfiability::UnSat(subgoal) = is_goal_query_satisfiable(db, solve_cx, &query)
        {
            let subgoal = subgoal.map(|subgoal| query.extract_subgoal(&mut table, subgoal));
            return WellFormedness::IllFormed { goal, subgoal };
        }
    }

    WellFormedness::WellFormed
}

/// The same instantiated requirements drive both well-formedness and the
/// permission check. A declaration can leave its subject to the provider.
pub(super) fn trait_requirement_goals<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    trait_inst: TraitInstId<'db>,
    with_self: bool,
) -> PredicateListId<'db> {
    let self_ty = trait_inst.self_ty(db);
    let constraints =
        collect_constraints(db, trait_inst.def(db).into()).instantiate(db, trait_inst.args(db));
    let assumptions = solve_cx.assumptions();
    let scope = solve_cx.normalization_scope_for_trait_inst(db, trait_inst);
    let normalized_list: Vec<_> = constraints
        .list(db)
        .iter()
        .filter(|&&goal| with_self || !mentions_ty(db, goal, self_ty))
        .map(|&goal| goal.normalize(db, scope, assumptions))
        .collect();
    PredicateListId::new(db, normalized_list)
}

/// Whether `value` mentions `ty`, in a projection or constant as well.
pub(crate) fn mentions_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    value: impl TyVisitable<'db>,
    ty: TyId<'db>,
) -> bool {
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        found: bool,
    }
    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if ty == self.ty {
                self.found = true;
            } else if !self.found {
                walk_ty(self, ty);
            }
        }
    }
    let mut finder = Finder {
        db,
        ty,
        found: false,
    };
    value.visit_with(&mut finder);
    finder.found
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub struct TraitGoalSolution<'db> {
    pub(crate) inst: TraitInstId<'db>,
    pub(crate) implementor: SelectedImpl<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum TraitSolveCompletion {
    /// The complete least-fixpoint answer set was computed.
    Saturated,
    /// The configured number of root proof identities was reached.
    RootAnswerLimit { limit: usize },
    /// The engine's work-item budget was exhausted.
    StepLimit { limit: usize },
    /// The engine's canonical-table budget was exhausted.
    TableLimit { limit: usize },
    /// The engine's pending-work budget was exhausted.
    PendingWorkLimit { limit: usize },
    /// Fe's bounded-type-growth guard stopped the search.
    MaximumTypeDepth,
    /// Salsa is iterating a recursive query to a fixpoint.
    Cycle,
    /// A projection inside the goal remains undecided because resolving it
    /// would bind a query inference variable.
    UndecidedProjection,
}

impl TraitSolveCompletion {
    pub fn is_saturated(self) -> bool {
        matches!(self, Self::Saturated)
    }

    pub fn hit_root_answer_limit(self) -> bool {
        matches!(self, Self::RootAnswerLimit { .. })
    }
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub enum GoalSatisfiability<'db> {
    /// Goal is satisfied with the unique solution.
    Satisfied(Solution<TraitGoalSolution<'db>>),
    /// The goal has multiple complete answers or resolution stopped before
    /// satisfiability and uniqueness could be decided.
    NeedsConfirmation {
        /// Complete or partial answers proved before resolution stopped.
        solutions: IndexSet<Solution<TraitGoalSolution<'db>>>,
        /// Whether the answer set is complete, or why resolution stopped.
        completion: TraitSolveCompletion,
    },

    /// Goal contains invalid.
    ContainsInvalid,
    /// The goal is not satisfied.
    /// It contains an unsatisfied subgoal if we can know the exact subgoal
    /// that makes the proof step stuck.
    UnSat(Option<Solution<TraitInstId<'db>>>),
}

impl GoalSatisfiability<'_> {
    pub fn is_satisfied(&self) -> bool {
        matches!(
            self,
            Self::Satisfied(_) | Self::NeedsConfirmation { .. } | Self::ContainsInvalid
        )
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct PredicateListId<'db> {
    pub list: Vec<TraitInstId<'db>>,
}

impl<'db> PredicateListId<'db> {
    pub fn pretty_print(&self, db: &'db dyn HirAnalysisDb) -> String {
        format!(
            "{{{}}}",
            self.list(db)
                .iter()
                .map(|pred| pred.pretty_print(db, true))
                .collect::<Vec<_>>()
                .join(", ")
        )
    }

    pub(super) fn merge(self, db: &'db dyn HirAnalysisDb, other: Self) -> Self {
        let mut predicates: IndexSet<_> = self.list(db).iter().copied().collect();
        predicates.extend(other.list(db).iter().copied());
        PredicateListId::new(db, predicates.into_iter().collect::<Vec<_>>())
    }

    pub fn empty_list(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(db, Vec::new())
    }

    /// The predicates of an item used at `mode`: its `mut?` bounds are
    /// `mut` at `mut`, and plain otherwise.
    pub fn at_mode(self, db: &'db dyn HirAnalysisDb, mode: Option<BorrowKind>) -> Self {
        if self
            .list(db)
            .iter()
            .all(|pred| pred.mode(db) != ModeMarker::MaybeMut)
        {
            return self;
        }
        Self::new(
            db,
            self.list(db)
                .iter()
                .map(|pred| pred.at_mode(db, mode))
                .collect::<Vec<_>>(),
        )
    }

    pub fn is_empty(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.list(db).is_empty()
    }

    /// Transitively extends the predicate list with all implied bounds:
    /// - Super trait bounds
    /// - Associated type bounds from trait definitions
    pub fn extend_all_bounds(self, db: &'db dyn HirAnalysisDb) -> Self {
        extend_all_bounds_query(db, self)
    }

    fn extend_all_bounds_uncached(self, db: &'db dyn HirAnalysisDb) -> Self {
        let mut all_predicates: IndexSet<TraitInstId<'db>> =
            self.list(db).iter().copied().collect();

        let mut worklist: Vec<TraitInstId<'db>> = self.list(db).to_vec();

        while let Some(pred) = worklist.pop() {
            let hir_trait = pred.def(db);
            let evidence = PredicateListId::new(db, vec![pred]);
            // 1. Collect super traits
            for super_trait in hir_trait.super_traits(db) {
                let inst = normalize_from_assumptions(
                    db,
                    super_trait.instantiate(db, pred.args(db)),
                    hir_trait.scope(),
                    evidence,
                );
                if predicate_has_recursive_assoc_projection(db, inst) {
                    continue;
                }

                if all_predicates.insert(inst) {
                    // New predicate added, add to worklist for further processing
                    worklist.push(inst);
                }
            }

            // 2. Collect associated type bounds
            let formal_trait =
                TraitInstId::new_simple(db, hir_trait, hir_trait.params(db).to_vec());
            for trait_type in hir_trait.assoc_types(db) {
                // Get the associated type name
                let Some(assoc_ty_name) = trait_type.name(db) else {
                    continue;
                };

                // Keep the entire bound in declaration coordinates until every
                // formal, including non-Self trait parameters, is instantiated.
                let assoc_ty = TyId::assoc_ty(db, formal_trait.trait_ref(db), assoc_ty_name);

                for bound in assoc_ty.assoc_type_bounds(db, trait_type) {
                    let trait_inst = normalize_from_assumptions(
                        db,
                        Binder::bind(hir_trait.into(), bound).instantiate(db, pred.args(db)),
                        hir_trait.scope(),
                        evidence,
                    );
                    // An equality can make the bound a concrete one,
                    // `[u256; 3]: Collection` from `H: Holds<Base = [u256; 3]>`.
                    // An implementation proves that, so it is not assumed: as
                    // a written bound on a concrete type would be (6-0005), it
                    // would be a second candidate for every method of the impl.
                    // A bound still generic in an argument or a binding,
                    // `Reader: Read<T>`, is evidence no implementation gives.
                    let concrete = |ty: &TyId<'db>| {
                        !ty.has_invalid(db) && !ty.has_param(db) && !ty.has_projection(db)
                    };
                    let concrete = trait_inst.args(db).iter().all(concrete)
                        && trait_inst.assoc_type_bindings(db).values().all(concrete);
                    if concrete || predicate_has_recursive_assoc_projection(db, trait_inst) {
                        continue;
                    }
                    if all_predicates.insert(trait_inst) {
                        worklist.push(trait_inst);
                    }
                }
            }
        }

        Self::new(db, all_predicates.into_iter().collect::<Vec<_>>())
    }
}

// Normalizing implied bounds can resolve traits under assumptions that lead
// back here. Iterate from the unextended list; extension only adds bounds.
#[salsa::tracked(returns(copy), cycle_initial = extend_all_bounds_cycle_initial)]
fn extend_all_bounds_query<'db>(
    db: &'db dyn HirAnalysisDb,
    predicates: PredicateListId<'db>,
) -> PredicateListId<'db> {
    predicates.extend_all_bounds_uncached(db)
}

fn extend_all_bounds_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    predicates: PredicateListId<'db>,
) -> PredicateListId<'db> {
    predicates
}

fn predicate_has_recursive_assoc_projection<'db>(
    db: &'db dyn HirAnalysisDb,
    pred: TraitInstId<'db>,
) -> bool {
    pred.args(db)
        .iter()
        .any(|&arg| ty_has_recursive_assoc_projection(db, arg))
}

fn ty_has_recursive_assoc_projection<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    fn impl_<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        visited_tys: &mut FxHashSet<TyId<'db>>,
        seen_assoc_keys: &mut FxHashSet<(crate::hir_def::Trait<'db>, crate::hir_def::IdentId<'db>)>,
    ) -> bool {
        if !visited_tys.insert(ty) {
            return false;
        }

        let has_cycle = match ty.data(db) {
            TyData::ConstTy(const_ty) => impl_(db, const_ty.ty(db), visited_tys, seen_assoc_keys),
            TyData::AssocTy(assoc_ty) => {
                let key = (assoc_ty.trait_.def(db), assoc_ty.name);
                if !seen_assoc_keys.insert(key) {
                    true
                } else {
                    let has_cycle = assoc_ty
                        .trait_
                        .args(db)
                        .iter()
                        .copied()
                        .any(|arg| impl_(db, arg, visited_tys, seen_assoc_keys));
                    seen_assoc_keys.remove(&key);
                    has_cycle
                }
            }
            TyData::QualifiedTy(trait_inst) => {
                let args_have_cycle = trait_inst
                    .args(db)
                    .iter()
                    .copied()
                    .any(|arg| impl_(db, arg, visited_tys, seen_assoc_keys));
                let assoc_bindings_have_cycle = trait_inst
                    .assoc_type_bindings(db)
                    .values()
                    .copied()
                    .any(|ty| impl_(db, ty, visited_tys, seen_assoc_keys));
                args_have_cycle || assoc_bindings_have_cycle
            }
            TyData::TyApp(lhs, rhs) => {
                impl_(db, *lhs, visited_tys, seen_assoc_keys)
                    || impl_(db, *rhs, visited_tys, seen_assoc_keys)
            }
            _ => false,
        };

        visited_tys.remove(&ty);
        has_cycle
    }

    impl_(db, ty, &mut FxHashSet::default(), &mut FxHashSet::default())
}

#[cfg(test)]
mod tests {
    use common::indexmap::{IndexMap, IndexSet};

    use super::{
        CanonicalGoalQuery, GoalSatisfiability, Selection, TraitInstId, TraitSolveCompletion,
        TraitSolveCx, goal_query_has_solution, is_goal_query_satisfiable, is_goal_satisfiable,
    };
    use crate::{
        analysis::ty::{
            adt_def::AdtRef,
            canonical::Canonical,
            trait_def::{ImplementorOrigin, resolve_trait_impl_instance},
            trait_resolution::{PredicateListId, constraint::collect_func_def_constraints},
            ty_def::{Kind, TyId, TyVarSort},
            ty_lower::collect_generic_params,
            unify::UnificationTable,
        },
        hir_def::{Func, IdentId, TopLevelMod, Trait},
        test_db::{HirAnalysisTestDb, find_func},
    };

    fn named_trait<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: TopLevelMod<'db>,
        name: &str,
    ) -> Trait<'db> {
        top_mod
            .all_traits(db)
            .iter()
            .copied()
            .find(|trait_| {
                trait_
                    .name(db)
                    .to_opt()
                    .is_some_and(|ident| ident.data(db) == name)
            })
            .unwrap_or_else(|| panic!("missing `{name}` trait"))
    }

    fn named_struct_ty<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: TopLevelMod<'db>,
        name: &str,
    ) -> TyId<'db> {
        let struct_ = top_mod
            .all_structs(db)
            .iter()
            .copied()
            .find(|struct_| {
                struct_
                    .name(db)
                    .to_opt()
                    .is_some_and(|ident| ident.data(db) == name)
            })
            .unwrap_or_else(|| panic!("missing `{name}` struct"));
        TyId::adt(db, AdtRef::from(struct_).as_adt(db))
    }

    fn nested_ty<'db>(
        db: &'db HirAnalysisTestDb,
        constructor: TyId<'db>,
        mut inner: TyId<'db>,
        depth: usize,
    ) -> TyId<'db> {
        for _ in 0..depth {
            inner = TyId::app(db, constructor, inner);
        }
        inner
    }

    #[test]
    fn predicate_merge_is_stable_and_idempotent() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("predicate_merge.fe".into(), "trait A {}\ntrait B {}");
        let (top_mod, _) = db.top_mod(file);
        let a = TraitInstId::new(
            &db,
            named_trait(&db, top_mod, "A"),
            vec![TyId::bool(&db)],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let b = TraitInstId::new(
            &db,
            named_trait(&db, top_mod, "B"),
            vec![TyId::bool(&db)],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let left = PredicateListId::new(&db, vec![a, b, a]);
        let right = PredicateListId::new(&db, vec![b, a]);
        let merged = left.merge(&db, right);
        assert_eq!(merged.list(&db), &[a, b]);
        assert_eq!(merged.merge(&db, left), merged);
    }

    #[test]
    fn solver_query_includes_assumptions() {
        fn query_for<'db>(
            db: &'db HirAnalysisTestDb,
            func: Func<'db>,
            needs_a: Trait<'db>,
        ) -> (CanonicalGoalQuery<'db>, TraitSolveCx<'db>) {
            let ty_param = collect_generic_params(db, func.into()).explicit_params(db)[0];
            let assumptions =
                collect_func_def_constraints(db, func.into(), true).instantiate_identity();
            let goal = TraitInstId::new(
                db,
                needs_a,
                vec![TyId::unit(db), ty_param],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            );
            let query = CanonicalGoalQuery::new(db, goal, assumptions);
            let solve_cx = TraitSolveCx::new(db, func.scope()).with_assumptions(assumptions);
            (query, solve_cx)
        }

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "trait_solver_query_includes_assumptions.fe".into(),
            r#"
trait A {}
trait NeedsA<T> {}

impl<T: A> NeedsA<T> for () {}

fn with_a<T: A>() -> bool {
    true
}

fn without_a<T>() -> bool {
    true
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);

        let needs_a = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|trait_| {
                trait_
                    .name(&db)
                    .to_opt()
                    .is_some_and(|name| name.data(&db) == "NeedsA")
            })
            .unwrap();
        let with_a = top_mod
            .all_funcs(&db)
            .iter()
            .copied()
            .find(|func| {
                func.name(&db)
                    .to_opt()
                    .is_some_and(|name| name.data(&db) == "with_a")
            })
            .unwrap();
        let without_a = top_mod
            .all_funcs(&db)
            .iter()
            .copied()
            .find(|func| {
                func.name(&db)
                    .to_opt()
                    .is_some_and(|name| name.data(&db) == "without_a")
            })
            .unwrap();

        let (with_query, with_cx) = query_for(&db, with_a, needs_a);
        let (without_query, without_cx) = query_for(&db, without_a, needs_a);

        assert_eq!(
            with_query.goal().pretty_print(&db, true),
            without_query.goal().pretty_print(&db, true)
        );
        assert_ne!(with_query.canonical(), without_query.canonical());
        assert!(matches!(
            is_goal_query_satisfiable(&db, with_cx, &with_query),
            GoalSatisfiability::Satisfied(_)
        ));
        assert!(matches!(
            is_goal_query_satisfiable(&db, without_cx, &without_query),
            GoalSatisfiability::UnSat(_)
        ));
    }

    #[test]
    fn tablesolve_classifies_cycles_and_distinct_implementors() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "tablesolve_classifies_cycles_and_distinct_implementors.fe".into(),
            r#"
trait Foo {}

struct Seed {}
struct SeedPeer {}
impl Foo for Seed {}
impl Foo for Seed where SeedPeer: Foo {}
impl Foo for SeedPeer where Seed: Foo {}

struct Dead {}
struct DeadPeer {}
impl Foo for Dead where DeadPeer: Foo {}
impl Foo for DeadPeer where Dead: Foo {}

struct Ambiguous {}
impl Foo for Ambiguous {}
impl Foo for Ambiguous {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let foo = named_trait(&db, top_mod, "Foo");
        let solve = |name| {
            let self_ty = named_struct_ty(&db, top_mod, name);
            let goal = TraitInstId::new(
                &db,
                foo,
                vec![self_ty],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            );
            is_goal_satisfiable(&db, TraitSolveCx::new(&db, top_mod.scope()), goal)
        };

        assert!(matches!(
            solve("SeedPeer"),
            GoalSatisfiability::Satisfied(_)
        ));
        assert!(matches!(solve("Dead"), GoalSatisfiability::UnSat(Some(_))));
        assert!(matches!(
            solve("Ambiguous"),
            GoalSatisfiability::NeedsConfirmation {
                solutions,
                completion: TraitSolveCompletion::Saturated,
            } if solutions.len() == 2
        ));
    }

    #[test]
    fn tablesolve_bounds_growing_seedless_cycles() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "tablesolve_bounds_growing_seedless_cycles.fe".into(),
            r#"
trait Foo {}
struct Dead {}
struct Wrap<T> {}
impl<T> Foo for T where Wrap<T>: Foo {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let foo = named_trait(&db, top_mod, "Foo");
        let dead = named_struct_ty(&db, top_mod, "Dead");
        let wrap = named_struct_ty(&db, top_mod, "Wrap");
        let deep_root = nested_ty(&db, wrap, dead, 300);

        for self_ty in [dead, deep_root] {
            let goal = TraitInstId::new(
                &db,
                foo,
                vec![self_ty],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            );
            assert!(matches!(
                is_goal_satisfiable(&db, TraitSolveCx::new(&db, top_mod.scope()), goal),
                GoalSatisfiability::NeedsConfirmation {
                    solutions,
                    completion: TraitSolveCompletion::MaximumTypeDepth,
                } if solutions.is_empty()
            ));
        }
    }

    #[test]
    fn tablesolve_allows_initially_deep_finite_queries() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "tablesolve_allows_initially_deep_finite_queries.fe".into(),
            r#"
trait Foo {}
trait Noise<T> {}

struct Leaf {}
struct Subject {}
struct Wrap<T> {}

impl<T> Foo for Wrap<T> {}
impl Foo for Subject {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let foo = named_trait(&db, top_mod, "Foo");
        let noise = named_trait(&db, top_mod, "Noise");
        let leaf = named_struct_ty(&db, top_mod, "Leaf");
        let subject = named_struct_ty(&db, top_mod, "Subject");
        let wrap = named_struct_ty(&db, top_mod, "Wrap");
        let deep = nested_ty(&db, wrap, leaf, 300);

        let deep_goal = TraitInstId::new(
            &db,
            foo,
            vec![deep],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        assert!(matches!(
            is_goal_satisfiable(&db, TraitSolveCx::new(&db, top_mod.scope()), deep_goal,),
            GoalSatisfiability::Satisfied(_)
        ));

        let unrelated_deep_assumption = TraitInstId::new(
            &db,
            noise,
            vec![subject, deep],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let assumptions = PredicateListId::new(&db, vec![unrelated_deep_assumption]);
        let shallow_goal = TraitInstId::new(
            &db,
            foo,
            vec![subject],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        assert!(matches!(
            is_goal_satisfiable(
                &db,
                TraitSolveCx::new(&db, top_mod.scope()).with_assumptions(assumptions),
                shallow_goal,
            ),
            GoalSatisfiability::Satisfied(_)
        ));
    }

    #[test]
    fn tablesolve_preserves_answers_when_growth_limit_stops_search() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "tablesolve_preserves_answers_when_growth_limit_stops_search.fe".into(),
            r#"
trait Seed {}
trait Grow {}

struct Wrap<T> {}

impl<T> Grow for T where T: Seed {}
impl<T> Grow for T where Wrap<T>: Grow {}

fn probe<T: Seed>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let grow = named_trait(&db, top_mod, "Grow");
        let probe = top_mod
            .all_funcs(&db)
            .iter()
            .copied()
            .find(|func| {
                func.name(&db)
                    .to_opt()
                    .is_some_and(|name| name.data(&db) == "probe")
            })
            .expect("missing `probe` function");
        let ty_param = collect_generic_params(&db, probe.into()).explicit_params(&db)[0];
        let assumptions =
            collect_func_def_constraints(&db, probe.into(), true).instantiate_identity();
        let goal = TraitInstId::new(
            &db,
            grow,
            vec![ty_param],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );

        assert!(matches!(
            is_goal_satisfiable(
                &db,
                TraitSolveCx::new(&db, top_mod.scope()).with_assumptions(assumptions),
                goal,
            ),
            GoalSatisfiability::NeedsConfirmation {
                solutions,
                completion: TraitSolveCompletion::MaximumTypeDepth,
            } if solutions.len() == 1
        ));
    }

    #[test]
    fn tablesolve_propagates_bindings_between_impl_constraints() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "tablesolve_propagates_bindings_between_impl_constraints.fe".into(),
            r#"
trait Goal<T> {}
trait Choose<T> {}
trait Accept<T> {}

struct Subject {}
struct A {}
struct B {}

impl Choose<A> for Subject {}
impl Accept<A> for Subject {}
impl Accept<B> for Subject {}
impl<SelfT, T> Goal<T> for SelfT where SelfT: Accept<T>, SelfT: Choose<T> {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let goal_trait = named_trait(&db, top_mod, "Goal");
        let subject = named_struct_ty(&db, top_mod, "Subject");
        let a = named_struct_ty(&db, top_mod, "A");
        let assumptions = PredicateListId::empty_list(&db);
        let solve_cx = TraitSolveCx::new(&db, top_mod.scope()).with_assumptions(assumptions);
        let mut table = UnificationTable::new(&db);
        let selected = table.new_var(TyVarSort::General, &Kind::Star);
        let goal = TraitInstId::new(
            &db,
            goal_trait,
            vec![subject, selected],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let query = CanonicalGoalQuery::new(&db, goal, assumptions);
        let GoalSatisfiability::Satisfied(solution) =
            is_goal_query_satisfiable(&db, solve_cx, &query)
        else {
            panic!("the second constraint must observe the first constraint's binding");
        };
        let actual = query.extract_solution(&mut table, solution).inst;
        let expected = TraitInstId::new(
            &db,
            goal_trait,
            vec![subject, a],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );

        assert_eq!(Canonical::new(&db, actual), Canonical::new(&db, expected));
    }

    #[test]
    fn target_search_finds_an_answer_beyond_the_ambiguity_cutoff() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "target_search_finds_an_answer_beyond_the_ambiguity_cutoff.fe".into(),
            r#"
trait Foo {}
struct First {}
struct Second {}
struct Third {}
struct Wrap<T> {}
impl Foo for First {}
impl Foo for First {}
impl<T> Foo for T where Wrap<T>: Foo {}
impl Foo for Second {}
impl Foo for Third {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let foo = named_trait(&db, top_mod, "Foo");
        let assumptions = PredicateListId::empty_list(&db);
        let solve_cx = TraitSolveCx::new(&db, top_mod.scope()).with_assumptions(assumptions);
        let mut table = UnificationTable::new(&db);
        let self_ty = table.new_var(TyVarSort::General, &Kind::Star);
        let goal = TraitInstId::new(
            &db,
            foo,
            vec![self_ty],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let query = CanonicalGoalQuery::new(&db, goal, assumptions);
        let GoalSatisfiability::NeedsConfirmation {
            solutions,
            completion: TraitSolveCompletion::RootAnswerLimit { limit: 2 },
        } = is_goal_query_satisfiable(&db, solve_cx, &query)
        else {
            panic!("the unconstrained goal must reach the configured answer cutoff");
        };
        assert_eq!(solutions.len(), 2);

        let returned: IndexSet<_> = solutions
            .iter()
            .map(|solution| Canonical::new(&db, solution.value.inst))
            .collect();
        assert_eq!(
            returned.len(),
            1,
            "the cutoff can contain two implementors of the same instance"
        );
        let target = ["First", "Second", "Third"]
            .into_iter()
            .map(|name| {
                let self_ty = named_struct_ty(&db, top_mod, name);
                Canonical::new(
                    &db,
                    TraitInstId::new(
                        &db,
                        foo,
                        vec![self_ty],
                        IndexMap::new(),
                        crate::hir_def::ModeMarker::None,
                    ),
                )
            })
            .find(|candidate| !returned.contains(candidate))
            .expect("the two-answer cutoff must omit one implementation");

        assert!(goal_query_has_solution(&db, solve_cx, &query, target));
    }
    #[test]
    fn implementation_selection_uses_assumptions_for_obligations() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "implementation_selection.fe".into(),
            r#"
trait Bound {}
trait Picks { type Output }
struct Wrap<T> {}
impl<T: Bound> Picks for Wrap<T> { type Output = T }
fn supported<T: Bound>() {}
fn unsupported<T>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let picks = named_trait(&db, top_mod, "Picks");
        let wrap = named_struct_ty(&db, top_mod, "Wrap");
        for (name, implementation) in [("supported", true), ("unsupported", false)] {
            let func = find_func(&db, top_mod, name);
            let parameter = collect_generic_params(&db, func.into()).explicit_params(&db)[0];
            let self_ty = TyId::app(&db, wrap, parameter);
            let goal = TraitInstId::new(
                &db,
                picks,
                vec![self_ty],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            );
            let constraints =
                collect_func_def_constraints(&db, func.into(), true).instantiate_identity();
            let assumptions = PredicateListId::new(
                &db,
                constraints
                    .list(&db)
                    .iter()
                    .copied()
                    .chain([goal])
                    .collect::<Vec<_>>(),
            );
            let solve = TraitSolveCx::new(&db, func.scope()).with_assumptions(assumptions);
            let Selection::Unique(resolved) = resolve_trait_impl_instance(&db, solve, goal) else {
                panic!("{name}: expected unique evidence");
            };
            assert_eq!(
                !matches!(
                    resolved.selected().origin(&db),
                    ImplementorOrigin::Assumption
                ),
                implementation
            );
            if implementation {
                assert_eq!(
                    resolved.instantiated_assoc_ty(&db, IdentId::new(&db, "Output")),
                    Some(parameter)
                );
            }
        }
    }

    #[test]
    fn implementation_selection_preserves_competing_impls_with_an_assumption() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "competing_implementation_selection.fe".into(),
            r#"
trait Picks {}
struct Wrap<T> {}
impl<T> Picks for Wrap<T> {}
impl<T> Picks for Wrap<T> {}
fn probe<T>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let func = find_func(&db, top_mod, "probe");
        let parameter = collect_generic_params(&db, func.into()).explicit_params(&db)[0];
        let self_ty = TyId::app(&db, named_struct_ty(&db, top_mod, "Wrap"), parameter);
        let goal = TraitInstId::new(
            &db,
            named_trait(&db, top_mod, "Picks"),
            vec![self_ty],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let solve = TraitSolveCx::new(&db, func.scope())
            .with_assumptions(PredicateListId::new(&db, vec![goal]));
        assert!(
            matches!(solve.select_impl(&db, goal), Selection::Ambiguous(implementors) if implementors.len() == 2)
        );
    }

    #[test]
    fn implementation_selection_does_not_discard_inference_answers_from_assumptions() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "inferred_implementation_selection.fe".into(),
            r#"
trait Picks {}
struct Concrete {}
impl Picks for Concrete {}
fn probe<T: Picks>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let func = find_func(&db, top_mod, "probe");
        let assumptions =
            collect_func_def_constraints(&db, func.into(), true).instantiate_identity();
        let mut table = UnificationTable::new(&db);
        let self_ty = table.new_var(TyVarSort::General, &Kind::Star);
        let goal = TraitInstId::new(
            &db,
            named_trait(&db, top_mod, "Picks"),
            vec![self_ty],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let solve = TraitSolveCx::new(&db, func.scope()).with_assumptions(assumptions);
        assert!(matches!(
            solve.select_impl(&db, goal),
            Selection::Ambiguous(_)
        ));
    }
}
