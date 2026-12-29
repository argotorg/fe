use super::generic_defaults::completed_default_formed_types;
use super::{
    binder::Binder,
    canonical::{Canonical, Canonicalized, Solution},
    const_expr::ConstExpr,
    const_ty::{ConstCaptureEnv, ConstTyData, ConstTyId},
    fold::TyFoldable,
    normalize::normalize_from_assumptions_with_observations,
    trait_def::{ImplementorId, TraitInstId, TraitRefId},
    trait_lower::TraitArgError,
    ty_def::{
        AssocTy, BorrowKind, FamilyCon, Kind, ShapeMode, TyBase, TyData, TyFlags, TyId, family_goal,
    },
    visitor::{TyVisitable, TyVisitor, collect_flags, walk_const_ty, walk_ty},
};
use crate::analysis::{
    HirAnalysisDb,
    semantic::{ConstRepr, SemConstId, SemConstValue, sem_const_ty},
    ty::{
        trait_resolution::{
            constraint::{collect_constraints_with_observations, ty_constraints_with_observations},
            table_solver::{
                TargetSolutionMatch, TargetSolutionStatus, has_solution, solve, solve_normalize,
            },
        },
        unify::UnificationTable,
    },
};
use crate::hir_def::{
    GenericArg, GenericParamOwner, IdentId, ImplTrait, ModeMarker, PathId,
    TraitRefId as HirTraitRefId, TypeId, TypeKind, scope_graph::ScopeId,
};
use common::indexmap::IndexSet;
use constraint::collect_constraints;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;

pub(crate) mod constraint;
mod table_solver;
pub(crate) use table_solver::header_ty_may_unify;

pub(crate) use table_solver::answering_assumption_with_observations;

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
        solution: Solution<'db, U>,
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
        Self::new_with_observations(db, goal, assumptions).0
    }

    pub(crate) fn new_with_observations(
        db: &'db dyn HirAnalysisDb,
        goal: TraitInstId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> (
        Self,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (extended, obs) = assumptions.extend_all_bounds_with_observations(db);
        (
            Self::from_query(
                db,
                TraitSolverQuery {
                    goal,
                    assumptions: extended,
                    require_impl: false,
                },
            ),
            obs,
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
        solution: Solution<'db, U>,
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
        solution: Solution<'db, TraitInstId<'db>>,
    ) -> TraitInstId<'db>
    where
        S: crate::analysis::ty::unify::UnificationStore<'db>,
    {
        self.original.preview_solution(table, solution)
    }
}

#[derive(Debug, Clone)]
pub enum Selection<T> {
    PendingDependency(PendingReason),
    Unique(T),
    Ambiguous(IndexSet<T>),
    NotFound,
}

#[derive(Debug, Clone)]
pub(crate) enum DetailedSelection<T> {
    PendingDependency(PendingReason),
    Unique(T),
    Ambiguous(IndexSet<T>),
    Incomplete {
        candidates: IndexSet<T>,
        completion: TraitSolveCompletion,
    },
    NotFound,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct TraitSolveCx<'db> {
    origin_view: crate::hir_def::IngotView<'db>,
    assumptions: PredicateListId<'db>,
}

impl<'db> TraitSolveCx<'db> {
    pub fn new(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> Self {
        Self {
            origin_view: scope.ingot_view(db),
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

    pub(crate) fn origin_view(self) -> crate::hir_def::IngotView<'db> {
        self.origin_view
    }

    pub(crate) fn select_impl(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> Selection<ImplementorId<'db>> {
        match self.select_impl_detailed(db, inst) {
            DetailedSelection::PendingDependency(reason) => Selection::PendingDependency(reason),
            DetailedSelection::Unique(selected) => Selection::Unique(selected),
            DetailedSelection::Ambiguous(candidates) => Selection::Ambiguous(candidates),
            DetailedSelection::Incomplete { candidates, .. } => Selection::Ambiguous(candidates),
            DetailedSelection::NotFound => Selection::NotFound,
        }
    }

    pub(crate) fn select_impl_detailed(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> DetailedSelection<ImplementorId<'db>> {
        self.select_impl_detailed_with_observations(db, inst).0
    }

    pub(crate) fn select_impl_detailed_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> (
        DetailedSelection<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let scope = self.normalization_scope_for_trait_inst(db, inst);
        let (inst, norm_obs) = normalize_trait_inst_preserving_validity_with_observations(
            db,
            inst,
            scope,
            self.assumptions,
        );
        // An assumption proves a bound; it is not a second implementation.
        // Keep inference goals on the ordinary proof query: an assumption may
        // select a different substitution from the implementations in scope.
        let (result, obs) = if inst.args(db).iter().any(|ty| ty.has_var(db))
            || inst
                .assoc_type_bindings(db)
                .values()
                .any(|ty| ty.has_var(db))
        {
            is_goal_satisfiable_with_evidence(db, self, inst)
        } else {
            let (extended, ext_obs) = self.assumptions.extend_all_bounds_with_observations(db);
            let query = CanonicalGoalQuery::from_query(
                db,
                TraitSolverQuery {
                    goal: inst,
                    assumptions: extended,
                    require_impl: true,
                },
            );
            let (first, first_obs) = is_goal_query_satisfiable_with_evidence(db, self, &query);
            let first_obs = ext_obs.union(db, first_obs);
            match first {
                // A bound with no provable implementation can still be supplied
                // by the caller. Incomplete searches cannot establish this.
                GoalSatisfiability::UnSat(_) => {
                    let (second, second_obs) = is_goal_satisfiable_with_evidence(db, self, inst);
                    (second, first_obs.union(db, second_obs))
                }
                result => (result, first_obs),
            }
        };
        (
            selection_from_satisfiability(result),
            norm_obs.union(db, obs),
        )
    }

    pub(crate) fn search_ingots_for_trait_inst(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> (
        crate::hir_def::IngotView<'db>,
        Option<crate::hir_def::IngotView<'db>>,
    ) {
        Self::search_ingots_for_trait_inst_with_origin(db, self.origin_view, inst)
    }

    pub(crate) fn search_ingots_for_trait_inst_with_origin(
        db: &'db dyn HirAnalysisDb,
        origin_view: crate::hir_def::IngotView<'db>,
        inst: TraitInstId<'db>,
    ) -> (
        crate::hir_def::IngotView<'db>,
        Option<crate::hir_def::IngotView<'db>>,
    ) {
        let trait_view = inst.def(db).ingot_view(db);
        let self_ty = inst.self_ty(db);
        let self_view = self_ty.ingot_view(db).or_else(|| {
            // For projection `Self` types that still don't yield an ingot (e.g. all-trait-param
            // args), fall back to other trait arguments as a best-effort proxy.
            match self_ty.data(db) {
                TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_) => inst
                    .args(db)
                    .iter()
                    .skip(1)
                    .find_map(|ty| ty.ingot_view(db)),
                _ => None,
            }
        });

        let primary = self_view.unwrap_or(origin_view);
        if primary == trait_view {
            (primary, None)
        } else {
            (primary, Some(trait_view))
        }
    }

    pub(crate) fn normalization_scope_for_trait_inst(
        self,
        db: &'db dyn HirAnalysisDb,
        inst: TraitInstId<'db>,
    ) -> ScopeId<'db> {
        Self::normalization_scope_for_trait_inst_with_origin(db, self.origin_view, inst)
    }

    pub(crate) fn normalization_scope_for_trait_inst_with_origin(
        db: &'db dyn HirAnalysisDb,
        origin_view: crate::hir_def::IngotView<'db>,
        inst: TraitInstId<'db>,
    ) -> ScopeId<'db> {
        let norm_view = inst
            .self_ty(db)
            .ingot_view(db)
            .or_else(|| inst.args(db).iter().find_map(|ty| ty.ingot_view(db)))
            .unwrap_or(origin_view);
        norm_view.root_mod_at(db).scope()
    }

    pub(crate) fn origin_scope(self, db: &'db dyn HirAnalysisDb) -> ScopeId<'db> {
        self.origin_view.root_mod_at(db).scope()
    }
}

fn selection_from_satisfiability<'db>(
    result: GoalSatisfiability<'db>,
) -> DetailedSelection<ImplementorId<'db>> {
    match result {
        GoalSatisfiability::Satisfied(solution) => {
            DetailedSelection::Unique(solution.value.implementor)
        }
        GoalSatisfiability::NeedsConfirmation {
            solutions,
            completion,
        } if solutions.len() > 1 || completion.is_saturated() => {
            DetailedSelection::Ambiguous(solutions.iter().map(|s| s.value.implementor).collect())
        }
        GoalSatisfiability::NeedsConfirmation {
            solutions,
            completion,
        } => DetailedSelection::Incomplete {
            candidates: solutions.iter().map(|s| s.value.implementor).collect(),
            completion,
        },
        GoalSatisfiability::PendingDependency(reason) => {
            DetailedSelection::PendingDependency(reason)
        }
        GoalSatisfiability::ContainsInvalid | GoalSatisfiability::UnSat(_) => {
            DetailedSelection::NotFound
        }
    }
}

pub(crate) fn normalize_trait_inst_preserving_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> TraitInstId<'db> {
    normalize_trait_inst_preserving_validity_with_observations(db, inst, scope, assumptions).0
}

pub(crate) fn normalize_trait_inst_preserving_validity_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> (
    TraitInstId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (normalized, obs) = inst.normalize_with_observations(db, scope, assumptions);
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
    let result = if !original_has_invalid
        && normalized_has_invalid
        && !collect_flags(db, normalized).contains(TyFlags::HAS_PENDING)
    {
        inst
    } else {
        normalized
    };
    (result, obs)
}

fn is_query_satisfiable<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_view: crate::hir_def::IngotView<'db>,
    query: Canonical<TraitSolverQuery<'db>>,
) -> &'db GoalSatisfiability<'db> {
    &is_query_satisfiable_with_evidence(db, origin_view, query).0
}

#[salsa::tracked(
    cycle_initial = is_query_satisfiable_cycle_initial,
    cycle_fn = is_query_satisfiable_cycle_fn
)]
fn is_query_satisfiable_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_view: crate::hir_def::IngotView<'db>,
    query: Canonical<TraitSolverQuery<'db>>,
) -> (
    GoalSatisfiability<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if query.flags(db).contains(TyFlags::HAS_PENDING) {
        return (
            GoalSatisfiability::PendingDependency(
                super::visitor::pending_reason(db, query.value().goal)
                    .unwrap_or(PendingReason::Input),
            ),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    if query.flags(db).contains(TyFlags::HAS_INVALID) {
        return (
            GoalSatisfiability::ContainsInvalid,
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    };

    solve(db, origin_view, query)
}

fn is_query_satisfiable_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _origin_view: crate::hir_def::IngotView<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
) -> (
    GoalSatisfiability<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    // A cycle can arise while collecting an impl whose constraints contain an associated-type
    // projection: resolving the projection needs the trait environment that is currently being
    // assembled for the outer goal. Treat the incomplete pass as ambiguous so callers keep the
    // candidate alive; the next fixpoint iteration can decide it once impl collection converges.
    (
        GoalSatisfiability::NeedsConfirmation {
            solutions: IndexSet::default(),
            completion: TraitSolveCompletion::Cycle,
        },
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn is_query_satisfiable_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(
        GoalSatisfiability<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        GoalSatisfiability<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _origin_view: crate::hir_def::IngotView<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
) -> (
    GoalSatisfiability<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let observations = last.1.union(db, value.1);
    if matches!(last.0, GoalSatisfiability::PendingDependency(_))
        || (!matches!(value.0, GoalSatisfiability::PendingDependency(_))
            && cycle.iteration() >= 8
            && matches!(
                last.0,
                GoalSatisfiability::UnSat(_) | GoalSatisfiability::NeedsConfirmation { .. }
            ))
    {
        (last.0.clone(), observations)
    } else {
        value.1 = observations;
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
    origin_view: crate::hir_def::IngotView<'db>,
    query: Canonical<NormalizeQuery<'db>>,
) -> (
    Solution<'db, ProjectionStep<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if let Some(reason) = super::visitor::pending_reason(db, query.value().trait_ref) {
        return (
            Solution {
                refinements: None,
                value: ProjectionStep::Resolved {
                    ty: TyId::invalid(
                        db,
                        super::ty_def::InvalidCause::PendingDependency(reason, None),
                    ),
                    origin: None,
                },
            },
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    if collect_flags(db, query.value().trait_ref).contains(TyFlags::HAS_INVALID) {
        return (
            Solution {
                refinements: None,
                value: ProjectionStep::Unresolved,
            },
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }

    solve_normalize(db, origin_view, query)
}

fn normalize_projection_step_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _origin_view: crate::hir_def::IngotView<'db>,
    _query: Canonical<NormalizeQuery<'db>>,
) -> (
    Solution<'db, ProjectionStep<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        Solution {
            refinements: None,
            value: ProjectionStep::Unresolved,
        },
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn normalize_projection_step_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(
        Solution<'db, ProjectionStep<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        Solution<'db, ProjectionStep<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _origin_view: crate::hir_def::IngotView<'db>,
    _query: Canonical<NormalizeQuery<'db>>,
) -> (
    Solution<'db, ProjectionStep<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let obs = last.1.union(db, value.1);
    if matches!(last.0.value, ProjectionStep::Resolved { ty, .. } if ty.has_pending(db)) {
        return (last.0, obs);
    }
    if matches!(value.0.value, ProjectionStep::Resolved { ty, .. } if ty.has_pending(db)) {
        value.1 = obs;
        return value;
    }
    if cycle.iteration() >= 8 && matches!(last.0.value, ProjectionStep::Unresolved) {
        (
            Solution {
                refinements: None,
                value: ProjectionStep::Unresolved,
            },
            obs,
        )
    } else {
        value.1 = obs;
        value
    }
}

pub(crate) fn normalize_projection_step_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    assoc: &AssocTy<'db>,
    scope: ScopeId<'db>,
    resolve_impls: bool,
) -> (
    ProjectionStep<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (assumptions, ext_obs) = if resolve_impls {
        solve_cx
            .assumptions()
            .extend_all_bounds_with_observations(db)
    } else {
        (
            solve_cx.assumptions(),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        )
    };
    let query = NormalizeQuery {
        trait_ref: assoc.trait_,
        name: assoc.name,
        mode: assoc.mode,
        scope: scope.ingot_view(db).root_mod_at(db).scope(),
        assumptions,
        resolve_impls,
    };
    let canonicalized = Canonicalized::new(db, query);
    let (sol, obs) =
        normalize_projection_step_query(db, solve_cx.origin_view(), canonicalized.canonical());
    let mut table = UnificationTable::new(db);
    (
        canonicalized.preview_solution(&mut table, sol),
        ext_obs.union(db, obs),
    )
}

#[salsa::tracked(
    returns(copy),
    cycle_initial=query_has_solution_cycle_initial,
    cycle_fn=query_has_solution_cycle_fn
)]
fn query_has_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_view: crate::hir_def::IngotView<'db>,
    query: Canonical<TraitSolverQuery<'db>>,
    target: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch<'db>,
) -> (
    TargetSolutionStatus,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if query.flags(db).contains(TyFlags::HAS_PENDING) {
        return (
            TargetSolutionStatus::Incomplete,
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    if query.flags(db).contains(TyFlags::HAS_INVALID) {
        return (
            TargetSolutionStatus::NotFound,
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    has_solution(db, origin_view, query, target, relation)
}

fn query_has_solution_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _origin_view: crate::hir_def::IngotView<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
    _target: Canonical<TraitInstId<'db>>,
    _relation: TargetSolutionMatch<'db>,
) -> (
    TargetSolutionStatus,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        TargetSolutionStatus::Incomplete,
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

#[allow(clippy::too_many_arguments)]
fn query_has_solution_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(
        TargetSolutionStatus,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    value: (
        TargetSolutionStatus,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _origin_view: crate::hir_def::IngotView<'db>,
    _query: Canonical<TraitSolverQuery<'db>>,
    _target: Canonical<TraitInstId<'db>>,
    _relation: TargetSolutionMatch<'db>,
) -> (
    TargetSolutionStatus,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let obs = last.1.union(db, value.1);
    let status = if cycle.iteration() >= 8 && last.0 != value.0 {
        TargetSolutionStatus::Incomplete
    } else {
        value.0
    };
    (status, obs)
}

#[cfg(test)]
pub(crate) fn goal_query_has_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
    target: Canonical<TraitInstId<'db>>,
) -> bool {
    goal_query_has_solution_with_observations(db, solve_cx, query, target).0
}

pub(crate) fn goal_query_has_solution_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
    target: Canonical<TraitInstId<'db>>,
) -> (
    bool,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (status, obs) = query_has_solution(
        db,
        solve_cx.origin_view(),
        query.canonical(),
        target,
        TargetSolutionMatch::Equal,
    );
    (matches!(status, TargetSolutionStatus::Found), obs)
}

pub(crate) fn goal_query_has_no_distinct_solution_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
    target: (
        Canonical<TraitInstId<'db>>,
        Option<super::canonical::KindRefinements<'db>>,
    ),
) -> (
    bool,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (status, obs) = query_has_solution(
        db,
        solve_cx.origin_view(),
        query.canonical(),
        target.0,
        TargetSolutionMatch::NotEqual(target.1),
    );
    (matches!(status, TargetSolutionStatus::NotFound), obs)
}

pub fn is_goal_query_satisfiable<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
) -> GoalSatisfiability<'db> {
    is_query_satisfiable(db, solve_cx.origin_view(), query.canonical()).clone()
}

pub(crate) fn is_goal_query_satisfiable_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    query: &CanonicalGoalQuery<'db>,
) -> (
    GoalSatisfiability<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (res, obs) =
        is_query_satisfiable_with_evidence(db, solve_cx.origin_view(), query.canonical());
    (res.clone(), *obs)
}

pub fn is_goal_satisfiable<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> GoalSatisfiability<'db> {
    let query = CanonicalGoalQuery::new(db, goal, solve_cx.assumptions());
    is_goal_query_satisfiable(db, solve_cx, &query)
}

pub(crate) fn is_goal_satisfiable_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> (
    GoalSatisfiability<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (query, query_obs) =
        CanonicalGoalQuery::new_with_observations(db, goal, solve_cx.assumptions());
    let (res, obs) = is_goal_query_satisfiable_with_evidence(db, solve_cx, &query);
    (res, query_obs.union(db, obs))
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
    is_goal_satisfiable(db, solve_cx, goal).proves(db, goal)
}

impl<'db> GoalSatisfiability<'db> {
    pub(crate) fn proves(&self, db: &'db dyn HirAnalysisDb, goal: TraitInstId<'db>) -> bool {
        match self {
            GoalSatisfiability::Satisfied(_) => true,
            GoalSatisfiability::NeedsConfirmation { solutions, .. } => {
                !solutions.is_empty() && !goal.args(db).iter().any(|ty| ty.has_var(db))
            }
            GoalSatisfiability::PendingDependency(_)
            | GoalSatisfiability::ContainsInvalid
            | GoalSatisfiability::UnSat(_) => false,
        }
    }
}

/// Checks if the given type is well-formed, i.e., the arguments of the given
/// type applications satisfies the constraints under the given assumptions.
/// The goal of each applied trait family in it is checked as the trait
/// reference it stands for, one level deep: the trait reference a family writes
/// is held to what a written bound is held to, and what its completed
/// arguments name is held to the structural tier only.
///
/// Callers outside this module pass a written type or the type of an
/// expression. Anything in this module that checks a part of a type recurses
/// through [`check_ty_wf_structural`], never through this function: the
/// completed default of a trait may write its own family at a larger subject,
/// and checking it as written would not end.
pub(crate) fn check_ty_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    ty: TyId<'db>,
) -> WellFormedness<'db> {
    check_ty_wf_with_observations(db, solve_cx, ty).0
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = check_ty_wf_cycle_initial,
    cycle_fn = check_ty_wf_cycle_fn
)]
pub(crate) fn check_ty_wf_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    ty: TyId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (wf, mut obs) = check_ty_wf_structural(db, solve_cx, ty);
    if !wf.is_wf() || !ty.flags(db).contains(TyFlags::HAS_FAMILY) {
        return (wf, obs);
    }
    let (goal_wf, goal_obs) = written_goal_wf(db, solve_cx, std::iter::once(ty));
    obs = obs.union(db, goal_obs);
    (goal_wf, obs)
}

/// Checks the types that a use formed, including the part the result erased.
/// Raw terms still carry their original obligations. A projection can also
/// produce a family, so validate its normalized term in the same use context.
pub(crate) fn check_written_type_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    ty: Option<TyId<'db>>,
    formed_types: &[TyId<'db>],
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> WellFormedness<'db> {
    check_written_type_wf_with_observations(db, solve_cx, ty, formed_types, scope, assumptions).0
}

fn check_written_type_wf_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    ty: Option<TyId<'db>>,
    formed_types: &[TyId<'db>],
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let types = ty.into_iter().chain(formed_types.iter().copied());
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    match check_type_structures(db, solve_cx, scope, assumptions, types, &mut obs) {
        Ok(terms) => {
            let (wf, goal_obs) = written_goal_wf(db, solve_cx, terms.into_iter());
            (wf, obs.union(db, goal_obs))
        }
        Err(wf) => (wf, obs),
    }
}

fn check_type_structures<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    types: impl Iterator<Item = TyId<'db>>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Result<IndexSet<TyId<'db>>, WellFormedness<'db>> {
    let mut terms = IndexSet::new();
    for ty in types {
        if !terms.insert(ty) {
            continue;
        }
        let (wf, obs) = check_ty_wf_structural(db, solve_cx, ty);
        *observations = observations.union(db, obs);
        if !wf.is_wf() {
            return Err(wf);
        }
        if ty.has_projection(db) {
            let (normalized, norm_obs) =
                crate::analysis::ty::normalize::normalize_ty_with_observations(
                    db,
                    ty,
                    scope,
                    assumptions,
                );
            *observations = observations.union(db, norm_obs);
            if terms.insert(normalized) {
                let (wf, obs) = check_ty_wf_structural(db, solve_cx, normalized);
                *observations = observations.union(db, obs);
                if !wf.is_wf() {
                    return Err(wf);
                }
            }
        }
    }
    Ok(terms)
}

/// Checks the trait reference of each applied trait family in `ty`, as
/// written, with the structural tier for its arguments: the arguments the
/// defaults of the trait fill in must be well formed and the requirements of
/// the trait must hold. What those arguments name is not completed in turn,
/// so a default that writes its own family at a larger subject is not followed.
fn written_goal_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    roots: impl Iterator<Item = TyId<'db>>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    struct Applications<'db> {
        db: &'db dyn HirAnalysisDb,
        seen: FxHashSet<TyId<'db>>,
        found: Vec<(TyId<'db>, usize)>,
    }
    impl<'db> TyVisitor<'db> for Applications<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if !ty.flags(self.db).contains(TyFlags::HAS_FAMILY) || !self.seen.insert(ty) {
                return;
            }
            let (head, args) = ty.decompose_ty_app(self.db);
            if let TyData::TyBase(TyBase::TraitFamily(family)) = head.data(self.db)
                && args.len() == family.subject_slot(self.db) + 1
            {
                self.found.push((ty, usize::from(family.written(self.db))));
            }
            walk_ty(self, ty);
        }
    }

    let mut applications = Applications {
        db,
        seen: FxHashSet::default(),
        found: Vec::new(),
    };
    for ty in roots {
        applications.visit_ty(ty);
    }
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    for (applied, explicit_args) in applications.found {
        match family_goal(db, applied) {
            Some(Ok(goal)) => {
                let (wf, goal_obs) = trait_inst_wf(
                    db,
                    solve_cx,
                    *goal,
                    TraitInstWfMode::AllStructural { explicit_args },
                );
                obs = obs.union(db, goal_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
            }
            // An argument that failed to lower reports its own error.
            Some(Err(TraitArgError::Ignored)) | None => {}
            Some(Err(error)) => {
                return (
                    WellFormedness::UnformableGoal(FamilyGoalError::new(
                        db,
                        applied,
                        error.clone(),
                    )),
                    obs,
                );
            }
        }
    }
    (WellFormedness::WellFormed, obs)
}

/// The structural tier of [`check_ty_wf`]: the children of each application
/// and its head, and nowhere else. It never forms the goal of an applied trait
/// family to check what that goal completes to, so it is what the check of a
/// goal's own arguments recurses through.
#[salsa::tracked(
    returns(copy),
    cycle_initial = check_ty_wf_cycle_initial,
    cycle_fn = check_ty_wf_cycle_fn
)]
fn check_ty_wf_structural<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    ty: TyId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    // Check the arguments and the structural content of the application base
    // (projections and const expressions).
    let (base, args) = ty.decompose_ty_app(db);
    for &arg in args {
        let (wf, arg_obs) = check_ty_wf_structural(db, solve_cx, arg);
        obs = obs.union(db, arg_obs);
        if !wf.is_wf() {
            return (wf, obs);
        }
    }
    match base.data(db) {
        TyData::AssocTy(assoc) => {
            let (wf, use_obs) =
                check_projected_trait_use_wf(db, solve_cx, assoc.trait_.as_predicate(db));
            obs = obs.union(db, use_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
        TyData::QualifiedTy(inst) => {
            let (wf, use_obs) = check_projected_trait_use_wf(db, solve_cx, *inst);
            obs = obs.union(db, use_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
        TyData::TyBase(TyBase::TraitFamily(family)) => {
            let (wf, fam_obs) = family_wf(db, solve_cx, *family, args);
            obs = obs.union(db, fam_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
        TyData::ConstTy(const_ty) => {
            let (wf, c_obs) = check_const_ty_wf(db, solve_cx, *const_ty);
            obs = obs.union(db, c_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
        TyData::TyApp(..)
        | TyData::TyVar(_)
        | TyData::TyParam(_)
        | TyData::TyBase(_)
        | TyData::TypeEval(_)
        | TyData::Never
        | TyData::Invalid(_) => {}
    }

    if ty.is_star_kind(db) && matches!(base.data(db), TyData::AssocTy(_) | TyData::TypeEval(_)) {
        let (extended, ext_obs) = solve_cx
            .assumptions()
            .extend_all_bounds_with_observations(db);
        obs = obs.union(db, ext_obs);
        let (normalized, norm_obs) = crate::analysis::ty::normalize::normalize_ty_with_observations(
            db,
            ty,
            solve_cx.origin_scope(db),
            extended,
        );
        obs = obs.union(db, norm_obs);
        let (constraints, c_obs) = ty_constraints_with_observations(db, normalized);
        obs = obs.union(db, c_obs);
        let (wf, goal_obs) = check_goals_wf_with_observations(db, solve_cx, constraints.list(db));
        return (wf, obs.union(db, goal_obs));
    }

    let (ty_preds, c_obs) = ty_constraints_with_observations(db, ty);
    obs = obs.union(db, c_obs);
    let constraints = ty_preds.list(db);
    let (wf, goal_obs) = if matches!(ty.kind(db), Kind::Abs(_) | Kind::ConstAbs(_)) {
        // `ty_constraints` fills missing parameters of a partial application
        // with inference variables; skip goals mentioning an inference var
        // and check the concrete goals for the supplied arguments.
        let goals: Vec<_> = constraints
            .iter()
            .copied()
            .filter(|&goal| !collect_flags(db, goal).contains(TyFlags::HAS_VAR))
            .collect();
        check_goals_wf_with_observations(db, solve_cx, &goals)
    } else {
        check_goals_wf_with_observations(db, solve_cx, constraints)
    };
    (wf, obs.union(db, goal_obs))
}

/// A well-formedness check that re-enters itself (for example through an
/// impl or constraint whose own header mentions the same type) is
/// provisionally well formed until the fixpoint settles.
fn check_ty_wf_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _solve_cx: TraitSolveCx<'db>,
    _ty: TyId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        WellFormedness::WellFormed,
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

/// Keeps an oscillating ill-formed cycle from toggling back to `WellFormed`
/// past the bounded fixpoint window, while leaving normal multi-round
/// convergence (such as impl-env assembly) unconstrained on early iterations.
fn wf_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(
        WellFormedness<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    value: (
        WellFormedness<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let obs = last.1.union(db, value.1);
    let wf = if cycle.iteration() >= 8 && !last.0.is_wf() {
        last.0
    } else {
        value.0
    };
    (wf, obs)
}

fn check_ty_wf_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(
        WellFormedness<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    value: (
        WellFormedness<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _solve_cx: TraitSolveCx<'db>,
    _ty: TyId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    wf_cycle_fn(db, cycle, last, value)
}

/// Whether `goals`, the bounds that a use of a declaration instantiates, hold
/// under the assumptions of `solve_cx`: the first that does not, with its
/// associated types normalized, makes the use ill-formed.
pub(crate) fn check_goals_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goals: &[TraitInstId<'db>],
) -> WellFormedness<'db> {
    check_goals_wf_with_observations(db, solve_cx, goals).0
}

pub(crate) fn check_goals_wf_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goals: &[TraitInstId<'db>],
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let scope = solve_cx.origin_scope(db);
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    for &goal in goals {
        let (norm_goal, norm_obs) =
            goal.normalize_with_observations(db, scope, solve_cx.assumptions());
        obs = obs.union(db, norm_obs);
        let (unsat, goal_obs) = unsatisfied_goal(db, solve_cx, norm_goal);
        obs = obs.union(db, goal_obs);
        if let Some(wf) = unsat {
            return (wf, obs);
        }
    }
    (WellFormedness::WellFormed, obs)
}

/// Not inlined: `check_ty_wf_structural` recurses once for every level of a
/// nested type, and the locals of constant-expression checking would otherwise
/// add to its stack frame.
#[inline(never)]
fn check_const_ty_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    const_ty: super::const_ty::ConstTyId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (wf, mut obs) = check_ty_wf_structural(db, solve_cx, const_ty.ty(db));
    if !wf.is_wf() {
        return (wf, obs);
    }

    match const_ty.data(db) {
        ConstTyData::Computation { description, .. } => {
            let (evaluated, _, eval_obs) =
                super::const_ty::evaluate_const_ty_in_context_with_observations(
                    db,
                    const_ty,
                    Some(description.ty()),
                    None,
                );
            obs = obs.union(db, eval_obs);
            if evaluated != const_ty {
                let (wf, sub_obs) =
                    check_ty_wf_structural(db, solve_cx, TyId::const_ty(db, evaluated));
                return (wf, obs.union(db, sub_obs));
            }
            if let ConstRepr::Term(term) = description.repr() {
                let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, TyId::const_ty(db, *term));
                return (wf, obs.union(db, sub_obs));
            }
        }
        ConstTyData::Value(value) => {
            let (wf, sub_obs) = check_sem_const_wf(db, solve_cx, value.value());
            return (wf, obs.union(db, sub_obs));
        }
        ConstTyData::Description(value) => {
            let (wf, sub_obs) = check_sem_const_wf(db, solve_cx, *value);
            return (wf, obs.union(db, sub_obs));
        }
        ConstTyData::Abstract(expr, _) => {
            let (wf, sub_obs) = check_const_expr_wf(db, solve_cx, *expr);
            obs = obs.union(db, sub_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
        ConstTyData::TyVar(..)
        | ConstTyData::TyParam(..)
        | ConstTyData::Invalid(..)
        | ConstTyData::UnEvaluated { .. } => {}
    }

    (WellFormedness::WellFormed, obs)
}

fn check_sem_const_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    value: SemConstId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    match value.value(db) {
        SemConstValue::Description(term) => {
            check_ty_wf_structural(db, solve_cx, TyId::const_ty(db, *term))
        }
        SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => {
            for child in elems.iter().copied() {
                let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, sem_const_ty(db, child));
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
                let (wf, sub_obs) = check_sem_const_wf(db, solve_cx, child);
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
            }
            (WellFormedness::WellFormed, obs)
        }
        SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => {
            for child in fields.iter().copied() {
                let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, sem_const_ty(db, child));
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
                let (wf, sub_obs) = check_sem_const_wf(db, solve_cx, child);
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
            }
            (WellFormedness::WellFormed, obs)
        }
        SemConstValue::Type(ty) => check_ty_wf_structural(db, solve_cx, ty.represented),
        SemConstValue::Meta { ty, .. } => check_ty_wf_structural(db, solve_cx, *ty),
        SemConstValue::Unit | SemConstValue::Scalar { .. } => (WellFormedness::WellFormed, obs),
    }
}

fn check_const_expr_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    expr: super::const_expr::ConstExprId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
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

    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    match expr.data(db) {
        ConstExpr::Invocation(invocation) => {
            let mut collector = TyCollector {
                db,
                tys: Vec::new(),
            };
            invocation.key.visit_with(&mut collector);
            invocation.args.visit_with(&mut collector);
            for ty in collector.tys {
                let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, ty);
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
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
                let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, ty);
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
            }
        }
        ConstExpr::Select {
            cond,
            then,
            otherwise,
        } => {
            for ty in [*cond, *then, *otherwise] {
                let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, ty);
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
            }
        }
        ConstExpr::UnOp { expr, .. } | ConstExpr::Field { value: expr, .. } => {
            let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, *expr);
            obs = obs.union(db, sub_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
        ConstExpr::Cast { expr, to } => {
            for ty in [*expr, *to] {
                let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, ty);
                obs = obs.union(db, sub_obs);
                if !wf.is_wf() {
                    return (wf, obs);
                }
            }
        }
        ConstExpr::TraitConst(assoc) => {
            let (wf, sub_obs) = check_projected_trait_use_wf(db, solve_cx, assoc.inst());
            obs = obs.union(db, sub_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
        ConstExpr::InherentConst(use_) => {
            let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, use_.receiver_ty());
            obs = obs.union(db, sub_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
    }

    (WellFormedness::WellFormed, obs)
}

fn check_projected_trait_use_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    for &arg in inst.args(db) {
        let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, arg);
        obs = obs.union(db, sub_obs);
        if !wf.is_wf() {
            return (wf, obs);
        }
    }
    for &ty in inst.assoc_type_bindings(db).values() {
        let (wf, sub_obs) = check_ty_wf_structural(db, solve_cx, ty);
        obs = obs.union(db, sub_obs);
        if !wf.is_wf() {
            return (wf, obs);
        }
    }

    let (unsat, goal_obs) = unsatisfied_goal(db, solve_cx, inst);
    (
        unsat.unwrap_or(WellFormedness::WellFormed),
        obs.union(db, goal_obs),
    )
}

fn unsatisfied_goal<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> (
    Option<WellFormedness<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let assumptions = solve_cx.assumptions();
    let mut table = UnificationTable::new(db);
    let query = CanonicalGoalQuery::new(db, goal, assumptions);
    let (sat, mut obs) = is_goal_query_satisfiable_with_evidence(db, solve_cx, &query);
    let res = if let GoalSatisfiability::UnSat(subgoal) = sat {
        let subgoal = subgoal.map(|subgoal| query.extract_subgoal(&mut table, subgoal));
        obs = obs.union(db, table.take_observations());
        Some(WellFormedness::IllFormed { goal, subgoal })
    } else {
        None
    };
    (res, obs)
}

/// The failure that prevented an applied trait family from forming its goal.
#[salsa::interned]
#[derive(Debug)]
pub(crate) struct FamilyGoalError<'db> {
    #[returns(copy)]
    pub(crate) applied: TyId<'db>,
    pub(crate) error: TraitArgError<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, SalsaValue)]
pub(crate) enum WellFormedness<'db> {
    WellFormed,
    IllFormed {
        goal: TraitInstId<'db>,
        subgoal: Option<TraitInstId<'db>>,
    },
    /// The goal that an applied trait family stands for cannot be formed, as a
    /// default fails for its subject. Carrying the interned error keeps the
    /// diagnostic self-contained if a cycle fixpoint settles on this outcome.
    UnformableGoal(FamilyGoalError<'db>),
}

impl<'db> WellFormedness<'db> {
    pub(crate) fn is_wf(self) -> bool {
        matches!(self, WellFormedness::WellFormed)
    }

    /// The diagnostic that reports an ill-formed use at `span`: an unsatisfied
    /// bound, with the unsatisfied subgoal if `with_subgoal`, or the error of a
    /// goal that cannot be formed, as a bound on the same trait reference
    /// reports it.
    pub(crate) fn diag(
        self,
        db: &'db dyn HirAnalysisDb,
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
            WellFormedness::UnformableGoal(goal_error) => {
                let trait_ = goal_error.applied(db).family_head(db)?.trait_(db);
                super::ty_error::trait_arg_error_diag(db, trait_, goal_error.error(db), span)
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
enum TraitInstWfMode {
    All,
    AllStructural { explicit_args: usize },
    Requirements { explicit_args: usize },
    RequirementsWithoutSelf { explicit_args: usize },
}

impl TraitInstWfMode {
    fn with_self(self) -> bool {
        matches!(
            self,
            Self::All | Self::AllStructural { .. } | Self::Requirements { .. }
        )
    }

    fn with_args(self) -> bool {
        matches!(self, Self::All | Self::AllStructural { .. })
    }

    fn structural(self) -> bool {
        matches!(self, Self::AllStructural { .. })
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
    trait_inst_wf(db, solve_cx, trait_inst, TraitInstWfMode::All).0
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
    .0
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
    .0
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
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        WellFormedness::WellFormed,
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn trait_inst_wf_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(
        WellFormedness<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    value: (
        WellFormedness<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _solve_cx: TraitSolveCx<'db>,
    _trait_inst: TraitInstId<'db>,
    _mode: TraitInstWfMode,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    wf_cycle_fn(db, cycle, last, value)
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
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let self_ty = trait_inst.self_ty(db);
    let check_arg = |idx: usize, ty: TyId<'db>| match mode {
        TraitInstWfMode::All | TraitInstWfMode::AllStructural { .. } => true,
        TraitInstWfMode::Requirements { explicit_args } => {
            idx > explicit_args || ty.is_const_ty(db)
        }
        TraitInstWfMode::RequirementsWithoutSelf { explicit_args } => {
            idx > 0 && (idx > explicit_args || ty.is_const_ty(db))
        }
    };
    let explicit_args = match mode {
        TraitInstWfMode::AllStructural { explicit_args }
        | TraitInstWfMode::Requirements { explicit_args }
        | TraitInstWfMode::RequirementsWithoutSelf { explicit_args } => Some(explicit_args),
        _ => None,
    };
    let scope = solve_cx.normalization_scope_for_trait_inst(db, trait_inst);
    let check_ty = |ty: TyId<'db>| {
        if mode.structural() {
            return check_ty_wf_structural(db, solve_cx, ty);
        }
        if !ty.has_projection(db) {
            return check_ty_wf_with_observations(db, solve_cx, ty);
        }
        check_written_type_wf_with_observations(
            db,
            solve_cx,
            Some(ty),
            &[],
            scope,
            solve_cx.assumptions(),
        )
    };
    for (idx, &ty) in trait_inst.args(db).iter().enumerate() {
        if check_arg(idx, ty) {
            let defaulted = explicit_args.is_some_and(|explicit| idx > explicit);
            let formed_types = if defaulted {
                completed_default_formed_types(
                    db,
                    trait_inst.def(db).into(),
                    idx - 1,
                    trait_inst.args(db),
                )
            } else {
                Vec::new()
            };
            let (wf, arg_obs) = if mode.structural()
                && defaulted
                && (ty.has_projection(db) || !formed_types.is_empty())
            {
                let mut struct_obs =
                    crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
                let types = std::iter::once(ty).chain(formed_types);
                let wf = check_type_structures(
                    db,
                    solve_cx,
                    scope,
                    solve_cx.assumptions(),
                    types,
                    &mut struct_obs,
                )
                .err()
                .unwrap_or(WellFormedness::WellFormed);
                (wf, struct_obs)
            } else if formed_types.is_empty() {
                check_ty(ty)
            } else {
                check_written_type_wf_with_observations(
                    db,
                    solve_cx,
                    Some(ty),
                    &formed_types,
                    scope,
                    solve_cx.assumptions(),
                )
            };
            obs = obs.union(db, arg_obs);
            if !wf.is_wf() {
                return (wf, obs);
            }
        }
    }
    for &ty in trait_inst
        .assoc_type_bindings(db)
        .values()
        .filter(|ty| mode.with_args() || ty.is_const_ty(db))
    {
        let (wf, ty_obs) = check_ty(ty);
        obs = obs.union(db, ty_obs);
        if !wf.is_wf() {
            return (wf, obs);
        }
    }

    let (decl_constraints, c_obs) =
        collect_constraints_with_observations(db, trait_inst.def(db).into());
    obs = obs.union(db, c_obs);
    let constraints = decl_constraints.instantiate(db, trait_inst.args(db));
    let goals: Vec<_> = constraints
        .list(db)
        .iter()
        .copied()
        .filter(|&goal| mode.with_self() || !mentions_ty(db, goal, self_ty))
        .collect();
    let (wf, req_obs) = first_unsatisfied_requirement(db, solve_cx, scope, goals);
    (wf, obs.union(db, req_obs))
}

/// Whether the instantiated requirements `goals` of a trait hold under the
/// assumptions of `solve_cx`, their associated types normalized in `scope`:
/// the first that does not makes the use ill-formed.
fn first_unsatisfied_requirement<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    scope: ScopeId<'db>,
    goals: Vec<TraitInstId<'db>>,
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let assumptions = solve_cx.assumptions();
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let normalized_constraints = PredicateListId::new(
        db,
        goals
            .into_iter()
            .map(|goal| {
                let (norm, norm_obs) = goal.normalize_with_observations(db, scope, assumptions);
                obs = obs.union(db, norm_obs);
                norm
            })
            .collect::<Vec<_>>(),
    );

    for &goal in normalized_constraints.list(db) {
        let mut table = UnificationTable::new(db);
        let query = CanonicalGoalQuery::new(db, goal, assumptions);
        let (sat, query_obs) = is_goal_query_satisfiable_with_evidence(db, solve_cx, &query);
        obs = obs.union(db, query_obs);
        if let GoalSatisfiability::UnSat(subgoal) = sat {
            let subgoal = subgoal.map(|subgoal| query.extract_subgoal(&mut table, subgoal));
            obs = obs.union(db, table.take_observations());
            return (WellFormedness::IllFormed { goal, subgoal }, obs);
        }
    }

    (WellFormedness::WellFormed, obs)
}

/// The well-formedness of a trait family head applied to `args`, the arguments
/// of the application that `ty` is. The arguments are children and have been
/// checked; this looks at the goal the family stands for.
///
/// The requirements of the trait that mention neither the subject nor a
/// parameter not yet given hold or fail for every subject, so they are checked
/// for the arguments given, whether or not the family has its subject yet. The
/// goal of an applied family is not formed here: it is formed and checked where
/// the family is written (`written_goal_wf`), once, and never from inside the
/// check of a completed argument.
///
/// Not inlined: `check_ty_wf_structural` recurses once for every level of a
/// nested type, and the locals of this path would otherwise add to its stack
/// frame.
#[inline(never)]
fn family_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    family: FamilyCon<'db>,
    args: &[TyId<'db>],
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let without_subject = &args[..args.len().min(family.subject_slot(db))];
    unapplied_family_wf(db, solve_cx, family, without_subject)
}

/// The requirements of the trait of `family` that hold whatever is still to be
/// given: `args` are the arguments given so far, the written ones and then the
/// bindings, and what is not given yet, the rest of the written arguments, the
/// ones left to defaults and the subject, is open.
fn unapplied_family_wf<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    family: FamilyCon<'db>,
    args: &[TyId<'db>],
) -> (
    WellFormedness<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let def = family.trait_(db);
    let formals = def.params(db);
    let written = usize::from(family.written(db));
    let given = args.len().min(written);
    let Some(rest) = formals.get(1 + given..) else {
        return (
            WellFormedness::WellFormed,
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    };
    let open: Vec<_> = std::iter::once(formals[0])
        .chain(rest.iter().copied())
        .collect();
    let actuals: Vec<_> = std::iter::once(formals[0])
        .chain(args[..given].iter().copied())
        .chain(rest.iter().copied())
        .collect();
    let owner = GenericParamOwner::Trait(def);
    let goals: Vec<_> = collect_constraints(db, owner)
        .instantiate_identity()
        .list(db)
        .iter()
        .copied()
        .filter(|&goal| {
            !open
                .iter()
                .any(|&formal| requirement_mentions(db, goal, formal))
        })
        .map(|goal| {
            Binder::bind(owner, PredicateListId::new(db, vec![goal]))
                .instantiate(db, &actuals)
                .list(db)[0]
        })
        .collect();
    let bindings: common::indexmap::IndexMap<_, _> = family
        .bindings(db)
        .iter()
        .copied()
        .zip(args.get(written..).unwrap_or_default().iter().copied())
        .collect();
    let family_inst =
        TraitInstId::new(db, def, actuals, bindings, crate::hir_def::ModeMarker::None);
    let scope = solve_cx.normalization_scope_for_trait_inst(db, family_inst);
    first_unsatisfied_requirement(db, solve_cx, scope, goals)
}

/// Whether `value` mentions `ty`, in a projection or constant as well.
pub(crate) fn mentions_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    value: impl TyVisitable<'db>,
    ty: TyId<'db>,
) -> bool {
    mentions(db, value, ty, true)
}

/// Whether the requirement `goal` of a trait mentions `ty`, the parameter of
/// the trait. A braced constant in it is read through its own expression: it
/// carries the substitution of the trait it is written in, which holds every
/// parameter whether the expression names it or not.
fn requirement_mentions<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
    ty: TyId<'db>,
) -> bool {
    mentions(db, goal, ty, false)
}

fn mentions<'db>(
    db: &'db dyn HirAnalysisDb,
    value: impl TyVisitable<'db>,
    ty: TyId<'db>,
    through_const_source: bool,
) -> bool {
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        through_const_source: bool,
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

        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            match const_ty.data(self.db) {
                ConstTyData::Computation { description, .. } if !self.through_const_source => {
                    self.visit_ty(const_ty.ty(self.db));
                    description.visit_with(self);
                }
                ConstTyData::UnEvaluated {
                    body,
                    ty,
                    template_ty,
                    capture: ConstCaptureEnv::Identity(domain),
                    ..
                } if !self.through_const_source => {
                    self.visit_ty(const_ty.ty(self.db));
                    if !self.found {
                        self.found = domain.body_mentions_formal(
                            self.db,
                            *body,
                            template_ty.or(*ty),
                            self.ty,
                        );
                    }
                }
                _ => walk_const_ty(self, const_ty),
            }
        }
    }
    let mut finder = Finder {
        db,
        ty,
        through_const_source,
        found: false,
    };
    value.visit_with(&mut finder);
    finder.found
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub struct TraitGoalSolution<'db> {
    pub(crate) inst: TraitInstId<'db>,
    pub(crate) implementor: ImplementorId<'db>,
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

/// The order chooses one diagnostic when multiple inputs are pending.
/// In particular, a matching derive gives more information than an open
/// goal that a generated module could satisfy. The join is independent
/// of the order in which tables and candidates are visited.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub enum PendingReason {
    Input,
    AuthoredImpl,
    GeneratedModule,
    PendingTraitPath,
    Derive,
}

impl PendingReason {
    pub(crate) fn record(self, pending: &mut Option<Self>) {
        *pending = (*pending).max(Some(self));
    }

    pub(crate) fn message(self) -> &'static str {
        match self {
            Self::Derive => {
                "matching derive request has unsettled `requires` bounds or associated items"
            }
            Self::PendingTraitPath => {
                "an authored `impl` names its trait through an unsettled import or pending module"
            }
            Self::AuthoredImpl => "an authored `impl` depends on pending generated declarations",
            Self::GeneratedModule => {
                "cannot decide trait resolution while generated modules are pending"
            }
            Self::Input => "type depends on an unsettled derive interface or pending module",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub enum GoalSatisfiability<'db> {
    PendingDependency(PendingReason),
    /// Goal is satisfied with the unique solution.
    Satisfied(Solution<'db, TraitGoalSolution<'db>>),
    /// The goal has multiple complete answers or resolution stopped before
    /// satisfiability and uniqueness could be decided.
    NeedsConfirmation {
        /// Complete or partial answers proved before resolution stopped.
        solutions: IndexSet<Solution<'db, TraitGoalSolution<'db>>>,
        /// Whether the answer set is complete, or why resolution stopped.
        completion: TraitSolveCompletion,
    },

    /// Goal contains invalid.
    ContainsInvalid,
    /// The goal is not satisfied.
    /// It contains an unsatisfied subgoal if we can know the exact subgoal
    /// that makes the proof step stuck.
    UnSat(Option<Solution<'db, TraitInstId<'db>>>),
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

    pub(crate) fn merge(self, db: &'db dyn HirAnalysisDb, other: Self) -> Self {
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
        self.extend_all_bounds_with_observations(db).0
    }

    pub(crate) fn extend_all_bounds_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Self,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        extend_all_bounds_with_observations_query(db, self)
    }

    pub(crate) fn extend_supertraits_only_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Self,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        extend_supertraits_only_with_observations_query(db, self)
    }

    fn extend_supertraits_only_with_observations_uncached(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Self,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut work = PredicateWorklist::new(self.list(db));
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;

        while let Some(idx) = work.pop(Expansion::SupertraitsOnly) {
            let pred = work.predicates[idx];
            let hir_trait = pred.def(db);
            let evidence = PredicateListId::new(db, vec![pred]);
            let (super_traits, super_obs) = hir_trait.super_traits_with_observations(db);
            obs = obs.union(db, super_obs);
            for super_trait in super_traits {
                let (inst, norm_obs) = normalize_from_assumptions_with_observations(
                    db,
                    super_trait.instantiate(db, pred.args(db)),
                    hir_trait.scope(),
                    evidence,
                );
                obs = obs.union(db, norm_obs);
                // Member lookup follows only supertraits. The worklist bounds cycles
                // while preserving finite repeated projections in arguments.
                if work.allows_edge(db, idx, inst) {
                    work.derive(db, idx, inst, None);
                }
            }
        }

        (
            Self::new(db, work.predicates.into_iter().collect::<Vec<_>>()),
            obs,
        )
    }

    // Pure projection bounds still affect visibility after evidence expansion
    // stops. Distinguish concrete substitutions, but never key the walk on
    // growing types such as T::Next::Next or nested generic arguments.
    pub(crate) fn implied_trait_defs(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> IndexSet<crate::hir_def::Trait<'db>> {
        let mut defs = IndexSet::new();
        let mut seen = FxHashSet::default();
        let mut pending = self.list(db).to_vec();
        while let Some(pred) = pending.pop() {
            let owner = pred.def(db);
            let args: Vec<_> = pred
                .args(db)
                .iter()
                .map(|&ty| bound_ty_is_concrete(db, ty))
                .collect();
            let bindings: Vec<_> = pred
                .assoc_type_bindings(db)
                .iter()
                .map(|(key, &ty)| (*key, bound_ty_is_concrete(db, ty)))
                .collect();
            if !seen.insert((owner, args, bindings)) {
                continue;
            }
            defs.insert(owner);
            let evidence = PredicateListId::new(db, vec![pred]);
            for edge in trait_direct_expansion_edges(db, owner) {
                let bound = normalize_from_assumptions_with_observations(
                    db,
                    Binder::bind(owner.into(), edge).instantiate(db, pred.args(db)),
                    owner.scope(),
                    evidence,
                )
                .0;
                if !predicate_is_concrete(db, bound) {
                    pending.push(bound);
                }
            }
        }
        defs
    }

    fn extend_all_bounds_with_observations_uncached(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Self,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut work = PredicateWorklist::new(self.list(db));
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;

        let mut seen_self_independent_traits = FxHashSet::default();
        let mut self_dependencies = FxHashMap::default();

        while let Some(idx) = work.pop(Expansion::AllBounds) {
            let pred = work.predicates[idx];
            let hir_trait = pred.def(db);
            let evidence = PredicateListId::new(db, vec![pred]);
            let exit_only = work.embed_depth[idx] == 2;
            let mut subject = pred.self_ty(db);
            let mut blocked_edges = FxHashSet::default();
            while let TyData::AssocTy(assoc_ty) = subject.data(db) {
                blocked_edges.insert((assoc_ty.trait_.def(db), assoc_ty.name));
                subject = assoc_ty.trait_.self_ty(db);
            }

            // 1. Collect super traits
            let (super_traits, super_obs) = hir_trait.super_traits_with_observations(db);
            obs = obs.union(db, super_obs);
            for super_trait in super_traits {
                let inst = super_trait.instantiate(db, pred.args(db));
                if exit_only
                    && inst.assoc_type_bindings(db).is_empty()
                    && !trait_reaches_assoc_type_binding_avoiding(db, inst.def(db), &blocked_edges)
                {
                    continue;
                }
                let (inst, norm_obs) = normalize_from_assumptions_with_observations(
                    db,
                    inst,
                    hir_trait.scope(),
                    evidence,
                );
                obs = obs.union(db, norm_obs);
                let Some(inst) = filter_recursive_projections(db, pred, inst) else {
                    continue;
                };

                if work.allows_edge(db, idx, inst) {
                    work.derive(db, idx, inst, None);
                }
            }

            // 2. Collect depth-1 associated type bounds (when `pred`'s subject
            // is not an associated-type projection), propagate bounds for
            // explicitly bound associated types (including mode-qualified shape
            // bindings), and preserve finite depth-2+ bounds that can reach an
            // associated-type equality binding (such as `type Out: Sub<Elem = X>`).
            // Recursive or pure-bound projection chains are resolved on demand
            // in the trait solver.
            let subject_is_assoc_ty = !blocked_edges.is_empty();

            // Only share deeper equality searches. Roots need their own depth-1
            // bounds and explicit bindings can change the projected subject.
            if subject_is_assoc_ty
                && !work.direct_exits_only[idx]
                && pred.assoc_type_bindings(db).is_empty()
                && !*self_dependencies
                    .entry(hir_trait)
                    .or_insert_with(|| trait_equality_depends_on_self(db, hir_trait))
            {
                let eq_obs = expand_independent_equalities_with_observations(
                    db,
                    pred,
                    &mut seen_self_independent_traits,
                    |bound| {
                        work.derive(db, idx, bound, None);
                    },
                );
                obs = obs.union(db, eq_obs);
                continue;
            }
            let formal_trait =
                TraitInstId::new_simple(db, hir_trait, hir_trait.params(db).to_vec());
            for trait_type in hir_trait.assoc_types(db) {
                // Get the associated type name
                let Some(assoc_ty_name) = trait_type.name(db) else {
                    continue;
                };
                let explicitly_bound = pred
                    .assoc_type_bindings(db)
                    .keys()
                    .any(|binding| binding.name == assoc_ty_name);

                let edge = (hir_trait, assoc_ty_name);
                if !explicitly_bound && blocked_edges.contains(&edge) {
                    continue;
                }

                // Keep the entire bound in declaration coordinates until every
                // formal, including non-Self trait parameters, is instantiated.
                let assoc_ty = TyId::assoc_ty(db, formal_trait.trait_ref(db), assoc_ty_name);

                let (assoc_bounds, assoc_obs) =
                    assoc_ty.assoc_type_bounds_with_observations(db, trait_type);
                obs = obs.union(db, assoc_obs);
                for bound in assoc_bounds {
                    if !work.allows_edge(db, idx, bound) {
                        continue;
                    }
                    if (exit_only || (subject_is_assoc_ty && !explicitly_bound))
                        && bound.assoc_type_bindings(db).is_empty()
                    {
                        let mut next_blocked = blocked_edges.clone();
                        next_blocked.insert(edge);
                        if !trait_reaches_assoc_type_binding_avoiding(
                            db,
                            bound.def(db),
                            &next_blocked,
                        ) {
                            continue;
                        }
                    }
                    let (trait_inst, norm_obs) = normalize_from_assumptions_with_observations(
                        db,
                        Binder::bind(hir_trait.into(), bound).instantiate(db, pred.args(db)),
                        hir_trait.scope(),
                        evidence,
                    );
                    obs = obs.union(db, norm_obs);
                    // An equality can make the bound a concrete one,
                    // `[u256; 3]: Collection` from `H: Holds<Base = [u256; 3]>`.
                    // An implementation proves that, so it is not assumed: as
                    // a written bound on a concrete type would be (6-0005), it
                    // would be a second candidate for every method of the impl.
                    // A bound still generic in an argument or a binding,
                    // `Reader: Read<T>`, is evidence no implementation gives.
                    let Some(trait_inst) = filter_recursive_projections(db, pred, trait_inst)
                    else {
                        continue;
                    };
                    if predicate_is_concrete(db, trait_inst) {
                        continue;
                    }
                    work.derive(db, idx, trait_inst, Some(bound));
                }
            }
        }

        (
            Self::new(db, work.predicates.into_iter().collect::<Vec<_>>()),
            obs,
        )
    }
}

// Indices stay stable because the set is append-only. Compare only along
// the derivation path so independent assumptions cannot prune one another.
struct PredicateWorklist<'db> {
    predicates: IndexSet<TraitInstId<'db>>,
    parents: Vec<Option<usize>>,
    incoming: Vec<Option<TraitInstId<'db>>>,
    embed_depth: Vec<u8>,
    path_depth: Vec<u8>,
    expanded: Vec<bool>,
    direct_exits_only: Vec<bool>,
    pending_direct: Vec<usize>,
    pending_zero: Vec<usize>,
    pending_one: Vec<usize>,
    pending_exits: Vec<usize>,
    permutations: Permutations<'db>,
    embed_memo: EmbedMemo<'db>,
}

impl<'db> PredicateWorklist<'db> {
    fn new(roots: &[TraitInstId<'db>]) -> Self {
        let predicates: IndexSet<_> = roots.iter().copied().collect();
        let n = predicates.len();
        Self {
            parents: vec![None; n],
            incoming: vec![None; n],
            embed_depth: vec![0; n],
            path_depth: vec![0; n],
            expanded: vec![false; n],
            direct_exits_only: vec![false; n],
            pending_direct: Vec::new(),
            pending_zero: (0..n).collect(),
            pending_one: Vec::new(),
            pending_exits: Vec::new(),
            predicates,
            permutations: Permutations::default(),
            embed_memo: FxHashMap::default(),
        }
    }

    fn pop(&mut self, expansion: Expansion) -> Option<usize> {
        loop {
            let idx = self
                .pending_zero
                .pop()
                .or_else(|| self.pending_one.pop())
                .or_else(|| match expansion {
                    Expansion::SupertraitsOnly => None,
                    Expansion::AllBounds => self.pending_exits.pop(),
                })
                .or_else(|| self.pending_direct.pop())?;
            // A promotion to depth zero leaves a stale entry at depth one.
            if !self.expanded[idx] {
                self.expanded[idx] = true;
                return Some(idx);
            }
        }
    }

    fn allows_edge(&self, db: &'db dyn HirAnalysisDb, idx: usize, edge: TraitInstId<'db>) -> bool {
        !self.direct_exits_only[idx]
            || (edge.def(db) != self.predicates[idx].def(db)
                && !edge.assoc_type_bindings(db).is_empty())
    }

    fn derive(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        parent: usize,
        inst: TraitInstId<'db>,
        incoming: Option<TraitInstId<'db>>,
    ) {
        let (derived, inserted) = self.predicates.insert_full(inst);
        // Path depth never decreases along edges, so expanded depths are final.
        // Only expanded nodes are parents, making reparenting cycle-free.
        if !inserted && self.expanded[derived] {
            return;
        }
        // A normalized predicate can hide the projection that produced it.
        // Compare the original declarations along this derivation path.
        let mut repeated = incoming.is_none();
        let mut permutation = false;
        let mut embed_depth = 0u8;
        let mut next = Some(parent);
        while let Some(idx) = next {
            next = self.parents[idx];
            repeated |= self.incoming[idx] == incoming;
            let anc = self.predicates[idx];
            if anc.def(db) != inst.def(db) {
                continue;
            }
            let grows = if anc.args(db) != inst.args(db) {
                let small = anc.args(db);
                let large = inst.args(db);
                // Shifting or duplicating existing arguments can embed positionally
                // without growing the set of types.
                if large.iter().all(|arg| small.contains(arg)) {
                    permutation |= small.iter().all(|arg| large.contains(arg));
                    continue;
                }
                args_embed(
                    db,
                    small,
                    large,
                    introduces_const(db, small, large),
                    &mut self.embed_memo,
                )
            } else {
                // Adding a binding alone does not grow an existing type.
                let mut changed = false;
                let embeds = anc.assoc_type_bindings(db).iter().all(|(key, &a)| {
                    inst.assoc_type_bindings(db).get(key).is_some_and(|&b| {
                        changed |= a != b;
                        ty_embeds(
                            db,
                            a,
                            b,
                            introduces_const(db, &[a], &[b]),
                            &mut self.embed_memo,
                        )
                    })
                });
                embeds && changed
            };
            if grows {
                embed_depth = embed_depth.max(self.embed_depth[idx].saturating_add(1));
            }
        }
        let path_depth = self.path_depth[parent].max(embed_depth);
        let queue_tier = match path_depth {
            0 => Some(0u8),
            1 => Some(1),
            // At the cutoff only inspect unused equality exits on projections.
            // Follow their consequences while they introduce no further growth.
            2 if self.path_depth[parent] < 2
                && matches!(inst.self_ty(db).data(db), TyData::AssocTy(_)) =>
            {
                Some(2)
            }
            2 if embed_depth == 0 => Some(2),
            _ => None,
        };
        if inserted {
            let stop = permutation
                && self
                    .permutations
                    .exhausted(db, inst.def(db), inst.args(db), repeated);
            self.parents.push(Some(parent));
            self.incoming.push(incoming);
            self.embed_depth.push(embed_depth);
            self.path_depth.push(path_depth);
            self.direct_exits_only.push(stop);
            self.expanded.push(false);
            // Defer direct equalities until normal paths have had a chance
            // to promote this predicate. Their consequences inherit its depth.
            if stop {
                if queue_tier.is_some() {
                    self.pending_direct.push(derived);
                }
                return;
            }
        } else if self.direct_exits_only[derived] || path_depth < self.path_depth[derived] {
            if self.direct_exits_only[derived] && queue_tier.is_none() {
                return;
            }
            if permutation
                && self
                    .permutations
                    .exhausted(db, inst.def(db), inst.args(db), repeated)
            {
                return;
            }
            self.direct_exits_only[derived] = false;
            self.parents[derived] = Some(parent);
            self.incoming[derived] = incoming;
            self.embed_depth[derived] = embed_depth;
            self.path_depth[derived] = path_depth;
        } else {
            return;
        }

        match queue_tier {
            Some(0) => self.pending_zero.push(derived),
            Some(1) => self.pending_one.push(derived),
            Some(2) => self.pending_exits.push(derived),
            _ => {}
        }
    }
}

type EmbedMemo<'db> = FxHashMap<(TyId<'db>, TyId<'db>, bool), bool>;

// Compare the entire argument list so a rotation of existing constants
// stays exact, while an unbounded sequence of new values counts as growth.
fn introduces_const<'db>(
    db: &'db dyn HirAnalysisDb,
    small: &[TyId<'db>],
    large: &[TyId<'db>],
) -> bool {
    let subtys = |args: &[TyId<'db>]| {
        let mut types = FxHashSet::default();
        for &arg in args {
            collect_ty_subtys(db, arg, &mut types);
        }
        types
    };
    let mut constants = subtys(large);
    constants.retain(|ty| matches!(ty.data(db), TyData::ConstTy(_)));
    !constants.is_empty() && !constants.is_subset(&subtys(small))
}

fn args_embed<'db>(
    db: &'db dyn HirAnalysisDb,
    small: &[TyId<'db>],
    large: &[TyId<'db>],
    allow_const_wildcard: bool,
    memo: &mut EmbedMemo<'db>,
) -> bool {
    small.len() == large.len()
        && small
            .iter()
            .zip(large)
            .all(|(&a, &b)| ty_embeds(db, a, b, allow_const_wildcard, memo))
}

fn ty_embeds<'db>(
    db: &'db dyn HirAnalysisDb,
    small: TyId<'db>,
    large: TyId<'db>,
    allow_const_wildcard: bool,
    memo: &mut EmbedMemo<'db>,
) -> bool {
    if let Some(&result) = memo.get(&(small, large, allow_const_wildcard)) {
        return result;
    }
    let result = small == large
        || match (small.data(db), large.data(db)) {
            (TyData::ConstTy(_), TyData::ConstTy(_)) => allow_const_wildcard,
            (s, TyData::TyApp(l, r)) => {
                ty_embeds(db, small, *l, allow_const_wildcard, memo)
                    || ty_embeds(db, small, *r, allow_const_wildcard, memo)
                    || matches!(s, TyData::TyApp(a, b) if ty_embeds(db, *a, *l, allow_const_wildcard, memo) && ty_embeds(db, *b, *r, allow_const_wildcard, memo))
            }
            (s, TyData::AssocTy(l)) => {
                l.trait_
                    .args(db)
                    .iter()
                    .any(|&b| ty_embeds(db, small, b, allow_const_wildcard, memo))
                    || matches!(s, TyData::AssocTy(s) if s.name == l.name && s.mode == l.mode
                    && s.trait_.def(db) == l.trait_.def(db)
                    && args_embed(db, s.trait_.args(db), l.trait_.args(db), allow_const_wildcard, memo))
            }
            (s, TyData::QualifiedTy(l)) => {
                let large_ref = l.trait_ref(db);
                large_ref
                    .args(db)
                    .iter()
                    .any(|&b| ty_embeds(db, small, b, allow_const_wildcard, memo))
                    || matches!(s, TyData::QualifiedTy(s) if s.trait_ref(db).def(db) == large_ref.def(db)
                    && args_embed(db, s.trait_ref(db).args(db), large_ref.args(db), allow_const_wildcard, memo))
            }
            _ => false,
        };
    memo.insert((small, large, allow_const_wildcard), result);
    result
}

// Normalizing implied bounds can resolve traits under assumptions that lead
// back here. Iterate from the unextended list; extension only adds bounds.
#[salsa::tracked(
    returns(clone),
    cycle_initial = extend_all_bounds_cycle_initial,
    cycle_fn = extend_all_bounds_cycle_fn
)]
fn extend_all_bounds_with_observations_query<'db>(
    db: &'db dyn HirAnalysisDb,
    predicates: PredicateListId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    predicates.extend_all_bounds_with_observations_uncached(db)
}

#[salsa::tracked(
    returns(clone),
    cycle_initial = extend_all_bounds_cycle_initial,
    cycle_fn = extend_all_bounds_cycle_fn
)]
fn extend_supertraits_only_with_observations_query<'db>(
    db: &'db dyn HirAnalysisDb,
    predicates: PredicateListId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    predicates.extend_supertraits_only_with_observations_uncached(db)
}

fn extend_all_bounds_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    predicates: PredicateListId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        predicates,
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn extend_all_bounds_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        PredicateListId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        PredicateListId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _predicates: PredicateListId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

pub(crate) fn assoc_type_implied_supertrait_bounds<'db>(
    db: &'db dyn HirAnalysisDb,
    owner_trait: crate::hir_def::Trait<'db>,
    assoc_name: IdentId<'db>,
) -> PredicateListId<'db> {
    assoc_type_implied_supertrait_bounds_with_observations(db, owner_trait, assoc_name).0
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = assoc_type_implied_supertrait_bounds_cycle_initial,
    cycle_fn = assoc_type_implied_supertrait_bounds_cycle_fn
)]
pub(crate) fn assoc_type_implied_supertrait_bounds_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    owner_trait: crate::hir_def::Trait<'db>,
    assoc_name: IdentId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let Some(trait_type) = owner_trait
        .assoc_types(db)
        .find(|trait_type| trait_type.name(db) == Some(assoc_name))
    else {
        return (
            PredicateListId::empty_list(db),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    };
    let formal_trait = TraitInstId::new_simple(db, owner_trait, owner_trait.params(db).to_vec());
    let formal_assoc_ty = TyId::assoc_ty(db, formal_trait.trait_ref(db), assoc_name);
    let (bounds, obs) = formal_assoc_ty.assoc_type_bounds_with_observations(db, trait_type);
    let (extended, ext_obs) =
        PredicateListId::new(db, bounds).extend_supertraits_only_with_observations(db);
    (extended, obs.union(db, ext_obs))
}

fn assoc_type_implied_supertrait_bounds_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _owner_trait: crate::hir_def::Trait<'db>,
    _assoc_name: IdentId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        PredicateListId::empty_list(db),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn assoc_type_implied_supertrait_bounds_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        PredicateListId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        PredicateListId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _owner_trait: crate::hir_def::Trait<'db>,
    _assoc_name: IdentId<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

type AssocKey<'db> = (crate::hir_def::Trait<'db>, crate::hir_def::IdentId<'db>);

fn trait_direct_expansion_edges<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: crate::hir_def::Trait<'db>,
) -> Vec<TraitInstId<'db>> {
    trait_direct_expansion_edges_with_observations(db, trait_).0
}

fn trait_direct_expansion_edges_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: crate::hir_def::Trait<'db>,
) -> (
    Vec<TraitInstId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let params = trait_.params(db);
    let mut edges = Vec::new();
    let (super_traits, mut obs) = trait_.super_traits_with_observations(db);
    for super_trait in super_traits {
        edges.push(super_trait.instantiate(db, params));
    }
    let formal_trait = TraitInstId::new_simple(db, trait_, params.to_vec());
    for trait_type in trait_.assoc_types(db) {
        let Some(assoc_ty_name) = trait_type.name(db) else {
            continue;
        };
        let assoc_ty = TyId::assoc_ty(db, formal_trait.trait_ref(db), assoc_ty_name);
        let (assoc_bounds, assoc_obs) =
            assoc_ty.assoc_type_bounds_with_observations(db, trait_type);
        obs = obs.union(db, assoc_obs);
        edges.extend(assoc_bounds);
    }
    (edges, obs)
}

fn predicate_is_concrete<'db>(db: &'db dyn HirAnalysisDb, pred: TraitInstId<'db>) -> bool {
    pred.args(db)
        .iter()
        .chain(pred.assoc_type_bindings(db).values())
        .all(|&ty| bound_ty_is_concrete(db, ty))
}

fn bound_ty_is_concrete<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    !ty.has_invalid(db) && !ty.has_param(db) && !ty.has_projection(db)
}

fn trait_reaches_assoc_type_binding<'db>(
    db: &'db dyn HirAnalysisDb,
    start: crate::hir_def::Trait<'db>,
) -> bool {
    trait_reaches_assoc_type_binding_avoiding(db, start, &FxHashSet::default())
}

type EqualityNode<'db> = (crate::hir_def::Trait<'db>, Vec<TyId<'db>>);

// Exact deduplication alone allows n! orderings. Limit recursive expansion
// separately for each trait and multiset, leaving unrelated arguments alone.
#[derive(Default)]
struct Permutations<'db>(FxHashMap<EqualityNode<'db>, PermutationVisits>);

#[derive(Default)]
struct PermutationVisits {
    limit: u8,
    total: u8,
    repeated: u8,
}

impl<'db> Permutations<'db> {
    fn exhausted(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        trait_: crate::hir_def::Trait<'db>,
        args: &[TyId<'db>],
        repeated: bool,
    ) -> bool {
        use salsa::plumbing::AsId;
        let mut key = args.to_vec();
        key.sort_unstable_by_key(|arg| arg.as_id());
        // Each recursive edge can retain a distinct cutoff predicate and
        // its equality consequences. Budget for the width of that frontier.
        let visits = self.0.entry((trait_, key)).or_insert_with(|| {
            let width = trait_direct_expansion_edges(db, trait_)
                .iter()
                .filter(|edge| edge.def(db) == trait_)
                .count();
            PermutationVisits {
                limit: (64 / width.clamp(1, 64)) as u8,
                ..Default::default()
            }
        });
        // Reserve half the budget for paths taking a new declaration.
        if visits.total >= visits.limit || (repeated && visits.repeated >= visits.limit.div_ceil(2))
        {
            return true;
        }
        visits.total += 1;
        visits.repeated += u8::from(repeated);
        false
    }
}

struct ActiveFrame<'db> {
    node: EqualityNode<'db>,
    incoming: Option<TraitInstId<'db>>,
    lowlink: usize,
    min_pruned_anc: usize,
    // A fresh traversal gets a new permutation budget.
    budget_pruned: bool,
    scc_start: usize,
}

fn expand_independent_equalities_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    root: TraitInstId<'db>,
    seen_self_independent_traits: &mut FxHashSet<EqualityNode<'db>>,
    mut emit: impl FnMut(TraitInstId<'db>),
) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let mut permutations = Permutations::default();
    let mut active_stack: Vec<ActiveFrame<'db>> = Vec::new();
    let mut active_index: FxHashMap<EqualityNode<'db>, usize> = FxHashMap::default();
    let mut scc_stack: Vec<EqualityNode<'db>> = Vec::new();
    let mut in_scc: FxHashMap<EqualityNode<'db>, (usize, usize, bool)> = FxHashMap::default();
    // The caller already traversed the projections in the root subject.
    let mut prefix = Vec::new();
    let mut subject = root.self_ty(db);
    while let TyData::AssocTy(assoc) = subject.data(db) {
        prefix.push((assoc.trait_, assoc.name));
        subject = assoc.trait_.self_ty(db);
    }
    let root = (root.def(db), root.args(db)[1..].to_vec());
    // A None frame finishes the current node after all its children.
    let mut pending = vec![Some((root, None))];
    while let Some(frame) = pending.pop() {
        let Some((node, incoming)) = frame else {
            let frame = active_stack.pop().unwrap();
            let depth = active_stack.len();
            active_index.remove(&frame.node);
            if let Some(parent) = active_stack.last_mut() {
                parent.lowlink = parent.lowlink.min(frame.lowlink);
                parent.min_pruned_anc = parent.min_pruned_anc.min(frame.min_pruned_anc);
                parent.budget_pruned |= frame.budget_pruned;
            }
            if frame.lowlink < depth {
                if frame.min_pruned_anc == usize::MAX || frame.min_pruned_anc <= frame.lowlink {
                    scc_stack.push(frame.node.clone());
                    in_scc.insert(
                        frame.node,
                        (frame.lowlink, frame.min_pruned_anc, frame.budget_pruned),
                    );
                }
            } else {
                let members: Vec<_> = scc_stack.drain(frame.scc_start..).collect();
                for member in &members {
                    in_scc.remove(member);
                }
                if frame.budget_pruned {
                    continue;
                }
                if frame.min_pruned_anc == usize::MAX {
                    seen_self_independent_traits.insert(frame.node);
                    seen_self_independent_traits.extend(members);
                } else if depth > 0 && frame.min_pruned_anc >= depth {
                    seen_self_independent_traits.insert(frame.node);
                }
            }
            continue;
        };
        if seen_self_independent_traits.contains(&node) {
            continue;
        }
        if let Some(&anc_idx) = active_index.get(&node) {
            if let Some(parent) = active_stack.last_mut() {
                parent.lowlink = parent.lowlink.min(anc_idx);
            }
            continue;
        }
        if let Some(&(scc_low, scc_pruned, scc_budget_pruned)) = in_scc.get(&node) {
            if let Some(parent) = active_stack.last_mut() {
                parent.lowlink = parent.lowlink.min(scc_low);
                parent.min_pruned_anc = parent.min_pruned_anc.min(scc_pruned);
                parent.budget_pruned |= scc_budget_pruned;
            }
            continue;
        }
        let trait_ = node.0;
        let args = &node.1;
        let same_multiset_anc = active_stack.iter().any(|anc| {
            anc.node.0 == trait_
                && anc.node.1.iter().all(|arg| args.contains(arg))
                && args.iter().all(|arg| anc.node.1.contains(arg))
        });
        let repeated = active_stack.iter().any(|frame| frame.incoming == incoming);
        let at_limit = same_multiset_anc && permutations.exhausted(db, trait_, args, repeated);
        let grows_from = |old_args: &[TyId<'db>]| {
            let mut subtys = FxHashSet::default();
            for &arg in old_args {
                collect_ty_subtys(db, arg, &mut subtys);
            }
            args.iter().any(|&arg| {
                if subtys.contains(&arg) {
                    return false;
                }
                if arg.has_param(db) || arg.has_projection(db) {
                    return true;
                }
                // Concrete arguments can also grow by repeated wrapping.
                let mut nested = FxHashSet::default();
                collect_ty_subtys(db, arg, &mut nested);
                old_args.iter().any(|old| nested.contains(old))
            })
        };
        let growth_ancestor = active_stack
            .iter()
            .position(|anc| anc.node.0 == trait_ && grows_from(&anc.node.1));
        let growing_prefix: Vec<_> = prefix
            .iter()
            .filter(|(owner, _)| owner.def(db) == trait_ && grows_from(&owner.args(db)[1..]))
            .map(|(_, name)| *name)
            .collect();
        // The caller may pass this very trait's Self as a real argument.
        // Reserve an index outside the declaration for the local receiver.
        let TyData::TyParam(receiver) = trait_.params(db)[0].data(db) else {
            unreachable!()
        };
        let mut receiver = receiver.clone();
        receiver.idx = usize::MAX;
        let formal_self = TyId::new(db, TyData::TyParam(receiver));
        let mut formal_args = vec![formal_self];
        formal_args.extend_from_slice(args);
        let depth = active_stack.len();
        active_index.insert(node.clone(), depth);
        active_stack.push(ActiveFrame {
            node,
            incoming,
            lowlink: depth,
            min_pruned_anc: usize::MAX,
            budget_pruned: at_limit,
            scc_start: scc_stack.len(),
        });
        pending.push(None);
        let (edges, edge_obs) = trait_direct_expansion_edges_with_observations(db, trait_);
        obs = obs.union(db, edge_obs);
        for edge in edges {
            let reaches_binding = trait_reaches_assoc_type_binding(db, edge.def(db));
            if edge.assoc_type_bindings(db).is_empty() && !reaches_binding {
                continue;
            }
            let inst = Binder::bind(trait_.into(), edge).instantiate(db, &formal_args);
            if !inst.assoc_type_bindings(db).is_empty() {
                obs = obs.union(
                    db,
                    emit_binding_consequences_with_observations(db, inst, formal_self, &mut emit),
                );
            }
            // A cutoff node still contributes its direct bindings above.
            if at_limit || !reaches_binding {
                continue;
            }
            // Compare declaration edges before substitution. Growth blocks only
            // edges already taken on this path, leaving sibling projections open.
            let repeated_prefix = matches!(edge.self_ty(db).data(db),
                TyData::AssocTy(assoc) if growing_prefix.contains(&assoc.name));
            let blocked_at = if repeated_prefix {
                Some(0)
            } else {
                growth_ancestor.filter(|&ancestor| {
                    active_stack[ancestor + 1..]
                        .iter()
                        .any(|frame| frame.incoming == Some(edge))
                })
            };
            if let Some(ancestor) = blocked_at {
                let current = active_stack.last_mut().unwrap();
                current.min_pruned_anc = current.min_pruned_anc.min(ancestor);
                continue;
            }
            pending.push(Some((
                (inst.def(db), inst.args(db)[1..].to_vec()),
                Some(edge),
            )));
        }
    }
    obs
}

fn is_binding_consequence<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    edge: TraitInstId<'db>,
) -> bool {
    match edge.self_ty(db).data(db) {
        TyData::AssocTy(assoc) => inst
            .assoc_type_bindings(db)
            .keys()
            .any(|key| key.name == assoc.name),
        _ => true,
    }
}

// Keep projections of the synthetic receiver local until normalization
// exposes a bound on an actual argument.
fn emit_binding_consequences_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    binding: TraitInstId<'db>,
    formal_self: TyId<'db>,
    emit: &mut impl FnMut(TraitInstId<'db>),
) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let mut work = PredicateWorklist::new(&[binding]);
    while let Some(idx) = work.pop(Expansion::AllBounds) {
        let inst = work.predicates[idx];
        let owner = inst.def(db);
        let evidence = PredicateListId::new(db, vec![inst]);
        let (edges, edge_obs) = trait_direct_expansion_edges_with_observations(db, owner);
        obs = obs.union(db, edge_obs);
        for edge in edges {
            if !work.allows_edge(db, idx, edge) || !is_binding_consequence(db, inst, edge) {
                continue;
            }
            let (bound, norm_obs) = normalize_from_assumptions_with_observations(
                db,
                Binder::bind(owner.into(), edge).instantiate(db, inst.args(db)),
                owner.scope(),
                evidence,
            );
            obs = obs.union(db, norm_obs);
            let Some(bound) = filter_recursive_projections(db, inst, bound) else {
                continue;
            };
            if predicate_is_concrete(db, bound) {
                continue;
            }
            if !collect_predicate_subtys(db, bound).contains(&formal_self) {
                emit(bound);
            } else if !bound.assoc_type_bindings(db).is_empty() {
                work.derive(db, idx, bound, Some(edge));
            }
        }
    }
    obs
}

// The receiver of each edge changes with Self. Only uses outside that
// position can pass Self into an equality or a later trait argument.
fn trait_equality_depends_on_self<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_def: crate::hir_def::Trait<'db>,
) -> bool {
    let mut visited = FxHashSet::default();
    // Before an equality, follow paths to bindings. After one, inspect
    // transferred bounds even if they lead to no further equality. Different
    // incoming bindings can expose different associated types on the same trait.
    let mut stack = vec![(trait_def, None)];
    while let Some((trait_, incoming)) = stack.pop() {
        if !visited.insert((trait_, incoming)) {
            continue;
        }
        let mut subtys = FxHashSet::default();
        for edge in trait_direct_expansion_edges(db, trait_) {
            if let Some(inst) = incoming {
                if !is_binding_consequence(db, inst, edge) {
                    continue;
                }
                stack.push((edge.def(db), Some(edge)));
            } else {
                let reaches_binding = trait_reaches_assoc_type_binding(db, edge.def(db));
                if !edge.assoc_type_bindings(db).is_empty() {
                    stack.push((edge.def(db), Some(edge)));
                } else if !reaches_binding {
                    continue;
                }
                if reaches_binding {
                    stack.push((edge.def(db), None));
                }
            }
            for &ty in edge.args(db)[1..]
                .iter()
                .chain(edge.assoc_type_bindings(db).values())
            {
                collect_ty_subtys(db, ty, &mut subtys);
            }
            if subtys.contains(&trait_.params(db)[0]) {
                return true;
            }
        }
    }
    false
}

// An equality reachable only by repeating an already-traversed
// `(Trait, AssocTyName)` projection edge cannot justify expanding an unbound
// intermediate projection.
fn trait_reaches_assoc_type_binding_avoiding<'db>(
    db: &'db dyn HirAnalysisDb,
    start: crate::hir_def::Trait<'db>,
    blocked_edges: &FxHashSet<(crate::hir_def::Trait<'db>, IdentId<'db>)>,
) -> bool {
    let mut visited = FxHashSet::default();
    let mut stack = vec![start];
    while let Some(trait_) = stack.pop() {
        if !visited.insert(trait_) {
            continue;
        }
        for edge in trait_direct_expansion_edges(db, trait_) {
            if let TyData::AssocTy(assoc_ty) = edge.self_ty(db).data(db)
                && blocked_edges.contains(&(trait_, assoc_ty.name))
            {
                continue;
            }
            if !edge.assoc_type_bindings(db).is_empty() {
                return true;
            }
            stack.push(edge.def(db));
        }
    }
    false
}

fn collect_ty_subtys<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    out: &mut FxHashSet<TyId<'db>>,
) {
    struct SubtyCollector<'db, 'a> {
        db: &'db dyn HirAnalysisDb,
        out: &'a mut FxHashSet<TyId<'db>>,
    }

    impl<'db> TyVisitor<'db> for SubtyCollector<'db, '_> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.out.insert(ty) {
                walk_ty(self, ty);
            }
        }
    }

    let mut collector = SubtyCollector { db, out };
    ty.visit_with(&mut collector);
}

fn collect_predicate_subtys<'db>(
    db: &'db dyn HirAnalysisDb,
    pred: TraitInstId<'db>,
) -> FxHashSet<TyId<'db>> {
    let mut subtys = FxHashSet::default();
    for &arg in pred.args(db) {
        collect_ty_subtys(db, arg, &mut subtys);
    }
    for &ty in pred.assoc_type_bindings(db).values() {
        collect_ty_subtys(db, ty, &mut subtys);
    }
    subtys
}

fn collect_ty_assoc_keys_checking_cycles<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    skip_existing: Option<&FxHashSet<TyId<'db>>>,
    memo: &mut FxHashMap<TyId<'db>, FxHashSet<AssocKey<'db>>>,
    active: &mut FxHashSet<TyId<'db>>,
) -> Result<FxHashSet<AssocKey<'db>>, ()> {
    if !ty.has_projection(db) {
        return Ok(FxHashSet::default());
    }
    if let Some(cached) = memo.get(&ty) {
        return Ok(cached.clone());
    }
    if !active.insert(ty) {
        return Ok(FxHashSet::default());
    }

    let result = match ty.data(db) {
        TyData::ConstTy(const_ty) => {
            collect_ty_assoc_keys_checking_cycles(db, const_ty.ty(db), skip_existing, memo, active)
        }
        TyData::AssocTy(assoc_ty) => {
            let mut keys = FxHashSet::default();
            for &arg in assoc_ty.trait_.args(db) {
                keys.extend(collect_ty_assoc_keys_checking_cycles(
                    db,
                    arg,
                    skip_existing,
                    memo,
                    active,
                )?);
            }
            let key = (assoc_ty.trait_.def(db), assoc_ty.name);
            let is_existing = skip_existing.is_some_and(|existing| existing.contains(&ty));
            if !keys.insert(key) && !is_existing {
                active.remove(&ty);
                return Err(());
            }
            Ok(keys)
        }
        TyData::QualifiedTy(trait_inst) => {
            let mut keys = FxHashSet::default();
            for &arg in trait_inst.args(db) {
                keys.extend(collect_ty_assoc_keys_checking_cycles(
                    db,
                    arg,
                    skip_existing,
                    memo,
                    active,
                )?);
            }
            for &bound_ty in trait_inst.assoc_type_bindings(db).values() {
                keys.extend(collect_ty_assoc_keys_checking_cycles(
                    db,
                    bound_ty,
                    skip_existing,
                    memo,
                    active,
                )?);
            }
            Ok(keys)
        }
        TyData::TyApp(lhs, rhs) => {
            let mut keys =
                collect_ty_assoc_keys_checking_cycles(db, *lhs, skip_existing, memo, active)?;
            keys.extend(collect_ty_assoc_keys_checking_cycles(
                db,
                *rhs,
                skip_existing,
                memo,
                active,
            )?);
            Ok(keys)
        }
        _ => Ok(FxHashSet::default()),
    };

    active.remove(&ty);
    if let Ok(ref keys) = result {
        memo.insert(ty, keys.clone());
    }
    result
}

fn expansion_reaches_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    start: crate::hir_def::Trait<'db>,
    target: crate::hir_def::Trait<'db>,
) -> bool {
    let mut visited = FxHashSet::default();
    let mut stack = vec![start];
    while let Some(owner) = stack.pop() {
        if owner == target {
            return true;
        }
        if visited.insert(owner) {
            stack.extend(
                trait_direct_expansion_edges(db, owner)
                    .into_iter()
                    .map(|edge| edge.def(db)),
            );
        }
    }
    false
}

enum Expansion {
    SupertraitsOnly,
    AllBounds,
}

// Arguments identify the predicate, but each associated equality can
// independently transfer bounds to its right-hand side.
fn filter_recursive_projections<'db>(
    db: &'db dyn HirAnalysisDb,
    pred: TraitInstId<'db>,
    inst: TraitInstId<'db>,
) -> Option<TraitInstId<'db>> {
    if !predicate_has_recursive_assoc_projection(db, inst) {
        return Some(inst);
    }

    let pred_subtys = collect_predicate_subtys(db, pred);
    let mut memo = FxHashMap::default();
    let mut recursive = |ty| {
        collect_ty_assoc_keys_checking_cycles(
            db,
            ty,
            Some(&pred_subtys),
            &mut memo,
            &mut FxHashSet::default(),
        )
        .is_err()
    };
    if inst.args(db).iter().any(|&ty| recursive(ty)) {
        return None;
    }
    // During full expansion, even a projected receiver may have an explicit bound
    // absent from its declaration. Keep finite transfers unless a return path
    // can turn each new binding into the next receiver.
    if matches!(inst.self_ty(db).data(db), TyData::TyParam(_))
        || !expansion_reaches_trait(db, inst.def(db), pred.def(db))
    {
        return Some(inst);
    }
    let mut bindings = inst.assoc_type_bindings(db).clone();
    bindings.retain(|_, ty| !recursive(*ty));
    Some(TraitInstId::new(
        db,
        inst.def(db),
        inst.args(db).to_vec(),
        bindings,
        inst.mode(db),
    ))
}

fn predicate_has_recursive_assoc_projection<'db>(
    db: &'db dyn HirAnalysisDb,
    pred: TraitInstId<'db>,
) -> bool {
    let mut memo = FxHashMap::default();
    let mut active = FxHashSet::default();
    pred.args(db)
        .iter()
        .chain(pred.assoc_type_bindings(db).values())
        .any(|&ty| {
            collect_ty_assoc_keys_checking_cycles(db, ty, None, &mut memo, &mut active).is_err()
        })
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;
    use common::indexmap::{IndexMap, IndexSet};

    use super::{
        CanonicalGoalQuery, DetailedSelection, GoalSatisfiability, ImplementorId, Selection,
        Solution, TraitGoalSolution, TraitInstId, TraitSolveCompletion, TraitSolveCx,
        goal_query_has_no_distinct_solution_with_observations, goal_query_has_solution,
        is_goal_query_satisfiable, is_goal_query_satisfiable_with_evidence, is_goal_satisfiable,
        selection_from_satisfiability,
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
    fn distinct_solution_fallback_preserves_observations_beyond_cutoff() {
        use common::{
            InputDb,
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
pub const fn peek() -> usize { unsafe { raw() } }
trait Never {}
trait Foo {}
struct First {}
struct Second {}
impl Foo for First {}
impl Foo for First {}
impl Foo for Second where [u8; peek()]: Never {}
"#
                .to_string(),
            ),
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
        let (sat, initial_obs) = is_goal_query_satisfiable_with_evidence(&db, solve_cx, &query);
        let GoalSatisfiability::NeedsConfirmation {
            solutions,
            completion: TraitSolveCompletion::RootAnswerLimit { limit: 2 },
        } = sat
        else {
            panic!("the unconstrained goal must reach the configured answer cutoff");
        };
        assert_eq!(solutions.len(), 2);
        assert!(
            initial_obs.is_empty(),
            "cutoff search must not have visited Second yet: {initial_obs:?}"
        );
        let first_projected = (
            Canonical::new(&db, solutions[0].value.inst),
            solutions[0].refinements,
        );
        let (no_distinct, fallback_obs) = goal_query_has_no_distinct_solution_with_observations(
            &db,
            solve_cx,
            &query,
            first_projected,
        );
        assert!(
            no_distinct,
            "Second's unsatisfiable bound proves no distinct solution"
        );
        assert!(
            !fallback_obs.unsafe_consts.is_empty(),
            "distinct-solution fallback must preserve unsafe const observation"
        );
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

    #[test]
    fn family_goal_and_two_tier_wf_check_applied_and_unapplied_families() {
        use super::{
            FamilyCon, TraitArgError, TyBase, TyData, WellFormedness, check_ty_wf, family_goal,
        };

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "family_wf_unit.fe".into(),
            r#"
trait Bar {}
struct HasBar {}
impl Bar for HasBar {}
struct NoBar {}
trait Foo<T: Bar = Self> {}
trait NeedBar<T: Bar> {}
trait K { const V: usize }
trait DivZ<const N: usize = { 1 / Self::V }>: K {}
struct One {}
impl K for One { const V: usize = 1 }
struct Zero {}
impl K for Zero { const V: usize = 0 }
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let solve = TraitSolveCx::new(&db, top_mod.scope());

        let has_bar = named_struct_ty(&db, top_mod, "HasBar");
        let no_bar = named_struct_ty(&db, top_mod, "NoBar");
        let one = named_struct_ty(&db, top_mod, "One");
        let zero = named_struct_ty(&db, top_mod, "Zero");

        // `trait Foo` applied to `HasBar` completes `T = Self = HasBar` and is well formed;
        // applied to `NoBar` fails `NoBar: Bar`.
        let foo_head = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                named_trait(&db, top_mod, "Foo"),
                0,
                vec![],
            ))),
        );
        assert!(family_goal(&db, foo_head).is_none());
        let foo_ok = TyId::app(&db, foo_head, has_bar);
        let goal_ok = family_goal(&db, foo_ok)
            .as_ref()
            .expect("applied family forms a goal")
            .as_ref()
            .expect("default completes cleanly");
        assert_eq!(goal_ok.args(&db).as_slice(), &[has_bar, has_bar]);
        assert!(check_ty_wf(&db, solve, foo_ok).is_wf());

        let foo_bad = TyId::app(&db, foo_head, no_bar);
        assert!(matches!(
            check_ty_wf(&db, solve, foo_bad),
            WellFormedness::IllFormed { .. }
        ));

        // Unapplied `trait NeedBar<NoBar>` fails structural WF even before any subject is given.
        let need_head = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                named_trait(&db, top_mod, "NeedBar"),
                1,
                vec![],
            ))),
        );
        assert!(check_ty_wf(&db, solve, TyId::app(&db, need_head, has_bar)).is_wf());
        assert!(matches!(
            check_ty_wf(&db, solve, TyId::app(&db, need_head, no_bar)),
            WellFormedness::IllFormed { .. }
        ));

        // `trait DivZ` unapplied does not evaluate its default; applied to `One` is WF;
        // applied to `Zero` yields `UnformableGoal` with `applied_default: true`.
        let divz_head = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                named_trait(&db, top_mod, "DivZ"),
                0,
                vec![],
            ))),
        );
        assert!(check_ty_wf(&db, solve, divz_head).is_wf());
        assert!(check_ty_wf(&db, solve, TyId::app(&db, divz_head, one)).is_wf());
        let divz_zero = check_ty_wf(&db, solve, TyId::app(&db, divz_head, zero));
        assert!(matches!(
            divz_zero,
            WellFormedness::UnformableGoal(goal_error)
                if matches!(
                    goal_error.error(&db),
                    TraitArgError::InvalidArg {
                        applied_default: true,
                        ..
                    }
                ) && matches!(
                    family_goal(&db, goal_error.applied(&db)),
                    Some(Err(TraitArgError::InvalidArg {
                        applied_default: true,
                        ..
                    }))
                )
        ));
    }

    #[test]
    fn extend_all_bounds_is_idempotent_with_repeated_projection_assumptions() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "idempotent_projection_bounds.fe".into(),
            r#"
trait Marker {}
trait GenBase<X> {}
trait Stronger<X>: GenBase<X> {}
trait Mirror {
    type Out: Marker
}
fn probe<T: Mirror>() where T::Out: Mirror, T::Out::Out: Stronger<T::Out::Out> {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let probe = find_func(&db, top_mod, "probe");
        let base = collect_func_def_constraints(&db, probe.into(), true).instantiate_identity();
        let once = base.extend_all_bounds(&db);
        let twice = once.extend_all_bounds(&db);
        assert_eq!(once, twice);

        let gen_base = named_trait(&db, top_mod, "GenBase");
        let stronger_pred = base
            .list(&db)
            .iter()
            .copied()
            .find(|pred| pred.def(&db) == named_trait(&db, top_mod, "Stronger"))
            .expect("missing `Stronger` predicate");
        let forwarded_super = TraitInstId::new(
            &db,
            gen_base,
            vec![stronger_pred.self_ty(&db), stronger_pred.args(&db)[1]],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        assert!(once.list(&db).contains(&forwarded_super));
    }

    #[test]
    fn concrete_equality_on_projection_uses_impl_without_ambiguity() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "concrete_eq_projection.fe".into(),
            r#"
trait Marker {}
trait Mirror {
    type Out: Marker
}
impl Marker for u8 {}
fn probe<T: Mirror<Out = u8>>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let probe = find_func(&db, top_mod, "probe");
        let mirror = named_trait(&db, top_mod, "Mirror");
        let marker = named_trait(&db, top_mod, "Marker");
        let ty_param = collect_generic_params(&db, probe.into()).explicit_params(&db)[0];
        let assumptions =
            collect_func_def_constraints(&db, probe.into(), true).instantiate_identity();
        let mirror_inst = TraitInstId::new(
            &db,
            mirror,
            vec![ty_param],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let projected = TyId::assoc_ty(&db, mirror_inst.trait_ref(&db), IdentId::new(&db, "Out"));
        let goal = TraitInstId::new(
            &db,
            marker,
            vec![projected],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let solve_cx = TraitSolveCx::new(&db, probe.scope()).with_assumptions(assumptions);
        let GoalSatisfiability::Satisfied(solution) = is_goal_satisfiable(&db, solve_cx, goal)
        else {
            panic!("expected unique concrete impl without ambiguity");
        };
        assert!(!matches!(
            solution.value.implementor.origin(&db),
            ImplementorOrigin::Assumption
        ));
    }

    #[test]
    fn multi_assoc_and_mutual_cycles_stay_bounded_in_extend_all_bounds() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "bounded_cycle_expansion.fe".into(),
            r#"
trait A { type Next: A + B + C + D }
trait B { type Next: A + B + C + D }
trait C { type Next: A + B + C + D }
trait D { type Next: A + B + C + D }
trait Marker {}
trait R {
    type A0: R
    type A1: R
    type A2: R
    type A3: R
    type A4: R
    type A5: R
    type A6: R
    type A7: R
    type Leaf: Marker
}
fn probe<T: A, U: R>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let probe = find_func(&db, top_mod, "probe");
        let base = collect_func_def_constraints(&db, probe.into(), true).instantiate_identity();
        let extended = base.extend_all_bounds(&db);
        assert!(
            extended.list(&db).len() <= 32,
            "unexpected predicate blowup: {}",
            extended.list(&db).len()
        );

        let a_trait = named_trait(&db, top_mod, "A");
        let d_trait = named_trait(&db, top_mod, "D");
        let t_param = collect_generic_params(&db, probe.into()).explicit_params(&db)[0];
        let t_next = TyId::assoc_ty(
            &db,
            TraitInstId::new(
                &db,
                a_trait,
                vec![t_param],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            )
            .trait_ref(&db),
            IdentId::new(&db, "Next"),
        );
        let t_next_next = TyId::assoc_ty(
            &db,
            TraitInstId::new(
                &db,
                a_trait,
                vec![t_next],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            )
            .trait_ref(&db),
            IdentId::new(&db, "Next"),
        );
        let goal = TraitInstId::new(
            &db,
            d_trait,
            vec![t_next_next],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let solve_cx = TraitSolveCx::new(&db, probe.scope()).with_assumptions(base);
        assert!(matches!(
            is_goal_satisfiable(&db, solve_cx, goal),
            GoalSatisfiability::Satisfied(_)
        ));
    }

    #[test]
    fn inference_owner_and_depth_three_implied_equality_defer_to_concrete_impl() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "inference_and_implied_equality_solver.fe".into(),
            r#"
trait Marker {}
trait Sub {
    type Out: Marker
}
trait BoundSub: Sub<Out = u8> {}
trait Wrap {
    type Mid: BoundSub
}
trait Outer {
    type Inner: Wrap
}
impl Marker for u8 {}
fn depth_three<T: Outer>() {}

trait Mirror {
    type Out: Marker
}
fn infer_owner<T: Mirror<Out = u8>>() {}

trait SubArg<X> {
    type Out: Marker
}
trait OuterArg {
    type A
    type Inner: SubArg<u16, Out = u8>
}
fn infer_non_self_arg<T: OuterArg<A = u16>>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);

        let depth_three = find_func(&db, top_mod, "depth_three");
        let outer = named_trait(&db, top_mod, "Outer");
        let wrap = named_trait(&db, top_mod, "Wrap");
        let sub = named_trait(&db, top_mod, "Sub");
        let marker = named_trait(&db, top_mod, "Marker");
        let t_param = collect_generic_params(&db, depth_three.into()).explicit_params(&db)[0];
        let t_outer = TraitInstId::new(
            &db,
            outer,
            vec![t_param],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let inner = TyId::assoc_ty(&db, t_outer.trait_ref(&db), IdentId::new(&db, "Inner"));
        let mid = TyId::assoc_ty(
            &db,
            TraitInstId::new(
                &db,
                wrap,
                vec![inner],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            )
            .trait_ref(&db),
            IdentId::new(&db, "Mid"),
        );
        let out = TyId::assoc_ty(
            &db,
            TraitInstId::new(
                &db,
                sub,
                vec![mid],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            )
            .trait_ref(&db),
            IdentId::new(&db, "Out"),
        );
        let assumptions =
            collect_func_def_constraints(&db, depth_three.into(), true).instantiate_identity();
        let goal = TraitInstId::new(
            &db,
            marker,
            vec![out],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let solve_cx = TraitSolveCx::new(&db, depth_three.scope()).with_assumptions(assumptions);
        let GoalSatisfiability::Satisfied(solution) = is_goal_satisfiable(&db, solve_cx, goal)
        else {
            panic!(
                "depth-3 implied equality must resolve to concrete Marker impl without ambiguity"
            );
        };
        assert!(!matches!(
            solution.value.implementor.origin(&db),
            ImplementorOrigin::Assumption
        ));

        let infer_owner = find_func(&db, top_mod, "infer_owner");
        let mirror = named_trait(&db, top_mod, "Mirror");
        let infer_assumptions =
            collect_func_def_constraints(&db, infer_owner.into(), true).instantiate_identity();
        let mut table = UnificationTable::new(&db);
        let infer_var = table.new_var(TyVarSort::General, &Kind::Star);
        let var_out = TyId::assoc_ty(
            &db,
            TraitInstId::new(
                &db,
                mirror,
                vec![infer_var],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            )
            .trait_ref(&db),
            IdentId::new(&db, "Out"),
        );
        let var_goal = TraitInstId::new(
            &db,
            marker,
            vec![var_out],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let var_solve_cx =
            TraitSolveCx::new(&db, infer_owner.scope()).with_assumptions(infer_assumptions);
        let var_res = is_goal_satisfiable(&db, var_solve_cx, var_goal);
        assert!(
            !matches!(
                var_res,
                GoalSatisfiability::Satisfied(sol)
                    if matches!(sol.value.implementor.origin(&db), ImplementorOrigin::Assumption)
            ),
            "inference-variable owner `<?0 as Mirror>::Out: Marker` under `T: Mirror<Out = u8>` must not emit an assumption proof"
        );

        let infer_non_self = find_func(&db, top_mod, "infer_non_self_arg");
        let sub_arg = named_trait(&db, top_mod, "SubArg");
        let outer_arg = named_trait(&db, top_mod, "OuterArg");
        let t_arg_param =
            collect_generic_params(&db, infer_non_self.into()).explicit_params(&db)[0];
        let t_outer_arg = TraitInstId::new(
            &db,
            outer_arg,
            vec![t_arg_param],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let t_a = TyId::assoc_ty(&db, t_outer_arg.trait_ref(&db), IdentId::new(&db, "A"));
        let infer_non_self_assumptions =
            collect_func_def_constraints(&db, infer_non_self.into(), true).instantiate_identity();
        let mut arg_table = UnificationTable::new(&db);
        let arg_var = arg_table.new_var(TyVarSort::General, &Kind::Star);
        let arg_out = TyId::assoc_ty(
            &db,
            TraitInstId::new(
                &db,
                sub_arg,
                vec![arg_var, t_a],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            )
            .trait_ref(&db),
            IdentId::new(&db, "Out"),
        );
        let arg_goal = TraitInstId::new(
            &db,
            marker,
            vec![arg_out],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let arg_solve_cx = TraitSolveCx::new(&db, infer_non_self.scope())
            .with_assumptions(infer_non_self_assumptions);
        let arg_res = is_goal_satisfiable(&db, arg_solve_cx, arg_goal);
        let has_assumption_solution = |res: &GoalSatisfiability<'_>| match res {
            GoalSatisfiability::Satisfied(sol) => {
                matches!(
                    sol.value.implementor.origin(&db),
                    ImplementorOrigin::Assumption
                )
            }
            GoalSatisfiability::NeedsConfirmation { solutions, .. } => {
                solutions.iter().any(|sol| {
                    matches!(
                        sol.value.implementor.origin(&db),
                        ImplementorOrigin::Assumption
                    )
                })
            }
            _ => false,
        };
        assert!(
            !has_assumption_solution(&arg_res),
            "inference-variable owner `<?0 as SubArg<T::A>>::Out: Marker` under `T: OuterArg<A = u16>` must not emit an assumption proof: {arg_res:?}"
        );

        let t_inner = TyId::assoc_ty(&db, t_outer_arg.trait_ref(&db), IdentId::new(&db, "Inner"));
        let unified_out = TyId::assoc_ty(
            &db,
            TraitInstId::new(
                &db,
                sub_arg,
                vec![t_inner, t_a],
                IndexMap::new(),
                crate::hir_def::ModeMarker::None,
            )
            .trait_ref(&db),
            IdentId::new(&db, "Out"),
        );
        let unified_goal = TraitInstId::new(
            &db,
            marker,
            vec![unified_out],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let unified_res = is_goal_satisfiable(&db, arg_solve_cx, unified_goal);
        let GoalSatisfiability::Satisfied(sol) = unified_res else {
            panic!(
                "unified `<T::Inner as SubArg<T::A>>::Out: Marker` must defer to concrete Marker impl: {unified_res:?}"
            );
        };
        assert!(!matches!(
            sol.value.implementor.origin(&db),
            ImplementorOrigin::Assumption
        ));
    }

    #[test]
    fn shared_dag_recursion_check_runs_in_linear_time() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "shared_dag_linear.fe".into(),
            r#"
trait Marker {}
trait Mirror {
    type Out
}
struct Pair<A, B> {
    a: A,
    b: B,
}
fn probe<T: Mirror>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let probe = find_func(&db, top_mod, "probe");
        let mirror = named_trait(&db, top_mod, "Mirror");
        let marker = named_trait(&db, top_mod, "Marker");
        let pair_con = named_struct_ty(&db, top_mod, "Pair");
        let t_param = collect_generic_params(&db, probe.into()).explicit_params(&db)[0];
        let mirror_inst = TraitInstId::new(
            &db,
            mirror,
            vec![t_param],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let mut dag = TyId::assoc_ty(&db, mirror_inst.trait_ref(&db), IdentId::new(&db, "Out"));
        for _ in 0..30 {
            let applied = TyId::app(&db, pair_con, dag);
            dag = TyId::app(&db, applied, dag);
        }
        let inst = TraitInstId::new(
            &db,
            marker,
            vec![dag],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        assert!(!super::predicate_has_recursive_assoc_projection(&db, inst));
        assert_eq!(
            super::filter_recursive_projections(&db, mirror_inst, inst),
            Some(inst)
        );
    }

    #[test]
    fn mode_qualified_shape_binding_propagates_bounds_on_projection_subject() {
        use crate::analysis::ty::trait_def::AssocBinding;
        use crate::analysis::ty::ty_def::ShapeMode;

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "mode_qualified_shape_binding.fe".into(),
            r#"
trait Marker {}
trait Mirror {
    type Out: Marker
}
trait Holder {
    type Inner
}
fn probe<H: Holder, U>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);

        let probe = find_func(&db, top_mod, "probe");
        let params = collect_generic_params(&db, probe.into()).explicit_params(&db);
        let holder = named_trait(&db, top_mod, "Holder");
        let mirror = named_trait(&db, top_mod, "Mirror");
        let marker = named_trait(&db, top_mod, "Marker");
        let h_holder = TraitInstId::new(
            &db,
            holder,
            vec![params[0]],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let h_inner = TyId::assoc_ty(&db, h_holder.trait_ref(&db), IdentId::new(&db, "Inner"));
        let mut bindings = IndexMap::new();
        bindings.insert(
            AssocBinding {
                name: IdentId::new(&db, "Out"),
                mode: Some(ShapeMode::Ref),
            },
            params[1],
        );
        let pred = TraitInstId::new(
            &db,
            mirror,
            vec![h_inner],
            bindings,
            crate::hir_def::ModeMarker::None,
        );
        let extended = PredicateListId::new(&db, vec![pred]).extend_all_bounds(&db);
        assert!(
            extended
                .list(&db)
                .iter()
                .any(|inst| inst.def(&db) == marker),
            "mode-qualified binding on projection subject must still trigger assoc-bound propagation: {extended:?}"
        );
    }

    #[test]
    fn selection_from_satisfiability_separates_incomplete_from_ambiguous() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("selection_incomplete_vs_ambiguous.fe"),
            "trait Tr {}\nstruct A {}\nstruct B {}\n",
        );
        let (top_mod, _) = db.top_mod(file);
        let tr = named_trait(&db, top_mod, "Tr");
        let a = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "A"))
            .unwrap();
        let b = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "B"))
            .unwrap();
        let inst_a =
            TraitInstId::new_simple(&db, tr, vec![TyId::adt(&db, AdtRef::Struct(a).as_adt(&db))]);
        let inst_b =
            TraitInstId::new_simple(&db, tr, vec![TyId::adt(&db, AdtRef::Struct(b).as_adt(&db))]);
        let sol_a = Solution {
            refinements: None,
            value: TraitGoalSolution {
                inst: inst_a,
                implementor: ImplementorId::assumption(&db, inst_a),
            },
        };
        let sol_b = Solution {
            refinements: None,
            value: TraitGoalSolution {
                inst: inst_b,
                implementor: ImplementorId::assumption(&db, inst_b),
            },
        };

        let mut single = IndexSet::new();
        single.insert(sol_a);
        let incomplete = selection_from_satisfiability(GoalSatisfiability::NeedsConfirmation {
            solutions: single.clone(),
            completion: TraitSolveCompletion::StepLimit { limit: 1 },
        });
        assert!(matches!(
            incomplete,
            DetailedSelection::Incomplete {
                candidates,
                completion: TraitSolveCompletion::StepLimit { limit: 1 },
            } if candidates.len() == 1
        ));

        let root_limit_single =
            selection_from_satisfiability(GoalSatisfiability::NeedsConfirmation {
                solutions: single,
                completion: TraitSolveCompletion::RootAnswerLimit { limit: 2 },
            });
        assert!(matches!(
            root_limit_single,
            DetailedSelection::Incomplete {
                candidates,
                completion: TraitSolveCompletion::RootAnswerLimit { limit: 2 },
            } if candidates.len() == 1
        ));

        let mut pair = IndexSet::new();
        pair.insert(sol_a);
        pair.insert(sol_b);
        let root_limit_pair =
            selection_from_satisfiability(GoalSatisfiability::NeedsConfirmation {
                solutions: pair.clone(),
                completion: TraitSolveCompletion::RootAnswerLimit { limit: 2 },
            });
        assert!(matches!(
            root_limit_pair,
            DetailedSelection::Ambiguous(cands) if cands.len() == 2
        ));
        let ambiguous = selection_from_satisfiability(GoalSatisfiability::NeedsConfirmation {
            solutions: pair,
            completion: TraitSolveCompletion::StepLimit { limit: 2 },
        });
        assert!(matches!(ambiguous, DetailedSelection::Ambiguous(cands) if cands.len() == 2));

        let saturated = selection_from_satisfiability(GoalSatisfiability::NeedsConfirmation {
            solutions: IndexSet::new(),
            completion: TraitSolveCompletion::Saturated,
        });
        assert!(matches!(saturated, DetailedSelection::Ambiguous(_)));
    }
}
