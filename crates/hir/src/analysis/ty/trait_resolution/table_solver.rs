//! Fe's adapter for the reusable [`tablesolve`] proof-forest engine.
//!
//! The external crate owns table creation, scheduling, consumer replay, and
//! answer deduplication. This module keeps the language-specific parts:
//! canonicalization, candidate lookup, unification, evidence construction, and
//! the small amount of diagnostic state needed for an unsatisfied subgoal.

use std::convert::Infallible;

use common::indexmap::IndexSet;
use rustc_hash::FxHashMap;
use tablesolve::{
    AnswerlessMode, CallbackOutcome, Canonical as TabledCanonical, CanonicalizeOutcome, Completion,
    Config, ConsumerId, ContextTransition, Event, Limits, Observer, ReportOptions,
    ResolutionContext, ResumeProvenance, Scheduling, Transition, solve_with_observer_and_options,
    solve_with_options,
};

use super::{
    CanonicalGoalQuery, GoalSatisfiability, TRAIT_SOLVER_ROOT_ANSWER_LIMIT, TraitGoalSolution,
    TraitSolveCompletion, TraitSolveCx, TraitSolverQuery, normalize_trait_inst_preserving_validity,
};
use crate::analysis::{
    HirAnalysisDb,
    ty::{
        canonical::{Canonical, Solution},
        clearable::{clearable_implementor, clearable_needs_impls},
        closure::{CallableTrait, CallableValue, callable_implementor},
        const_expr::ConstExpr,
        const_ty::ConstTyData,
        fold::{TyFoldable, TyFolder},
        normalize::{normalize_from_assumptions, normalize_ty},
        sol_codec::{SolCodecImpl, sol_codec_implementor},
        trait_def::{ImplementorId, TraitInstId, impl_header_matches, impls_for_trait_in_ingots},
        trait_lower::complete_candidate_impl_assoc_ty,
        ty_def::{AssocTy, BorrowKind, TyData, TyId, TyVarSort},
        unify::{PersistentUnificationTable, Unifiable},
        visitor::{TyVisitable, TyVisitor, walk_assoc_ty, walk_ty},
    },
};
use crate::hir_def::scope_graph::ScopeId;

/// Temporary bounded-term-size guard for non-regular recursive goals.
///
/// The initial query may itself contain a legitimately deep finite type, so
/// bound growth relative to that query instead of imposing an absolute depth.
const MAXIMUM_TYPE_GROWTH: usize = 256;

type Query<'db> = Canonical<TraitSolverQuery<'db>>;
type GoalSolution<'db> = Solution<TraitGoalSolution<'db>>;
type UnsatSubgoal<'db> = Solution<TraitInstId<'db>>;

/// The predicate's trait and arguments, without its associated equalities
/// and mode, which unification compares on their own.
fn trait_inst_head<'db>(db: &'db dyn HirAnalysisDb, inst: TraitInstId<'db>) -> TraitInstId<'db> {
    TraitInstId::new_simple(db, inst.def(db), inst.args(db).to_vec())
}

/// Whether the impl `header` can match the normalized `goal`, checked before
/// the header is instantiated and normalized.
///
/// Instantiation rebuilds types structurally, and normalization of a valid
/// header never makes it invalid, so the header's base types and applications
/// reach unification unchanged, where different ones never unify. Parameters,
/// projections, consts, and error types are not compared.
fn impl_header_may_match<'db>(
    db: &'db dyn HirAnalysisDb,
    header: ImplementorId<'db>,
    goal: TraitInstId<'db>,
) -> bool {
    fn may_unify<'db>(db: &'db dyn HirAnalysisDb, header: TyId<'db>, goal: TyId<'db>) -> bool {
        match (header.data(db), goal.data(db)) {
            (TyData::TyApp(header_abs, header_arg), TyData::TyApp(goal_abs, goal_arg)) => {
                may_unify(db, *header_abs, *goal_abs) && may_unify(db, *header_arg, *goal_arg)
            }
            (TyData::TyBase(_) | TyData::TyApp(..), TyData::TyBase(_) | TyData::TyApp(..)) => {
                header == goal
            }
            _ => true,
        }
    }

    let inst = header.trait_(db);
    inst.args(db)
        .iter()
        .chain(inst.assoc_type_bindings(db).values())
        .chain(header.types(db).values())
        .any(|ty| ty.has_invalid(db))
        || inst
            .args(db)
            .iter()
            .zip(goal.args(db))
            .all(|(&header, &goal)| may_unify(db, header, goal))
}

fn normalize_assoc_binding<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    solve_cx: TraitSolveCx<'db>,
) -> TyId<'db> {
    let ty = ty.fold_with(db, table);
    if solve_cx.resolve_impls {
        normalize_ty(db, ty, scope, solve_cx.assumptions)
    } else {
        normalize_from_assumptions(db, ty, scope, solve_cx.assumptions)
    }
}

/// Why a candidate does not answer a goal.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mismatch {
    /// It does not.
    Rejected,
    /// A projection that only an impl could resolve is in the way, in a search
    /// that doesn't resolve projections through impls.
    Undecided,
}

/// Whether `value` names a projection that an impl could resolve: one whose
/// trait reference the header of some impl matches, or whose self type is a
/// callable value. Any other projection resolves only through an assumption.
fn names_resolvable_projection<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::Ingot<'db>,
    value: impl TyVisitable<'db>,
) -> bool {
    struct Resolvable<'db> {
        db: &'db dyn HirAnalysisDb,
        origin_ingot: crate::Ingot<'db>,
        found: bool,
    }
    impl<'db> TyVisitor<'db> for Resolvable<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            match ty.data(self.db) {
                TyData::QualifiedTy(_) => self.found = true,
                TyData::ConstTy(const_ty)
                    if let ConstTyData::Abstract(expr, _) = const_ty.data(self.db)
                        && let ConstExpr::TraitConst(use_) = expr.data(self.db) =>
                {
                    let inst = use_.inst();
                    let (primary, secondary) =
                        TraitSolveCx::search_ingots_for_trait_inst_with_origin(
                            self.db,
                            self.origin_ingot,
                            inst,
                        );
                    self.found |= impl_header_matches(
                        self.db,
                        primary,
                        secondary,
                        Canonical::new(self.db, inst),
                    );
                    if !self.found {
                        inst.visit_with(self);
                    }
                    return;
                }
                _ => {}
            }
            if !self.found {
                walk_ty(self, ty);
            }
        }

        fn visit_assoc_ty(&mut self, assoc: &AssocTy<'db>) {
            let inst = assoc.trait_.as_predicate(self.db);
            let (primary, secondary) = TraitSolveCx::search_ingots_for_trait_inst_with_origin(
                self.db,
                self.origin_ingot,
                inst,
            );
            self.found |= (CallableTrait::of(self.db, inst.def(self.db)).is_some()
                && CallableValue::of(self.db, inst.self_ty(self.db)).is_some())
                || impl_header_matches(self.db, primary, secondary, Canonical::new(self.db, inst));
            if !self.found {
                walk_assoc_ty(self, assoc);
            }
        }
    }

    let mut visitor = Resolvable {
        db,
        origin_ingot,
        found: false,
    };
    value.visit_with(&mut visitor);
    visitor.found
}

fn is_projection_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    match ty.data(db) {
        TyData::AssocTy(_) | TyData::QualifiedTy(_) => true,
        TyData::ConstTy(const_ty) => matches!(
            const_ty.data(db),
            ConstTyData::Abstract(expr, _)
                if matches!(expr.data(db), ConstExpr::TraitConst(_))
        ),
        _ => false,
    }
}

/// Whether `implementor`'s header covers every resolvable projection in `goal`
/// with a bare parameter rather than a concrete type or another projection, so
/// selecting `implementor` without normalizing projections does not inspect or
/// depend on the unresolved projection itself.
fn impl_header_covers_projections<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::Ingot<'db>,
    implementor: ImplementorId<'db>,
    goal: TraitInstId<'db>,
) -> bool {
    fn arg_covers<'db>(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: crate::Ingot<'db>,
        header_arg: TyId<'db>,
        goal_arg: TyId<'db>,
    ) -> bool {
        let is_bare_param = matches!(header_arg.data(db), TyData::TyParam(_))
            || matches!(
                header_arg.data(db),
                TyData::ConstTy(c) if matches!(c.data(db), ConstTyData::TyParam(..))
            );
        if is_bare_param {
            return true;
        }
        if is_projection_ty(db, goal_arg) && names_resolvable_projection(db, origin_ingot, goal_arg)
        {
            return false;
        }
        if let (TyData::TyApp(h_abs, h_arg), TyData::TyApp(g_abs, g_arg)) =
            (header_arg.data(db), goal_arg.data(db))
        {
            return arg_covers(db, origin_ingot, *h_abs, *g_abs)
                && arg_covers(db, origin_ingot, *h_arg, *g_arg);
        }
        !names_resolvable_projection(db, origin_ingot, goal_arg)
    }

    let header = implementor.trait_(db);
    header
        .args(db)
        .iter()
        .zip(goal.args(db))
        .all(|(&header_arg, &goal_arg)| arg_covers(db, origin_ingot, header_arg, goal_arg))
}

/// Unifies `a` with `b`. In a search that doesn't resolve projections
/// through impls, a mismatch that only projections an impl could resolve are
/// in the way of is undecided: with each a fresh variable, the two unify.
fn unify_or_undecided<'db, T>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    a: T,
    b: T,
    solve_cx: TraitSolveCx<'db>,
) -> Result<(), Mismatch>
where
    T: Copy + TyFoldable<'db> + Unifiable<'db>,
{
    struct OpenProjections<'a, 'db> {
        table: &'a mut PersistentUnificationTable<'db>,
        /// The search's origin ingot, to open only the projections an impl
        /// could resolve, or none to open every projection.
        resolvable_from: Option<crate::Ingot<'db>>,
        opened: FxHashMap<TyId<'db>, TyId<'db>>,
    }
    impl<'db> TyFolder<'db> for OpenProjections<'_, 'db> {
        fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
            if is_projection_ty(db, ty)
                && self
                    .resolvable_from
                    .is_none_or(|ingot| names_resolvable_projection(db, ingot, ty))
            {
                *self
                    .opened
                    .entry(ty)
                    .or_insert_with(|| self.table.new_var(TyVarSort::General, ty.kind(db)))
            } else {
                ty.super_fold_with(db, self)
            }
        }
    }

    if table.unify(a, b).is_ok() {
        return Ok(());
    }
    if solve_cx.resolve_impls {
        return Err(Mismatch::Rejected);
    }
    // With every projection open, most mismatches are told apart without
    // looking up an impl.
    let undecided = [None, Some(solve_cx.origin_ingot)]
        .into_iter()
        .all(|resolvable_from| {
            let snapshot = table.snapshot();
            let mut open = OpenProjections {
                table,
                resolvable_from,
                opened: FxHashMap::default(),
            };
            let (a, b) = (a.fold_with(db, &mut open), b.fold_with(db, &mut open));
            let unifies = table.unify(a, b).is_ok();
            table.rollback_to(snapshot);
            unifies
        });
    Err(if undecided {
        Mismatch::Undecided
    } else {
        Mismatch::Rejected
    })
}

fn unify_trait_inst_head_with_normalized_args<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    solve_cx: TraitSolveCx<'db>,
) -> Result<(), Mismatch> {
    let err = match unify_or_undecided(
        db,
        table,
        trait_inst_head(db, candidate),
        trait_inst_head(db, goal),
        solve_cx,
    ) {
        Ok(()) => return Ok(()),
        Err(err) => err,
    };

    let cand_args = candidate.args(db);
    let goal_args = goal.args(db);
    if candidate.def(db) != goal.def(db)
        || cand_args.len() != goal_args.len()
        || !cand_args
            .get(1..)
            .is_some_and(|args| args.iter().any(|arg| arg.has_projection(db)))
    {
        return Err(err);
    }

    let snapshot = table.snapshot();
    let mut undecided = false;
    let mut check_pair =
        |table: &mut PersistentUnificationTable<'db>, lhs, rhs| match unify_or_undecided(
            db, table, lhs, rhs, solve_cx,
        ) {
            Ok(()) => Ok(()),
            Err(Mismatch::Undecided) => {
                undecided = true;
                Ok(())
            }
            Err(Mismatch::Rejected) => Err(Mismatch::Rejected),
        };

    if let (Some(&cand_self), Some(&goal_self)) = (cand_args.first(), goal_args.first())
        && check_pair(table, cand_self, goal_self).is_err()
    {
        table.rollback_to(snapshot);
        return Err(Mismatch::Rejected);
    }
    for (&cand_arg, &goal_arg) in cand_args[1..].iter().zip(&goal_args[1..]) {
        if !cand_arg.has_projection(db) && check_pair(table, cand_arg, goal_arg).is_err() {
            table.rollback_to(snapshot);
            return Err(Mismatch::Rejected);
        }
    }
    for (&cand_arg, &goal_arg) in cand_args[1..].iter().zip(&goal_args[1..]) {
        if cand_arg.has_projection(db) {
            let folded = cand_arg.fold_with(db, table);
            if table.unify(folded, goal_arg).is_ok() {
                continue;
            }
            let normalized = normalize_assoc_binding(db, table, folded, scope, solve_cx);
            let normalized = if !folded.has_invalid(db) && normalized.has_invalid(db) {
                folded
            } else {
                normalized
            };
            if check_pair(table, normalized, goal_arg).is_err() {
                table.rollback_to(snapshot);
                return Err(Mismatch::Rejected);
            }
        }
    }
    if undecided {
        table.rollback_to(snapshot);
        return Err(Mismatch::Undecided);
    }
    Ok(())
}

fn unify_trait_inst_with_normalized_assoc_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    solve_cx: TraitSolveCx<'db>,
) -> Result<(), Mismatch> {
    unify_trait_inst_head_with_normalized_args(db, table, candidate, goal, scope, solve_cx)?;

    // Each of the goal's equalities holds by the candidate's, which may bind
    // an associated shape at every mode where the goal names one.
    for (&binding, &goal_assoc_ty) in goal.assoc_type_bindings(db) {
        let candidate_assoc_ty = candidate
            .bound_assoc_ty(db, binding)
            .ok_or(Mismatch::Rejected)?;
        let candidate_assoc_ty =
            normalize_assoc_binding(db, table, candidate_assoc_ty, scope, solve_cx);
        let goal_assoc_ty = normalize_assoc_binding(db, table, goal_assoc_ty, scope, solve_cx);
        unify_or_undecided(db, table, candidate_assoc_ty, goal_assoc_ty, solve_cx)?;
    }

    Ok(())
}

/// Whether `assumption` answers the normalized `goal`: a `mut` goal holds
/// only by a `mut` assumption.
fn assumption_answers<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    assumption: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    solve_cx: TraitSolveCx<'db>,
) -> Result<(), Mismatch> {
    if assumption.def(db) != goal.def(db) || (goal.is_mut(db) && !assumption.is_mut(db)) {
        return Err(Mismatch::Rejected);
    }
    let snapshot = table.snapshot();
    let first_err = match unify_trait_inst_with_normalized_assoc_bindings(
        db, table, assumption, goal, scope, solve_cx,
    ) {
        Ok(()) => return Ok(()),
        Err(err) => err,
    };
    table.rollback_to(snapshot);
    let normalized_assumption = normalize_trait_inst_preserving_validity(
        db,
        assumption,
        scope,
        solve_cx.assumptions,
        solve_cx.resolve_impls,
    );
    if normalized_assumption == assumption {
        return Err(first_err);
    }
    let snapshot = table.snapshot();
    let res = unify_trait_inst_with_normalized_assoc_bindings(
        db,
        table,
        normalized_assumption,
        goal,
        scope,
        solve_cx,
    );
    if res.is_err() {
        table.rollback_to(snapshot);
    }
    res
}

/// Whether the solver tries the assumptions for the normalized `goal`.
fn goal_can_use_assumptions<'db>(db: &'db dyn HirAnalysisDb, goal: TraitInstId<'db>) -> bool {
    goal.args(db).iter().any(|ty| {
        ty.has_param(db)
            || ty.has_var(db)
            || matches!(ty.data(db), TyData::AssocTy(_) | TyData::QualifiedTy(_))
    })
}

/// The position, in `solve_cx`'s extended assumption list, of the first
/// assumption that answers `goal`, in the order the solver tries them.
pub(crate) fn answering_assumption<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> Option<usize> {
    // The goal may name inference variables of its caller's table.
    let query = CanonicalGoalQuery::new(db, goal, solve_cx.assumptions);
    let mut table = PersistentUnificationTable::new(db);
    let query = query.canonical().extract_identity(&mut table);
    let scope = solve_cx.normalization_scope_for_trait_inst(db, query.goal);
    let solve_cx = solve_cx.with_assumptions(query.assumptions);
    let goal = normalize_trait_inst_preserving_validity(
        db,
        query.goal,
        scope,
        query.assumptions,
        solve_cx.resolve_impls,
    );
    if !goal_can_use_assumptions(db, goal) {
        return None;
    }
    query.assumptions.list(db).iter().position(|&assumption| {
        let mut scratch = table.clone();
        assumption_answers(db, &mut scratch, assumption, goal, scope, solve_cx).is_ok()
            && goal.fold_with(db, &mut scratch) == goal
    })
}

/// The trait reference of each projection `goal` names, an outer projection's
/// before those of the projections in its arguments.
fn projection_traits<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
) -> IndexSet<TraitInstId<'db>> {
    struct ProjectionTraits<'db> {
        db: &'db dyn HirAnalysisDb,
        traits: IndexSet<TraitInstId<'db>>,
    }
    impl<'db> TyVisitor<'db> for ProjectionTraits<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_assoc_ty(&mut self, assoc: &AssocTy<'db>) {
            self.traits.insert(assoc.trait_.as_predicate(self.db));
            walk_assoc_ty(self, assoc);
        }
    }

    let mut visitor = ProjectionTraits {
        db,
        traits: IndexSet::default(),
    };
    goal.visit_with(&mut visitor);
    visitor.traits
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StopReason {
    MaximumTypeDepth,
    TargetFound,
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
    Implementor(ImplementorId<'db>),
    Assumption(usize),
    /// The builtin implementation of the callable value, a closure or a
    /// function item, that is the goal's self type (`ty::closure`), built
    /// from the goal in its own table.
    Callable,
    /// The compiler's `Clearable` implementation for the goal's self type
    /// (`ty::clearable`), proved through its component types.
    Clearable,
    /// The compiler's `LaneCodec<T>` implementation for std's Solidity codec
    /// and a `T` without a `SolPacked` encoding (`ty::sol_codec`).
    SolCodec,
}

#[derive(Clone)]
struct Branch<'db> {
    table: PersistentUnificationTable<'db>,
    root_goal: TraitInstId<'db>,
    remaining_goals: Vec<TraitInstId<'db>>,
    selected_impl: ImplementorId<'db>,
}

#[derive(Clone)]
struct PreparedQuery<'db> {
    table: PersistentUnificationTable<'db>,
    query: TraitSolverQuery<'db>,
    scope: ScopeId<'db>,
    normalized_goal: TraitInstId<'db>,
}

#[derive(Clone, Copy)]
struct TargetAnswer<'db> {
    root: Query<'db>,
    inst: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch,
}

#[derive(Debug, Clone, Copy)]
struct TypeDepthBudget {
    initial_max_depth: usize,
}

impl TypeDepthBudget {
    fn new<'db>(
        db: &'db dyn HirAnalysisDb,
        root: TraitSolverQuery<'db>,
        target: Option<TargetAnswer<'db>>,
    ) -> Self {
        let mut initial_max_depth = maximum_ty_depth(db, root);
        if let Some(target) = target {
            initial_max_depth = initial_max_depth.max(maximum_ty_depth(db, target.inst.value()));
        }
        Self { initial_max_depth }
    }

    fn exceeded<'db, V>(self, db: &'db dyn HirAnalysisDb, value: V) -> bool
    where
        V: TyVisitable<'db>,
    {
        type_depth_growth_exceeded(self.initial_max_depth, maximum_ty_depth(db, value))
    }
}

fn type_depth_growth_exceeded(initial_depth: usize, current_depth: usize) -> bool {
    current_depth.saturating_sub(initial_depth) > MAXIMUM_TYPE_GROWTH
}

struct TraitResolutionContext<'db> {
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::Ingot<'db>,
    /// Whether goals normalize their projections through impls (see
    /// [`TraitSolveCx::without_impl_normalization`]).
    resolve_impls: bool,
    /// Whether a candidate was passed over that only a projection an impl
    /// could resolve kept from answering its goal.
    undecided: bool,
    prepared_queries: FxHashMap<Query<'db>, PreparedQuery<'db>>,
    target: Option<TargetAnswer<'db>>,
    type_depth_budget: TypeDepthBudget,
}

impl<'db> TraitResolutionContext<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: crate::Ingot<'db>,
        resolve_impls: bool,
        root: TraitSolverQuery<'db>,
        target: Option<TargetAnswer<'db>>,
    ) -> Self {
        Self {
            db,
            origin_ingot,
            resolve_impls,
            undecided: false,
            prepared_queries: FxHashMap::default(),
            target,
            type_depth_budget: TypeDepthBudget::new(db, root, target),
        }
    }

    /// Passes over a candidate that does not answer a goal. The search goes
    /// on: another candidate may answer it.
    fn mismatch_transition(&mut self, mismatch: Mismatch) -> ContextTransition<Self> {
        self.undecided |= mismatch == Mismatch::Undecided;
        Transition::Reject
    }

    /// The search's context with the assumptions of one of its queries.
    fn solve_cx(&self, assumptions: super::PredicateListId<'db>) -> TraitSolveCx<'db> {
        TraitSolveCx {
            origin_ingot: self.origin_ingot,
            assumptions,
            resolve_impls: self.resolve_impls,
        }
    }

    fn prepare_query(&mut self, key: Query<'db>) -> PreparedQuery<'db> {
        if let Some(prepared) = self.prepared_queries.get(&key) {
            return prepared.clone();
        }

        let mut table = PersistentUnificationTable::new(self.db);
        let query = key.extract_identity(&mut table);
        let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
            self.db,
            self.origin_ingot,
            query.goal,
        );
        let normalized_goal = normalize_trait_inst_preserving_validity(
            self.db,
            query.goal,
            scope,
            query.assumptions,
            self.resolve_impls,
        );
        let prepared = PreparedQuery {
            table,
            query,
            scope,
            normalized_goal,
        };
        self.prepared_queries.insert(key, prepared.clone());
        prepared
    }

    fn answer(
        &self,
        parent: &Query<'db>,
        branch: &mut Branch<'db>,
        goal: TraitInstId<'db>,
    ) -> GoalSolution<'db> {
        parent.canonicalize_solution(
            self.db,
            &mut branch.table,
            TraitGoalSolution {
                inst: goal,
                implementor: branch.selected_impl,
            },
        )
    }

    fn finish_branch(
        &self,
        parent: &Query<'db>,
        mut branch: Branch<'db>,
    ) -> ContextTransition<Self> {
        let root_goal = branch.root_goal;
        let answer = self.answer(parent, &mut branch, root_goal);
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
            Transition::Answer(answer)
        }
    }

    fn continue_branch(
        &self,
        parent: &Query<'db>,
        mut branch: Branch<'db>,
        assumptions: super::PredicateListId<'db>,
    ) -> ContextTransition<Self> {
        let Some(next_goal) = branch.remaining_goals.pop() else {
            return self.finish_branch(parent, branch);
        };

        // `tablesolve` keys a suspension before retaining its branch state. Fold
        // through every substitution accumulated so far so table sharing never
        // sees a stale, pre-unification subgoal.
        let next_goal = next_goal.fold_with(self.db, &mut branch.table);
        let assumptions = assumptions.fold_with(self.db, &mut branch.table);
        Transition::Suspend {
            goal: TraitSolverQuery {
                goal: next_goal,
                assumptions,
                require_impl: false,
            },
            state: branch,
        }
    }
}

impl<'db> ResolutionContext for TraitResolutionContext<'db> {
    type Goal = TraitSolverQuery<'db>;
    type Key = Query<'db>;
    type Clause = Clause<'db>;
    type Answer = GoalSolution<'db>;
    type AnswerKey = GoalSolution<'db>;
    type Output = GoalSolution<'db>;
    type State = Branch<'db>;
    type Rebase = CanonicalGoalQuery<'db>;
    type Error = Infallible;
    type StopReason = StopReason;

    fn canonicalize(
        &mut self,
        goal: Self::Goal,
    ) -> Result<CanonicalizeOutcome<Self::Key, Self::Rebase, Self::StopReason>, Self::Error> {
        // Assumptions participate in the table key, so they must be bounded
        // together with the goal; otherwise substitutions can create an
        // unbounded sequence of keys while the goal itself stays shallow.
        let exceeds_type_depth = self.type_depth_budget.exceeded(self.db, goal);
        let query = CanonicalGoalQuery::from_query(self.db, goal);
        let canonical = TabledCanonical::new(query.canonical(), query);
        if exceeds_type_depth {
            Ok(CanonicalizeOutcome::Stop {
                canonical,
                reason: StopReason::MaximumTypeDepth,
            })
        } else {
            Ok(CanonicalizeOutcome::Continue(canonical))
        }
    }

    fn clauses(
        &mut self,
        key: &Self::Key,
    ) -> Result<CallbackOutcome<Vec<Self::Clause>, Self::StopReason>, Self::Error> {
        let prepared = self.prepare_query(*key);
        let goal = prepared.normalized_goal;
        let assumptions = if !prepared.query.require_impl && goal_can_use_assumptions(self.db, goal)
        {
            prepared.query.assumptions.list(self.db).len()
        } else {
            0
        };
        let assumption_clauses = (0..assumptions).map(Clause::Assumption);
        // Without impl normalization, whether a struct or an enum is clearable
        // is undecided (only an assumption can answer it). When a goal names
        // a projection an impl could resolve, keep projection-independent impls
        // whose headers cover every resolvable projection with a bare parameter
        // alongside assumptions, while keeping the search undecided.
        if !self.resolve_impls && clearable_needs_impls(self.db, goal) {
            self.undecided = true;
            return Ok(CallbackOutcome::Continue(assumption_clauses.collect()));
        }
        if !self.resolve_impls && names_resolvable_projection(self.db, self.origin_ingot, goal) {
            self.undecided = true;
            let mut clauses = Vec::new();
            if goal
                .assoc_type_bindings(self.db)
                .values()
                .all(|&ty| !names_resolvable_projection(self.db, self.origin_ingot, ty))
            {
                let (primary, secondary) = TraitSolveCx::search_ingots_for_trait_inst_with_origin(
                    self.db,
                    self.origin_ingot,
                    goal,
                );
                let implementors = impls_for_trait_in_ingots(
                    self.db,
                    primary,
                    secondary,
                    Canonical::new(self.db, goal),
                );
                clauses.extend(
                    implementors
                        .iter()
                        .copied()
                        .filter(|&implementor| {
                            impl_header_covers_projections(
                                self.db,
                                self.origin_ingot,
                                implementor,
                                goal,
                            )
                        })
                        .map(Clause::Implementor),
                );
            }
            clauses.extend(assumption_clauses);
            return Ok(CallbackOutcome::Continue(clauses));
        }
        // An impl lives in its normalized self type's ingot or its trait's
        // (`trait_impl_admissibility`): `<Option<P> as Unwrap>::Out: Copy` is
        // `P: Copy`, whose impl is in `P`'s ingot, not `Option`'s.
        let (primary, secondary) = TraitSolveCx::search_ingots_for_trait_inst_with_origin(
            self.db,
            self.origin_ingot,
            prepared.normalized_goal,
        );
        let implementors = impls_for_trait_in_ingots(
            self.db,
            primary,
            secondary,
            Canonical::new(self.db, prepared.normalized_goal),
        );

        let mut clauses = Vec::with_capacity(implementors.len() + assumptions);
        clauses.extend(implementors.iter().copied().map(Clause::Implementor));
        if callable_implementor(self.db, prepared.normalized_goal).is_some() {
            clauses.push(Clause::Callable);
        }
        if clearable_implementor(self.db, prepared.normalized_goal).is_some() {
            clauses.push(Clause::Clearable);
        }
        match sol_codec_implementor(
            self.db,
            prepared.normalized_goal,
            prepared.scope,
            prepared.query.assumptions,
            self.resolve_impls,
        ) {
            SolCodecImpl::Implementor(_) => clauses.push(Clause::SolCodec),
            SolCodecImpl::Undecided => self.undecided = true,
            SolCodecImpl::None => {}
        }
        clauses.extend(assumption_clauses);
        Ok(CallbackOutcome::Continue(clauses))
    }

    fn apply_clause(
        &mut self,
        key: &Self::Key,
        clause: Self::Clause,
    ) -> Result<ContextTransition<Self>, Self::Error> {
        let PreparedQuery {
            mut table,
            query,
            scope,
            normalized_goal,
        } = self.prepare_query(*key);

        // A `mut` goal holds by an implementation that gives the `mut` modes,
        // with its `mut?` bounds at `mut`, or by a `mut` assumption.
        let goal_mode = Some(if normalized_goal.is_mut(self.db) {
            BorrowKind::Mut
        } else {
            BorrowKind::Ref
        });
        let selected_impl = match clause {
            Clause::Implementor(selected_impl) => {
                if !impl_header_may_match(self.db, selected_impl, normalized_goal)
                    || normalized_goal.is_mut(self.db) && !selected_impl.gives_mut(self.db)
                {
                    return Ok(Transition::Reject);
                }
                // Candidates are headers; lower only the associated types
                // the goal binds (see `impls_for_trait_def`).
                let Some(candidate) = normalized_goal
                    .assoc_type_bindings(self.db)
                    .keys()
                    .try_fold(selected_impl, |implementor, binding| {
                        complete_candidate_impl_assoc_ty(self.db, implementor, binding.name)
                    })
                else {
                    return Ok(Transition::Reject);
                };
                let candidate = table.instantiate_with_fresh_vars(candidate);
                let normalized_candidate = normalize_trait_inst_preserving_validity(
                    self.db,
                    candidate.trait_inst(self.db),
                    scope,
                    query.assumptions,
                    self.resolve_impls,
                );
                if let Err(mismatch) = unify_trait_inst_with_normalized_assoc_bindings(
                    self.db,
                    &mut table,
                    normalized_candidate,
                    normalized_goal,
                    scope,
                    self.solve_cx(query.assumptions),
                ) {
                    return Ok(self.mismatch_transition(mismatch));
                }

                let constraints = candidate.constraints(self.db);
                let mut remaining_goals: Vec<_> = constraints
                    .list(self.db)
                    .iter()
                    .map(|constraint| {
                        constraint
                            .at_mode(self.db, goal_mode)
                            .fold_with(self.db, &mut table)
                    })
                    .collect();
                // A projection the goal still names is well formed only if
                // its trait reference holds, which is settled before the where
                // clauses, from the innermost projection. Otherwise `impl<T:
                // Seq> Tr for W<T> where W<T::Tail>: Tr` answers `W<Nil>: Tr`
                // by `W<<Nil as Seq>::Tail>: Tr`, which it answers by the next
                // tail, without end.
                //
                // An assumption that is the trait reference answers it here: a
                // subgoal's search would try every assumption for it.
                let assumptions = query.assumptions.list(self.db);
                remaining_goals.extend(
                    projection_traits(self.db, normalized_goal)
                        .into_iter()
                        .filter(|inst| {
                            !goal_can_use_assumptions(self.db, *inst) || !assumptions.contains(inst)
                        }),
                );
                let branch = Branch {
                    table,
                    root_goal: query.goal,
                    remaining_goals,
                    selected_impl,
                };
                return Ok(self.continue_branch(key, branch, query.assumptions));
            }
            Clause::Assumption(index) => {
                let Some(&assumption) = query.assumptions.list(self.db).get(index) else {
                    return Ok(Transition::Reject);
                };
                if let Err(mismatch) = assumption_answers(
                    self.db,
                    &mut table,
                    assumption,
                    normalized_goal,
                    scope,
                    self.solve_cx(query.assumptions),
                ) {
                    return Ok(self.mismatch_transition(mismatch));
                }
                ImplementorId::assumption(self.db, query.goal.fold_with(self.db, &mut table))
            }
            Clause::Clearable => {
                let Some((selected_impl, remaining_goals)) =
                    clearable_implementor(self.db, normalized_goal)
                else {
                    return Ok(Transition::Reject);
                };
                let branch = Branch {
                    table,
                    root_goal: query.goal,
                    remaining_goals,
                    selected_impl,
                };
                return Ok(self.continue_branch(key, branch, query.assumptions));
            }
            Clause::SolCodec => match sol_codec_implementor(
                self.db,
                normalized_goal,
                scope,
                query.assumptions,
                self.resolve_impls,
            ) {
                SolCodecImpl::Implementor(implementor) => implementor,
                SolCodecImpl::Undecided => return Ok(self.mismatch_transition(Mismatch::Undecided)),
                SolCodecImpl::None => return Ok(Transition::Reject),
            },
            Clause::Callable => {
                let Some(implementor) = callable_implementor(self.db, normalized_goal) else {
                    return Ok(Transition::Reject);
                };
                if let Err(mismatch) = unify_trait_inst_with_normalized_assoc_bindings(
                    self.db,
                    &mut table,
                    implementor.trait_inst(self.db),
                    normalized_goal,
                    scope,
                    self.solve_cx(query.assumptions),
                ) {
                    return Ok(self.mismatch_transition(mismatch));
                }
                implementor
            }
        };

        let branch = Branch {
            table,
            root_goal: query.goal,
            remaining_goals: Vec::new(),
            selected_impl,
        };
        Ok(self.finish_branch(key, branch))
    }

    fn resume(
        &mut self,
        parent: &Self::Key,
        mut branch: Self::State,
        answer: Self::Answer,
        rebase: Self::Rebase,
    ) -> Result<ContextTransition<Self>, Self::Error> {
        let pending_goal = rebase.goal();
        let solution = rebase.extract_solution(&mut branch.table, answer).inst;

        let normalized_pending = {
            let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                self.db,
                self.origin_ingot,
                pending_goal,
            );
            normalize_trait_inst_preserving_validity(
                self.db,
                pending_goal.fold_with(self.db, &mut branch.table),
                scope,
                rebase.assumptions(),
                self.resolve_impls,
            )
        };
        let normalized_solution = {
            let scope = TraitSolveCx::normalization_scope_for_trait_inst_with_origin(
                self.db,
                self.origin_ingot,
                solution,
            );
            normalize_trait_inst_preserving_validity(
                self.db,
                solution.fold_with(self.db, &mut branch.table),
                scope,
                rebase.assumptions(),
                self.resolve_impls,
            )
        };
        if let Err(mismatch) = unify_or_undecided(
            self.db,
            &mut branch.table,
            normalized_pending,
            normalized_solution,
            self.solve_cx(rebase.assumptions()),
        ) {
            return Ok(self.mismatch_transition(mismatch));
        }
        let resumed_root = branch.root_goal.fold_with(self.db, &mut branch.table);
        let resumed_assumptions = rebase.assumptions().fold_with(self.db, &mut branch.table);
        if self.type_depth_budget.exceeded(
            self.db,
            TraitSolverQuery {
                goal: resumed_root,
                assumptions: resumed_assumptions,
                require_impl: parent.value().require_impl,
            },
        ) {
            return Ok(Transition::Stop(StopReason::MaximumTypeDepth));
        }

        Ok(self.continue_branch(parent, branch, rebase.assumptions()))
    }

    fn rebase_answer(
        &mut self,
        answer: &Self::Answer,
        _rebase: &Self::Rebase,
    ) -> Result<Self::Output, Self::Error> {
        // Solver entry points materialize an already-canonical query as the
        // root goal. Root answers therefore stay in that canonical coordinate
        // system until the outer `CanonicalGoalQuery` extracts them.
        Ok(*answer)
    }

    fn answer_key(&self, _key: &Self::Key, answer: &Self::Answer) -> Self::AnswerKey {
        *answer
    }
}

struct SuspendedGoal<'db> {
    query: CanonicalGoalQuery<'db>,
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
        query: &CanonicalGoalQuery<'db>,
    ) {
        let index = consumer.index();
        if self.suspended.len() <= index {
            self.suspended.resize_with(index + 1, || None);
        }
        self.suspended[index] = Some(SuspendedGoal {
            query: query.clone(),
            table: state.table.clone(),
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
        root: Query<'db>,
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
                return Some(root.canonicalize_solution(
                    db,
                    &mut suspended.table,
                    suspended.query.goal(),
                ));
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
    }
}

pub(super) fn solve<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::Ingot<'db>,
    query: Query<'db>,
    resolve_impls: bool,
) -> GoalSatisfiability<'db> {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = query.extract_identity(&mut root_table);
    let mut context = TraitResolutionContext::new(db, origin_ingot, resolve_impls, root_goal, None);
    let mut observer = UnresolvedGoalObserver::default();
    let config = Config {
        limits: Limits {
            max_root_answers: Some(TRAIT_SOLVER_ROOT_ANSWER_LIMIT),
            ..Limits::default()
        },
        ..Config::default()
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
    let solutions: IndexSet<_> = report.answers.into_iter().collect();
    let completion = match map_completion(report.completion) {
        TraitSolveCompletion::Saturated if context.undecided => {
            TraitSolveCompletion::UnresolvedProjection
        }
        completion => completion,
    };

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

pub(super) fn has_solution<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::Ingot<'db>,
    query: Query<'db>,
    target: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch,
) -> TargetSolutionStatus {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = query.extract_identity(&mut root_table);
    let target = TargetAnswer {
        root: query,
        inst: target,
        relation,
    };
    let mut context = TraitResolutionContext::new(db, origin_ingot, true, root_goal, Some(target));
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
    match report.completion {
        Completion::Adapter(StopReason::TargetFound) => TargetSolutionStatus::Found,
        Completion::Saturated => TargetSolutionStatus::NotFound,
        Completion::RootAnswerLimit { .. }
        | Completion::StepLimit { .. }
        | Completion::TableLimit { .. }
        | Completion::PendingWorkLimit { .. }
        | Completion::Adapter(StopReason::MaximumTypeDepth) => TargetSolutionStatus::Incomplete,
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
            let args = assoc.trait_.args(db).iter();
            args.map(|&arg| ty_depth_impl(db, arg)).max().unwrap_or(0) + 1
        }
        TyData::QualifiedTy(trait_inst) => ty_depth_impl(db, trait_inst.self_ty(db)) + 1,
        TyData::TyApp(lhs, rhs) => {
            let lhs_depth = ty_depth_impl(db, *lhs);
            let rhs_depth = ty_depth_impl(db, *rhs);
            std::cmp::max(lhs_depth, rhs_depth) + 1
        }
    }
}

fn maximum_ty_depth<'db, V>(db: &'db dyn HirAnalysisDb, value: V) -> usize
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
    use camino::Utf8PathBuf;
    use common::indexmap::IndexMap;
    use num_bigint::BigInt;

    use super::{
        Completion, MAXIMUM_TYPE_GROWTH, Mismatch, StopReason, TraitSolveCompletion,
        answering_assumption, map_completion, names_resolvable_projection,
        type_depth_growth_exceeded, unify_or_undecided,
    };
    use crate::analysis::{
        semantic::int_const,
        ty::{
            AdtRef,
            assoc_const::AssocConstUse,
            const_ty::{abstract_const_ty_from_assoc_const_use, const_ty_from_sem_const},
            trait_def::TraitInstId,
            trait_resolution::{
                GoalSatisfiability, PredicateListId, TraitSolveCx, is_goal_satisfiable,
            },
            ty_def::{Kind, PrimTy, TyBase, TyData, TyId, TyVarSort},
            ty_lower::collect_generic_params,
            unify::PersistentUnificationTable,
        },
    };
    use crate::hir_def::{CallableDef, IdentId, ItemKind, ModeMarker, TopLevelMod, Trait};
    use crate::test_db::{HirAnalysisTestDb, find_func};

    fn named_trait<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: TopLevelMod<'db>,
        name: &str,
    ) -> Trait<'db> {
        top_mod
            .all_traits(db)
            .iter()
            .copied()
            .find(|t| t.name(db).to_opt().is_some_and(|n| n.data(db) == name))
            .unwrap_or_else(|| panic!("missing `{name}` trait"))
    }

    fn named_struct_ty<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: TopLevelMod<'db>,
        name: &str,
    ) -> TyId<'db> {
        let s = top_mod
            .all_structs(db)
            .iter()
            .copied()
            .find(|s| s.name(db).to_opt().is_some_and(|n| n.data(db) == name))
            .unwrap_or_else(|| panic!("missing `{name}` struct"));
        TyId::adt(db, AdtRef::from(s).as_adt(db))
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
    fn unify_or_undecided_preserves_repeated_projection_identity() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("unify_repeated_projection_identity.fe"),
            r#"
trait Seq {
    type Tail
}

trait Pick<A, B> {}

struct S {}

impl Seq for S {
    type Tail = u8
}

fn probe<T: Seq, U>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let seq = named_trait(&db, top_mod, "Seq");
        let pick = named_trait(&db, top_mod, "Pick");
        let s_ty = named_struct_ty(&db, top_mod, "S");
        let probe = find_func(&db, top_mod, "probe");
        let params = collect_generic_params(&db, probe.into()).explicit_params(&db);
        let (t_param, u_param) = (params[0], params[1]);
        let tail = IdentId::new(&db, "Tail");

        let t_seq = TraitInstId::new(&db, seq, vec![t_param], IndexMap::new(), ModeMarker::None);
        let s_seq = TraitInstId::new(&db, seq, vec![s_ty], IndexMap::new(), ModeMarker::None);
        let p_assumption = TyId::assoc_ty(&db, t_seq.trait_ref(&db), tail);
        let p_impl = TyId::assoc_ty(&db, s_seq.trait_ref(&db), tail);

        let solve_cx = TraitSolveCx::new(&db, probe.scope())
            .with_assumptions(PredicateListId::new(&db, vec![t_seq]))
            .without_impl_normalization();

        let pick_u8_u16 = TraitInstId::new(
            &db,
            pick,
            vec![
                u_param,
                TyId::u8(&db),
                TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U16))),
            ],
            IndexMap::new(),
            ModeMarker::None,
        );
        let pick_u8_u8 = TraitInstId::new(
            &db,
            pick,
            vec![u_param, TyId::u8(&db), TyId::u8(&db)],
            IndexMap::new(),
            ModeMarker::None,
        );
        let pick_assumption_pp = TraitInstId::new(
            &db,
            pick,
            vec![u_param, p_assumption, p_assumption],
            IndexMap::new(),
            ModeMarker::None,
        );
        let pick_impl_pp = TraitInstId::new(
            &db,
            pick,
            vec![u_param, p_impl, p_impl],
            IndexMap::new(),
            ModeMarker::None,
        );

        let mut table = PersistentUnificationTable::new(&db);
        assert_eq!(
            unify_or_undecided(&db, &mut table, pick_assumption_pp, pick_u8_u16, solve_cx),
            Err(Mismatch::Rejected)
        );
        assert_eq!(
            unify_or_undecided(&db, &mut table, pick_impl_pp, pick_u8_u16, solve_cx),
            Err(Mismatch::Rejected)
        );
        assert_eq!(
            unify_or_undecided(&db, &mut table, pick_impl_pp, pick_u8_u8, solve_cx),
            Err(Mismatch::Undecided)
        );
    }

    #[test]
    fn answering_assumption_does_not_bind_goal_vars() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("answering_assumption_does_not_bind_goal_vars.fe"),
            r#"
trait Tr {}

struct Concrete {}

impl Tr for Concrete {}

fn probe<T>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let tr = named_trait(&db, top_mod, "Tr");
        let concrete_ty = named_struct_ty(&db, top_mod, "Concrete");
        let probe = find_func(&db, top_mod, "probe");
        let t_param = collect_generic_params(&db, probe.into()).explicit_params(&db)[0];

        let concrete_tr = TraitInstId::new(
            &db,
            tr,
            vec![concrete_ty],
            IndexMap::new(),
            ModeMarker::None,
        );
        let t_tr = TraitInstId::new(&db, tr, vec![t_param], IndexMap::new(), ModeMarker::None);
        let assumptions = PredicateListId::new(&db, vec![concrete_tr, t_tr]);
        let solve_cx = TraitSolveCx::new(&db, probe.scope()).with_assumptions(assumptions);

        let mut table = PersistentUnificationTable::new(&db);
        let var = table.new_var(TyVarSort::General, &Kind::Star);
        let var_tr = TraitInstId::new(&db, tr, vec![var], IndexMap::new(), ModeMarker::None);

        assert_eq!(answering_assumption(&db, solve_cx, var_tr), None);
        assert_eq!(answering_assumption(&db, solve_cx, concrete_tr), None);
        assert_eq!(answering_assumption(&db, solve_cx, t_tr), Some(1));
    }

    #[test]
    fn trait_const_acts_as_projection_without_impl_normalization() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("trait_const_acts_as_projection.fe"),
            r#"
trait Preset {}

trait Fields {
    const COUNT: usize
}

trait Check {}

trait Pick<const A: usize, const B: usize> {}

trait NonCallable {
    type Out
}

struct Concrete {}

impl Fields for Concrete {
    const COUNT: usize = 2
}

struct Generic<P> {}

impl<P: Preset> Fields for Generic<P> {
    const COUNT: usize = 2
}

impl Check for [u8; 2] {}

fn probe<T: Fields, P: Preset, U>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let fields = named_trait(&db, top_mod, "Fields");
        let check = named_trait(&db, top_mod, "Check");
        let pick = named_trait(&db, top_mod, "Pick");
        let non_callable = named_trait(&db, top_mod, "NonCallable");
        let concrete_ty = named_struct_ty(&db, top_mod, "Concrete");
        let generic_ty = named_struct_ty(&db, top_mod, "Generic");
        let probe = find_func(&db, top_mod, "probe");
        let params = collect_generic_params(&db, probe.into()).explicit_params(&db);
        let (t_param, p_param, u_param) = (params[0], params[1], params[2]);

        let count_ident = IdentId::new(&db, "COUNT");
        let usize_ty = TyId::usize(&db);
        let concrete_fields = TraitInstId::new(
            &db,
            fields,
            vec![concrete_ty],
            IndexMap::new(),
            ModeMarker::None,
        );
        let generic_p = TyId::app(&db, generic_ty, p_param);
        let generic_fields = TraitInstId::new(
            &db,
            fields,
            vec![generic_p],
            IndexMap::new(),
            ModeMarker::None,
        );
        let t_fields = TraitInstId::new(
            &db,
            fields,
            vec![t_param],
            IndexMap::new(),
            ModeMarker::None,
        );
        let assumptions = PredicateListId::new(&db, vec![t_fields]);

        let concrete_count = TyId::const_ty(
            &db,
            abstract_const_ty_from_assoc_const_use(
                &db,
                AssocConstUse::new(probe.scope(), assumptions, concrete_fields, count_ident),
                usize_ty,
            ),
        );
        let generic_count = TyId::const_ty(
            &db,
            abstract_const_ty_from_assoc_const_use(
                &db,
                AssocConstUse::new(probe.scope(), assumptions, generic_fields, count_ident),
                usize_ty,
            ),
        );
        let t_count = TyId::const_ty(
            &db,
            abstract_const_ty_from_assoc_const_use(
                &db,
                AssocConstUse::new(probe.scope(), assumptions, t_fields, count_ident),
                usize_ty,
            ),
        );

        let array_con = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Array)));
        let arr_u8 = TyId::app(&db, array_con, TyId::u8(&db));
        let arr_concrete = TyId::app_structural(&db, arr_u8, concrete_count);
        let arr_t = TyId::app_structural(&db, arr_u8, t_count);

        let solve_cx = TraitSolveCx::new(&db, probe.scope())
            .with_assumptions(assumptions)
            .without_impl_normalization();

        let goal_concrete = TraitInstId::new(
            &db,
            check,
            vec![arr_concrete],
            IndexMap::new(),
            ModeMarker::None,
        );
        assert!(matches!(
            is_goal_satisfiable(&db, solve_cx, goal_concrete),
            GoalSatisfiability::NeedsConfirmation {
                completion: TraitSolveCompletion::UnresolvedProjection,
                ..
            }
        ));

        let goal_t = TraitInstId::new(&db, check, vec![arr_t], IndexMap::new(), ModeMarker::None);
        assert!(matches!(
            is_goal_satisfiable(&db, solve_cx, goal_t),
            GoalSatisfiability::UnSat(_)
        ));

        let one = TyId::const_ty(
            &db,
            const_ty_from_sem_const(&db, int_const(&db, usize_ty, BigInt::from(1))),
        );
        let two = TyId::const_ty(
            &db,
            const_ty_from_sem_const(&db, int_const(&db, usize_ty, BigInt::from(2))),
        );
        let pick_gg = TraitInstId::new(
            &db,
            pick,
            vec![u_param, generic_count, generic_count],
            IndexMap::new(),
            ModeMarker::None,
        );
        let pick_12 = TraitInstId::new(
            &db,
            pick,
            vec![u_param, one, two],
            IndexMap::new(),
            ModeMarker::None,
        );
        let pick_22 = TraitInstId::new(
            &db,
            pick,
            vec![u_param, two, two],
            IndexMap::new(),
            ModeMarker::None,
        );
        let mut table = PersistentUnificationTable::new(&db);
        assert_eq!(
            unify_or_undecided(&db, &mut table, pick_gg, pick_12, solve_cx),
            Err(Mismatch::Rejected)
        );
        assert_eq!(
            unify_or_undecided(&db, &mut table, pick_gg, pick_22, solve_cx),
            Err(Mismatch::Undecided)
        );

        let helper = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(f) => Some(f),
                _ => None,
            })
            .expect("missing func");
        let fn_ty = TyId::func(&db, CallableDef::Func(helper));
        let non_callable_inst = TraitInstId::new(
            &db,
            non_callable,
            vec![fn_ty],
            IndexMap::new(),
            ModeMarker::None,
        );
        let non_callable_out = TyId::assoc_ty(
            &db,
            non_callable_inst.trait_ref(&db),
            IdentId::new(&db, "Out"),
        );
        assert!(!names_resolvable_projection(
            &db,
            top_mod.ingot(&db),
            non_callable_out
        ));
    }

    #[test]
    fn non_normalizing_search_keeps_projection_independent_blanket_impl() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from(
                "non_normalizing_search_keeps_projection_independent_blanket_impl.fe",
            ),
            r#"
trait Mark {}
trait Seq {
    type Tail
}
trait Tr {
    type Out
}

struct Wrap<X> {}
struct W<X> {}

impl<X> Mark for X {}
impl<X> Seq for Wrap<X> {
    type Tail = X
}
impl<X> Tr for W<X> where <Wrap<X> as Seq>::Tail: Mark {
    type Out = u8
}

fn f<X>(_ x: own <W<X> as Tr>::Out) -> u8 where W<X>: Tr {
    x
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }

    #[test]
    fn non_normalizing_search_rejects_impl_matching_projection_header_without_cycle() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("non_normalizing_search_rejects_impl_matching_projection_header.fe"),
            r#"
trait Mark {}
trait Tr {
    type Out
}

struct S {}

impl Tr for S where <S as Tr>::Out: Mark {
    type Out = u8
}

impl Mark for <S as Tr>::Out {}

fn f() where S: Tr {
    let _x: <S as Tr>::Out = 1
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let _diags = db.run_on_top_mod(top_mod);
    }
}
