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
    CanonicalGoalQuery, ChosenImpl, ChosenImpls, GoalSatisfiability, PredicateListId,
    TRAIT_SOLVER_ROOT_ANSWER_LIMIT, TraitGoalSolution, TraitSolveCompletion, TraitSolveCx,
    TraitSolverQuery, normalize_trait_inst_preserving_validity,
};
use crate::analysis::{
    HirAnalysisDb,
    name_resolution::Tier,
    ty::{
        canonical::{Canonical, Canonicalized, Solution},
        clearable::clearable_implementor,
        closure::callable_implementor,
        const_ty::ConstTyData,
        fold::{TyFoldable, TyFolder},
        sol_codec::sol_codec_implementor,
        trait_def::{ImplementorId, TraitInstId, impls_for_trait_in_ingots},
        trait_lower::complete_candidate_impl_assoc_ty,
        ty_def::{BorrowKind, TyData, TyFlags, TyId, TyVarSort},
        unify::{
            PersistentUnificationTable, UnificationError, UnificationResult, UnificationStore,
            UnificationTableBase,
        },
        visitor::{TyVisitable, TyVisitor, walk_ty},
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

/// Whether the types `header` and `goal` can unify, judged by their base types
/// and applications alone. Parameters, projections, consts and error types are
/// not compared.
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

/// Whether an implementation for the self type `header`, as a header states it
/// before anything is evaluated, can serve a goal or a receiver of the self
/// type `goal`. Unevaluated constants and inference variables can match, and a
/// capability around either type is looked through.
pub(crate) fn self_ty_may_match<'db>(
    db: &'db dyn HirAnalysisDb,
    header: TyId<'db>,
    goal: TyId<'db>,
) -> bool {
    let bare = |ty: TyId<'db>| ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    may_unify(db, bare(header), bare(goal))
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

/// Select a lexical header before checking its conditions. A failing explicit
/// candidate does not silently fall back to an ordinary implementation.
#[derive(Clone, Copy)]
pub(crate) enum ChoiceMatch<'db> {
    Implementation(usize, super::ChosenImpl<'db>),
    NeedsGeneration(usize, super::generation::GenerationRequest<'db>),
    Unsettled(usize),
}

impl ChoiceMatch<'_> {
    pub(crate) fn index(self) -> usize {
        match self {
            Self::Implementation(index, _)
            | Self::NeedsGeneration(index, _)
            | Self::Unsettled(index) => index,
        }
    }
}

/// One priority scan serves proof shortcuts and solver candidate availability.
pub(super) fn matching_choice_in<'db>(
    db: &'db dyn HirAnalysisDb,
    choices: Option<super::ChosenImpls<'db>>,
    goal: TraitInstId<'db>,
    table: &mut PersistentUnificationTable<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<ChoiceMatch<'db>> {
    use super::{ChoiceEntry, generation::GenerationRequest};

    let choices = choices?;
    let items = choices.items(db);
    let mut end = items.len();
    while end != 0 {
        let frame = choices.frame(db, end - 1);
        end = frame.start;
        if frame.len() == 1 {
            let index = frame.start;
            if let Some(matched) =
                match_choice_entry(db, index, items[index], goal, table, scope, assumptions)
            {
                return Some(matched);
            }
            continue;
        }

        let mut selected: Option<(ChoiceMatch<'db>, _, Option<_>)> = None;
        for index in frame.rev() {
            let entry = items[index];
            let mut probe = table.clone();
            let Some(matched) =
                match_choice_entry(db, index, entry, goal, &mut probe, scope, assumptions)
            else {
                continue;
            };
            if matches!(matched, ChoiceMatch::Unsettled(_)) {
                return Some(matched);
            }
            let opening = match entry {
                ChoiceEntry::Provider(opening) => Some(opening),
                ChoiceEntry::Impl(_) | ChoiceEntry::Declared(_) => None,
            };
            match &selected {
                Some((previous, _, earlier)) if opening.is_some() || earlier.is_some() => {
                    let message = if opening.is_some() && earlier.is_some() {
                        "one `with` header gives two derive providers for this trait application"
                    } else {
                        "one `with` header gives a derive provider and a choice for this trait application"
                    };
                    let opening = opening.or(*earlier).expect("provider conflict");
                    let refusal = GenerationRequest::refused(db, opening, goal, message);
                    return Some(ChoiceMatch::NeedsGeneration(previous.index(), refusal));
                }
                Some(_) => {}
                None => selected = Some((matched, probe, opening)),
            }
        }
        if let Some((matched, proof, _)) = selected {
            *table = proof;
            return Some(matched);
        }
    }
    None
}

pub(super) fn match_choice_entry<'db>(
    db: &'db dyn HirAnalysisDb,
    index: usize,
    entry: super::ChoiceEntry<'db>,
    goal: TraitInstId<'db>,
    table: &mut PersistentUnificationTable<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<ChoiceMatch<'db>> {
    let choice = match entry {
        super::ChoiceEntry::Impl(choice) => choice,
        // A declared operand answers only goals of its trait and self type, and
        // is chosen only then: any other goal never forces it.
        super::ChoiceEntry::Declared(operand) => {
            if operand.trait_(db) != goal.def(db)
                || !self_ty_may_match(db, operand.self_ty(db), goal.self_ty(db))
            {
                return None;
            }
            super::super::ty_check::module_with::declared_choice(db, operand).choice?
        }
        super::ChoiceEntry::Provider(opening) => {
            if !opening.may_offer(db, goal.def(db)) {
                return None;
            }
            let unresolved = super::super::visitor::collect_flags(db, goal)
                .intersects(super::super::ty_def::TyFlags::HAS_VAR);
            // A default can depend on an unresolved Self or another argument.
            // Until the goal settles, its canonical residual can still change.
            if unresolved
                && goal.def(db).param_set(db).required_explicit_param_count(db) + 1
                    < goal.args(db).len()
            {
                return Some(ChoiceMatch::Unsettled(index));
            }
            match super::generation::provider_offers_goal(db, opening, goal) {
                Ok(false) => return None,
                _ if unresolved => return Some(ChoiceMatch::Unsettled(index)),
                Ok(true) => {}
                Err(reason) => {
                    let request =
                        super::generation::GenerationRequest::refused(db, opening, goal, reason);
                    return Some(ChoiceMatch::NeedsGeneration(index, request));
                }
            }
            let Some(implementation) =
                crate::core::meta::scoped_derive_implementation(db, opening, goal)
            else {
                return Some(ChoiceMatch::NeedsGeneration(
                    index,
                    super::generation::GenerationRequest::new(db, opening, goal),
                ));
            };
            super::ChosenImpl {
                template: implementation,
                applied: Some(implementation),
                inherited: None,
            }
        }
    };
    let implementation = choice.implementation();
    if implementation.trait_(db).def(db) != goal.def(db) {
        return None;
    }
    let mut probe = table.clone();
    let candidate = choice.instantiate(&mut probe);
    match_header_args(
        db,
        &mut probe,
        candidate.trait_(db),
        goal,
        scope,
        [assumptions; 2],
    )
    .ok()?;
    let matched_goal = goal.fold_with(db, &mut probe);
    if Canonicalized::new(db, goal).canonical() != Canonicalized::new(db, matched_goal).canonical()
    {
        // A lexical opening does not decide the caller's unresolved arguments.
        return Some(ChoiceMatch::Unsettled(index));
    }
    let candidate = candidate.fold_with(db, &mut probe);
    *table = probe;
    Some(ChoiceMatch::Implementation(
        index,
        ChosenImpl {
            template: choice.template,
            applied: Some(candidate),
            inherited: None,
        },
    ))
}

/// Match the entire head before consulting mode, associated bindings, or
/// prerequisites. Projections may depend on substitutions found later in the
/// head, including in another part of the same type application.
pub(crate) fn match_header_args<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    left: TraitInstId<'db>,
    right: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: [PredicateListId<'db>; 2],
) -> UnificationResult {
    compare_headers(db, table, left, right, scope, assumptions, false).map(|_| ())
}

/// Match receiver types under the same projection rules as an ordinary header.
pub(crate) fn match_header_type<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    left: TyId<'db>,
    right: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> UnificationResult {
    if !left.has_projection(db) && !right.has_projection(db) {
        return table.unify_header(left, right);
    }
    compare_type_pairs(
        db,
        table,
        vec![(left, right)],
        |table, (left, right)| {
            let assumptions = assumptions.fold_with(db, table);
            (
                normalize_assoc_binding(db, table, left, scope, assumptions),
                normalize_assoc_binding(db, table, right, scope, assumptions),
            )
        },
        false,
    )
    .map(|_| ())
}

/// As `match_header_args`, but headers that unresolved associated types or
/// constants prevent from being proved disjoint are matched, and the result
/// says whether the match is only possible, not exact.
pub(crate) fn match_header_args_possible<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    left: TraitInstId<'db>,
    right: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: [PredicateListId<'db>; 2],
) -> Result<bool, UnificationError> {
    compare_headers(db, table, left, right, scope, assumptions, true)
        .map(|matched| matches!(matched, HeaderMatch::Possible))
}

/// Compare positional trait identity during normalization. Bind structural
/// arguments before checking projection identities in the current table.
/// Starting another normalizer here would restart the active cycle guards.
pub(crate) fn match_prepared_header<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    left: TraitInstId<'db>,
    right: TraitInstId<'db>,
) -> UnificationResult {
    compare_header_pairs(db, table, left, right, |_, pair| pair, false).map(|_| ())
}

pub(crate) fn match_prepared_type<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    left: TyId<'db>,
    right: TyId<'db>,
) -> UnificationResult {
    if !left.has_projection(db) && !right.has_projection(db) {
        return table.unify_header(left, right);
    }
    compare_type_pairs(db, table, vec![(left, right)], |_, pair| pair, false).map(|_| ())
}

#[derive(Clone, Copy)]
enum HeaderMatch {
    Exact,
    Possible,
}

/// Whether `ty` holds a constant whose value is not yet known: an abstract
/// expression, or a deferred body that reads a parameter or variable. Two
/// headers that differ only at such a constant are not provably disjoint.
fn has_open_const<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    struct Open<'db> {
        db: &'db dyn HirAnalysisDb,
        open: bool,
    }
    impl<'db> TyVisitor<'db> for Open<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.open {
                return;
            }
            if let TyData::ConstTy(const_ty) = ty.data(self.db) {
                self.open |= match const_ty.data(self.db) {
                    ConstTyData::Abstract(..) => true,
                    ConstTyData::UnEvaluated { .. } => ty.flags(self.db).intersects(
                        TyFlags::HAS_PARAM | TyFlags::HAS_VAR | TyFlags::HAS_PROJECTION,
                    ),
                    _ => false,
                };
            }
            walk_ty(self, ty);
        }
    }

    let mut open = Open { db, open: false };
    open.visit_ty(ty);
    open.open
}

/// Whether a header argument holds an unresolved projection or a constant
/// whose value is not known, so that failing to unify does not prove the
/// header disjoint from another.
pub(crate) fn header_may_be_open<'db>(db: &'db dyn HirAnalysisDb, inst: TraitInstId<'db>) -> bool {
    inst.args(db)
        .iter()
        .any(|&ty| ty.has_projection(db) || has_open_const(db, ty))
}

fn compare_headers<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    left: TraitInstId<'db>,
    right: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: [PredicateListId<'db>; 2],
    allow_possible: bool,
) -> Result<HeaderMatch, UnificationError> {
    compare_header_pairs(
        db,
        table,
        left,
        right,
        |table, (left, right)| {
            let [left_assumptions, right_assumptions] =
                assumptions.map(|assumptions| assumptions.fold_with(db, table));
            (
                normalize_assoc_binding(db, table, left, scope, left_assumptions),
                normalize_assoc_binding(db, table, right, scope, right_assumptions),
            )
        },
        allow_possible,
    )
}

type HeaderPair<'db> = (TyId<'db>, TyId<'db>);

fn compare_header_pairs<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    left: TraitInstId<'db>,
    right: TraitInstId<'db>,
    normalize_pair: impl FnMut(&mut UnificationTableBase<'db, U>, HeaderPair<'db>) -> HeaderPair<'db>,
    allow_possible: bool,
) -> Result<HeaderMatch, UnificationError> {
    if left.def(db) != right.def(db) || left.args(db).len() != right.args(db).len() {
        return Err(UnificationError::TypeMismatch);
    }
    // A projection or, where a possible match is wanted, an open constant
    // can make an argument that fails to unify still overlap.
    if ![left, right].iter().any(|head| {
        head.args(db)
            .iter()
            .any(|&ty| ty.has_projection(db) || (allow_possible && has_open_const(db, ty)))
    }) {
        table.unify_header(trait_inst_head(db, left), trait_inst_head(db, right))?;
        return Ok(HeaderMatch::Exact);
    }
    let pairs = left
        .args(db)
        .iter()
        .copied()
        .zip(right.args(db).iter().copied())
        .collect::<Vec<_>>();
    compare_type_pairs(db, table, pairs, normalize_pair, allow_possible)
}

fn compare_type_pairs<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    mut pairs: Vec<HeaderPair<'db>>,
    mut normalize_pair: impl FnMut(
        &mut UnificationTableBase<'db, U>,
        HeaderPair<'db>,
    ) -> HeaderPair<'db>,
    allow_possible: bool,
) -> Result<HeaderMatch, UnificationError> {
    let mut deferred = Vec::new();
    while let Some((left, right)) = pairs.pop() {
        let has_projection = left.has_projection(db) || right.has_projection(db);
        let open = allow_possible && (has_open_const(db, left) || has_open_const(db, right));
        if !has_projection && !open {
            table.unify_header(left, right)?;
        } else if let (TyData::TyApp(left_abs, left_arg), TyData::TyApp(right_abs, right_arg)) =
            (left.data(db), right.data(db))
            && !left.is_shape_projection(db)
            && !right.is_shape_projection(db)
        {
            pairs.push((*left_abs, *right_abs));
            pairs.push((*left_arg, *right_arg));
        } else if !has_projection {
            // An open constant against another type: equal only once the
            // constant is known.
            if table.unify_header(left, right).is_err() {
                deferred.push((left, right));
            }
        } else {
            deferred.push((left, right));
        }
    }

    // An equality discharged by normalization can itself bind a variable
    // used by another deferred pair. Retry failures only after such progress.
    while !deferred.is_empty() {
        let before = deferred.len();
        deferred.retain(|&pair| {
            let (left, right) = normalize_pair(table, pair);
            table.unify_header(left, right).is_err()
        });
        if deferred.len() == before {
            if !allow_possible {
                return Err(UnificationError::TypeMismatch);
            }
            let residual = deferred
                .into_iter()
                .map(|pair| normalize_pair(table, pair))
                .collect::<Vec<_>>();
            return possible_header_overlap(db, table, residual);
        }
    }
    Ok(HeaderMatch::Exact)
}

fn possible_header_overlap<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    mut pairs: Vec<(TyId<'db>, TyId<'db>)>,
) -> Result<HeaderMatch, UnificationError> {
    struct UnknownProjections<'a, 'db, U: UnificationStore<'db>> {
        table: &'a mut UnificationTableBase<'db, U>,
        outputs: FxHashMap<TyId<'db>, TyId<'db>>,
    }

    impl<'db, U: UnificationStore<'db>> TyFolder<'db> for UnknownProjections<'_, 'db, U> {
        fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
            if matches!(ty.data(db), TyData::AssocTy(_)) || ty.is_shape_projection(db) {
                *self
                    .outputs
                    .entry(ty)
                    .or_insert_with(|| self.table.new_var(TyVarSort::General, ty.kind(db)))
            } else if let TyData::ConstTy(const_ty) = ty.data(db)
                && has_open_const(db, ty)
            {
                // An unknown constant is any value of its type.
                *self.outputs.entry(ty).or_insert_with(|| {
                    let key = self
                        .table
                        .new_key(const_ty.ty(db).kind(db), TyVarSort::General);
                    TyId::const_ty_var(db, const_ty.ty(db), TyVarSort::General, key)
                })
            } else {
                ty.super_fold_with(db, self)
            }
        }
    }

    // The exact comparison already used the caller's facts. Approximate each
    // unknown output consistently so repeated projections still impose equality.
    let mut unknown = UnknownProjections {
        table,
        outputs: FxHashMap::default(),
    };
    for (left, right) in &mut pairs {
        *left = left.fold_with(db, &mut unknown);
        *right = right.fold_with(db, &mut unknown);
    }
    for (left, right) in pairs {
        table.unify_header(left, right)?;
    }
    Ok(HeaderMatch::Possible)
}

/// The trait goal either operand of a single with could answer.
pub(crate) fn common_choice_goal<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    left: ChosenImpl<'db>,
    right: ChosenImpl<'db>,
) -> Option<(TraitInstId<'db>, bool)> {
    if left.implementation().trait_(db).def(db) != right.implementation().trait_(db).def(db) {
        return None;
    }
    let mut table = PersistentUnificationTable::new(db);
    let assumptions = solve_cx.assumptions().extend_all_bounds(db);
    let left = left.instantiate(&mut table);
    let right = right.instantiate(&mut table);
    let scope = solve_cx.normalization_scope_for_trait_inst(db, left.trait_(db));
    let left = trait_inst_head(db, left.trait_(db));
    let right = trait_inst_head(db, right.trait_(db));
    let matched =
        compare_headers(db, &mut table, left, right, scope, [assumptions; 2], true).ok()?;
    let assumptions = assumptions.fold_with(db, &mut table);
    let left = left.fold_with(db, &mut table);
    Some((
        normalize_trait_inst_preserving_validity(db, left, scope, assumptions),
        matches!(matched, HeaderMatch::Possible),
    ))
}

fn normalize_assoc_binding<'db, U: UnificationStore<'db>>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTableBase<'db, U>,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: super::PredicateListId<'db>,
) -> TyId<'db> {
    let ty = ty.fold_with(db, table);
    crate::analysis::ty::normalize::normalize_ty(db, ty, scope, assumptions)
}

fn unify_trait_inst_with_normalized_assoc_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: super::PredicateListId<'db>,
) -> UnificationResult {
    match_header_args(db, table, candidate, goal, scope, [assumptions; 2])?;

    unify_assoc_bindings(db, table, candidate, goal, scope, assumptions)
}

fn unify_assoc_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> UnificationResult {
    // Each required equality holds by the candidate's binding at that mode.
    for (&binding, &goal_assoc_ty) in goal.assoc_type_bindings(db) {
        let candidate_assoc_ty = candidate
            .bound_assoc_ty(db, binding)
            .ok_or(UnificationError::TypeMismatch)?;
        let candidate_assoc_ty =
            normalize_assoc_binding(db, table, candidate_assoc_ty, scope, assumptions);
        let goal_assoc_ty = normalize_assoc_binding(db, table, goal_assoc_ty, scope, assumptions);
        table.unify_header(candidate_assoc_ty, goal_assoc_ty)?;
    }
    Ok(())
}

/// Instantiate the specified lexical opening at an already attributed goal.
/// The caller proves its conditions with that goal's source evidence.
pub(crate) fn match_chosen_header<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    choice: ChosenImpl<'db>,
    complete: ImplementorId<'db>,
    goal: TraitInstId<'db>,
) -> Option<(ImplementorId<'db>, TraitInstId<'db>)> {
    let solve_cx = solve_cx.with_choices(Some(ChosenImpls::new(
        db,
        vec![super::ChoiceEntry::Impl(choice)],
    )));
    let (query, mut table) = solve_cx.prepare_goal(db, goal);
    let choice = query.choices?.items(db)[0].implementation()?;
    let mut application = choice.instantiate(&mut table);
    let scope = solve_cx.normalization_scope_for_trait_inst(db, query.goal);
    let goal = normalize_trait_inst_preserving_validity(db, query.goal, scope, query.assumptions);
    match_header_args(
        db,
        &mut table,
        application.trait_(db),
        goal,
        scope,
        [query.assumptions; 2],
    )
    .ok()?;
    application = complete.reapply(db, application);
    check_chosen_bindings(db, &mut table, application, goal, scope, query.assumptions)?;
    Some((
        application.fold_with(db, &mut table),
        goal.fold_with(db, &mut table),
    ))
}

fn check_chosen_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    candidate: ImplementorId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<()> {
    if goal.is_mut(db) && !candidate.gives_mut(db) {
        return None;
    }
    let assumptions = assumptions.fold_with(db, table);
    unify_assoc_bindings(
        db,
        table,
        candidate.trait_inst(db),
        goal,
        scope,
        assumptions,
    )
    .ok()
}

/// Whether `assumption` answers the normalized `goal`: a `mut` goal holds
/// only by a `mut` assumption.
fn assumption_answers<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut PersistentUnificationTable<'db>,
    assumption: TraitInstId<'db>,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: super::PredicateListId<'db>,
) -> bool {
    (!goal.is_mut(db) || assumption.is_mut(db))
        && unify_trait_inst_with_normalized_assoc_bindings(
            db,
            table,
            assumption,
            goal,
            scope,
            assumptions,
        )
        .is_ok()
}

/// Whether a declared bound can answer this use in its normalization context.
/// Callers address the matching declaration slot in their own order.
pub(crate) fn assumption_matcher<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> impl Fn(TraitInstId<'db>) -> bool + 'db {
    let scope = solve_cx.normalization_scope_for_trait_inst(db, goal);
    let assumptions = solve_cx.assumptions().extend_all_bounds(db);
    let normalized_goal = normalize_trait_inst_preserving_validity(db, goal, scope, assumptions);
    move |assumption| {
        if assumption == goal {
            return true;
        }
        // A stronger predicate can name the same symbolic projection. Keep
        // that shared head while checking mode and the required equalities.
        let goal = if assumption.def(db) == goal.def(db) && assumption.args(db) == goal.args(db) {
            goal
        } else {
            normalized_goal
        };
        assumption_answers(
            db,
            &mut PersistentUnificationTable::new(db),
            assumption,
            goal,
            scope,
            assumptions,
        )
    }
}

/// The first matching slot in the extended assumption list.
pub(crate) fn answering_assumption<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
) -> Option<usize> {
    solve_cx
        .assumptions()
        .extend_all_bounds(db)
        .list(db)
        .iter()
        .copied()
        .position(assumption_matcher(db, solve_cx, goal))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StopReason<'db> {
    NeedsGeneration(super::generation::GenerationRequest<'db>),
    UnresolvedChoice,
    MaximumTypeDepth,
    TargetFound,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) enum TargetSolutionStatus<'db> {
    Found,
    NotFound,
    Incomplete,
    NeedsGeneration(super::generation::GenerationRequest<'db>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum TargetSolutionMatch {
    Equal,
    NotEqual,
}

enum Clause<'db> {
    Implementor(ImplementorId<'db>),
    Chosen {
        selected: ImplementorId<'db>,
        application: ImplementorId<'db>,
        table: PersistentUnificationTable<'db>,
    },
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
    chosen: Option<ImplementorId<'db>>,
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
    tier: Tier,
    prepared_queries: FxHashMap<Query<'db>, PreparedQuery<'db>>,
    target: Option<TargetAnswer<'db>>,
    type_depth_budget: TypeDepthBudget,
}

impl<'db> TraitResolutionContext<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        origin_ingot: crate::Ingot<'db>,
        tier: Tier,
        root: TraitSolverQuery<'db>,
        target: Option<TargetAnswer<'db>>,
    ) -> Self {
        Self {
            db,
            origin_ingot,
            tier,
            prepared_queries: FxHashMap::default(),
            target,
            type_depth_budget: TypeDepthBudget::new(db, root, target),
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
        let normalized_goal =
            normalize_trait_inst_preserving_validity(self.db, query.goal, scope, query.assumptions);
        let prepared = PreparedQuery {
            table,
            query,
            scope,
            normalized_goal,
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
                    TyData::AssocTy(_) | TyData::QualifiedTy(_)
                )
        })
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
                chosen: branch.chosen,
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

    fn impl_branch(
        &self,
        mut table: PersistentUnificationTable<'db>,
        root_goal: TraitInstId<'db>,
        goal_mode: Option<BorrowKind>,
        selected_impl: ImplementorId<'db>,
        candidate: ImplementorId<'db>,
        chosen: Option<ImplementorId<'db>>,
    ) -> Branch<'db> {
        let remaining_goals = candidate
            .constraints(self.db)
            .list(self.db)
            .iter()
            .map(|constraint| {
                constraint
                    .at_mode(self.db, goal_mode)
                    .fold_with(self.db, &mut table)
            })
            .collect();
        Branch {
            table,
            root_goal,
            remaining_goals,
            selected_impl,
            chosen,
        }
    }

    fn continue_branch(
        &self,
        parent: &Query<'db>,
        mut branch: Branch<'db>,
        assumptions: super::PredicateListId<'db>,
    ) -> ContextTransition<Self> {
        if branch.remaining_goals.is_empty() {
            return self.finish_branch(parent, branch);
        }
        let next_index = parent
            .value()
            .choices
            .and_then(|choices| {
                branch.remaining_goals.iter().rposition(|goal| {
                    let goal = goal.fold_with(self.db, &mut branch.table);
                    !goal.args(self.db).iter().any(|ty| ty.has_var(self.db))
                        || !choices.items(self.db).iter().any(|entry| match entry {
                            super::ChoiceEntry::Provider(opening) => {
                                opening.may_offer(self.db, goal.def(self.db))
                            }
                            // A declared operand may answer a goal of its trait,
                            // and is not chosen to say so.
                            super::ChoiceEntry::Declared(operand) => {
                                operand.trait_(self.db) == goal.def(self.db)
                            }
                            super::ChoiceEntry::Impl(choice) => {
                                let implementation = choice
                                    .implementation()
                                    .fold_with(self.db, &mut branch.table);
                                implementation.trait_inst(self.db).def(self.db) == goal.def(self.db)
                                    && impl_header_may_match(self.db, implementation, goal)
                            }
                        })
                })
            })
            .unwrap_or(branch.remaining_goals.len() - 1);
        let next_goal = branch.remaining_goals.remove(next_index);

        // `tablesolve` keys a suspension before retaining its branch state. Fold
        // through every substitution accumulated so far so table sharing never
        // sees a stale, pre-unification subgoal.
        let next_goal = next_goal.fold_with(self.db, &mut branch.table);
        let assumptions = assumptions.fold_with(self.db, &mut branch.table);
        let choices = parent
            .value()
            .choices
            .map(|choices| choices.fold_with(self.db, &mut branch.table));
        Transition::Suspend {
            goal: TraitSolverQuery {
                goal: next_goal,
                assumptions,
                require_impl: false,
                choices,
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
    type StopReason = StopReason<'db>;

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
        let mut prepared = self.prepare_query(*key);
        match matching_choice_in(
            self.db,
            prepared.query.choices,
            prepared.normalized_goal,
            &mut prepared.table,
            prepared.scope,
            prepared.query.assumptions,
        ) {
            Some(ChoiceMatch::Implementation(_, choice)) => {
                return Ok(CallbackOutcome::Continue(vec![Clause::Chosen {
                    selected: choice.template,
                    application: choice.implementation(),
                    table: prepared.table,
                }]));
            }
            Some(ChoiceMatch::NeedsGeneration(_, request)) => {
                return Ok(CallbackOutcome::Stop(StopReason::NeedsGeneration(request)));
            }
            Some(ChoiceMatch::Unsettled(_)) => {
                return Ok(CallbackOutcome::Stop(StopReason::UnresolvedChoice));
            }
            None => {}
        }
        // A declared bound answers a settled goal that no `with` choice
        // matches, before implementations are tried: an implementation's own
        // prerequisites could otherwise stop the search on a generation
        // request that the declared bound makes unnecessary. This is the
        // precedence that `prove_outcome` gives evidence.
        if !prepared.query.require_impl
            && !super::super::visitor::collect_flags(self.db, prepared.normalized_goal)
                .intersects(super::super::ty_def::TyFlags::HAS_VAR)
        {
            let declared: Vec<_> = prepared
                .query
                .assumptions
                .list(self.db)
                .iter()
                .enumerate()
                .filter(|&(_, &bound)| {
                    bound == prepared.query.goal || bound == prepared.normalized_goal
                })
                .map(|(index, _)| Clause::Assumption(index))
                .collect();
            if !declared.is_empty() {
                return Ok(CallbackOutcome::Continue(declared));
            }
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
            self.tier,
            self.origin_ingot,
        );

        let mut clauses =
            Vec::with_capacity(implementors.len() + prepared.query.assumptions.list(self.db).len());
        clauses.extend(implementors.iter().copied().map(Clause::Implementor));
        if callable_implementor(self.db, prepared.normalized_goal).is_some() {
            clauses.push(Clause::Callable);
        }
        if clearable_implementor(self.db, prepared.normalized_goal).is_some() {
            clauses.push(Clause::Clearable);
        }
        if sol_codec_implementor(
            self.db,
            prepared.normalized_goal,
            prepared.scope,
            prepared.query.assumptions,
        )
        .is_some()
        {
            clauses.push(Clause::SolCodec);
        }
        if !prepared.query.require_impl && self.goal_can_use_assumptions(prepared.normalized_goal) {
            clauses.extend(
                (0..prepared.query.assumptions.list(self.db).len()).map(Clause::Assumption),
            );
        }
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
        let complete_for_goal = |selected_impl| {
            normalized_goal
                .assoc_type_bindings(self.db)
                .keys()
                .try_fold(selected_impl, |implementor, binding| {
                    complete_candidate_impl_assoc_ty(self.db, implementor, binding.name)
                })
        };
        let selected_impl = match clause {
            Clause::Chosen {
                selected,
                application,
                table: mut matched_table,
            } => {
                let Some(complete) = complete_for_goal(selected) else {
                    return Ok(Transition::Reject);
                };
                let candidate = complete.reapply(self.db, application);
                if check_chosen_bindings(
                    self.db,
                    &mut matched_table,
                    candidate,
                    normalized_goal,
                    scope,
                    query.assumptions,
                )
                .is_none()
                {
                    return Ok(Transition::Reject);
                }
                let branch = self.impl_branch(
                    matched_table,
                    query.goal,
                    goal_mode,
                    selected,
                    candidate,
                    Some(application),
                );
                return Ok(self.continue_branch(key, branch, query.assumptions));
            }
            Clause::Implementor(selected_impl) => {
                if !impl_header_may_match(self.db, selected_impl, normalized_goal)
                    || normalized_goal.is_mut(self.db) && !selected_impl.gives_mut(self.db)
                {
                    return Ok(Transition::Reject);
                }
                // Candidates are headers; lower only the associated types
                // the goal binds (see impls_for_trait_def).
                let Some(candidate) = complete_for_goal(selected_impl) else {
                    return Ok(Transition::Reject);
                };
                let candidate = table.instantiate_with_fresh_vars(candidate);
                let normalized_candidate = normalize_trait_inst_preserving_validity(
                    self.db,
                    candidate.trait_inst(self.db),
                    scope,
                    query.assumptions,
                );
                if unify_trait_inst_with_normalized_assoc_bindings(
                    self.db,
                    &mut table,
                    normalized_candidate,
                    normalized_goal,
                    scope,
                    query.assumptions,
                )
                .is_err()
                {
                    return Ok(Transition::Reject);
                }
                let branch =
                    self.impl_branch(table, query.goal, goal_mode, selected_impl, candidate, None);
                return Ok(self.continue_branch(key, branch, query.assumptions));
            }
            Clause::Assumption(index) => {
                let Some(&assumption) = query.assumptions.list(self.db).get(index) else {
                    return Ok(Transition::Reject);
                };
                if !assumption_answers(
                    self.db,
                    &mut table,
                    assumption,
                    normalized_goal,
                    scope,
                    query.assumptions,
                ) {
                    return Ok(Transition::Reject);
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
                    chosen: None,
                };
                return Ok(self.continue_branch(key, branch, query.assumptions));
            }
            Clause::SolCodec => {
                let Some(implementor) =
                    sol_codec_implementor(self.db, normalized_goal, scope, query.assumptions)
                else {
                    return Ok(Transition::Reject);
                };
                implementor
            }
            Clause::Callable => {
                let Some(implementor) = callable_implementor(self.db, normalized_goal) else {
                    return Ok(Transition::Reject);
                };
                if unify_trait_inst_with_normalized_assoc_bindings(
                    self.db,
                    &mut table,
                    implementor.trait_inst(self.db),
                    normalized_goal,
                    scope,
                    query.assumptions,
                )
                .is_err()
                {
                    return Ok(Transition::Reject);
                }
                implementor
            }
        };

        let branch = Branch {
            table,
            root_goal: query.goal,
            remaining_goals: Vec::new(),
            selected_impl,
            chosen: None,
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
            )
        };
        if branch
            .table
            .unify(normalized_pending, normalized_solution)
            .is_err()
        {
            return Ok(Transition::Reject);
        }
        let resumed_root = branch.root_goal.fold_with(self.db, &mut branch.table);
        let resumed_assumptions = rebase.assumptions().fold_with(self.db, &mut branch.table);
        if self.type_depth_budget.exceeded(
            self.db,
            TraitSolverQuery {
                goal: resumed_root,
                assumptions: resumed_assumptions,
                require_impl: parent.value().require_impl,
                choices: parent.value().choices,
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

fn map_completion(completion: Completion<StopReason<'_>>) -> TraitSolveCompletion {
    match completion {
        Completion::Saturated => TraitSolveCompletion::Saturated,
        Completion::RootAnswerLimit { limit } => TraitSolveCompletion::RootAnswerLimit { limit },
        Completion::StepLimit { limit } => TraitSolveCompletion::StepLimit { limit },
        Completion::TableLimit { limit } => TraitSolveCompletion::TableLimit { limit },
        Completion::PendingWorkLimit { limit } => TraitSolveCompletion::PendingWorkLimit { limit },
        Completion::Adapter(StopReason::UnresolvedChoice) => TraitSolveCompletion::UnresolvedChoice,
        Completion::Adapter(StopReason::MaximumTypeDepth) => TraitSolveCompletion::MaximumTypeDepth,
        Completion::Adapter(StopReason::NeedsGeneration(_)) => {
            unreachable!("generation dependency is handled before ordinary completion")
        }
        Completion::Adapter(StopReason::TargetFound) => {
            unreachable!("ordinary trait solving never installs a target")
        }
    }
}

pub(super) fn solve<'db>(
    db: &'db dyn HirAnalysisDb,
    origin_ingot: crate::Ingot<'db>,
    tier: Tier,
    query: Query<'db>,
) -> GoalSatisfiability<'db> {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = query.extract_identity(&mut root_table);
    let mut context = TraitResolutionContext::new(db, origin_ingot, tier, root_goal, None);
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
    if let Completion::Adapter(StopReason::NeedsGeneration(request)) = report.completion {
        return GoalSatisfiability::NeedsGeneration(request);
    }
    let root = report.root;
    let solutions: IndexSet<_> = report.answers.into_iter().collect();
    let completion = map_completion(report.completion);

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
    tier: Tier,
    query: Query<'db>,
    target: Canonical<TraitInstId<'db>>,
    relation: TargetSolutionMatch,
) -> TargetSolutionStatus<'db> {
    let mut root_table = PersistentUnificationTable::new(db);
    let root_goal = query.extract_identity(&mut root_table);
    let target = TargetAnswer {
        root: query,
        inst: target,
        relation,
    };
    let mut context = TraitResolutionContext::new(db, origin_ingot, tier, root_goal, Some(target));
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
        Completion::Adapter(StopReason::NeedsGeneration(request)) => {
            TargetSolutionStatus::NeedsGeneration(request)
        }
        Completion::Adapter(StopReason::TargetFound) => TargetSolutionStatus::Found,
        Completion::Saturated => TargetSolutionStatus::NotFound,
        Completion::RootAnswerLimit { .. }
        | Completion::StepLimit { .. }
        | Completion::TableLimit { .. }
        | Completion::PendingWorkLimit { .. }
        | Completion::Adapter(StopReason::MaximumTypeDepth)
        | Completion::Adapter(StopReason::UnresolvedChoice) => TargetSolutionStatus::Incomplete,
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
        | TyData::AssocTy { .. }
        | TyData::TyVar(_) => 1,
        TyData::QualifiedTy(trait_inst) => ty_depth_impl(db, trait_inst.self_ty(db)) + 1,
        TyData::ConstraintTerm(goal) => maximum_ty_depth(db, *goal) + 1,
        TyData::TraitFamily(family) => {
            family
                .arguments(db)
                .iter()
                .chain(family.associated(db).values())
                .map(|&ty| ty_depth_impl(db, ty))
                .max()
                .unwrap_or(0)
                + 1
        }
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
