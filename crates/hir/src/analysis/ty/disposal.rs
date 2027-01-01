//! Structural permission to end an owned value. The compiler supplies one
//! ordinary candidate with a goal for each owned component. A cleanup hook
//! neither supplies evidence nor changes these premises.

use common::indexmap::IndexMap;

use super::{
    canonical::Solution,
    corelib::resolve_core_trait,
    normalize::normalize_ty,
    ownership::marker,
    trait_def::{ImplementorId, ImplementorOrigin, TraitInstId},
    trait_resolution::{
        CanonicalGoalQuery, GoalSatisfiability, PendingReason, PredicateListId, TraitGoalSolution,
        TraitSolveCompletion, TraitSolveCx, TraitSolverQuery, constraint,
        goal_query_has_unchanged_solution, is_goal_query_satisfiable,
    },
    ty_def::{Kind, PrimTy, ShapeCon, TyBase, TyData, TyId, TyVarSort, collect_variables},
};
use crate::{analysis::HirAnalysisDb, hir_def::scope_graph::ScopeId};

pub(crate) fn is_disposal_goal<'db>(db: &'db dyn HirAnalysisDb, goal: TraitInstId<'db>) -> bool {
    let def = goal.def(db);
    def.name(db)
        .to_opt()
        .is_some_and(|name| name.data(db) == "Droppable")
        && Some(def) == marker(db, def.scope())
}

/// A concrete use cannot establish the supertrait for an invalid generic impl.
/// Keep the declaration's parameters rigid and use only its own assumptions.
pub(crate) fn impl_disposal_premise<'db>(
    db: &'db dyn HirAnalysisDb,
    selected: ImplementorId<'db>,
) -> Option<TraitSolverQuery<'db>> {
    let ImplementorOrigin::Hir(item) = selected.origin(db) else {
        return None;
    };
    let def = selected.trait_def(db);
    let is_drop = match def.name(db).to_opt()?.data(db).as_str() {
        "Copy" if resolve_core_trait(db, item.scope(), &["marker", "Copy"]) == Some(def) => false,
        "Drop" if resolve_core_trait(db, item.scope(), &["ops", "Drop"]) == Some(def) => true,
        _ => return None,
    };
    let bounds = def.super_traits(db);
    let goal = bounds
        .into_iter()
        .map(|bound| bound.instantiate(db, selected.trait_inst(db).args(db)))
        .find(|&goal| is_disposal_goal(db, goal))?;

    // Copy may be conditional. A destructor must work for every legal
    // instantiation of the owner, including those with no written caller.
    let assumptions = if is_drop && let Some(adt) = goal.self_ty(db).adt_def(db) {
        let declared = constraint::collect_constraints(db, adt.adt_ref(db).generic_owner());
        declared.instantiate(db, goal.self_ty(db).generic_args(db))
    } else {
        selected.constraints(db)
    };
    let assumptions = assumptions.extend_all_bounds(db);
    Some(TraitSolverQuery {
        goal,
        assumptions,
        require_impl: false,
    })
}

pub(crate) fn droppable_implementor<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<(ImplementorId<'db>, Vec<TraitInstId<'db>>)> {
    if !is_disposal_goal(db, goal) {
        return None;
    }
    let ty = goal.self_ty(db);
    let fields = components(db, ty)?;
    let premises = fields
        .into_iter()
        .map(|field| {
            let field = normalize_ty(db, field, scope, assumptions);
            TraitInstId::new_simple(db, goal.def(db), vec![field])
        })
        .collect();
    let implementor = ImplementorId::new(
        db,
        goal,
        Vec::new(),
        IndexMap::new(),
        ImplementorOrigin::Structural,
    );
    Some((implementor, premises))
}

/// These heads never own a component. In particular a view or a raw
/// pointer does not own its referent.
fn is_structural_leaf<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Prim(PrimTy::Array | PrimTy::Tuple(_))) => ty == TyId::unit(db),
        TyData::TyBase(
            TyBase::Prim(_) | TyBase::Func(_) | TyBase::Contract(_) | TyBase::TypeVal(_),
        )
        | TyData::Never => true,
        // Unsuffixed integers range only over scalar integer types.
        TyData::TyVar(_) => ty.is_integral_var(db),
        _ => false,
    }
}

/// A decomposition is for an intact value. The access checker first removes
/// inactive variants and transferred fields when examining a partial value.
fn components<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<Vec<TyId<'db>>> {
    if ty.has_invalid(db) || !matches!(ty.kind(db), Kind::Star) {
        return None;
    }
    if is_structural_leaf(db, ty) {
        return Some(Vec::new());
    }
    let (head, args) = ty.decompose_ty_app(db);
    match head.data(db) {
        TyData::TyBase(TyBase::Prim(PrimTy::Array)) => {
            if ty.array_len(db) == Some(0) {
                Some(Vec::new())
            } else {
                Some(vec![*args.first()?])
            }
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_))) => Some(args.to_vec()),
        TyData::TyBase(TyBase::Shape(ShapeCon::Value)) => Some(
            args.iter()
                .copied()
                .filter(|arg| matches!(arg.kind(db), Kind::Star))
                .collect(),
        ),
        TyData::TyBase(TyBase::Closure(closure)) if !closure.call_kind(db).captures_open() => {
            Some(closure.captures(db).to_vec())
        }
        TyData::TyBase(TyBase::Adt(adt)) => {
            if adt.adt_ref(db).is_linear(db) || args.len() != adt.params(db).len() {
                return None;
            }
            Some(
                adt.fields(db)
                    .iter()
                    .flat_map(|variant| variant.iter_types(db))
                    .map(|field| field.instantiate(db, args))
                    .collect(),
            )
        }
        // No assumption about an abstract constructor follows from its
        // arguments. Assumptions and projection reduction are solver clauses.
        _ => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum Disposal {
    Proven,
    Denied,
    Unresolved,
    Pending(PendingReason),
    Incomplete(TraitSolveCompletion),
    MissingMarker,
}

impl Disposal {
    pub(crate) fn may_be_linear(self) -> bool {
        !matches!(self, Self::Proven)
    }

    /// The absence of a proof after an interrupted search is not a
    /// counterexample to the predicate.
    pub(crate) fn interruption(self) -> Option<String> {
        use TraitSolveCompletion as Stop;
        Some(match self {
            Self::Pending(reason) => reason.message().into(),
            Self::MissingMarker => "the builtin disposal marker is unavailable".into(),
            Self::Incomplete(Stop::RootAnswerLimit { limit }) => {
                format!("the trait solver reached its limit of {limit} root answers")
            }
            Self::Incomplete(Stop::StepLimit { limit }) => {
                format!("the trait solver reached its limit of {limit} steps")
            }
            Self::Incomplete(Stop::TableLimit { limit }) => {
                format!("the trait solver reached its limit of {limit} tables")
            }
            Self::Incomplete(Stop::PendingWorkLimit { limit }) => {
                format!("the trait solver reached its limit of {limit} pending items")
            }
            Self::Incomplete(Stop::MaximumTypeDepth) => {
                "the trait solver reached its type depth limit".into()
            }
            Self::Incomplete(Stop::Cycle) => "the recursive obligation has not converged".into(),
            Self::Incomplete(Stop::UndecidedProjection) => {
                "an associated type remains undecided".into()
            }
            Self::Incomplete(Stop::Saturated) | Self::Unresolved | Self::Denied | Self::Proven => {
                return None;
            }
        })
    }
}

/// Use the same proof as a written bound. An incomplete or invalid goal cannot
/// authorize the access checker to erase a live place.
pub(crate) fn ty_discard_status<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> Disposal {
    let Some(marker) = marker(db, scope) else {
        return Disposal::MissingMarker;
    };
    let ty = normalize_ty(db, ty, scope, assumptions);
    let open = ty.has_var(db);
    if ty.has_invalid(db)
        || (open
            && collect_variables(db, &ty)
                .iter()
                .any(|v| v.sort != TyVarSort::Integral))
    {
        return Disposal::Unresolved;
    }
    // A leaf has a proof with no premises. Expanding the enclosing bounds
    // here can ask for the very const expression whose temporaries are
    // being checked, as in a recursive bound containing `N + 1`.
    let assumptions = if is_structural_leaf(db, ty) {
        PredicateListId::empty_list(db)
    } else {
        assumptions
    };
    let goal = TraitInstId::new_simple(db, marker, vec![ty]);
    let cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    let query = CanonicalGoalQuery::new(db, goal, assumptions);
    // A solution that first picks a particular integer type cannot establish
    // the obligation for the still-unsuffixed expression.
    let proves = |answer: &Solution<'db, TraitGoalSolution<'db>>| {
        !open || answer.proves_unchanged(query.canonical().value().goal)
    };
    match is_goal_query_satisfiable(db, cx, &query) {
        GoalSatisfiability::Satisfied(answer) if proves(&answer) => Disposal::Proven,
        GoalSatisfiability::Satisfied(_) => Disposal::Unresolved,
        GoalSatisfiability::PendingDependency(reason) => Disposal::Pending(reason),
        GoalSatisfiability::NeedsConfirmation {
            solutions,
            completion,
        } => {
            // Permission requires a proof for every possible width. It does
            // not require choosing a unique implementation for that proof.
            if open
                && completion.hit_root_answer_limit()
                && goal_query_has_unchanged_solution(db, cx, &query)
            {
                Disposal::Proven
            } else if !completion.covers_projected_answers(db, cx, &query, &solutions) {
                Disposal::Incomplete(completion)
            } else if solutions.iter().any(proves) {
                Disposal::Proven
            } else {
                Disposal::Unresolved
            }
        }
        GoalSatisfiability::ContainsInvalid => Disposal::Unresolved,
        GoalSatisfiability::UnSat(_) => {
            let (head, _) = ty.decompose_ty_app(db);
            if open
                || matches!(head.data(db), TyData::TyParam(_) | TyData::AssocTy(_))
                || (ty.is_array(db) && ty.array_len(db).is_none())
            {
                Disposal::Unresolved
            } else {
                Disposal::Denied
            }
        }
    }
}
