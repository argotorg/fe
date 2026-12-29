use crate::core::hir_def::{IdentId, Trait, scope_graph::ScopeId};
use common::indexmap::{IndexMap, IndexSet};
use rustc_hash::FxHashSet;
use thin_vec::ThinVec;

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        is_scope_visible_from,
        traits_in_scope::{
            trait_visibility_is_pending, traits_available_for_selection, visible_candidates,
        },
    },
    ty::{
        binder::Binder,
        canonical::{Canonical, Canonicalized, Solution},
        closure::{CallableTrait, callable_insts},
        fold::TyFoldable as _,
        method_table::{MethodProbe, ProbedMethod, collect_methods, probe_method_with_pending},
        normalize::normalize_from_assumptions,
        trait_def::{
            ImplementorId, ImplementorOrigin, TraitInstId, method_impls_for_ty,
            resolve_trait_impl_instance,
        },
        trait_lower::pending_trait_can_compete_with_observations,
        trait_resolution::{
            CanonicalGoalQuery, GoalSatisfiability, PendingReason, PredicateListId, Selection,
            TraitSolveCx, assoc_type_implied_supertrait_bounds_with_observations,
            constraint::{candidate_bounds_observations, collect_candidate_constraints},
            goal_query_has_solution_with_observations, header_ty_may_unify,
            is_goal_query_satisfiable_with_evidence,
        },
        ty_def::{TyData, TyId},
        ty_lower::{CompleteSubst, collect_generic_params},
        unify::UnificationTable,
    },
};
use crate::core::semantic::trait_self_predicate;
use crate::hir_def::{CallableDef, Func, GenericParamOwner, ImplTrait, ItemKind};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum MethodCandidate<'db> {
    InherentMethod(ProbedMethod<'db>),
    TraitMethod(TraitMethodCand<'db>),
    NeedsConfirmation(TraitMethodCand<'db>),
}

impl<'db> MethodCandidate<'db> {
    pub fn name(&self, db: &'db dyn HirAnalysisDb) -> IdentId<'db> {
        match self {
            MethodCandidate::InherentMethod(cand) => {
                cand.def.name(db).expect("inherent methods have names")
            }
            MethodCandidate::TraitMethod(cand) | MethodCandidate::NeedsConfirmation(cand) => cand
                .method
                .name(db)
                .to_opt()
                .expect("trait methods have names"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct TraitMethodCand<'db> {
    pub inst: Solution<'db, TraitInstId<'db>>,
    pub method: Func<'db>,
}

impl<'db> TraitMethodCand<'db> {
    fn new(inst: Solution<'db, TraitInstId<'db>>, method: Func<'db>) -> Self {
        Self { inst, method }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum AssembledTraitMethodCand<'db> {
    Impl {
        implementor: ImplementorId<'db>,
        method: Func<'db>,
    },
    Assumption {
        inst: TraitInstId<'db>,
        method: Func<'db>,
    },
    /// A fixed trait (operator or callable) whose re-export is unsettled.
    /// Its arguments can rule it out, but it cannot prove an obligation.
    Pending {
        inst: TraitInstId<'db>,
        method: Func<'db>,
    },
}

impl<'db> AssembledTraitMethodCand<'db> {
    fn trait_def(self, db: &'db dyn HirAnalysisDb) -> Trait<'db> {
        match self {
            AssembledTraitMethodCand::Impl { implementor, .. } => implementor.trait_def(db),
            AssembledTraitMethodCand::Assumption { inst, .. }
            | AssembledTraitMethodCand::Pending { inst, .. } => inst.def(db),
        }
    }

    fn diagnostic_inst(self, db: &'db dyn HirAnalysisDb) -> TraitInstId<'db> {
        match self {
            AssembledTraitMethodCand::Impl { implementor, .. } => implementor.trait_(db),
            AssembledTraitMethodCand::Assumption { inst, .. }
            | AssembledTraitMethodCand::Pending { inst, .. } => inst,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AmbiguousTraitMethodCand<'db> {
    pub cand: TraitMethodCand<'db>,
    pub needs_confirmation: bool,
    pub pending: Option<PendingReason>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AmbiguousTraitMethods<'db> {
    pub candidates: ThinVec<AmbiguousTraitMethodCand<'db>>,
    pub diagnostic_traits: ThinVec<TraitInstId<'db>>,
}

#[derive(Clone, Copy)]
enum TraitCandidateCheck<'db> {
    Confirmed(TraitMethodCand<'db>),
    NeedsConfirmation(TraitMethodCand<'db>),
    Pending(TraitMethodCand<'db>, PendingReason),
    Unsatisfied(TraitMethodCand<'db>),
    Rejected,
}

type MethodSelection<'db> = Result<MethodCandidate<'db>, MethodSelectionError<'db>>;

pub(crate) fn select_method_candidate<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    trait_: Option<Trait<'db>>,
) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
    select_method_candidate_with_observations(db, receiver, method_name, scope, assumptions, trait_)
        .0
}

pub(crate) fn select_method_candidate_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    trait_: Option<Trait<'db>>,
) -> (
    Result<MethodCandidate<'db>, MethodSelectionError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let filter = trait_.map_or(TraitFilter::Any, TraitFilter::Trait);
    select_filtered_method_with_observations(
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        filter,
        |_, _| true,
    )
}

/// Selects the method a call `f(..)` of the value `receiver` runs: `call`
/// of a core callable trait whose receiver is `self`, else `call_mut`
/// of one whose receiver is `mut self`. Other methods named `call` do not
/// make a type callable.
pub(crate) fn select_callable_value_method_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> (
    Result<MethodCandidate<'db>, MethodSelectionError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let mut select = |callable: CallableTrait| {
        let name = IdentId::new(db, callable.method().to_string());
        let (res, step_obs) = select_filtered_method_with_observations(
            db,
            receiver,
            name,
            scope,
            assumptions,
            TraitFilter::Callable(callable),
            |_, _| true,
        );
        obs = obs.union(db, step_obs);
        res
    };
    let selected = match select(CallableTrait {
        mut_receiver: false,
    }) {
        Err(MethodSelectionError::NotFound) => select(CallableTrait { mut_receiver: true }),
        selected => selected,
    };
    (selected, obs)
}

pub(crate) fn select_filtered_method_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    filter: TraitFilter<'db>,
    accepts_override: impl FnMut(Func<'db>, &MethodSelection<'db>) -> bool,
) -> (
    Result<MethodCandidate<'db>, MethodSelectionError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let receiver_ty = receiver.original();
    if receiver_ty.is_ty_var(db) {
        return (
            Err(MethodSelectionError::ReceiverTypeMustBeKnown),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }

    let candidates =
        assemble_method_candidates(db, receiver, method_name, scope, assumptions, filter);

    let selector = MethodSelector {
        db,
        receiver,
        scope,
        candidates,
        assumptions,
        filter,
    };

    let res = selector.select(accepts_override);
    (res, selector.candidates.observations.get())
}

/// The methods a selection considers.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum TraitFilter<'db> {
    /// Inherent methods, then the methods of every trait.
    Any,
    /// The methods of one trait.
    Trait(Trait<'db>),
    /// A core callable trait is visible even outside its lexical scope.
    Callable(CallableTrait),
}

pub(crate) fn select_trait_method_candidates_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    trait_: Trait<'db>,
) -> (
    Result<AmbiguousTraitMethods<'db>, MethodSelectionError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let receiver_ty = receiver.original();
    if receiver_ty.is_ty_var(db) {
        return (
            Err(MethodSelectionError::ReceiverTypeMustBeKnown),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }

    let filter = TraitFilter::Trait(trait_);
    let candidates =
        assemble_method_candidates(db, receiver, method_name, scope, assumptions, filter);

    let selector = MethodSelector {
        db,
        receiver,
        scope,
        candidates,
        assumptions,
        filter,
    };

    // Every candidate implements `trait_`, which the caller picked directly
    // (e.g. `Div` for `/`), so trait visibility in `scope` must not filter
    // them. Multiple candidates are impls for different generic arguments,
    // like `Div<u256>` and `Div<Wei>`, and the caller disambiguates them.
    if !selector.candidates.pending_trait_paths.is_empty() {
        return (
            Err(MethodSelectionError::PendingDependency(
                PendingReason::PendingTraitPath,
            )),
            selector.candidates.observations.get(),
        );
    }
    let traits = &selector.candidates.traits;
    if traits.is_empty() {
        return (
            Err(MethodSelectionError::NotFound),
            selector.candidates.observations.get(),
        );
    }
    let res = Ok(selector.trait_method_candidates(traits.iter().copied()));
    (res, selector.candidates.observations.get())
}

fn assemble_method_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    filter: TraitFilter<'db>,
) -> AssembledCandidates<'db> {
    CandidateAssembler {
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        filter,
        candidates: AssembledCandidates::default(),
    }
    .assemble()
}

struct CandidateAssembler<'db, 'a> {
    db: &'db dyn HirAnalysisDb,
    /// The type that method is being called on.
    receiver: &'a Canonicalized<'db, TyId<'db>>,
    /// The name of the method being called.
    method_name: IdentId<'db>,
    /// The scope that candidates are being assembled in.
    scope: ScopeId<'db>,
    /// The assumptions for the type bound in the current scope.
    assumptions: PredicateListId<'db>,
    filter: TraitFilter<'db>,
    candidates: AssembledCandidates<'db>,
}

fn receiver_base<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
    ty.as_capability(db)
        .map_or(ty, |(_, inner)| inner)
        .base_ty(db)
}

fn inherent_method_visible<'db>(
    db: &'db dyn HirAnalysisDb,
    def: CallableDef<'db>,
    scope: ScopeId<'db>,
) -> bool {
    is_scope_visible_from(db, def.scope(), scope)
}

/// Match the receiver the same way as the settled lookup. Methods and
/// inherent constants infer missing arguments, but a trait member can be
/// selected on a constructor itself.
pub(super) enum PendingReceiver<'db> {
    Term(Canonical<TyId<'db>>),
    AsWritten(Canonical<TyId<'db>>),
}

/// Probe the receiver and decidable bounds of an unresolved impl.
pub(super) fn pending_impl_match<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: PendingReceiver<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
    header_obs: crate::analysis::semantic::access::trust::EvalObservations<'db>,
    owner: GenericParamOwner<'db>,
) -> (
    Option<CompleteSubst<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = header_obs.union(db, candidate_bounds_observations(db, owner));
    let mut table = UnificationTable::new(db);
    let (receiver, ty) = match receiver {
        PendingReceiver::Term(receiver) => {
            let receiver = receiver.extract_identity(&mut table);
            (
                table.instantiate_to_term(receiver),
                table.instantiate_to_term(ty),
            )
        }
        PendingReceiver::AsWritten(receiver) => (receiver.extract_identity(&mut table), ty),
    };
    if !header_ty_may_unify(db, ty, receiver) {
        return (None, obs);
    }
    let formal_params = collect_generic_params(db, owner).params(db);
    let fresh_params = table.instantiate_with_fresh_vars(formal_params.to_vec());
    let ty = Binder::bind(owner, ty).instantiate(db, &fresh_params);
    let constraints = collect_candidate_constraints(db, owner).instantiate(db, &fresh_params);
    let match_res = table.probe_partial_match(ty, receiver);
    obs = obs.union(db, table.take_observations());
    if !matches!(
        match_res,
        Ok(()) | Err(crate::analysis::ty::unify::UnificationError::PendingDependency)
    ) {
        return (None, obs);
    }
    let cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    if !constraints.list(db).iter().all(|constraint| {
        let goal = constraint.fold_with(db, &mut table);
        let query = CanonicalGoalQuery::new(db, goal, assumptions);
        let (sat, query_obs) = is_goal_query_satisfiable_with_evidence(db, cx, &query);
        obs = obs.union(db, query_obs);
        !matches!(sat, GoalSatisfiability::UnSat(_))
    }) {
        obs = obs.union(db, table.take_observations());
        return (None, obs);
    }
    obs = obs.union(db, table.take_observations());

    // Only receiver bindings usable outside this probe can close a trait
    // argument. Leave unsolved slots at their declaration parameters.
    let resolved_params = formal_params
        .iter()
        .zip(fresh_params)
        .map(|(&formal, param)| {
            let resolved = param.fold_with(db, &mut table);
            if resolved.has_var(db) {
                formal
            } else {
                resolved
            }
        })
        .collect();
    (
        CompleteSubst::for_owner(db, owner, resolved_params).ok(),
        obs,
    )
}

impl<'db, 'a> CandidateAssembler<'db, 'a> {
    fn assemble(mut self) -> AssembledCandidates<'db> {
        if self.filter == TraitFilter::Any {
            self.assemble_inherent_method_candidates();
        }
        self.assemble_trait_method_candidates();
        self.candidates
    }

    fn assemble_inherent_method_candidates(&mut self) {
        let view = self
            .receiver
            .original()
            .ingot_view(self.db)
            .unwrap_or_else(|| self.scope.ingot_view(self.db));
        let (methods, pending_candidates, obs) = probe_method_with_pending(
            self.db,
            view,
            MethodProbe {
                receiver: self.receiver.original(),
                assumptions: self.assumptions,
            },
            self.scope,
            self.method_name,
        );
        self.candidates.record_observations(self.db, obs);
        for method in methods {
            self.candidates.insert_inherent_method(method);
        }

        // An invisible competitor can only change the visibility diagnostic
        // when no visible inherent method already matches.
        let visible = |def| inherent_method_visible(self.db, def, self.scope);
        let matters = |def| {
            visible(def)
                || !self
                    .candidates
                    .inherent_methods
                    .iter()
                    .any(|m| visible(m.def))
        };
        self.candidates.pending_inherent = pending_candidates.iter().copied().any(matters)
            || (view.stage(self.db) == common::ingot::Stage::InterfaceInput
                && collect_methods(self.db, view)
                    .pending_impls
                    .iter()
                    .any(|(item, impl_obs)| {
                        item.funcs(self.db).any(|f| {
                            f.name(self.db).to_opt() == Some(self.method_name)
                                && matters(CallableDef::Func(f))
                        }) && {
                            let (ty, ty_obs) = item.ty_with_observations(self.db);
                            let (matched, obs) = pending_impl_match(
                                self.db,
                                PendingReceiver::Term(self.receiver.canonical()),
                                self.scope,
                                self.assumptions,
                                ty,
                                impl_obs.union(self.db, ty_obs),
                                (*item).into(),
                            );
                            self.candidates.record_observations(self.db, obs);
                            matched.is_some()
                        }
                    }));
    }

    fn assemble_trait_method_candidates(&mut self) {
        let scope_view = self.scope.ingot_view(self.db);
        // Callable values implement their callable traits without HIR impls.
        // The shapes are built from the canonical receiver, whose variables
        // are the ones a candidate's check seeds its table with.
        for inst in callable_insts(self.db, self.receiver.canonical().value()) {
            self.insert_assumption_trait_method_cand(inst);
        }

        self.receiver.with_materialized(self.db, |cx| {
            let receiver = cx.query();
            let mut solve_assumptions = self.assumptions;
            let mut item = Some(self.scope.item());
            while let Some(current) = item {
                if let ItemKind::Trait(trait_) = current {
                    let pred = trait_self_predicate(self.db, trait_);
                    solve_assumptions =
                        solve_assumptions.merge(self.db, PredicateListId::new(self.db, vec![pred]));
                    break;
                }
                item = current.scope().parent_item(self.db);
            }
            let (norm_assumptions, ext_obs) =
                solve_assumptions.extend_all_bounds_with_observations(self.db);
            self.candidates.record_observations(self.db, ext_obs);

            for &pred in self.assumptions.list(self.db) {
                let snapshot = cx.snapshot();
                // `*`-kind receivers need a fully applied self type before
                // bound unification, otherwise abstract constructors can never
                // match the concrete receiver term.
                let norm_pred = if pred.self_ty(self.db).has_projection(self.db) {
                    let norm_args: Vec<_> = pred
                        .args(self.db)
                        .iter()
                        .map(|&arg| {
                            let (norm, obs) =
                                crate::analysis::ty::normalize::normalize_ty_with_observations(
                                    self.db,
                                    arg,
                                    self.scope,
                                    self.assumptions,
                                );
                            self.candidates.record_observations(self.db, obs);
                            norm
                        })
                        .collect();
                    TraitInstId::new(
                        self.db,
                        pred.def(self.db),
                        norm_args,
                        pred.assoc_type_bindings(self.db).clone(),
                        pred.mode(self.db),
                    )
                } else {
                    pred
                };
                let pred_self = norm_pred.self_ty(self.db);
                let self_ty = if receiver.is_star_kind(self.db) {
                    cx.materialize_to_term(pred_self)
                } else {
                    cx.materialize(pred_self)
                };

                if cx.unify::<TyId<'db>>(receiver, self_ty).is_ok() {
                    let norm_pred = normalize_from_assumptions(
                        self.db,
                        norm_pred,
                        self.scope,
                        norm_assumptions,
                    );
                    self.insert_assumption_trait_method_cand(norm_pred);
                    for super_trait in norm_pred.def(self.db).super_traits(self.db) {
                        let super_trait = super_trait.instantiate(self.db, norm_pred.args(self.db));
                        let super_trait = normalize_from_assumptions(
                            self.db,
                            super_trait,
                            self.scope,
                            norm_assumptions,
                        );
                        self.insert_assumption_trait_method_cand(super_trait);
                    }
                }

                cx.rollback_to(snapshot);
            }

            let receiver_orig = self.receiver.original();
            let mut receiver_unwrapped = receiver_orig;
            while let Some((_, inner)) = receiver_unwrapped.as_capability(self.db) {
                receiver_unwrapped = inner;
            }
            if let TyData::AssocTy(assoc_ty) = receiver_unwrapped.base_ty(self.db).data(self.db) {
                let solve_cx =
                    TraitSolveCx::new(self.db, self.scope).with_assumptions(solve_assumptions);
                let use_assoc_bounds = matches!(
                    resolve_trait_impl_instance(self.db, solve_cx, assoc_ty.trait_.as_predicate(self.db)),
                    Selection::Unique(resolved)
                        if matches!(resolved.selected().origin(self.db), ImplementorOrigin::Assumption)
                );
                if use_assoc_bounds {
                    let owner_trait = assoc_ty.trait_.def(self.db);
                    let normalized = normalize_from_assumptions(
                        self.db,
                        receiver_unwrapped,
                        self.scope,
                        norm_assumptions,
                    );
                    let match_receiver = if normalized == receiver_orig {
                        receiver
                    } else if receiver_unwrapped.is_star_kind(self.db) {
                        cx.materialize_to_term(normalized)
                    } else {
                        cx.materialize(normalized)
                    };
                    let (implied_bounds, imp_obs) =
                        assoc_type_implied_supertrait_bounds_with_observations(
                            self.db,
                            owner_trait,
                            assoc_ty.name,
                        );
                    self.candidates.record_observations(self.db, imp_obs);
                    for &bound in implied_bounds.list(self.db) {
                        let snapshot = cx.snapshot();
                        let bound_inst = Binder::bind(owner_trait.into(), bound)
                            .instantiate(self.db, assoc_ty.trait_.args(self.db));
                        let bound_inst = normalize_from_assumptions(
                            self.db,
                            bound_inst,
                            self.scope,
                            norm_assumptions,
                        );
                        let self_ty = if receiver_unwrapped.is_star_kind(self.db) {
                            cx.materialize_to_term(bound_inst.self_ty(self.db))
                        } else {
                            cx.materialize(bound_inst.self_ty(self.db))
                        };

                        if cx.unify::<TyId<'db>>(match_receiver, self_ty).is_ok() {
                            let materialized = cx.materialize(bound_inst);
                            if let Some(bound_inst) = cx.try_extract::<TraitInstId<'db>>(materialized) {
                                self.insert_assumption_trait_method_cand(bound_inst);
                            }
                        }

                        cx.rollback_to(snapshot);
                    }
                }
            }
        });

        // Abstract receivers rely on bounds. For a neutral computation, fall
        // back to proven impls only when no bound supplies this method.
        match receiver_base(self.db, self.receiver.original()).data(self.db) {
            TyData::TyParam(_) | TyData::AssocTy(_) | TyData::QualifiedTy(_) => return,
            TyData::TypeEval(_) if !self.candidates.traits.is_empty() => return,
            _ => {}
        }
        let search_views = [
            Some(scope_view),
            self.receiver
                .original()
                .ingot_view(self.db)
                .filter(|&view| view != scope_view),
        ];
        for view in search_views.into_iter().flatten() {
            // A pending trait path has no lowered implementor yet. Its
            // authored methods can still compete for this receiver.
            if view.stage(self.db) == common::ingot::Stage::InterfaceInput {
                let env = crate::analysis::ty::trait_def::ingot_trait_env(self.db, view);
                for &item in &env.pending_trait_impls {
                    let (ty, ty_obs) = item.ty_with_observations(self.db);
                    let (matched, obs) = pending_impl_match(
                        self.db,
                        PendingReceiver::Term(self.receiver.canonical()),
                        self.scope,
                        self.assumptions,
                        ty,
                        ty_obs,
                        item.into(),
                    );
                    self.candidates.record_observations(self.db, obs);
                    if let Some(matched) = matched {
                        // An absent override can inherit a default from the
                        // unresolved trait. Explicit signatures can be probed.
                        let method = item
                            .methods(self.db)
                            .find(|f| f.name(self.db).to_opt() == Some(self.method_name));
                        let expected = match self.filter {
                            TraitFilter::Any => None,
                            TraitFilter::Trait(def) => Some(def),
                            TraitFilter::Callable(callable) => callable.trait_(self.db, self.scope),
                        };
                        if let Some(def) = expected {
                            let (args, args_obs) =
                                crate::analysis::ty::trait_lower::pending_trait_args_with_observations(
                                    self.db,
                                    item,
                                    def,
                                    Some(&matched),
                                );
                            self.candidates.record_observations(self.db, args_obs);
                            let Some(args) = args else {
                                continue;
                            };
                            if args.len() == def.params(self.db).len()
                                && let Some(method) = def.method(self.db, self.method_name)
                            {
                                let inst = TraitInstId::new(
                                    self.db,
                                    def,
                                    args,
                                    IndexMap::new(),
                                    crate::hir_def::ModeMarker::None,
                                );
                                self.candidates
                                    .traits
                                    .insert(AssembledTraitMethodCand::Pending { inst, method });
                                continue;
                            }
                        }
                        self.candidates
                            .pending_trait_paths
                            .push((item, method, matched));
                    }
                }
            }
            let trait_def = match self.filter {
                TraitFilter::Trait(def) => Some(def),
                _ => None,
            };
            let implementors =
                method_impls_for_ty(self.db, view, trait_def, self.receiver.canonical());
            for &imp in implementors {
                self.insert_impl_trait_method_cand(imp);
            }
        }
    }

    fn allow_trait(&self, trait_def: Trait<'db>) -> bool {
        match self.filter {
            TraitFilter::Any => true,
            TraitFilter::Trait(trait_) => trait_ == trait_def,
            TraitFilter::Callable(callable) => {
                CallableTrait::of(self.db, trait_def) == Some(callable)
            }
        }
    }

    fn insert_impl_trait_method_cand(&mut self, implementor: ImplementorId<'db>) {
        let trait_def = implementor.trait_def(self.db);
        if !self.allow_trait(trait_def) {
            return;
        }
        if let Some(&trait_method) = trait_def.method_defs(self.db).get(&self.method_name) {
            self.candidates
                .traits
                .insert(AssembledTraitMethodCand::Impl {
                    implementor,
                    method: trait_method,
                });
        }
    }

    fn insert_assumption_trait_method_cand(&mut self, inst: TraitInstId<'db>) {
        let trait_def = inst.def(self.db);
        if !self.allow_trait(trait_def) {
            return;
        }
        let Some(&trait_method) = trait_def.method_defs(self.db).get(&self.method_name) else {
            return;
        };
        // Bounds on one trait instance that differ only in associated type
        // bindings, such as `A<T = u256>` and the `A` a bound on a subtrait
        // implies, are one candidate with every binding.
        let same = self.candidates.traits.iter().copied().find(|cand| {
            matches!(cand, AssembledTraitMethodCand::Assumption { inst: known, .. }
                if known.def(self.db) == trait_def && known.args(self.db) == inst.args(self.db))
        });
        let inst = match same {
            Some(
                known @ AssembledTraitMethodCand::Assumption {
                    inst: known_inst, ..
                },
            ) => {
                self.candidates.traits.remove(&known);
                let mut bindings = known_inst.assoc_type_bindings(self.db).clone();
                for (&name, &ty) in inst.assoc_type_bindings(self.db) {
                    bindings.entry(name).or_insert(ty);
                }
                TraitInstId::new(
                    self.db,
                    trait_def,
                    inst.args(self.db).to_vec(),
                    bindings,
                    inst.mode(self.db),
                )
            }
            _ => inst,
        };
        self.candidates
            .traits
            .insert(AssembledTraitMethodCand::Assumption {
                inst,
                method: trait_method,
            });
    }
}

struct MethodSelector<'db, 'a> {
    db: &'db dyn HirAnalysisDb,
    receiver: &'a Canonicalized<'db, TyId<'db>>,
    scope: ScopeId<'db>,
    candidates: AssembledCandidates<'db>,
    assumptions: PredicateListId<'db>,
    filter: TraitFilter<'db>,
}

impl<'db, 'a> MethodSelector<'db, 'a> {
    fn select(
        &self,
        mut accepts_override: impl FnMut(Func<'db>, &MethodSelection<'db>) -> bool,
    ) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
        if self.candidates.pending_inherent {
            return Err(MethodSelectionError::PendingDependency(
                PendingReason::Input,
            ));
        }
        if let Some(res) = self.select_inherent_method() {
            return res;
        }

        // Even if every existing candidate is visible, a new trait can
        // supply a competing implementation on an existing receiver.
        // A fixed trait, such as an operator's, is independent of imports.
        let available = std::cell::LazyCell::new(|| self.available_traits());
        if self.filter == TraitFilter::Any
            && trait_visibility_is_pending(self.db, self.scope, || &available)
        {
            return Err(MethodSelectionError::PendingDependency(
                PendingReason::PendingTraitPath,
            ));
        }
        let known = self.select_trait_methods(|def| {
            matches!(self.filter, TraitFilter::Callable(_)) || available.contains(&def)
        });
        if self.candidates.pending_trait_paths.is_empty() {
            return known;
        }

        // In a closed scope, a pending path can compete with a visible
        // provider only by naming a trait that is also visible.
        let proven = match &known {
            Ok(MethodCandidate::TraitMethod(cand)) => Some(cand.inst.value),
            _ => None,
        };
        let visible_name = if self.filter == TraitFilter::Any
            && let Ok(MethodCandidate::TraitMethod(cand) | MethodCandidate::NeedsConfirmation(cand)) =
                &known
            && available.contains(&cand.inst.value.def(self.db))
        {
            cand.method.name(self.db).to_opt()
        } else {
            None
        };
        if self
            .candidates
            .pending_trait_paths
            .iter()
            .any(|(item, method, matched)| {
                if let Some(name) = visible_name
                    && !available.iter().any(|&def| {
                        if def.method(self.db, name).is_none() {
                            return false;
                        }
                        let (competes, obs) = pending_trait_can_compete_with_observations(
                            self.db,
                            *item,
                            def,
                            self.receiver.original(),
                            proven,
                            matched,
                        );
                        self.candidates.record_observations(self.db, obs);
                        competes
                    })
                {
                    return false;
                }
                (*method).is_none_or(|method| accepts_override(method, &known))
            })
        {
            return Err(MethodSelectionError::PendingDependency(
                PendingReason::PendingTraitPath,
            ));
        }
        known
    }

    fn select_inherent_method(
        &self,
    ) -> Option<Result<MethodCandidate<'db>, MethodSelectionError<'db>>> {
        let inherent_methods = &self.candidates.inherent_methods;
        let visible_inherent_methods: Vec<_> = inherent_methods
            .iter()
            .copied()
            .filter(|cand| inherent_method_visible(self.db, cand.def, self.scope))
            .collect();

        match visible_inherent_methods.len() {
            0 => {
                if inherent_methods.is_empty() {
                    None
                } else {
                    Some(Err(MethodSelectionError::InvisibleInherentMethod(
                        inherent_methods.iter().next().unwrap().def,
                    )))
                }
            }
            1 => Some(Ok(MethodCandidate::InherentMethod(
                visible_inherent_methods[0],
            ))),

            _ => Some(Err(MethodSelectionError::AmbiguousInherentMethod(
                inherent_methods.iter().map(|cand| cand.def).collect(),
            ))),
        }
    }

    /// Selects the most appropriate trait method candidate.
    ///
    /// This function checks the available trait method candidates and attempts
    /// to find the best match. If there is only one candidate, it is returned.
    /// If there are multiple candidates, it checks for visibility and
    /// ambiguity.
    ///
    /// **NOTE**: If there is no ambiguity, the trait does not need to be
    /// visible.
    ///
    /// # Returns
    ///
    /// * `Ok(Candidate)` - The selected method candidate.
    /// * `Err(MethodSelectionError)` - An error indicating the reason for
    ///   failure.
    fn select_trait_methods(&self, in_scope: impl Fn(Trait<'db>) -> bool) -> MethodSelection<'db> {
        // For a fully-known receiver, drop trait candidates whose impl is
        // provably inapplicable: either the self type cannot unify
        // (`Rejected`) or the impl's `where`-clause is unsatisfiable
        // (`Unsatisfied`). Otherwise a blanket `impl<T: Marker> Trait for T`
        // that cannot apply to this receiver would still count as a competing
        // candidate below and could, for instance, turn an otherwise
        // unambiguous `concrete.method()` call into a spurious "import the
        // trait" error (the single-candidate path resolves without requiring
        // the trait to be in scope, but a second, inapplicable candidate
        // defeats it).
        //
        // With an inference-variable receiver we cannot prove inapplicability
        // yet, so everything is kept (matching the prior behavior). If pruning
        // would remove every candidate, the originals are kept so the
        // unsatisfied-bound diagnostics below still fire instead of reporting
        // "not found".
        //
        // Each candidate is checked exactly once here and the result is carried
        // through pruning and selection, so the trait solver isn't re-run for
        // the same candidate.
        let checked: Vec<(AssembledTraitMethodCand<'db>, TraitCandidateCheck<'db>)> = self
            .candidates
            .traits
            .iter()
            .copied()
            .map(|cand| (cand, self.check_trait_cand(cand)))
            .collect();
        let checked = self.prune_inapplicable_trait_checks(checked);
        let visible = |(cand, _): &(AssembledTraitMethodCand<'db>, TraitCandidateCheck<'db>)| {
            in_scope(cand.trait_def(self.db))
        };
        // Visibility precedes signature matching. Even an incompatible
        // override can remove the sole provider's exemption from imports.
        if !self.candidates.pending_trait_paths.is_empty()
            && let [only] = checked.as_slice()
            && !visible(only)
        {
            return Err(MethodSelectionError::PendingDependency(
                PendingReason::PendingTraitPath,
            ));
        }
        let visible = match visible_candidates(checked, || visible) {
            Ok(visible) => visible,
            // Suggests trait imports.
            Err(invisible) => {
                // A sole remaining provider needs no import.
                if let Some(reason) = invisible
                    .iter()
                    .filter_map(|(_, check)| match check {
                        TraitCandidateCheck::Pending(_, reason) => Some(*reason),
                        _ => None,
                    })
                    .max()
                {
                    return Err(MethodSelectionError::PendingDependency(reason));
                }
                return Err(MethodSelectionError::InvisibleTraitMethod(
                    invisible
                        .iter()
                        .map(|(cand, _)| cand.trait_def(self.db))
                        .collect(),
                ));
            }
        };

        match visible.len() {
            0 => Err(MethodSelectionError::NotFound),

            1 => Self::finalize_sole_check(visible[0].1),

            _ => {
                // Some candidates are equivalent after trait solving (e.g., an explicit
                // bound and an implied/blanket-derived bound for the same method), but we
                // must still treat distinct methods as ambiguous so later return-type
                // constraints can disambiguate them.
                let mut selected = IndexMap::default();
                let mut pending = IndexMap::default();
                let mut unsatisfied = IndexSet::default();
                for (_, check) in visible.iter().copied() {
                    match check {
                        TraitCandidateCheck::Confirmed(cand) => {
                            selected
                                .entry(cand)
                                .and_modify(|confirmed| *confirmed = true)
                                .or_insert(true);
                        }
                        TraitCandidateCheck::Pending(cand, reason) => {
                            reason.record(pending.entry(cand).or_default());
                            selected.entry(cand).or_insert(false);
                        }
                        TraitCandidateCheck::NeedsConfirmation(cand) => {
                            selected.entry(cand).or_insert(false);
                        }
                        TraitCandidateCheck::Unsatisfied(cand) => {
                            unsatisfied.insert(cand);
                        }
                        TraitCandidateCheck::Rejected => {}
                    }
                }

                if selected.is_empty() {
                    if unsatisfied.len() == 1 {
                        return Ok(MethodCandidate::NeedsConfirmation(
                            *unsatisfied.iter().next().unwrap(),
                        ));
                    }
                    if !unsatisfied.is_empty() {
                        let diagnostic_traits = visible
                            .iter()
                            .map(|(cand, _)| cand.diagnostic_inst(self.db))
                            .collect();
                        let candidates = unsatisfied
                            .into_iter()
                            .map(|cand| AmbiguousTraitMethodCand {
                                cand,
                                needs_confirmation: true,
                                pending: None,
                            })
                            .collect();
                        return Err(MethodSelectionError::AmbiguousTraitMethod(
                            AmbiguousTraitMethods {
                                candidates,
                                diagnostic_traits,
                            },
                        ));
                    }
                    return Err(MethodSelectionError::NotFound);
                }

                if selected.len() == 1 {
                    let (cand, confirmed) = selected.into_iter().next().unwrap();
                    return Ok(if confirmed {
                        MethodCandidate::TraitMethod(cand)
                    } else {
                        MethodCandidate::NeedsConfirmation(cand)
                    });
                }

                let confirmed: Vec<_> = selected
                    .iter()
                    .filter_map(|(&cand, &confirmed)| confirmed.then_some(cand))
                    .collect();
                if confirmed.len() == 1
                    && pending.is_empty()
                    && (self.receiver.original().has_var(self.db)
                        || selected
                            .iter()
                            .filter_map(|(&cand, &confirmed)| (!confirmed).then_some(cand))
                            .all(|cand| self.candidate_specializes_to(cand, confirmed[0])))
                {
                    return Ok(MethodCandidate::TraitMethod(confirmed[0]));
                }

                let diagnostic_traits = visible
                    .iter()
                    .map(|(cand, _)| cand.diagnostic_inst(self.db))
                    .collect();
                let candidates = selected
                    .into_iter()
                    .map(|(cand, confirmed)| AmbiguousTraitMethodCand {
                        cand,
                        needs_confirmation: !confirmed,
                        pending: pending.get(&cand).copied().flatten(),
                    })
                    .collect();
                Err(MethodSelectionError::AmbiguousTraitMethod(
                    AmbiguousTraitMethods {
                        candidates,
                        diagnostic_traits,
                    },
                ))
            }
        }
    }

    /// Resolves the outcome when a single trait candidate remains (the only
    /// assembled candidate, or the only visible one). An unsatisfiable
    /// candidate is still surfaced as `NeedsConfirmation` so the unmet bound is
    /// reported downstream rather than as a bare "method not found".
    fn finalize_sole_check(
        check: TraitCandidateCheck<'db>,
    ) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
        match check {
            TraitCandidateCheck::Confirmed(cand) => Ok(MethodCandidate::TraitMethod(cand)),
            TraitCandidateCheck::Pending(cand, _)
            | TraitCandidateCheck::NeedsConfirmation(cand)
            | TraitCandidateCheck::Unsatisfied(cand) => {
                Ok(MethodCandidate::NeedsConfirmation(cand))
            }
            TraitCandidateCheck::Rejected => Err(MethodSelectionError::NotFound),
        }
    }

    fn trait_method_candidates(
        &self,
        traits: impl IntoIterator<Item = AssembledTraitMethodCand<'db>>,
    ) -> AmbiguousTraitMethods<'db> {
        let checked = self.prune_inapplicable_trait_checks(
            traits
                .into_iter()
                .map(|cand| (cand, self.check_trait_cand(cand)))
                .collect(),
        );
        let mut selected = IndexMap::default();
        let mut pending = IndexMap::default();
        let mut diagnostic_traits = ThinVec::new();
        for (cand, check) in checked {
            diagnostic_traits.push(cand.diagnostic_inst(self.db));
            match check {
                TraitCandidateCheck::Confirmed(cand) => {
                    selected.insert(cand, true);
                }
                TraitCandidateCheck::Pending(cand, reason) => {
                    reason.record(pending.entry(cand).or_default());
                    selected.entry(cand).or_insert(false);
                }
                TraitCandidateCheck::NeedsConfirmation(cand)
                | TraitCandidateCheck::Unsatisfied(cand) => {
                    selected.entry(cand).or_insert(false);
                }
                TraitCandidateCheck::Rejected => {}
            }
        }

        let candidates = selected
            .into_iter()
            .map(|(cand, confirmed)| AmbiguousTraitMethodCand {
                cand,
                needs_confirmation: !confirmed,
                pending: pending.get(&cand).copied().flatten(),
            })
            .collect();
        AmbiguousTraitMethods {
            candidates,
            diagnostic_traits,
        }
    }

    fn prune_inapplicable_trait_checks(
        &self,
        checked: Vec<(AssembledTraitMethodCand<'db>, TraitCandidateCheck<'db>)>,
    ) -> Vec<(AssembledTraitMethodCand<'db>, TraitCandidateCheck<'db>)> {
        // A neutral computation cannot be refined to satisfy an impl.
        // Drop speculative impls before visibility and ambiguity checks.
        if matches!(
            receiver_base(self.db, self.receiver.original()).data(self.db),
            TyData::TypeEval(_)
        ) {
            return checked
                .into_iter()
                .filter(|(cand, check)| {
                    matches!(cand, AssembledTraitMethodCand::Assumption { .. })
                        || matches!(check, TraitCandidateCheck::Confirmed(_))
                })
                .collect();
        }
        if checked.len() <= 1 || self.receiver.original().has_var(self.db) {
            return checked;
        }

        let applicable: Vec<_> = checked
            .iter()
            .copied()
            .filter(|(_, check)| {
                !matches!(
                    check,
                    TraitCandidateCheck::Rejected | TraitCandidateCheck::Unsatisfied(_)
                )
            })
            .collect();
        if applicable.is_empty() {
            checked
        } else {
            applicable
        }
    }

    fn candidate_specializes_to(
        &self,
        candidate: TraitMethodCand<'db>,
        confirmed: TraitMethodCand<'db>,
    ) -> bool {
        // The caller has ruled out inference variables in the receiver.
        // Any kind equations in this probe are local to the candidate.
        // Only the independently confirmed solution will be committed.
        let candidate_inst = candidate.inst.value;
        let confirmed_inst = confirmed.inst.value;
        if candidate_inst.def(self.db) != confirmed_inst.def(self.db)
            || candidate.method.name(self.db) != confirmed.method.name(self.db)
        {
            return false;
        }

        let solve_cx = TraitSolveCx::new(self.db, self.scope).with_assumptions(self.assumptions);
        let query = CanonicalGoalQuery::new(self.db, candidate_inst, self.assumptions);
        let confirmed = Canonical::new(self.db, confirmed_inst);
        let (sat, obs) = is_goal_query_satisfiable_with_evidence(self.db, solve_cx, &query);
        self.candidates.record_observations(self.db, obs);
        match sat {
            GoalSatisfiability::Satisfied(solution) => {
                Canonical::new(self.db, solution.value.inst) == confirmed
            }
            GoalSatisfiability::NeedsConfirmation {
                solutions,
                completion,
            } => {
                let reached_answer_cutoff = completion.hit_root_answer_limit();
                let contains_confirmed = solutions
                    .into_iter()
                    .any(|solution| Canonical::new(self.db, solution.value.inst) == confirmed);
                contains_confirmed
                    || (reached_answer_cutoff && {
                        let (found, obs) = goal_query_has_solution_with_observations(
                            self.db, solve_cx, &query, confirmed,
                        );
                        self.candidates.record_observations(self.db, obs);
                        found
                    })
            }
            GoalSatisfiability::PendingDependency(_)
            | GoalSatisfiability::ContainsInvalid
            | GoalSatisfiability::UnSat(_) => false,
        }
    }

    fn check_trait_cand(&self, cand: AssembledTraitMethodCand<'db>) -> TraitCandidateCheck<'db> {
        match cand {
            AssembledTraitMethodCand::Impl {
                implementor,
                method,
            } => self.check_impl_cand(implementor, method),
            AssembledTraitMethodCand::Pending { inst, method } => {
                let mut table = UnificationTable::new(self.db);
                let receiver = self.receiver.canonical().extract_identity(&mut table);
                let inst = table.instantiate_with_fresh_vars(inst);
                let target = table.instantiate_to_term(inst.self_ty(self.db));
                let receiver = table.instantiate_to_term(receiver);
                let match_res = table.probe_partial_match(target, receiver);
                self.candidates
                    .record_observations(self.db, table.take_observations());
                if !matches!(
                    match_res,
                    Ok(()) | Err(crate::analysis::ty::unify::UnificationError::PendingDependency)
                ) {
                    return TraitCandidateCheck::Rejected;
                }
                let inst = inst
                    .with_self_ty(self.db, receiver)
                    .fold_with(self.db, &mut table);
                TraitCandidateCheck::Pending(
                    TraitMethodCand::new(
                        self.receiver
                            .canonicalize_solution(self.db, &mut table, inst),
                        method,
                    ),
                    PendingReason::PendingTraitPath,
                )
            }
            AssembledTraitMethodCand::Assumption { inst, method } => {
                match self.check_inst(inst, method) {
                    MethodCandidate::TraitMethod(cand) => TraitCandidateCheck::Confirmed(cand),
                    MethodCandidate::NeedsConfirmation(cand) => {
                        TraitCandidateCheck::NeedsConfirmation(cand)
                    }
                    MethodCandidate::InherentMethod(_) => unreachable!(),
                }
            }
        }
    }

    fn check_impl_cand(
        &self,
        implementor: ImplementorId<'db>,
        method: Func<'db>,
    ) -> TraitCandidateCheck<'db> {
        if let ImplementorOrigin::Hir(impl_trait) = implementor.origin(self.db) {
            self.candidates.record_observations(
                self.db,
                candidate_bounds_observations(self.db, impl_trait.into()),
            );
        }
        let mut table = UnificationTable::new(self.db);
        let receiver_ty = self.receiver.canonical().extract_identity(&mut table);
        let implementor = table.instantiate_with_fresh_vars(implementor);
        let impl_ty = table.instantiate_to_term(implementor.self_ty(self.db));
        let receiver_ty = table.instantiate_to_term(receiver_ty);
        let mut pending = implementor.pending_dependency(self.db);
        let mut inst = implementor.trait_inst(self.db);
        let match_res = table.probe_partial_match(impl_ty, receiver_ty);
        self.candidates
            .record_observations(self.db, table.take_observations());
        match match_res {
            Ok(()) => {}
            Err(crate::analysis::ty::unify::UnificationError::PendingDependency) => {
                // Confirm against the actual receiver, but still check the
                // bounds using bindings from the known parts of its type.
                inst = inst.with_self_ty(self.db, receiver_ty);
                PendingReason::Input.record(&mut pending);
            }
            Err(_) => return TraitCandidateCheck::Rejected,
        }

        let solve_cx = TraitSolveCx::new(self.db, self.scope).with_assumptions(self.assumptions);
        let mut needs_confirmation = false;
        let mut unsatisfied = false;
        for &constraint in implementor.constraints(self.db).list(self.db) {
            let constraint = constraint.fold_with(self.db, &mut table);
            let query = CanonicalGoalQuery::new(self.db, constraint, self.assumptions);
            let (sat, obs) = is_goal_query_satisfiable_with_evidence(self.db, solve_cx, &query);
            self.candidates.record_observations(self.db, obs);
            match sat {
                GoalSatisfiability::Satisfied(solution) => {
                    // A unique solution can bind impl parameters that the self
                    // type doesn't determine (e.g. a trait argument fixed only
                    // by this bound). Unify it back into the table so the trait
                    // instance built below reflects those bindings instead of
                    // leaving them as unconstrained inference variables (which
                    // would drop the bound from the inferred method signature).
                    let solved = query.extract_solution(&mut table, solution).inst;
                    let _ = table.unify(constraint, solved);
                    self.candidates
                        .record_observations(self.db, table.take_observations());
                }
                GoalSatisfiability::PendingDependency(reason) => reason.record(&mut pending),
                GoalSatisfiability::NeedsConfirmation { .. }
                | GoalSatisfiability::ContainsInvalid => {
                    needs_confirmation = true;
                }
                GoalSatisfiability::UnSat(_) => {
                    unsatisfied = true;
                    break;
                }
            }
        }
        self.candidates
            .record_observations(self.db, table.take_observations());

        let inst = inst.fold_with(self.db, &mut table);
        let cand = TraitMethodCand::new(
            self.receiver
                .canonicalize_solution(self.db, &mut table, inst),
            method,
        );
        if unsatisfied {
            TraitCandidateCheck::Unsatisfied(cand)
        } else if let Some(reason) = pending {
            TraitCandidateCheck::Pending(cand, reason)
        } else if needs_confirmation {
            TraitCandidateCheck::NeedsConfirmation(cand)
        } else {
            TraitCandidateCheck::Confirmed(cand)
        }
    }

    /// Finds an instance of a trait method for the given trait definition and
    /// method.
    ///
    /// This function attempts to unify the receiver type with the method's self
    /// type, and assigns type variables to the trait parameters. It then
    /// checks if the goal is satisfiable given the current assumptions.
    /// Depending on the result, it either returns a confirmed trait method
    /// candidate or one that needs further confirmation.
    fn check_inst(&self, inst: TraitInstId<'db>, method: Func<'db>) -> MethodCandidate<'db> {
        let mut table = UnificationTable::new(self.db);
        // Seed the table with receiver's canonical variables so that subsequent
        // canonicalization can safely probe them.
        let receiver_ty = self.receiver.canonical().extract_identity(&mut table);

        // `inst` comes from an in-scope assumption (or an intrinsic callable
        // shape), so its `TyParam`s are rigid outer parameters of the enclosing
        // scope rather than universally quantified impl parameters. Preserve
        // them across all receiver forms, and unify `self_ty` against
        // `receiver_ty` so any inference variables in `receiver_ty` (such as
        // `Option::None`) bind to the assumption's `Self` type.
        let query = CanonicalGoalQuery::new(self.db, inst, self.assumptions);

        let (sat, obs) = is_goal_query_satisfiable_with_evidence(
            self.db,
            TraitSolveCx::new(self.db, self.scope).with_assumptions(self.assumptions),
            &query,
        );
        self.candidates.record_observations(self.db, obs);
        match sat {
            GoalSatisfiability::Satisfied(solution) => {
                // Map back the solution to the current context without erasing
                // rigid outer type parameters.
                let solution = query.extract_solution(&mut table, solution).inst;
                let sol_self_ty = table.instantiate_to_term(solution.self_ty(self.db));
                let receiver_term = table.instantiate_to_term(receiver_ty);
                let _ = table.unify(sol_self_ty, receiver_term);
                self.candidates
                    .record_observations(self.db, table.take_observations());
                let solution = solution.fold_with(self.db, &mut table);

                MethodCandidate::TraitMethod(TraitMethodCand::new(
                    self.receiver
                        .canonicalize_solution(self.db, &mut table, solution),
                    method,
                ))
            }

            GoalSatisfiability::NeedsConfirmation { .. }
            | GoalSatisfiability::PendingDependency(_)
            | GoalSatisfiability::ContainsInvalid
            | GoalSatisfiability::UnSat(_) => {
                let inst_self_ty = table.instantiate_to_term(inst.self_ty(self.db));
                let receiver_term = table.instantiate_to_term(receiver_ty);
                let _ = table.unify(inst_self_ty, receiver_term);
                self.candidates
                    .record_observations(self.db, table.take_observations());
                let inst = inst.fold_with(self.db, &mut table);

                MethodCandidate::NeedsConfirmation(TraitMethodCand::new(
                    self.receiver
                        .canonicalize_solution(self.db, &mut table, inst),
                    method,
                ))
            }
        }
    }

    fn available_traits(&self) -> IndexSet<Trait<'db>> {
        // A callable value's shapes are intrinsic to its type.
        let shapes = callable_insts(self.db, self.receiver.canonical().value());
        traits_available_for_selection(
            self.db,
            self.scope,
            self.assumptions
                .implied_trait_defs(self.db)
                .into_iter()
                .chain(shapes.iter().map(|inst| inst.def(self.db)))
                // Projection bounds assembled on demand also bring their methods into scope.
                .chain(self.candidates.traits.iter().filter_map(|cand| match cand {
                    AssembledTraitMethodCand::Assumption { inst, .. } => Some(inst.def(self.db)),
                    AssembledTraitMethodCand::Impl { .. }
                    | AssembledTraitMethodCand::Pending { .. } => None,
                })),
        )
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum MethodSelectionError<'db> {
    PendingDependency(PendingReason),
    AmbiguousInherentMethod(ThinVec<CallableDef<'db>>),
    AmbiguousTraitMethod(AmbiguousTraitMethods<'db>),
    NotFound,
    InvisibleInherentMethod(CallableDef<'db>),
    InvisibleTraitMethod(ThinVec<Trait<'db>>),
    ReceiverTypeMustBeKnown,
}

#[derive(Default)]
struct AssembledCandidates<'db> {
    pending_inherent: bool,
    pending_trait_paths: Vec<(ImplTrait<'db>, Option<Func<'db>>, CompleteSubst<'db>)>,
    inherent_methods: FxHashSet<ProbedMethod<'db>>,
    traits: IndexSet<AssembledTraitMethodCand<'db>>,
    observations: std::cell::Cell<crate::analysis::semantic::access::trust::EvalObservations<'db>>,
}

impl<'db> AssembledCandidates<'db> {
    fn record_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
        observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        if !observations.is_empty() {
            self.observations
                .set(self.observations.get().union(db, observations));
        }
    }

    fn insert_inherent_method(&mut self, method: ProbedMethod<'db>) {
        self.inherent_methods.insert(method);
    }
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;

    use crate::{
        analysis::{
            name_resolution::{PathRes, resolve_path},
            ty::{
                canonical::Canonical, trait_def::impls_for_ty, trait_resolution::PredicateListId,
            },
        },
        hir_def::{IdentId, PathId},
        test_db::HirAnalysisTestDb,
    };

    #[test]
    fn address_has_storage_key_impl_in_std_trait_env() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("address_has_storage_key_impl_in_std_trait_env.fe"),
            r#"
use std::evm::storage_map::StorageKey

fn test_it() {
    let _ = Address::zero()
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);

        let assumptions = PredicateListId::empty_list(&db);
        let scope = top_mod.scope();

        let address = match resolve_path(
            &db,
            PathId::from_ident(&db, IdentId::new(&db, "Address".to_string())),
            scope,
            assumptions,
            false,
        )
        .unwrap()
        {
            PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) => ty,
            res => panic!("expected Address to resolve to a type, got {res:?}"),
        };
        let storage_key = match resolve_path(
            &db,
            PathId::from_ident(&db, IdentId::new(&db, "StorageKey".to_string())),
            scope,
            assumptions,
            false,
        )
        .unwrap()
        {
            PathRes::Trait(inst) => inst.def(&db),
            res => panic!("expected StorageKey to resolve to a trait, got {res:?}"),
        };

        let std_view = address
            .ingot_view(&db)
            .expect("Address should come from std");
        let impls = impls_for_ty(&db, std_view, Canonical::new(&db, address));
        let impl_trait_names: Vec<_> = impls
            .iter()
            .map(|imp| imp.trait_(&db).pretty_print(&db, false))
            .collect();

        assert!(
            impls.iter().any(|imp| imp.trait_def(&db) == storage_key),
            "expected StorageKey impl for Address, found {impl_trait_names:?}"
        );
    }

    #[test]
    fn address_storage_key_method_resolves_across_std_modules() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("address_storage_key_method_resolves_across_std_modules.fe"),
            r#"
use std::evm::storage_map::StorageKey

fn test_it() {
    let a = Address::new(42)
    let _len = a.encoded_len()
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }

    #[test]
    fn storage_map_accepts_address_key_and_value() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("storage_map_accepts_address_key_and_value.fe"),
            r#"
use std::evm::StorageMap

fn test_it(_ map: mut StorageMap<Address, Address>, _ key: Address) -> Address {
    map[key] = key
    map.get(key)
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }
}
