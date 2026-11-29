use super::visibility_checker::is_scope_visible_to_lexical_writers;
use crate::core::hir_def::{IdentId, Trait, scope_graph::ScopeId};
use common::indexmap::{IndexMap, IndexSet};
use rustc_hash::FxHashSet;
use thin_vec::ThinVec;

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        Tier, authored_first_filling, is_scope_visible_from,
        traits_in_scope::traits_available_for_selection,
    },
    ty::{
        canonical::{Canonical, Canonicalized, Solution},
        closure::{CallableTrait, callable_insts},
        fold::{TyFoldable, TyFolder},
        method_table::{MethodProbe, ProbedMethod, probe_method},
        trait_def::{ImplementorId, TraitInstId, impls_for_trait_and_ty, impls_for_ty},
        trait_resolution::{
            ChoiceEntry, ChosenImpl, ChosenImpls, GoalSatisfiability, PredicateListId,
            TraitSolveCx, generation::GenerationRequest, goal_query_has_solution,
            is_goal_query_satisfiable, self_ty_may_match,
        },
        ty_def::{TyData, TyId},
        unify::UnificationTable,
        visitor::{TyVisitable, TyVisitor},
    },
};
use crate::hir_def::{CallableDef, Func};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum MethodCandidate<'db> {
    InherentMethod(ProbedMethod<'db>),
    TraitMethod(TraitMethodCand<'db>),
    NeedsConfirmation(TraitMethodCand<'db>),
}

impl<'db> TyVisitable<'db> for MethodCandidate<'db> {
    fn visit_with<V: TyVisitor<'db> + ?Sized>(&self, visitor: &mut V) {
        match self {
            MethodCandidate::InherentMethod(cand) => cand.visit_with(visitor),
            MethodCandidate::TraitMethod(cand) | MethodCandidate::NeedsConfirmation(cand) => {
                cand.inst.visit_with(visitor)
            }
        }
    }
}

impl<'db> TyFoldable<'db> for MethodCandidate<'db> {
    fn super_fold_with<F: TyFolder<'db>>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self {
        let fold = |cand: TraitMethodCand<'db>, folder: &mut F| TraitMethodCand {
            inst: cand.inst.fold_with(db, folder),
            method: cand.method,
        };
        match self {
            MethodCandidate::InherentMethod(cand) => {
                MethodCandidate::InherentMethod(cand.fold_with(db, folder))
            }
            MethodCandidate::TraitMethod(cand) => MethodCandidate::TraitMethod(fold(cand, folder)),
            MethodCandidate::NeedsConfirmation(cand) => {
                MethodCandidate::NeedsConfirmation(fold(cand, folder))
            }
        }
    }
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
    pub inst: Solution<TraitInstId<'db>>,
    pub method: Func<'db>,
}

impl<'db> TraitMethodCand<'db> {
    fn new(inst: Solution<TraitInstId<'db>>, method: Func<'db>) -> Self {
        Self { inst, method }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum AssembledTraitMethodCand<'db> {
    Offered {
        inst: TraitInstId<'db>,
        method: Func<'db>,
    },
    Impl {
        implementor: ImplementorId<'db>,
        method: Func<'db>,
    },
    Assumption {
        inst: TraitInstId<'db>,
        method: Func<'db>,
    },
    /// An implementation opened by `with`. It is a candidate for the call, as
    /// an ordinary implementation is, and asserts nothing.
    Chosen {
        choice: ChosenImpl<'db>,
        method: Func<'db>,
    },
}

impl<'db> AssembledTraitMethodCand<'db> {
    fn trait_def(self, db: &'db dyn HirAnalysisDb) -> Trait<'db> {
        match self {
            AssembledTraitMethodCand::Impl { implementor, .. } => implementor.trait_def(db),
            AssembledTraitMethodCand::Assumption { inst, .. }
            | AssembledTraitMethodCand::Offered { inst, .. } => inst.def(db),
            AssembledTraitMethodCand::Chosen { choice, .. } => {
                choice.implementation().trait_def(db)
            }
        }
    }

    fn diagnostic_inst(self, db: &'db dyn HirAnalysisDb) -> TraitInstId<'db> {
        match self {
            AssembledTraitMethodCand::Impl { implementor, .. } => implementor.trait_(db),
            AssembledTraitMethodCand::Assumption { inst, .. }
            | AssembledTraitMethodCand::Offered { inst, .. } => inst,
            AssembledTraitMethodCand::Chosen { choice, .. } => choice.implementation().trait_(db),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AmbiguousTraitMethodCand<'db> {
    pub cand: TraitMethodCand<'db>,
    pub needs_confirmation: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AmbiguousTraitMethods<'db> {
    pub candidates: ThinVec<AmbiguousTraitMethodCand<'db>>,
    pub diagnostic_traits: ThinVec<TraitInstId<'db>>,
}

/// A method selection and the generation requests its candidate probes stopped
/// on. A probe that stops on a pending request leaves its candidate unconfirmed;
/// the request is still owed to preparation.
pub(crate) struct MethodSelectionOutcome<'db> {
    pub(crate) result: Result<MethodCandidate<'db>, MethodSelectionError<'db>>,
    pub(crate) pending: Vec<GenerationRequest<'db>>,
    /// The result is a candidate whose bounds are proven not to hold, kept only
    /// so that its unmet bound is reported. Nothing applies to the receiver,
    /// so a lower tier may still supply a method.
    pub(crate) unsatisfied: bool,
}

impl<'db> MethodSelectionOutcome<'db> {
    fn of(result: Result<MethodCandidate<'db>, MethodSelectionError<'db>>) -> Self {
        Self {
            result,
            pending: Vec::new(),
            unsatisfied: false,
        }
    }

    /// Whether a method applies to the receiver: one was found that is not
    /// merely the diagnostic fallback of a proven unmet bound.
    pub(crate) fn applies(&self) -> bool {
        !matches!(self.result, Err(MethodSelectionError::NotFound)) && !self.unsatisfied
    }
}

#[derive(Clone, Copy)]
enum TraitCandidateCheck<'db> {
    Confirmed(TraitMethodCand<'db>),
    NeedsConfirmation(TraitMethodCand<'db>),
    Unsatisfied(TraitMethodCand<'db>),
    Rejected,
}

impl<'db> TraitCandidateCheck<'db> {
    fn cand(&self) -> Option<TraitMethodCand<'db>> {
        match *self {
            Self::Confirmed(cand) | Self::NeedsConfirmation(cand) | Self::Unsatisfied(cand) => {
                Some(cand)
            }
            Self::Rejected => None,
        }
    }
}

/// A trait candidate, its check, and the generation requests that its probe
/// stopped on.
type CheckedTraitCand<'db> = (
    AssembledTraitMethodCand<'db>,
    TraitCandidateCheck<'db>,
    Vec<GenerationRequest<'db>>,
);

pub(crate) fn select_method_candidate<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    trait_: Option<Trait<'db>>,
) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
    select_method_candidate_with_choices(
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        choices,
        trait_,
    )
    .result
}

pub(crate) fn select_method_candidate_with_choices<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    trait_: Option<Trait<'db>>,
) -> MethodSelectionOutcome<'db> {
    let filter = trait_.map_or(TraitFilter::Any, TraitFilter::Trait);
    select_filtered_method(
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        choices,
        filter,
    )
}

/// Selects the method a call `f(..)` of the value `receiver` runs: `call`
/// of a core callable trait whose receiver is `self`, else `call_mut`
/// of one whose receiver is `mut self`. Other methods named `call` do not
/// make a type callable.
///
/// The order of the two is a preference between implementations. Every
/// implementation counts: a generated implementation of `Fn` or `FnMut` is
/// refused where it is requested (see `presence_decision`), so none competes
/// with a written one.
pub(crate) fn select_callable_value_method<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
    let select = |name: &str| {
        let name = IdentId::new(db, name.to_string());
        select_filtered_method_in(
            db,
            receiver,
            name,
            scope,
            assumptions,
            choices,
            TraitFilter::CallableTraits,
            Tier::All,
        )
        .result
    };
    match select("call") {
        Err(MethodSelectionError::NotFound) => select("call_mut"),
        selected => selected,
    }
}

fn select_filtered_method<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    filter: TraitFilter<'db>,
) -> MethodSelectionOutcome<'db> {
    // Which method a name selects, inherent or of some trait, is one
    // procedure. Inside the ingot that generates them, generated items only
    // fill gaps: the procedure runs without them first, and again with them
    // only if it found no method at all. A selection limited to one trait, as
    // for a unary operator, is the same procedure over fewer candidates.
    let select = |tier: Tier| {
        select_filtered_method_in(
            db,
            receiver,
            method_name,
            scope,
            assumptions,
            choices,
            filter,
            tier,
        )
    };
    authored_first_filling(
        db,
        scope.ingot(db),
        select,
        MethodSelectionOutcome::applies,
        // A candidate whose bound is proven unmet is what the authored tier
        // found, and its diagnostics are the answer, unless the generated
        // items supply a method that applies.
        |authored, full| {
            if full.applies() || matches!(authored.result, Err(MethodSelectionError::NotFound)) {
                full
            } else {
                authored
            }
        },
    )
}

/// Selects a method in one `tier`, without falling back to the other. A
/// longer lookup procedure that selects a method as one of its steps, such as
/// the members of a type path, runs this inside its own tiers.
pub(crate) fn select_method_candidate_in<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    tier: Tier,
) -> MethodSelectionOutcome<'db> {
    select_filtered_method_in(
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        choices,
        TraitFilter::Any,
        tier,
    )
}

#[allow(clippy::too_many_arguments)]
fn select_filtered_method_in<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    filter: TraitFilter<'db>,
    tier: Tier,
) -> MethodSelectionOutcome<'db> {
    let receiver_ty = receiver.original();
    if receiver_ty.is_ty_var(db) {
        return MethodSelectionOutcome::of(Err(MethodSelectionError::ReceiverTypeMustBeKnown));
    }

    let candidates = assemble_method_candidates(
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        choices,
        filter,
        tier,
    );
    MethodSelector {
        db,
        receiver,
        scope,
        candidates,
        assumptions,
        choices,
        filter,
        tier,
        pending: Default::default(),
        probed: Default::default(),
        unsatisfied: Default::default(),
    }
    .select()
}

/// The methods a selection considers.
#[derive(Clone, Copy, PartialEq, Eq)]
enum TraitFilter<'db> {
    /// Inherent methods, then the methods of every trait.
    Any,
    /// The methods of one trait.
    Trait(Trait<'db>),
    /// The methods of the core callable traits, which are visible
    /// whether or not they are in scope.
    CallableTraits,
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn select_trait_method_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    trait_: Trait<'db>,
    tier: Tier,
) -> Result<AmbiguousTraitMethods<'db>, MethodSelectionError<'db>> {
    let receiver_ty = receiver.original();
    if receiver_ty.is_ty_var(db) {
        return Err(MethodSelectionError::ReceiverTypeMustBeKnown);
    }

    let filter = TraitFilter::Trait(trait_);
    // An operator is looked up through the implementations a block opens. The
    // traits a provider offers are candidates of method calls only: an
    // operator names a trait of another package, which a scoped derive does
    // not serve, and the use is refused with the rule (see
    // `ops_trait_not_implemented`).
    let choices = choices.and_then(|choices| {
        choices.retain(db, |_, entry| !matches!(entry, ChoiceEntry::Provider(_)))
    });
    // The caller names the trait and decides which tier to ask.
    let candidates = assemble_method_candidates(
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        choices,
        filter,
        tier,
    );

    let selector = MethodSelector {
        db,
        receiver,
        scope,
        candidates,
        assumptions,
        choices,
        filter,
        tier,
        pending: Default::default(),
        probed: Default::default(),
        unsatisfied: Default::default(),
    };

    // Every candidate implements `trait_`, which the caller picked directly
    // (e.g. `Div` for `/`), so trait visibility in `scope` must not filter
    // them. Multiple candidates are impls for different generic arguments,
    // like `Div<u256>` and `Div<Wei>`, and the caller disambiguates them.
    let traits = &selector.candidates.traits;
    if traits.is_empty() {
        return Err(MethodSelectionError::NotFound);
    }
    Ok(selector.trait_method_candidates(traits.iter().copied()))
}

#[allow(clippy::too_many_arguments)]
fn assemble_method_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    receiver: &Canonicalized<'db, TyId<'db>>,
    method_name: IdentId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    filter: TraitFilter<'db>,
    tier: Tier,
) -> AssembledCandidates<'db> {
    CandidateAssembler {
        db,
        receiver,
        method_name,
        scope,
        assumptions,
        choices,
        filter,
        tier,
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
    /// The implementations opened by the enclosing `with` blocks.
    choices: Option<ChosenImpls<'db>>,
    filter: TraitFilter<'db>,
    /// Whether the methods and implementations generated in the ingot of
    /// `scope` are candidates.
    tier: Tier,
    candidates: AssembledCandidates<'db>,
}

fn receiver_is_ty_param_like<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    let receiver_ty = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    matches!(
        receiver_ty.base_ty(db).data(db),
        TyData::TyParam(_) | TyData::AssocTy(_) | TyData::QualifiedTy(_)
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
        let ingot = self
            .receiver
            .original()
            .ingot(self.db)
            .unwrap_or_else(|| self.scope.ingot(self.db));
        for method in probe_method(
            self.db,
            ingot,
            self.tier,
            MethodProbe {
                receiver: self.receiver.original(),
                assumptions: self.assumptions,
            },
            self.scope,
            self.method_name,
        ) {
            self.candidates.insert_inherent_method(method);
        }
    }

    fn assemble_trait_method_candidates(&mut self) {
        let scope_ingot = self.scope.ingot(self.db);
        // Callable values implement their callable traits without HIR impls.
        // The shapes are built from the canonical receiver, whose variables
        // are the ones a candidate's check seeds its table with.
        for inst in callable_insts(self.db, self.receiver.canonical().value()) {
            self.insert_assumption_trait_method_cand(inst);
        }

        // When the receiver is a type parameter (e.g. `D` in `fn f<D: Trait>(d: D)`),
        // we don't know its concrete type yet, so probing impls would pull in many
        // unrelated candidates and frequently lead to spurious ambiguity.
        //
        // In that case, rely on in-scope bounds (`assumptions`) to provide method
        // candidates.
        let receiver_is_ty_param = receiver_is_ty_param_like(self.db, self.receiver.original());

        if !receiver_is_ty_param {
            let search_ingots = [
                Some(scope_ingot),
                self.receiver
                    .original()
                    .ingot(self.db)
                    .filter(|&ingot| ingot != scope_ingot),
            ];
            for ingot in search_ingots.into_iter().flatten() {
                let tier = self.tier.for_table(self.db, scope_ingot, ingot);
                let implementors = if let TraitFilter::Trait(trait_def) = self.filter {
                    impls_for_trait_and_ty(
                        self.db,
                        ingot,
                        tier,
                        trait_def,
                        self.receiver.canonical(),
                    )
                } else {
                    impls_for_ty(self.db, ingot, tier, self.receiver.canonical())
                };
                for &imp in implementors {
                    self.insert_impl_trait_method_cand(imp);
                }
            }
        }

        // An offered trait contributes a declaration candidate, never an
        // assumed proof. The ordinary lexical solver decides availability.
        if let Some(choices) = self.choices {
            let visible = choices.items(self.db).iter().any(|entry| {
                matches!(entry, ChoiceEntry::Provider(opening) if opening.hints(self.db).open)
            }).then(|| traits_available_for_selection(
                self.db,
                self.scope,
                self.assumptions.list(self.db).iter().map(|inst| inst.def(self.db)),
            ));
            for entry in choices.items(self.db) {
                let ChoiceEntry::Provider(opening) = entry else {
                    continue;
                };
                for trait_ in opening.traits_for_lookup(
                    self.db,
                    visible.iter().flat_map(|traits| traits.iter().copied()),
                ) {
                    if !self.allow_trait(trait_) {
                        continue;
                    }
                    let Some(&method) = trait_.method_defs(self.db).get(&self.method_name) else {
                        continue;
                    };
                    let mut table = UnificationTable::new(self.db);
                    let receiver = self.receiver.canonical().extract_identity(&mut table);
                    // An opening that offers exactly one closed family of the
                    // trait settles the parameters nothing in the call fixes.
                    let offered = opening.unique_family(self.db, trait_).and_then(|family| {
                        match family.apply(self.db, receiver).data(self.db) {
                            TyData::ConstraintTerm(inst) => Some(*inst),
                            _ => None,
                        }
                    });
                    // Otherwise declaration parameters become inference
                    // variables. The provider only decides whether it can serve
                    // the resolved goal.
                    let inst = offered.unwrap_or_else(|| {
                        let mut args = vec![receiver];
                        let params = crate::analysis::ty::ty_lower::collect_generic_params(
                            self.db,
                            trait_.into(),
                        );
                        args.extend_from_slice(&params.params(self.db)[1..]);
                        TraitInstId::new_simple(self.db, trait_, args)
                    });
                    self.candidates
                        .traits
                        .insert(AssembledTraitMethodCand::Offered { inst, method });
                }
            }
        }

        // An implementation opened by `with` is a candidate whatever the
        // receiver is: its parameters are fresh variables in the check, and a
        // receiver that does not unify with its self type rejects it.
        let chosen = self
            .choices
            .map(|choices| choices.items(self.db).clone())
            .unwrap_or_default();
        // A declared operand is chosen only when its trait declares the method
        // and its self type can be the receiver's. An operator is looked up the
        // same way.
        let (db, method_name, receiver) = (self.db, self.method_name, self.receiver.original());
        for choice in chosen.into_iter().filter_map(|entry| {
            entry.implementation_if(db, |trait_, self_ty| {
                trait_.method_defs(db).contains_key(&method_name)
                    && self_ty_may_match(db, self_ty, receiver)
            })
        }) {
            self.insert_chosen_trait_method_cand(choice);
        }

        self.receiver.with_materialized(self.db, |cx| {
            let receiver = cx.query();
            for &pred in self.assumptions.list(self.db) {
                let snapshot = cx.snapshot();
                // `*`-kind receivers need a fully applied self type before
                // bound unification, otherwise abstract constructors can never
                // match the concrete receiver term.
                let self_ty = if receiver.is_star_kind(self.db) {
                    cx.materialize_to_term(pred.self_ty(self.db))
                } else {
                    cx.materialize(pred.self_ty(self.db))
                };

                if cx.unify::<TyId<'db>>(receiver, self_ty).is_ok() {
                    self.insert_assumption_trait_method_cand(pred);
                    for super_trait in pred.def(self.db).super_traits(self.db) {
                        let super_trait = super_trait.instantiate(self.db, pred.args(self.db));
                        self.insert_assumption_trait_method_cand(super_trait);
                    }
                }

                cx.rollback_to(snapshot);
            }
        });
    }

    fn allow_trait(&self, trait_def: Trait<'db>) -> bool {
        match self.filter {
            TraitFilter::Any => true,
            TraitFilter::Trait(trait_) => trait_ == trait_def,
            TraitFilter::CallableTraits => CallableTrait::of(self.db, trait_def).is_some(),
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

    fn insert_chosen_trait_method_cand(&mut self, choice: ChosenImpl<'db>) {
        let trait_def = choice.implementation().trait_def(self.db);
        if !self.allow_trait(trait_def) {
            return;
        }
        if let Some(&method) = trait_def.method_defs(self.db).get(&self.method_name) {
            self.candidates
                .traits
                .insert(AssembledTraitMethodCand::Chosen { choice, method });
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

/// Whether an implementation is a candidate for a receiver.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ImplementorCheck {
    /// The receiver does not unify with the implementation's self type.
    Rejected,
    /// A condition of the implementation is proved not to hold.
    Unsatisfied,
    /// Every condition is proved or still open: the implementation is a
    /// candidate that a later goal confirms.
    NeedsConfirmation,
    /// Every condition holds.
    Confirmed,
}

/// Checks `receiver_ty` against `implementor`, an implementation instantiated
/// in `table`, and confirms its conditions in `solve_cx`. A solution that the
/// conditions determine is unified into `table`, so an instance built from
/// `implementor` afterwards reflects it. This is how method selection and
/// constant selection decide whether an implementation is a candidate.
///
/// A condition that stops on a generation request is recorded in `requests`.
/// A request that can never be served is no proof, so the implementation is
/// unsatisfied; a pending one leaves it unconfirmed.
pub(crate) fn confirm_implementor<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    table: &mut UnificationTable<'db>,
    receiver_ty: TyId<'db>,
    implementor: ImplementorId<'db>,
    requests: &mut Vec<GenerationRequest<'db>>,
) -> ImplementorCheck {
    let impl_ty = table.instantiate_to_term(implementor.self_ty(db));
    let receiver_ty = table.instantiate_to_term(receiver_ty);
    if table.unify(impl_ty, receiver_ty).is_err() {
        return ImplementorCheck::Rejected;
    }

    let mut needs_confirmation = false;
    for &constraint in implementor.constraints(db).list(db) {
        let constraint = constraint.fold_with(db, &mut *table);
        let query = solve_cx.query(db, constraint);
        match is_goal_query_satisfiable(db, solve_cx, &query) {
            GoalSatisfiability::Satisfied(solution) => {
                // A unique solution can bind impl parameters that the self
                // type doesn't determine (e.g. a trait argument fixed only
                // by this bound). Unify it back into the table so the trait
                // instance built from the implementation reflects those
                // bindings instead of leaving them as unconstrained inference
                // variables (which would drop the bound from the inferred
                // method signature).
                let solved = query.extract_solution(&mut *table, solution).inst;
                let _ = table.unify(constraint, solved);
            }
            GoalSatisfiability::NeedsGeneration(request) => {
                requests.push(request);
                if generation_request_is_refused(db, request) {
                    return ImplementorCheck::Unsatisfied;
                }
                needs_confirmation = true;
            }
            GoalSatisfiability::NeedsConfirmation { .. } | GoalSatisfiability::ContainsInvalid => {
                needs_confirmation = true;
            }
            GoalSatisfiability::UnSat(_) => return ImplementorCheck::Unsatisfied,
        }
    }
    if needs_confirmation {
        ImplementorCheck::NeedsConfirmation
    } else {
        ImplementorCheck::Confirmed
    }
}

/// Whether `request` can never be served: it was refused when it was made or
/// its demand cannot be frozen. A candidate whose proof stops on such a
/// request does not apply.
fn generation_request_is_refused<'db>(
    db: &'db dyn HirAnalysisDb,
    request: GenerationRequest<'db>,
) -> bool {
    request.refusal(db).is_some()
        || crate::core::meta::freeze_generation_request(db, request).is_err()
}

struct MethodSelector<'db, 'a> {
    db: &'db dyn HirAnalysisDb,
    receiver: &'a Canonicalized<'db, TyId<'db>>,
    scope: ScopeId<'db>,
    candidates: AssembledCandidates<'db>,
    assumptions: PredicateListId<'db>,
    choices: Option<ChosenImpls<'db>>,
    filter: TraitFilter<'db>,
    /// Whether the candidates are checked with the implementations generated
    /// in the ingot of `scope`.
    tier: Tier,
    /// Requests that the probes of the selected candidates stopped on. A probe
    /// of a candidate that is not selected contributes none: it never runs a
    /// provider.
    pending: std::cell::RefCell<Vec<GenerationRequest<'db>>>,
    /// The requests of the candidate probe in progress, moved to that
    /// candidate's check when the probe ends.
    probed: std::cell::RefCell<Vec<GenerationRequest<'db>>>,
    /// Set when the result is a candidate with a proven unmet bound.
    unsatisfied: std::cell::Cell<bool>,
}

impl<'db, 'a> MethodSelector<'db, 'a> {
    /// The context a candidate's conditions are confirmed in: the facts in
    /// scope, with the implementations opened by `with` as candidates.
    fn solve_cx(&self) -> TraitSolveCx<'db> {
        TraitSolveCx::new(self.db, self.scope, self.tier)
            .with_assumptions(self.assumptions)
            .with_choices(self.choices)
    }

    fn select(self) -> MethodSelectionOutcome<'db> {
        let result = match self.select_inherent_method() {
            Some(res) => res,
            None => self.select_trait_methods(),
        };
        MethodSelectionOutcome {
            result,
            pending: self.pending.into_inner(),
            unsatisfied: self.unsatisfied.get(),
        }
    }

    fn select_inherent_method(
        &self,
    ) -> Option<Result<MethodCandidate<'db>, MethodSelectionError<'db>>> {
        let inherent_methods = &self.candidates.inherent_methods;
        let visible_inherent_methods: Vec<_> = inherent_methods
            .iter()
            .copied()
            .filter(|cand| self.is_inherent_method_visible(cand.def))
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
    fn select_trait_methods(&self) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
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
        let checked: Vec<CheckedTraitCand<'db>> = self
            .candidates
            .traits
            .iter()
            .copied()
            .map(|cand| {
                let (check, requests) = self.check_trait_cand(cand);
                (cand, check, requests)
            })
            .collect();
        let checked = self.prune_inapplicable_trait_checks(checked);

        if checked.len() == 1 {
            let result = self.finalize_sole_check(checked[0].1);
            return self.release_requests(&checked, result);
        }

        let available_traits = self.available_traits();
        let visible: Vec<_> = checked
            .iter()
            .filter(|(cand, _, _)| {
                self.filter == TraitFilter::CallableTraits
                    || available_traits.contains(&cand.trait_def(self.db))
            })
            .cloned()
            .collect();

        let visible = self.merge_equal_instances(visible);
        match visible.len() {
            0 => {
                if checked.is_empty() {
                    Err(MethodSelectionError::NotFound)
                } else {
                    // Suggests trait imports.
                    let traits = checked
                        .iter()
                        .map(|(cand, _, _)| cand.trait_def(self.db))
                        .collect();
                    Err(MethodSelectionError::InvisibleTraitMethod(traits))
                }
            }

            1 => {
                let result = self.finalize_sole_check(visible[0].1);
                self.release_requests(&visible, result)
            }

            _ => {
                let result = self.select_among_visible(&visible);
                self.release_requests(&visible, result)
            }
        }
    }

    /// Passes the requests of the candidate that `result` selects on to
    /// preparation. The probes of the other candidates are dropped: a request
    /// is a demand of the body only if the proof that the program uses
    /// stopped on it, and a refused or ambiguous selection runs nothing.
    fn release_requests(
        &self,
        checked: &[CheckedTraitCand<'db>],
        result: Result<MethodCandidate<'db>, MethodSelectionError<'db>>,
    ) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
        if let Ok(
            MethodCandidate::TraitMethod(selected) | MethodCandidate::NeedsConfirmation(selected),
        ) = &result
        {
            let mut pending = self.pending.borrow_mut();
            for (_, check, requests) in checked {
                if check.cand().as_ref() == Some(selected) {
                    pending.extend(requests.iter().copied());
                }
            }
        }
        result
    }

    /// Chooses among several visible trait candidates.
    fn select_among_visible(
        &self,
        visible: &[CheckedTraitCand<'db>],
    ) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
        // Some candidates are equivalent after trait solving (e.g., an explicit
        // bound and an implied/blanket-derived bound for the same method), but we
        // must still treat distinct methods as ambiguous so later return-type
        // constraints can disambiguate them.
        let mut selected = IndexMap::default();
        let mut unsatisfied = IndexSet::default();
        for (_, check, _) in visible.iter().cloned() {
            match check {
                TraitCandidateCheck::Confirmed(cand) => {
                    selected
                        .entry(cand)
                        .and_modify(|confirmed| *confirmed = true)
                        .or_insert(true);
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
                self.unsatisfied.set(true);
                return Ok(MethodCandidate::NeedsConfirmation(
                    *unsatisfied.iter().next().unwrap(),
                ));
            }
            if !unsatisfied.is_empty() {
                let diagnostic_traits = visible
                    .iter()
                    .map(|(cand, _, _)| cand.diagnostic_inst(self.db))
                    .collect();
                let candidates = unsatisfied
                    .into_iter()
                    .map(|cand| AmbiguousTraitMethodCand {
                        cand,
                        needs_confirmation: true,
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
            .map(|(cand, _, _)| cand.diagnostic_inst(self.db))
            .collect();
        let candidates = selected
            .into_iter()
            .map(|(cand, confirmed)| AmbiguousTraitMethodCand {
                cand,
                needs_confirmation: !confirmed,
            })
            .collect();
        Err(MethodSelectionError::AmbiguousTraitMethod(
            AmbiguousTraitMethods {
                candidates,
                diagnostic_traits,
            },
        ))
    }

    /// Resolves the outcome when a single trait candidate remains (the only
    /// assembled candidate, or the only visible one). An unsatisfiable
    /// candidate is still surfaced as `NeedsConfirmation` so the unmet bound is
    /// reported downstream rather than as a bare "method not found".
    fn finalize_sole_check(
        &self,
        check: TraitCandidateCheck<'db>,
    ) -> Result<MethodCandidate<'db>, MethodSelectionError<'db>> {
        match check {
            TraitCandidateCheck::Confirmed(cand) => Ok(MethodCandidate::TraitMethod(cand)),
            TraitCandidateCheck::NeedsConfirmation(cand) => {
                Ok(MethodCandidate::NeedsConfirmation(cand))
            }
            TraitCandidateCheck::Unsatisfied(cand) => {
                self.unsatisfied.set(true);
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
                .map(|cand| {
                    let (check, requests) = self.check_trait_cand(cand);
                    (cand, check, requests)
                })
                .collect(),
        );
        let checked = self.merge_equal_instances(checked);
        let mut selected = IndexMap::default();
        let mut diagnostic_traits = ThinVec::new();
        for (cand, check, _) in checked {
            diagnostic_traits.push(cand.diagnostic_inst(self.db));
            match check {
                TraitCandidateCheck::Confirmed(cand) => {
                    selected.insert(cand, true);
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
            })
            .collect();
        AmbiguousTraitMethods {
            candidates,
            diagnostic_traits,
        }
    }

    /// Rewrites each candidate to the first one that names the same method of
    /// the same trait instance once constants are evaluated. An
    /// implementation's header, as candidates are lowered, keeps an array
    /// length such as the `3` of `[u256; 3]` deferred, while the header of a
    /// chosen or opened implementation holds its value: the two name one
    /// instance. Which implementation answers it is decided when the call's
    /// goal is solved under the choices, not here. Different instances, such
    /// as `Get<[u8; 3]>` and `Get<[u8; 4]>`, stay apart.
    fn merge_equal_instances(
        &self,
        checked: Vec<CheckedTraitCand<'db>>,
    ) -> Vec<CheckedTraitCand<'db>> {
        // Only candidates of one trait method can name one instance.
        let mut methods = FxHashSet::default();
        if checked
            .iter()
            .filter_map(|(_, check, _)| check.cand())
            .all(|cand| methods.insert(cand.method))
        {
            return checked;
        }
        let mut first: IndexMap<TraitMethodCand<'db>, TraitMethodCand<'db>> = IndexMap::default();
        let mut representative = |cand: TraitMethodCand<'db>| {
            let key = TraitMethodCand::new(cand.inst.consts_evaluated(self.db), cand.method);
            *first.entry(key).or_insert(cand)
        };
        checked
            .into_iter()
            .map(|(assembled, check, requests)| {
                let check = match check {
                    TraitCandidateCheck::Confirmed(cand) => {
                        TraitCandidateCheck::Confirmed(representative(cand))
                    }
                    TraitCandidateCheck::NeedsConfirmation(cand) => {
                        TraitCandidateCheck::NeedsConfirmation(representative(cand))
                    }
                    TraitCandidateCheck::Unsatisfied(cand) => {
                        TraitCandidateCheck::Unsatisfied(representative(cand))
                    }
                    TraitCandidateCheck::Rejected => TraitCandidateCheck::Rejected,
                };
                (assembled, check, requests)
            })
            .collect()
    }

    fn prune_inapplicable_trait_checks(
        &self,
        checked: Vec<CheckedTraitCand<'db>>,
    ) -> Vec<CheckedTraitCand<'db>> {
        if checked.len() <= 1 || self.receiver.original().has_var(self.db) {
            return checked;
        }

        let applicable: Vec<_> = checked
            .iter()
            .filter(|(_, check, _)| {
                !matches!(
                    check,
                    TraitCandidateCheck::Rejected | TraitCandidateCheck::Unsatisfied(_)
                )
            })
            .cloned()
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
        let mut table = UnificationTable::new(self.db);
        let candidate_inst = self.receiver.extract_solution(&mut table, candidate.inst);
        let confirmed_inst = self.receiver.extract_solution(&mut table, confirmed.inst);
        if candidate_inst.def(self.db) != confirmed_inst.def(self.db)
            || candidate.method.name(self.db) != confirmed.method.name(self.db)
        {
            return false;
        }

        let solve_cx = self.solve_cx();
        let query = solve_cx.query(self.db, candidate_inst);
        let confirmed = Canonical::new(self.db, confirmed_inst);
        let mut table = UnificationTable::new(self.db);
        match is_goal_query_satisfiable(self.db, solve_cx, &query) {
            GoalSatisfiability::Satisfied(solution) => {
                Canonical::new(self.db, query.extract_solution(&mut table, solution).inst)
                    == confirmed
            }
            GoalSatisfiability::NeedsConfirmation {
                solutions,
                completion,
            } => {
                let reached_answer_cutoff = completion.hit_root_answer_limit();
                let contains_confirmed = solutions.into_iter().any(|solution| {
                    Canonical::new(self.db, query.extract_solution(&mut table, solution).inst)
                        == confirmed
                });
                contains_confirmed
                    || (reached_answer_cutoff
                        && goal_query_has_solution(
                            self.db,
                            solve_cx,
                            &query,
                            confirmed,
                            &mut Vec::new(),
                        ))
            }
            GoalSatisfiability::ContainsInvalid | GoalSatisfiability::UnSat(_) => false,
            // A request met while comparing candidates belongs to no
            // candidate's probe and is not owed.
            GoalSatisfiability::NeedsGeneration(_) => false,
        }
    }

    /// Whether `request` can never be served; see
    /// `generation_request_is_refused`.
    fn request_is_refused(&self, request: GenerationRequest<'db>) -> bool {
        generation_request_is_refused(self.db, request)
    }

    /// Checks one candidate and returns the generation requests that its
    /// probe stopped on, which preparation owes only if the candidate is
    /// selected.
    fn check_trait_cand(
        &self,
        cand: AssembledTraitMethodCand<'db>,
    ) -> (TraitCandidateCheck<'db>, Vec<GenerationRequest<'db>>) {
        let start = self.probed.borrow().len();
        let check = match cand {
            AssembledTraitMethodCand::Impl {
                implementor,
                method,
            } => {
                let mut table = UnificationTable::new(self.db);
                let receiver_ty = self.receiver.canonical().extract_identity(&mut table);
                let implementor = table.instantiate_with_fresh_vars(implementor);
                self.check_implementor(table, receiver_ty, implementor, method)
            }
            AssembledTraitMethodCand::Chosen { choice, method } => {
                let mut table = UnificationTable::new(self.db);
                let receiver_ty = self.receiver.canonical().extract_identity(&mut table);
                // The choice's own arguments are kept as they are: those it
                // inherits from an enclosing item are not freshened.
                let implementor = choice.instantiate(&mut table);
                self.check_implementor(table, receiver_ty, implementor, method)
            }
            AssembledTraitMethodCand::Assumption { inst, method }
            | AssembledTraitMethodCand::Offered { inst, method } => {
                let offered = matches!(cand, AssembledTraitMethodCand::Offered { .. });
                self.check_inst(inst, method, offered)
            }
        };
        let requests = self.probed.borrow_mut().split_off(start);
        (check, requests)
    }

    /// Checks the receiver against `implementor`, an implementation
    /// instantiated in `table`, and confirms its conditions.
    fn check_implementor(
        &self,
        mut table: UnificationTable<'db>,
        receiver_ty: TyId<'db>,
        implementor: ImplementorId<'db>,
        method: Func<'db>,
    ) -> TraitCandidateCheck<'db> {
        let mut requests = Vec::new();
        let check = confirm_implementor(
            self.db,
            self.solve_cx(),
            &mut table,
            receiver_ty,
            implementor,
            &mut requests,
        );
        self.probed.borrow_mut().extend(requests);
        if check == ImplementorCheck::Rejected {
            return TraitCandidateCheck::Rejected;
        }

        let inst = implementor
            .trait_inst(self.db)
            .fold_with(self.db, &mut table);
        let cand = TraitMethodCand::new(
            self.receiver
                .canonicalize_solution(self.db, &mut table, inst),
            method,
        );
        match check {
            ImplementorCheck::Rejected => unreachable!("returned above"),
            ImplementorCheck::Unsatisfied => TraitCandidateCheck::Unsatisfied(cand),
            ImplementorCheck::NeedsConfirmation => TraitCandidateCheck::NeedsConfirmation(cand),
            ImplementorCheck::Confirmed => TraitCandidateCheck::Confirmed(cand),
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
    fn check_inst(
        &self,
        declared: TraitInstId<'db>,
        method: Func<'db>,
        offered: bool,
    ) -> TraitCandidateCheck<'db> {
        let mut table = UnificationTable::new(self.db);
        // Seed the table with receiver's canonical variables so that subsequent
        // canonicalization can safely probe them.
        let receiver_ty = self.receiver.canonical().extract_identity(&mut table);

        // If the receiver is a type parameter (e.g. `D` in `fn f<D: Trait>(d: D)`),
        // prefer preserving any trait arguments coming from bounds rather than
        // introducing fresh inference vars. Otherwise, unconstrained trait args
        // can trigger spurious "type annotation needed" diagnostics on method calls
        // whose signatures don't mention those args (e.g. `AbiDecoder<A>::read_word`).
        let receiver_is_ty_param = receiver_is_ty_param_like(self.db, self.receiver.original());

        let solve_cx = self.solve_cx();
        let inst = if receiver_is_ty_param && !offered {
            declared
        } else {
            let inst = table.instantiate_with_fresh_vars(declared);
            let inst_self_ty = table.instantiate_to_term(inst.self_ty(self.db));
            let receiver_term = table.instantiate_to_term(receiver_ty);
            let _ = table.unify(inst_self_ty, receiver_term);
            inst.fold_with(self.db, &mut table)
        };

        // An offered declaration's arguments are holes to be settled by the
        // call. Assumption arguments already denote the caller's types.
        let query = solve_cx.query(self.db, if offered { inst } else { declared });
        let result = is_goal_query_satisfiable(self.db, solve_cx, &query);
        match result {
            GoalSatisfiability::Satisfied(solution) => {
                // Map back the solution to the current context.
                let solution = query.extract_solution(&mut table, solution).inst;
                // Replace TyParams in the solved instance with fresh inference vars so
                // downstream unification can bind them (e.g., T = u32). For receiver type
                // parameters, keep the bound's args intact.
                let solution = if receiver_is_ty_param {
                    solution
                } else {
                    let solution = table.instantiate_with_fresh_vars(solution);
                    let sol_self_ty = table.instantiate_to_term(solution.self_ty(self.db));
                    let receiver_term = table.instantiate_to_term(receiver_ty);
                    let _ = table.unify(sol_self_ty, receiver_term);
                    solution.fold_with(self.db, &mut table)
                };

                TraitCandidateCheck::Confirmed(TraitMethodCand::new(
                    self.receiver
                        .canonicalize_solution(self.db, &mut table, solution),
                    method,
                ))
            }

            GoalSatisfiability::NeedsConfirmation { .. }
            | GoalSatisfiability::NeedsGeneration(_)
            | GoalSatisfiability::ContainsInvalid
            | GoalSatisfiability::UnSat(_) => {
                // An offered candidate that cannot apply is unsatisfied, so
                // that an applicable candidate is preferred to it: its goal
                // has no solution, or only a request that can never be
                // served. An assumption candidate stays unconfirmed.
                let unsatisfied = offered
                    && match result {
                        GoalSatisfiability::UnSat(_) => true,
                        GoalSatisfiability::NeedsGeneration(request) => {
                            self.request_is_refused(request)
                        }
                        _ => false,
                    };
                if let GoalSatisfiability::NeedsGeneration(request) = result {
                    self.probed.borrow_mut().push(request);
                }
                let cand = TraitMethodCand::new(
                    self.receiver
                        .canonicalize_solution(self.db, &mut table, inst),
                    method,
                );
                if unsatisfied {
                    TraitCandidateCheck::Unsatisfied(cand)
                } else {
                    TraitCandidateCheck::NeedsConfirmation(cand)
                }
            }
        }
    }

    fn is_inherent_method_visible(&self, def: CallableDef) -> bool {
        is_scope_visible_from(self.db, def.scope(), self.scope)
            || is_scope_visible_to_lexical_writers(self.db, def.scope(), self.scope)
    }

    fn available_traits(&self) -> IndexSet<Trait<'db>> {
        // A callable value's shapes are intrinsic to its type.
        let shapes = callable_insts(self.db, self.receiver.canonical().value());
        traits_available_for_selection(
            self.db,
            self.scope,
            self.assumptions
                .list(self.db)
                .iter()
                .chain(&shapes)
                .map(|inst| inst.def(self.db))
                .chain(
                    self.choices
                        .into_iter()
                        .flat_map(|choices| choices.items(self.db).iter())
                        .flat_map(|entry| match entry {
                            ChoiceEntry::Provider(opening) => {
                                opening.hints(self.db).traits.as_slice()
                            }
                            ChoiceEntry::Impl(_) | ChoiceEntry::Declared(_) => &[],
                        })
                        .copied(),
                )
                .chain(
                    self.choices
                        .iter()
                        .flat_map(|choices| choices.items(self.db))
                        .filter_map(|entry| match entry {
                            ChoiceEntry::Impl(choice) => {
                                Some(choice.implementation().trait_def(self.db))
                            }
                            ChoiceEntry::Declared(operand) => Some(operand.trait_(self.db)),
                            ChoiceEntry::Provider(_) => None,
                        }),
                ),
        )
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum MethodSelectionError<'db> {
    AmbiguousInherentMethod(ThinVec<CallableDef<'db>>),
    AmbiguousTraitMethod(AmbiguousTraitMethods<'db>),
    NotFound,
    InvisibleInherentMethod(CallableDef<'db>),
    InvisibleTraitMethod(ThinVec<Trait<'db>>),
    ReceiverTypeMustBeKnown,
}

#[derive(Default)]
struct AssembledCandidates<'db> {
    inherent_methods: FxHashSet<ProbedMethod<'db>>,
    traits: IndexSet<AssembledTraitMethodCand<'db>>,
}

impl<'db> AssembledCandidates<'db> {
    fn insert_inherent_method(&mut self, method: ProbedMethod<'db>) {
        self.inherent_methods.insert(method);
    }
}

#[cfg(test)]
mod tests {
    use crate::analysis::name_resolution::Tier;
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

        let std_ingot = address.ingot(&db).expect("Address should come from std");
        let impls = impls_for_ty(&db, std_ingot, Tier::All, Canonical::new(&db, address));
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
