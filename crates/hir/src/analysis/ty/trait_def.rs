//! This module contains all trait related types definitions.

use crate::{
    analysis::ty::{
        method_cmp::{compare_impl_method, method_param_correspondence},
        normalize::normalize_ty,
        trait_lower::{
            ImplSelfKey, collect_trait_impls, complete_impl_trait,
            complete_selected_impl_with_observations,
        },
        trait_resolution::{GoalSatisfiability, PredicateListId, Selection},
        ty_check::{BodyOwner, diag_depends_on_param_instantiation, infer_body},
    },
    hir_def::{Body, Contract, Func, GenericParamOwner, IdentId, ImplTrait, ModeMarker, Trait},
};
use common::{
    indexmap::{IndexMap, IndexSet},
    ingot::IngotKind,
};
use rustc_hash::FxHashMap;
use salsa::SalsaValue;

use super::{
    canonical::Canonical,
    closure::{CallableTrait, callable_params},
    diagnostics::{ImplDiag, TyDiagCollection},
    fold::{TyFoldable, TyFolder},
    shape::Shape,
    trait_lower::collect_implementor_methods,
    trait_resolution::{
        TraitSolveCx, constraint::collect_candidate_constraints, is_goal_satisfiable,
        normalize_trait_inst_preserving_validity_with_observations,
    },
    ty_def::{BorrowKind, ShapeMode, TyBase, TyData, TyId},
    ty_lower::{CompleteSubst, ParamBasis, ParamDomainId, ParamKey, PartialSubst, param_schema},
    unify::UnificationTable,
    visitor::{TyVisitable, TyVisitor},
};
use crate::analysis::HirAnalysisDb;

/// Returns [`TraitEnv`] for the given stage-indexed ingot view.
#[salsa::tracked(cycle_initial=ingot_trait_env_cycle_initial)]
pub(crate) fn ingot_trait_env<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> TraitEnv<'db> {
    TraitEnv::collect(db, view)
}

/// Returns all implementors for the given trait definition.
///
/// Note: this intentionally does **not** pre-filter implementors by unifying with a
/// specific goal instance. Projection-heavy goals (e.g. involving associated type
/// projections) often only become unifiable after normalization, and unification
/// rejects unresolved associated types. The solver normalizes before unifying
/// candidates, so any filtering here must be an over-approximation.
///
/// The implementors are headers; their associated types are not lowered.
/// Lowering `type Space = Inner<P>::Space` proves the bounds of `Inner`'s
/// impl, `P: Pinned`, which looks up this trait's impls again. Consumers lower
/// the associated types they read, one binding at a time.
pub(crate) fn impls_for_trait_def<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    trait_def: Trait<'db>,
) -> &'db Vec<ImplementorId<'db>> {
    &impls_for_trait_def_with_evidence(db, view, trait_def).0
}

#[salsa::tracked(
    cycle_initial = impls_for_trait_def_cycle_initial,
    cycle_fn = impls_for_trait_def_cycle_fn
)]
pub(crate) fn impls_for_trait_def_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    trait_def: Trait<'db>,
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let env = ingot_trait_env(db, view);
    let (mut out, obs) = env.impls_for_trait_with_evidence(db, trait_def);

    if is_std_evm_contract_trait_def(db, trait_def) {
        out.extend(contract_virtual_impls(db, view).iter().copied());
    }

    (out, obs)
}

fn impls_for_trait_def_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _view: crate::hir_def::IngotView<'db>,
    _trait_def: Trait<'db>,
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        Vec::new(),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn impls_for_trait_def_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        Vec<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        Vec<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _view: crate::hir_def::IngotView<'db>,
    _trait_def: Trait<'db>,
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

/// Different nominal heads cannot unify after freshening or saturation.
/// Keep error types and unknown heads for the full unification check.
fn impl_self_ty_may_match<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_ty: TyId<'db>,
    ty: TyId<'db>,
) -> bool {
    if impl_ty.has_invalid(db) {
        return true;
    }
    let impl_base = impl_ty.base_ty(db);
    let ty_base = ty.base_ty(db);
    match (impl_base.data(db), ty_base.data(db)) {
        (TyData::TyBase(_), TyData::TyBase(_)) => impl_base == ty_base,
        _ => true,
    }
}

/// Returns possible method providers, including pending receiver matches.
///
/// Method lookup knows both halves of this key for explicitly selected traits
/// (notably operator traits). Intersecting them before completing candidates is
/// important: receiver-only lookup necessarily includes every blanket and
/// otherwise unindexed impl, whose signatures may themselves require method
/// lookup while being lowered.
#[salsa::tracked]
pub(crate) fn method_impls_for_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    trait_def: Option<Trait<'db>>,
    ty: Canonical<TyId<'db>>,
) -> Vec<ImplementorId<'db>> {
    let mut table = UnificationTable::new(db);
    let ty = ty.extract_identity(&mut table);
    impls_matching(
        db,
        view,
        &mut table,
        ty,
        ImplHeader::Method(trait_def),
        || {},
        |_, _, _, _| true,
    )
    .0
    .into_iter()
    .map(|implementor| complete_impl_trait(db, implementor))
    .collect()
}

/// Returns all implementors for the given trait inst, searching across a
/// deterministic set of stage-indexed ingot views.
#[salsa::tracked(
    cycle_initial = impls_for_trait_in_ingots_cycle_initial,
    cycle_fn = impls_for_trait_in_ingots_cycle_fn
)]
pub(crate) fn impls_for_trait_in_ingots_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    primary: crate::hir_def::IngotView<'db>,
    secondary: Option<crate::hir_def::IngotView<'db>>,
    trait_: Canonical<TraitInstId<'db>>,
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut table = UnificationTable::new(db);
    let trait_def = trait_.extract_identity(&mut table).def(db);
    let mut dedup: IndexSet<ImplementorId<'db>> = IndexSet::default();
    let (primary_impls, primary_obs) = impls_for_trait_def_with_evidence(db, primary, trait_def);
    let mut obs = *primary_obs;
    dedup.extend(primary_impls.iter().copied());
    if let Some(secondary) = secondary {
        let (secondary_impls, secondary_obs) =
            impls_for_trait_def_with_evidence(db, secondary, trait_def);
        dedup.extend(secondary_impls.iter().copied());
        obs = obs.union(db, *secondary_obs);
    }
    (dedup.into_iter().collect(), obs)
}

fn impls_for_trait_in_ingots_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _primary: crate::hir_def::IngotView<'db>,
    _secondary: Option<crate::hir_def::IngotView<'db>>,
    _trait_: Canonical<TraitInstId<'db>>,
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        Vec::new(),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn impls_for_trait_in_ingots_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        Vec<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        Vec<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _primary: crate::hir_def::IngotView<'db>,
    _secondary: Option<crate::hir_def::IngotView<'db>>,
    _trait_: Canonical<TraitInstId<'db>>,
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

fn is_std_evm_contract_trait_def<'db>(db: &'db dyn HirAnalysisDb, trait_def: Trait<'db>) -> bool {
    let Some(name) = trait_def.name(db).to_opt() else {
        return false;
    };
    if name.data(db) != "Contract" {
        return false;
    }
    if trait_def.top_mod(db).ingot(db).kind(db) != IngotKind::Std {
        return false;
    }
    true
}

#[salsa::tracked]
fn contract_virtual_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> Vec<ImplementorId<'db>> {
    let Some(contract_trait) = std_evm_contract_trait_def(db, view) else {
        return Vec::new();
    };

    let init_args_ident = IdentId::new(db, "InitArgs".to_string());

    let mut out = Vec::new();
    for top_mod in view.all_modules_at(db) {
        for &contract in top_mod.all_contracts(db).iter() {
            let self_ty = TyId::contract(db, contract);
            let trait_inst = TraitInstId::new_simple(db, contract_trait, vec![self_ty]);

            let init_args_ty = contract.init_args_ty(db);
            let mut types = IndexMap::new();
            types.insert(init_args_ident, init_args_ty);

            let implementor = ImplementorId::new(
                db,
                trait_inst,
                Vec::new(),
                types,
                ImplementorOrigin::VirtualContract(contract),
            );
            out.push(implementor);
        }
    }

    out
}

#[salsa::tracked(returns(copy))]
fn std_evm_contract_trait_def<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> Option<Trait<'db>> {
    use crate::analysis::name_resolution::resolve_path;
    use common::ingot::IngotKind;

    let scope = view.root_mod_at(db).scope();
    let assumptions = PredicateListId::empty_list(db);

    let std_root = if view.ingot(db).kind(db) == IngotKind::Std {
        IdentId::make_ingot(db)
    } else {
        IdentId::new(db, "std".to_string())
    };

    let path = crate::hir_def::PathId::from_ident(db, std_root)
        .push_ident(db, IdentId::new(db, "evm".to_string()))
        .push_ident(db, IdentId::new(db, "Contract".to_string()));

    match resolve_path(db, path, scope, assumptions, false).ok()? {
        crate::analysis::name_resolution::PathRes::Trait(inst) => Some(inst.def(db)),
        _ => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ImplementorOrigin<'db> {
    Hir(ImplTrait<'db>),
    VirtualContract(Contract<'db>),
    Assumption,
    /// A callable value's implementation of its callable traits: a
    /// closure's or a function item's (`ty::closure`).
    Callable,
    /// The compiler's structural implementation of a marker trait
    /// (`ty::clearable`).
    Structural,
}

fn ingot_trait_env_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    view: crate::hir_def::IngotView<'db>,
) -> TraitEnv<'db> {
    // Return an empty trait environment when we detect a cycle
    TraitEnv {
        pending_trait_impls: Vec::new(),
        impls: FxHashMap::default(),
        impls_by_self: FxHashMap::default(),
        unindexed_self_impls: Vec::new(),
        view,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct ResolvedImplInstance<'db> {
    selected: ImplementorId<'db>,
    instantiated: ImplementorId<'db>,
    trait_inst: TraitInstId<'db>,
}

impl<'db> ResolvedImplInstance<'db> {
    /// The implementation `selected`, as `instantiated` for `trait_inst`,
    /// answering `trait_inst`.
    pub(crate) fn new(
        selected: ImplementorId<'db>,
        instantiated: ImplementorId<'db>,
        trait_inst: TraitInstId<'db>,
    ) -> Self {
        Self {
            selected,
            instantiated,
            trait_inst,
        }
    }

    pub fn selected(self) -> ImplementorId<'db> {
        self.selected
    }

    pub(crate) fn instantiated(self) -> ImplementorId<'db> {
        self.instantiated
    }

    pub fn trait_inst(self) -> TraitInstId<'db> {
        self.trait_inst
    }

    pub fn impl_args(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        self.instantiated.params(db)
    }

    pub fn impl_params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        self.selected.params(db)
    }

    /// The trait method `name` of this already-selected impl, called at
    /// `mode`, with the body it runs. Absent when the trait has no such
    /// method.
    ///
    /// The body's generic arguments match the selected implementation for an
    /// explicit method and the resolved trait instance for a default method.
    pub fn method(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
        mode: Option<BorrowKind>,
    ) -> Option<ResolvedMethodInstance<'db>> {
        let implementor = self.selected();
        let declaration = implementor
            .trait_def(db)
            .method_defs(db)
            .get(&name)
            .copied()?;
        let (body, body_args) = if let Some(func) = implementor.method_at(db, name, mode) {
            (Some(func), self.impl_args(db).to_vec())
        } else {
            (
                declaration.body(db).is_some().then_some(declaration),
                self.trait_inst().args(db).to_vec(),
            )
        };
        let (body_to_nominal, effect_pairs) = body.map_or_else(
            || (Vec::new(), Some(Vec::new())),
            |body| {
                if body == declaration {
                    (
                        (0..param_schema(db, body.into(), ParamBasis::Full)
                            .keys(db)
                            .len())
                            .map(Some)
                            .collect(),
                        None,
                    )
                } else {
                    let correspondence = method_param_correspondence(
                        db,
                        body.as_callable(db).expect("selected method is callable"),
                        BodyOwner::func_at(db, body, mode).mode(),
                        declaration
                            .as_callable(db)
                            .expect("trait method is callable"),
                        BodyOwner::func_at(db, declaration, mode).mode(),
                        implementor.trait_inst(db),
                    );
                    (
                        correspondence.body_to_trait_slots.clone(),
                        Some(correspondence.trait_effect_to_body.clone()),
                    )
                }
            },
        );
        Some(ResolvedMethodInstance {
            resolved: self,
            declaration,
            body,
            body_args,
            body_to_nominal,
            effect_pairs,
        })
    }

    pub fn assoc_ty_template(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
    ) -> Option<TyId<'db>> {
        self.selected.assoc_ty(db, name)
    }

    /// The selected implementation's conditions, instantiated for the goal.
    pub(crate) fn instantiated_constraints(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> PredicateListId<'db> {
        self.instantiated.constraints(db)
    }

    pub fn instantiated_assoc_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
    ) -> Option<TyId<'db>> {
        self.instantiated.assoc_ty(db, name)
    }
}

impl<'db> TyFoldable<'db> for ResolvedImplInstance<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            selected: self.selected,
            instantiated: self.instantiated.fold_with(db, folder),
            trait_inst: self.trait_inst.fold_with(db, folder),
        }
    }
}

impl<'db> TyVisitable<'db> for ResolvedImplInstance<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.instantiated.visit_with(visitor);
        self.trait_inst.visit_with(visitor);
    }
}

pub(crate) fn instantiate_selected_impl_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    selected: ImplementorId<'db>,
    inst: TraitInstId<'db>,
) -> (
    Option<ResolvedImplInstance<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if matches!(selected.origin(db), ImplementorOrigin::Assumption) {
        return (
            Some(ResolvedImplInstance {
                selected,
                instantiated: selected,
                trait_inst: inst,
            }),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }

    // The selection proved the goal's associated-type bindings, which only
    // normalization relates to the implementation's; its arguments follow
    // from the trait's.
    let mut table = UnificationTable::new(db);
    let instantiated = table.instantiate_with_fresh_vars(selected);
    for (&impl_arg, &arg) in instantiated
        .trait_inst(db)
        .args(db)
        .iter()
        .zip(inst.args(db))
    {
        if table.unify(impl_arg, arg).is_err() {
            return (None, table.take_observations());
        }
    }
    let resolved = ResolvedImplInstance {
        selected,
        instantiated: instantiated.fold_with(db, &mut table),
        trait_inst: inst.fold_with(db, &mut table),
    };
    (Some(resolved), table.take_observations())
}

pub(crate) fn resolve_trait_impl_instance<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
) -> Selection<ResolvedImplInstance<'db>> {
    resolve_trait_impl_instance_with_observations(db, solve_cx, inst).0
}

pub(crate) fn resolve_trait_impl_instance_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
) -> (
    Selection<ResolvedImplInstance<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (detailed, obs) = resolve_trait_impl_instance_detailed_query(db, solve_cx, inst);
    let selection = match detailed {
        DetailedImplSelection::Unique(resolved) => Selection::Unique(resolved),
        DetailedImplSelection::Ambiguous | DetailedImplSelection::Incomplete(_) => {
            Selection::Ambiguous(IndexSet::new())
        }
        DetailedImplSelection::PendingDependency(reason) => Selection::PendingDependency(reason),
        DetailedImplSelection::MappingFailed(_) | DetailedImplSelection::NotFound => {
            Selection::NotFound
        }
    };
    (selection, obs)
}

pub(crate) fn resolve_trait_impl_instance_detailed_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
) -> (
    DetailedImplSelection<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    resolve_trait_impl_instance_detailed_query(db, solve_cx, inst)
}

/// An implementation selection preserving incomplete solver stops and mapping
/// failures separately from ambiguity or absence.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum DetailedImplSelection<'db> {
    PendingDependency(super::trait_resolution::PendingReason),
    Unique(ResolvedImplInstance<'db>),
    Ambiguous,
    Incomplete(super::trait_resolution::TraitSolveCompletion),
    MappingFailed(ImplementorId<'db>),
    NotFound,
}

/// Call sites and method checks select the same implementations repeatedly.
#[salsa::tracked(
    returns(copy),
    cycle_initial = resolve_trait_impl_instance_cycle_initial,
    cycle_fn = resolve_trait_impl_instance_cycle_fn
)]
fn resolve_trait_impl_instance_detailed_query<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
) -> (
    DetailedImplSelection<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    use super::trait_resolution::DetailedSelection;
    let assumptions = solve_cx.assumptions();
    let norm_scope = solve_cx.normalization_scope_for_trait_inst(db, inst);
    let (inst, norm_obs) = normalize_trait_inst_preserving_validity_with_observations(
        db,
        inst,
        norm_scope,
        assumptions,
    );
    let (selected, sel_obs) = solve_cx.select_impl_detailed_with_observations(db, inst);
    let mut obs = norm_obs.union(db, sel_obs);
    let resolved = match selected {
        // A unique proof can still bind a caller's inference variables.
        // Instance construction has no caller table to commit those bindings.
        DetailedSelection::Unique(_)
            if super::visitor::collect_flags(db, inst)
                .contains(super::ty_def::TyFlags::HAS_VAR) =>
        {
            DetailedImplSelection::Ambiguous
        }
        DetailedSelection::Unique(selected) => {
            let (resolved, resolve_obs) = resolve_selected_impl_instance(db, selected, inst);
            obs = obs.union(db, resolve_obs);
            resolved
        }
        // There is deliberately no resolved instance for a non-unique
        // selection. Re-unifying each candidate would both fabricate evidence
        // the caller must not consume and attempt to fold inference variables
        // owned by the caller through a fresh local table.
        DetailedSelection::Ambiguous(_) => DetailedImplSelection::Ambiguous,
        DetailedSelection::Incomplete { completion, .. } => {
            DetailedImplSelection::Incomplete(completion)
        }
        DetailedSelection::PendingDependency(reason) => {
            DetailedImplSelection::PendingDependency(reason)
        }
        DetailedSelection::NotFound => DetailedImplSelection::NotFound,
    };
    (resolved, obs)
}

fn resolve_selected_impl_instance<'db>(
    db: &'db dyn HirAnalysisDb,
    selected: ImplementorId<'db>,
    inst: TraitInstId<'db>,
) -> (
    DetailedImplSelection<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (completed, mut obs) = complete_selected_impl_with_observations(db, selected);
    let Some(completed) = completed else {
        return (DetailedImplSelection::MappingFailed(selected), obs);
    };
    let (resolved, inst_obs) = instantiate_selected_impl_with_observations(db, completed, inst);
    obs = obs.union(db, inst_obs);
    let selection = resolved.map_or(
        DetailedImplSelection::MappingFailed(selected),
        DetailedImplSelection::Unique,
    );
    (selection, obs)
}

/// A selection that needs itself does not hold. Normalizing a goal under the
/// selection can name a constant of the impl being selected, such as
/// `T: Gate<Foo<T>::N>` while selecting `Foo<T>: Size`; that constant has no
/// value until the selection holds without it.
fn resolve_trait_impl_instance_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _solve_cx: TraitSolveCx<'db>,
    _inst: TraitInstId<'db>,
) -> (
    DetailedImplSelection<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        DetailedImplSelection::NotFound,
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn resolve_trait_impl_instance_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        DetailedImplSelection<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        DetailedImplSelection<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _solve_cx: TraitSolveCx<'db>,
    _inst: TraitInstId<'db>,
) -> (
    DetailedImplSelection<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

/// A selected method retains the proof origin and the nominal trait reference.
/// A trait default body selected through an assumption remains generic-bound
/// dispatch until a concrete implementation is chosen.
#[derive(Debug, Clone)]
pub struct ResolvedMethodInstance<'db> {
    resolved: ResolvedImplInstance<'db>,
    declaration: Func<'db>,
    body: Option<Func<'db>>,
    body_args: Vec<TyId<'db>>,
    body_to_nominal: Vec<Option<usize>>,
    /// The declaration's effects paired with the body's, absent when the body
    /// is the declaration.
    effect_pairs: Option<Vec<(usize, usize)>>,
}

#[derive(Debug, Clone)]
pub enum MethodArgMapError<'db> {
    MissingBody,
    NominalArity {
        expected: usize,
        given: usize,
    },
    SelectedPrefixArity {
        expected: usize,
        given: usize,
    },
    MissingNominalRole(ParamKey<'db>),
    MissingEffectRole(usize),
    MissingProviderRole(u32),
    InconsistentProviderRole {
        nominal: u32,
        first: u32,
        second: u32,
    },
    SignatureArity {
        func: Func<'db>,
        expected_generics: usize,
        given_generics: usize,
        declared_inputs: usize,
        parameter_inputs: usize,
    },
    /// A spread instantiated with a shape that lists no parameters.
    SpreadNotListed {
        func: Func<'db>,
        shape: TyId<'db>,
    },
    SignatureMismatch {
        nominal: Func<'db>,
        body: Func<'db>,
        nominal_args: Vec<TyId<'db>>,
        body_args: Vec<TyId<'db>>,
        evidence: PredicateListId<'db>,
        nominal_signature: String,
        body_signature: String,
    },
}

impl<'db> ResolvedMethodInstance<'db> {
    pub fn resolved(&self) -> ResolvedImplInstance<'db> {
        self.resolved
    }

    pub fn body(&self) -> Option<Func<'db>> {
        self.body
    }

    pub fn body_args(&self) -> &[TyId<'db>] {
        &self.body_args
    }

    pub fn effect_pairs(&self) -> Option<&[(usize, usize)]> {
        self.effect_pairs.as_deref()
    }

    pub fn origin(&self, db: &'db dyn HirAnalysisDb) -> ImplementorOrigin<'db> {
        self.resolved.selected().origin(db)
    }

    /// Rebase an already-completed nominal method instance into the selected
    /// body schema. Inherited values come from implementation selection; the
    /// method's own and hidden slots are matched by structural role.
    pub fn complete_body_args(
        &self,
        db: &'db dyn HirAnalysisDb,
        nominal_args: &[TyId<'db>],
    ) -> Result<CompleteSubst<'db>, MethodArgMapError<'db>> {
        let body = self.body.ok_or(MethodArgMapError::MissingBody)?;
        let nominal_schema = param_schema(db, self.declaration.into(), ParamBasis::Full);
        if nominal_args.len() != nominal_schema.keys(db).len() {
            return Err(MethodArgMapError::NominalArity {
                expected: nominal_schema.keys(db).len(),
                given: nominal_args.len(),
            });
        }
        let body_schema = param_schema(db, body.into(), ParamBasis::Full);
        let inherited_len = GenericParamOwner::Func(body)
            .parent(db)
            .map_or(0, |parent| {
                param_schema(db, parent, ParamBasis::Full).keys(db).len()
            });
        if self.body_args.len() != inherited_len {
            return Err(MethodArgMapError::SelectedPrefixArity {
                expected: inherited_len,
                given: self.body_args.len(),
            });
        }

        let domain = ParamDomainId::full(db, body_schema);
        let mut args = PartialSubst::new(db, domain);
        for (slot, &arg) in self.body_args.iter().enumerate() {
            args.bind(db, body_schema.keys(db)[slot], arg)
                .expect("selected inherited parameter key");
        }
        for (body_slot, &key) in body_schema.keys(db).iter().enumerate().skip(inherited_len) {
            if let Some(nominal_slot) = self.body_to_nominal.get(body_slot).copied().flatten() {
                args.bind(db, key, nominal_args[nominal_slot])
                    .expect("selected nominal parameter key");
            } else if !matches!(key, ParamKey::EffectProvider { func, effect_idx }
                    if func.effect_from_row(db, effect_idx))
            {
                return Err(MethodArgMapError::MissingNominalRole(key));
            }
        }
        // The call provides the effects of an implementation's rows, so their
        // provider slots keep their body formals.
        Ok(args.residualize(db))
    }
}

/// Returns proven implementations and reports possible alternatives separately.
pub(crate) fn impls_for_ty_with_satisfied_constraints_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    ty: Canonical<TyId<'db>>,
    assumptions: PredicateListId<'db>,
    declares_member: impl Fn(Trait<'db>) -> bool,
    report_blocked: impl FnOnce(),
    mut report_pending: impl FnMut(ImplementorId<'db>, Option<TraitInstId<'db>>),
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut table = UnificationTable::new(db);
    let ty = ty.extract_identity(&mut table);
    let solve_cx =
        TraitSolveCx::new(db, view.root_mod_at(db).scope()).with_assumptions(assumptions);
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let (matched, header_obs) = impls_matching(
        db,
        view,
        &mut table,
        ty,
        ImplHeader::SelfTy,
        report_blocked,
        |table, source, inst, pending_header| {
            if !declares_member(inst.trait_def(db)) {
                return false;
            }
            if let ImplementorOrigin::Hir(impl_trait) = source.origin(db) {
                obs = obs.union(
                    db,
                    super::trait_resolution::constraint::candidate_bounds_observations(
                        db,
                        impl_trait.into(),
                    ),
                );
            }
            let mut pending = pending_header
                || inst.pending_dependency(db).is_some()
                || super::visitor::pending_reason(db, inst.trait_(db)).is_some();
            let mut requires_confirmation = false;
            for &constraint in inst.constraints(db).list(db) {
                let (sat, sat_obs) = super::trait_resolution::is_goal_satisfiable_with_evidence(
                    db,
                    solve_cx,
                    constraint.fold_with(db, table),
                );
                obs = obs.union(db, sat_obs);
                match sat {
                    GoalSatisfiability::Satisfied(_) => {}
                    GoalSatisfiability::PendingDependency(_) => pending = true,
                    GoalSatisfiability::NeedsConfirmation { .. } => requires_confirmation = true,
                    _ => return false,
                }
            }
            if pending {
                let application = inst.trait_(db).with_self_ty(db, ty).fold_with(db, table);
                report_pending(
                    source,
                    application.has_fixed_inputs(db).then_some(application),
                );
            }
            !pending && !requires_confirmation
        },
    );
    (
        matched,
        obs.union(db, header_obs)
            .union(db, table.take_observations()),
    )
}

/// What the header of an impl must match besides its self type.
#[derive(Clone, Copy)]
enum ImplHeader<'db> {
    /// Any trait.
    SelfTy,
    /// Method lookup may also restrict the trait.
    Method(Option<Trait<'db>>),
}

/// The implementors in `view` whose header matches `ty` and `header`, and
/// that `applies` accepts, given each instantiated in `table`. Every impl
/// lookup by header is this one: nothing is proved unless `applies` proves it.
fn impls_matching<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    table: &mut UnificationTable<'db>,
    ty: TyId<'db>,
    header: ImplHeader<'db>,
    report_blocked: impl FnOnce(),
    mut applies: impl FnMut(
        &mut UnificationTable<'db>,
        ImplementorId<'db>,
        ImplementorId<'db>,
        bool,
    ) -> bool,
) -> (
    Vec<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if ty.has_invalid(db) {
        report_blocked();
        return (
            vec![],
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    if ty.base_ty(db).is_never(db) {
        return (
            vec![],
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    let trait_def = match header {
        ImplHeader::SelfTy => None,
        ImplHeader::Method(trait_def) => trait_def,
    };
    let env = ingot_trait_env(db, view);
    let (mut raw_impls, header_obs) = match trait_def {
        Some(trait_def) => {
            let (impls, obs) = env.impls_for_trait_with_evidence(db, trait_def);
            (impls, obs)
        }
        None => env.impls_for_self_key_with_evidence(db, ty.base_ty(db)),
    };

    if ty.as_contract(db).is_some()
        && trait_def.is_none_or(|trait_def| is_std_evm_contract_trait_def(db, trait_def))
    {
        raw_impls.extend(contract_virtual_impls(db, view).iter().copied());
    }

    let matched = raw_impls
        .into_iter()
        .filter(|impl_| {
            if !impl_self_ty_may_match(db, impl_.self_ty(db), ty) {
                return false;
            }
            let snapshot = table.snapshot();
            let inst = table.instantiate_with_fresh_vars(*impl_);
            let matches = match header_unifies(db, table, inst, ty) {
                Ok(()) => applies(table, *impl_, inst, false),
                Err(super::unify::UnificationError::PendingDependency) => {
                    applies(table, *impl_, inst, true)
                }
                Err(_) => false,
            };
            table.rollback_to(snapshot);
            matches
        })
        .collect();
    (matched, header_obs)
}

/// Unifies the header of `inst`, an instantiated implementor, with `ty`.
fn header_unifies<'db>(
    db: &'db dyn HirAnalysisDb,
    table: &mut UnificationTable<'db>,
    inst: ImplementorId<'db>,
    ty: TyId<'db>,
) -> Result<(), super::unify::UnificationError> {
    let impl_ty = table.instantiate_to_term(inst.self_ty(db));
    let ty = table.instantiate_to_term(ty);
    if impl_ty.has_pending(db) || ty.has_pending(db) {
        table.probe_partial_match(impl_ty, ty)
    } else {
        table.unify(impl_ty, ty)
    }
}

/// Returns all implementors for the given `ty`.
#[salsa::tracked]
pub(crate) fn impls_for_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    ty: Canonical<TyId<'db>>,
) -> Vec<ImplementorId<'db>> {
    let mut table = UnificationTable::new(db);
    let ty = ty.extract_identity(&mut table);
    impls_matching(
        db,
        view,
        &mut table,
        ty,
        ImplHeader::SelfTy,
        || {},
        |_, _, _, pending| !pending,
    )
    .0
    .into_iter()
    .map(|implementor| complete_impl_trait(db, implementor))
    .collect()
}

/// Returns the selected body, its declared template type, and the checked
/// substitution over the body's owner. Explicit impl bodies use impl
/// arguments; inherited defaults use trait arguments.
///
/// An inherited default is inferred as the trait checks it, against its
/// declared type over the trait's parameters, when that check passes. Its
/// declaration check defers a mismatch with a parameter (`const D: Self::X =
/// 1`: an integer is no `Self::X`) to each selection. Such a default is
/// inferred against the declared type as the selection, normalized in its
/// context, gives it, if that names no parameter and no inference variable:
/// `u256` where `X = u256`. The body's own types stay over the trait's
/// parameters, and the substitution instantiates them once.
pub fn assoc_const_body_template_for_trait_inst<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: TraitInstId<'db>,
    const_name: IdentId<'db>,
) -> Option<(Body<'db>, TyId<'db>, CompleteSubst<'db>)> {
    let resolved = match resolve_trait_impl_instance(db, solve_cx, inst) {
        Selection::Unique(resolved) => resolved,
        Selection::Ambiguous(_ambiguous) => return None,
        Selection::PendingDependency(_) | Selection::NotFound => return None,
    };
    selected_assoc_const_body_template(db, solve_cx, resolved, const_name)
}

pub(crate) fn selected_assoc_const_body_template<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    resolved: ResolvedImplInstance<'db>,
    const_name: IdentId<'db>,
) -> Option<(Body<'db>, TyId<'db>, CompleteSubst<'db>)> {
    if resolved.selected().is_pending_derive(db) {
        return None;
    }
    let explicit = match resolved.selected().origin(db) {
        ImplementorOrigin::Hir(impl_trait) => impl_trait
            .assoc_consts(db)
            .into_iter()
            .find(|constant| constant.name(db) == Some(const_name))
            .and_then(|constant| {
                Some((
                    constant.value_body(db)?,
                    constant.ty(db)?,
                    CompleteSubst::for_owner(
                        db,
                        impl_trait.into(),
                        resolved.impl_args(db).to_vec(),
                    )
                    .ok()?,
                ))
            }),
        ImplementorOrigin::VirtualContract(_)
        | ImplementorOrigin::Callable
        | ImplementorOrigin::Structural => None,
        ImplementorOrigin::Assumption => return None,
    };
    explicit.or_else(|| {
        let inst = resolved.trait_inst();
        let trait_ = inst.def(db);
        let constant = trait_.const_(db, const_name)?;
        let body = constant.default_body(db)?;
        let declared = constant.ty(db)?;
        let owner = BodyOwner::AnonConstBody {
            body,
            expected: declared,
        };
        let ty = if !(declared.has_param(db) || declared.has_projection(db))
            || !infer_body(db, owner)
                .0
                .iter()
                .any(|diag| diag_depends_on_param_instantiation(db, diag))
        {
            declared
        } else {
            let selected = normalize_ty(
                db,
                constant.ty_binder(db)?.instantiate(db, inst.args(db)),
                solve_cx.normalization_scope_for_trait_inst(db, inst),
                solve_cx.assumptions(),
            );
            if selected.has_param(db) || selected.has_var(db) {
                return None;
            }
            selected
        };
        Some((
            body,
            ty,
            CompleteSubst::for_owner(db, trait_.into(), inst.args(db).to_vec()).ok()?,
        ))
    })
}

/// Represents the trait environment of an ingot, which maintain all trait
/// implementors which can be used in the ingot.
#[derive(Debug, PartialEq, Eq, Clone, SalsaValue)]
pub(crate) struct TraitEnv<'db> {
    pub(crate) pending_trait_impls: Vec<ImplTrait<'db>>,
    /// Syntax-only impl candidates grouped by trait definition.
    pub(crate) impls: FxHashMap<Trait<'db>, Vec<ImplTrait<'db>>>,

    /// Syntax-only impl candidates grouped by their nominal self-type root.
    impls_by_self: FxHashMap<ImplSelfKey<'db>, Vec<ImplTrait<'db>>>,

    /// Blanket, alias-rooted, projection-rooted, or otherwise unindexable impls
    /// that must be considered for every receiver type.
    unindexed_self_impls: Vec<ImplTrait<'db>>,

    view: crate::hir_def::IngotView<'db>,
}

impl<'db> TraitEnv<'db> {
    fn collect(db: &'db dyn HirAnalysisDb, view: crate::hir_def::IngotView<'db>) -> Self {
        let mut impls: FxHashMap<Trait<'db>, Vec<ImplTrait<'db>>> = FxHashMap::default();
        let mut impls_by_self: FxHashMap<ImplSelfKey<'db>, Vec<ImplTrait<'db>>> =
            FxHashMap::default();
        let mut pending_trait_impls = Vec::new();
        let mut unindexed_self_impls = Vec::new();

        for impl_map in view
            .resolved_external_ingots_at(db)
            .iter()
            .map(|(_, external)| collect_trait_impls(db, *external))
            .chain(std::iter::once(collect_trait_impls(db, view)))
        {
            // Raw collection is syntax-only. Candidate lookup performs semantic
            // lowering after this environment has been fully assembled.
            for (trait_def, implementors) in &impl_map.by_trait {
                impls
                    .entry(*trait_def)
                    .or_default()
                    .extend(implementors.iter().copied());
            }
            for (self_key, implementors) in &impl_map.by_self {
                impls_by_self
                    .entry(*self_key)
                    .or_default()
                    .extend(implementors.iter().copied());
            }
            pending_trait_impls.extend(impl_map.pending_trait_impls.iter().copied());
            unindexed_self_impls.extend(impl_map.unindexed_self.iter().copied());
        }

        Self {
            impls,
            impls_by_self,
            pending_trait_impls,
            unindexed_self_impls,
            view,
        }
    }

    fn impls_for_self_key_with_evidence(
        &self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
    ) -> (
        Vec<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let key = match ty.data(db) {
            TyData::TyBase(TyBase::Prim(prim)) => Some(ImplSelfKey::Prim(*prim)),
            TyData::TyBase(TyBase::Adt(adt)) => Some(ImplSelfKey::Item(adt.scope(db))),
            TyData::TyBase(TyBase::Contract(contract)) => Some(ImplSelfKey::Item(contract.scope())),
            _ => None,
        };
        let mut out = Vec::new();
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        for impl_trait in key
            .and_then(|key| self.impls_by_self.get(&key))
            .into_iter()
            .flatten()
            .chain(&self.unindexed_self_impls)
        {
            let (header, impl_obs) =
                super::trait_lower::lower_impl_trait_header_with_evidence(db, *impl_trait);
            obs = obs.union(db, impl_obs);
            if let Some(header) = header {
                out.push(header);
            }
        }
        (out, obs)
    }

    fn impls_for_trait_with_evidence(
        &self,
        db: &'db dyn HirAnalysisDb,
        trait_def: Trait<'db>,
    ) -> (
        Vec<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut out = Vec::new();
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        if let Some(impls) = self.impls.get(&trait_def) {
            for impl_trait in impls {
                let (header, impl_obs) =
                    super::trait_lower::lower_impl_trait_header_with_evidence(db, *impl_trait);
                obs = obs.union(db, impl_obs);
                if let Some(header) = header {
                    out.push(header);
                }
            }
        }
        (out, obs)
    }
}

/// Represents a slim, internal view of a trait impl, derived from an
/// `ImplTrait` item and its lowered trait instance.
#[salsa::interned]
#[derive(Debug, PartialOrd, Ord)]
pub struct ImplementorId<'db> {
    /// The trait instance that this impl realizes.
    #[returns(copy)]
    pub(crate) trait_: TraitInstId<'db>,

    /// The type parameters of this implementor.
    pub(crate) params: Vec<TyId<'db>>,

    pub(crate) types: IndexMap<IdentId<'db>, TyId<'db>>,

    #[returns(copy)]
    pub(crate) origin: ImplementorOrigin<'db>,
}

impl<'db> ImplementorId<'db> {
    pub(crate) fn assumption(db: &'db dyn HirAnalysisDb, inst: TraitInstId<'db>) -> Self {
        ImplementorId::new(
            db,
            inst,
            Vec::new(),
            IndexMap::new(),
            ImplementorOrigin::Assumption,
        )
    }

    pub(crate) fn is_pending_derive(self, db: &'db dyn HirAnalysisDb) -> bool {
        matches!(self.origin(db), ImplementorOrigin::Hir(item) if item.is_pending_derive(db))
    }

    pub(crate) fn pending_dependency(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Option<super::trait_resolution::PendingReason> {
        if self.is_pending_derive(db) {
            Some(super::trait_resolution::PendingReason::Derive)
        } else if let ImplementorOrigin::Hir(item) = self.origin(db) {
            super::trait_resolution::constraint::candidate_bounds_pending(db, item.into())
        } else {
            None
        }
    }

    pub(crate) fn hir_impl_trait(self, db: &'db dyn HirAnalysisDb) -> ImplTrait<'db> {
        match self.origin(db) {
            ImplementorOrigin::Hir(impl_trait) => impl_trait,
            ImplementorOrigin::VirtualContract(contract) => panic!(
                "requested HIR impl-trait for virtual implementor (contract={})",
                contract
                    .name(db)
                    .to_opt()
                    .map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string())
            ),
            ImplementorOrigin::Assumption => {
                panic!("requested HIR impl-trait for assumption-based implementor")
            }
            ImplementorOrigin::Callable => {
                panic!("requested HIR impl-trait for a callable value's builtin implementor")
            }
            ImplementorOrigin::Structural => {
                panic!("requested HIR impl-trait for a structural builtin implementor")
            }
        }
    }

    /// Associated type defined in this impl, if any.
    pub(crate) fn assoc_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
    ) -> Option<TyId<'db>> {
        self.types(db).get(&name).copied()
    }

    /// Trait definition implemented by this impl.
    pub(crate) fn trait_def(self, db: &'db dyn HirAnalysisDb) -> Trait<'db> {
        self.trait_(db).def(db)
    }

    /// Semantic self type of this impl.
    pub(crate) fn self_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.trait_(db).self_ty(db)
    }

    /// Trait instance realized by this impl, including its associated type definitions.
    pub(crate) fn trait_inst(self, db: &'db dyn HirAnalysisDb) -> TraitInstId<'db> {
        let trait_inst = self.trait_(db);
        if self.types(db).is_empty() {
            return trait_inst;
        }

        let mut assoc_type_bindings = trait_inst.assoc_type_bindings(db).clone();
        for (name, ty) in self.types(db) {
            assoc_type_bindings.insert(AssocBinding::of(*name), *ty);
        }

        TraitInstId::new(
            db,
            trait_inst.def(db),
            trait_inst.args(db).to_vec(),
            assoc_type_bindings,
            trait_inst.mode(db),
        )
    }

    /// Returns the constraints that the implementor requires when the
    /// implementation is selected.
    pub(crate) fn constraints(self, db: &'db dyn HirAnalysisDb) -> PredicateListId<'db> {
        match self.origin(db) {
            ImplementorOrigin::Hir(impl_trait) => {
                collect_candidate_constraints(db, impl_trait.into())
                    .instantiate(db, self.params(db))
            }
            ImplementorOrigin::VirtualContract(_)
            | ImplementorOrigin::Assumption
            | ImplementorOrigin::Callable
            | ImplementorOrigin::Structural => PredicateListId::empty_list(db),
        }
    }

    /// Method map for this impl, keyed by name: for a method with one body
    /// per mode, its `ref` body.
    pub(crate) fn methods(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> &'db IndexMap<IdentId<'db>, Func<'db>> {
        &collect_implementor_methods(db, self).methods
    }

    /// The impl's body of the method `name` at `mode`: the `mut` body of a
    /// method with one body per mode at `mut`, and its method otherwise.
    pub(crate) fn method_at(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
        mode: Option<BorrowKind>,
    ) -> Option<Func<'db>> {
        let methods = collect_implementor_methods(db, self);
        mode.filter(|&mode| mode == BorrowKind::Mut)
            .and_then(|_| methods.mut_bodies.get(&name))
            .or_else(|| methods.methods.get(&name))
            .copied()
    }

    /// Whether the implementation gives the trait's `mut?` method `trait_m`,
    /// named `name`, its `mut` mode: by a `mut?` method, a `mut` body, or
    /// the trait method's default body.
    fn gives_mut_mode(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
        trait_m: Func<'db>,
    ) -> bool {
        let methods = collect_implementor_methods(db, self);
        methods.mut_bodies.contains_key(&name)
            || methods
                .methods
                .get(&name)
                .map_or(trait_m.body(db).is_some(), |method| method.is_maybe_mut(db))
    }

    /// Whether the implementation gives the trait's `mut?` methods their
    /// `mut` modes, so `T: mut Trait` holds by it under its `mut?` bounds:
    /// each such method is `mut?` or keeps its `mut?` default body. A
    /// compiler-made implementor's trait has no `mut?` methods.
    pub(crate) fn gives_mut(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.trait_def(db)
            .method_defs(db)
            .iter()
            .filter(|(_, method)| method.is_maybe_mut(db))
            .all(|(&name, &method)| self.gives_mut_mode(db, name, method))
    }

    /// Compare impl methods vs. trait methods and report missing/mismatched ones.
    pub(crate) fn diags_method_conformance(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<TyDiagCollection<'db>> {
        if !matches!(self.origin(db), ImplementorOrigin::Hir(_)) {
            return Vec::new();
        }
        let mut diags = vec![];
        let impl_methods = self.methods(db);
        let hir_trait = self.trait_def(db);
        let trait_methods = self.trait_def(db).method_defs(db);
        let mut required_methods: IndexSet<_> = trait_methods
            .iter()
            .filter_map(|(name, &trait_method)| trait_method.body(db).is_none().then_some(*name))
            .collect();

        let methods = collect_implementor_methods(db, self);
        for (first, other) in &methods.conflicts {
            diags.push(
                ImplDiag::ConflictMethodImpl {
                    primary: other.as_callable(db).unwrap(),
                    conflict_with: first.as_callable(db).unwrap(),
                }
                .into(),
            );
        }
        for (name, impl_m) in impl_methods {
            let Some(trait_m) = trait_methods.get(name) else {
                diags.push(
                    ImplDiag::MethodNotDefinedInTrait {
                        primary: self.hir_impl_trait(db).span().trait_ref().into(),
                        method_name: *name,
                        trait_: hir_trait,
                    }
                    .into(),
                );
                continue;
            };
            let trait_m = trait_m.as_callable(db).unwrap();
            compare_impl_method(
                db,
                impl_m.as_callable(db).unwrap(),
                trait_m,
                self.trait_inst(db),
                BorrowKind::Ref,
                &mut diags,
            );
            if let Some(mut_body) = methods.mut_bodies.get(name) {
                compare_impl_method(
                    db,
                    mut_body.as_callable(db).unwrap(),
                    trait_m,
                    self.trait_inst(db),
                    BorrowKind::Mut,
                    &mut diags,
                );
            }
            required_methods.remove(name);
        }

        // Either every `mut?` method of the trait has its `mut` mode here, or
        // none has.
        let modes: Vec<_> = trait_methods
            .iter()
            .filter(|(_, method)| method.is_maybe_mut(db))
            .map(|(&name, &method)| (name, self.gives_mut_mode(db, name, method)))
            .collect();
        if let Some(&(given, _)) = modes.iter().find(|(_, gives)| *gives)
            && let Some(&(missing, _)) = modes.iter().find(|(_, gives)| !gives)
        {
            diags.push(
                ImplDiag::PartialMutImpl {
                    primary: self.hir_impl_trait(db).span().trait_ref().into(),
                    given,
                    missing,
                }
                .into(),
            );
        }

        if !required_methods.is_empty() {
            diags.push(
                ImplDiag::NotAllTraitItemsImplemented {
                    primary: self.hir_impl_trait(db).span().ty().into(),
                    not_implemented: required_methods.into_iter().collect(),
                }
                .into(),
            );
        }

        diags
    }
}

/// Returns `true` if the given two implementors conflict.
///
/// This mirrors the legacy `Implementor`-based semantics:
/// - instantiate both implementors with fresh vars and unify them;
/// - then check that the merged constraints are satisfiable.
pub(crate) fn does_impl_trait_conflict<'db>(
    db: &'db dyn HirAnalysisDb,
    a: ImplementorId<'db>,
    b: ImplementorId<'db>,
) -> bool {
    let mut table = UnificationTable::new(db);
    let a = table.instantiate_with_fresh_vars(a);
    let b = table.instantiate_with_fresh_vars(b);

    if table.unify(a, b).is_err() {
        return false;
    }

    let a_constraints = a.constraints(db);
    let b_constraints = b.constraints(db);

    if a_constraints.is_empty(db) && b_constraints.is_empty(db) {
        return true;
    }

    // Check if all constraints from both implementations would be satisfiable
    // when the types are unified.
    let merged_constraints = a_constraints.merge(db, b_constraints);
    let solve_cx = TraitSolveCx::new(db, a.trait_def(db).scope())
        .with_assumptions(PredicateListId::empty_list(db));

    for &constraint in merged_constraints.list(db) {
        let constraint = constraint.fold_with(db, &mut table);

        match is_goal_satisfiable(db, solve_cx, constraint) {
            GoalSatisfiability::UnSat(_) | GoalSatisfiability::ContainsInvalid => {
                return false;
            }
            _ => {
                // Constraint is satisfiable or needs more information, continue checking.
            }
        }
    }

    true
}

/// The positional identity of a trait application. Associated equalities live
/// in predicates and resolution evidence, not in a projection's identity.
#[salsa::interned]
#[derive(Debug)]
pub struct TraitRefId<'db> {
    #[returns(copy)]
    pub key: Trait<'db>,
    pub args: Vec<TyId<'db>>,
}

impl<'db> TraitRefId<'db> {
    pub fn def(self, db: &'db dyn HirAnalysisDb) -> Trait<'db> {
        self.key(db)
    }

    pub fn self_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.args(db)[0]
    }

    pub fn as_predicate(self, db: &'db dyn HirAnalysisDb) -> TraitInstId<'db> {
        TraitInstId::new_simple(db, self.def(db), self.args(db).to_vec())
    }

    pub fn project_assoc_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
    ) -> Option<TyId<'db>> {
        self.def(db)
            .assoc_ty(db, name)
            .map(|_| TyId::assoc_ty(db, self, name))
    }
}

/// What an associated equality binds: an associated type, or an associated
/// shape, at one mode (`Step<ref> = ref u256`) or at every mode as an impl
/// gives it (`shape Step = mut? u256`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub struct AssocBinding<'db> {
    pub name: IdentId<'db>,
    pub mode: Option<ShapeMode>,
}

impl<'db> AssocBinding<'db> {
    /// The binding of the associated type `name`, or of the associated shape
    /// `name` at every mode.
    pub fn of(name: IdentId<'db>) -> Self {
        Self { name, mode: None }
    }

    /// The order equalities are compared in: by name, then mode.
    pub fn canonical_cmp(&self, db: &'db dyn HirAnalysisDb, other: &Self) -> std::cmp::Ordering {
        (self.name.data(db), self.mode).cmp(&(other.name.data(db), other.mode))
    }

    pub fn pretty_print(self, db: &'db dyn HirAnalysisDb) -> String {
        let mode = match self.mode {
            Some(ShapeMode::Ref) => "<ref>",
            Some(ShapeMode::Mut) => "<mut>",
            Some(ShapeMode::Inherit) | None => "",
        };
        format!("{}{mode}", self.name.data(db))
    }
}

/// A trait predicate, including associated equality evidence when present.
#[salsa::interned]
#[derive(Debug, PartialOrd, Ord)]
pub struct TraitInstId<'db> {
    #[returns(copy)]
    pub key: Trait<'db>,
    /// Regular type and const parameters: [Self, ExplicitTypeParam1, ..., ExplicitConstParamN]
    pub args: Vec<TyId<'db>>,

    /// Associated equalities specified by user, eg `Iterator<Item=i32>` or
    /// `Driver<Step<ref> = ref u256>`
    pub assoc_type_bindings: IndexMap<AssocBinding<'db>, TyId<'db>>,

    /// The modes the predicate grants the trait's `mut?` methods at:
    /// `T: Trait` grants `ref`, `T: mut Trait` both. `mut?` (`T: mut? Trait`)
    /// is `mut` where the item it bounds is used at `mut`, and stands only
    /// in an item's declared bounds.
    #[returns(copy)]
    pub mode: ModeMarker,
}

impl<'db> TraitInstId<'db> {
    pub fn def(self, db: &'db dyn HirAnalysisDb) -> Trait<'db> {
        self.key(db)
    }

    pub fn new_simple(db: &'db dyn HirAnalysisDb, def: Trait<'db>, args: Vec<TyId<'db>>) -> Self {
        Self::new(db, def, args, IndexMap::new(), ModeMarker::None)
    }

    /// A fixed trait application can have at most one implementation in
    /// any coherent completion. Include Self, the other arguments and
    /// associated equalities, before any inference from a candidate.
    /// The never type is closed but unifies with other types, even as
    /// the argument of a constructor.
    pub(crate) fn has_fixed_inputs(self, db: &'db dyn HirAnalysisDb) -> bool {
        use super::ty_def::TyFlags;
        self.mode(db) != ModeMarker::MaybeMut
            && !super::visitor::collect_flags(db, self).intersects(
                TyFlags::HAS_VAR
                    | TyFlags::HAS_NEVER
                    | TyFlags::HAS_INVALID
                    | TyFlags::HAS_PROJECTION
                    | TyFlags::HAS_PARAM,
            )
    }

    /// The predicate with `mode` in place of its own.
    pub fn with_mode(self, db: &'db dyn HirAnalysisDb, mode: ModeMarker) -> Self {
        Self::new(
            db,
            self.def(db),
            self.args(db).clone(),
            self.assoc_type_bindings(db).clone(),
            mode,
        )
    }

    /// The predicate with `self_ty` as its `Self` argument.
    pub fn with_self_ty(self, db: &'db dyn HirAnalysisDb, self_ty: TyId<'db>) -> Self {
        let mut args = self.args(db).clone();
        match args.first_mut() {
            Some(arg) => *arg = self_ty,
            None => args.push(self_ty),
        }
        Self::new(
            db,
            self.def(db),
            args,
            self.assoc_type_bindings(db).clone(),
            self.mode(db),
        )
    }

    /// The predicate a bound of an item used at `mode` is: a `mut?` bound is
    /// `mut` at `mut`, and plain otherwise.
    pub fn at_mode(self, db: &'db dyn HirAnalysisDb, mode: Option<BorrowKind>) -> Self {
        match (self.mode(db), mode) {
            (ModeMarker::MaybeMut, Some(BorrowKind::Mut)) => self.with_mode(db, ModeMarker::Mut),
            (ModeMarker::MaybeMut, _) => self.with_mode(db, ModeMarker::None),
            _ => self,
        }
    }

    /// The goal that the predicate's self type grants the trait's `mut?`
    /// methods at `mut`: `T: mut Trait`, which the predicate's associated
    /// equalities, checked with it, need not repeat.
    pub fn mut_goal(self, db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(
            db,
            self.def(db),
            self.args(db).clone(),
            IndexMap::new(),
            ModeMarker::Mut,
        )
    }

    /// Whether the predicate grants the `mut` modes of the trait's `mut?`
    /// methods.
    pub fn is_mut(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.mode(db) == ModeMarker::Mut
    }

    /// Extract positional identity only. The caller remains responsible for
    /// preserving this predicate's associated equalities as evidence.
    pub fn trait_ref(self, db: &'db dyn HirAnalysisDb) -> TraitRefId<'db> {
        TraitRefId::new(db, self.def(db), self.args(db).to_vec())
    }

    pub fn with_fresh_vars(
        db: &'db dyn HirAnalysisDb,
        def: Trait<'db>,
        table: &mut UnificationTable<'db>,
    ) -> Self {
        let args = table.instantiate_with_fresh_vars(def.params(db).to_vec());
        Self::new_simple(db, def, args)
    }

    pub fn assoc_ty_bindings(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<(AssocBinding<'db>, TyId<'db>)> {
        self.assoc_type_bindings(db)
            .iter()
            .map(|(&binding, &ty)| (binding, ty))
            .collect()
    }

    /// The type the predicate binds `binding` to: its own equality, or, for
    /// an associated shape at a mode, the shape it binds at every mode, at
    /// that mode.
    pub fn bound_assoc_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        binding: AssocBinding<'db>,
    ) -> Option<TyId<'db>> {
        let bindings = self.assoc_type_bindings(db);
        if let Some(&ty) = bindings.get(&binding) {
            return Some(ty);
        }
        let shape = *bindings.get(&AssocBinding::of(binding.name))?;
        Some(
            binding
                .mode
                .map_or(shape, |mode| shape.at_shape_mode(db, mode)),
        )
    }

    pub fn project_assoc_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        name: IdentId<'db>,
    ) -> Option<TyId<'db>> {
        self.trait_ref(db).project_assoc_ty(db, name)
    }

    /// Normalize arguments of this trait instance.
    pub(crate) fn normalize(
        self,
        db: &'db dyn HirAnalysisDb,
        scope: crate::core::hir_def::scope_graph::ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> Self {
        self.normalize_with_observations(db, scope, assumptions).0
    }

    pub(crate) fn normalize_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        scope: crate::core::hir_def::scope_graph::ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> (
        Self,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        let normalized_args: Vec<_> = self
            .args(db)
            .iter()
            .map(|&arg| {
                let (arg, arg_obs) = crate::analysis::ty::normalize::normalize_ty_with_observations(
                    db,
                    arg,
                    scope,
                    assumptions,
                );
                obs = obs.union(db, arg_obs);
                arg
            })
            .collect();
        (
            Self::new(
                db,
                self.def(db),
                normalized_args,
                self.assoc_type_bindings(db).clone(),
                self.mode(db),
            ),
            obs,
        )
    }

    pub fn pretty_print(self, db: &dyn HirAnalysisDb, as_pred: bool) -> String {
        if as_pred {
            let inst = self.pretty_print(db, false);
            let self_ty = self.self_ty(db);
            format!("{}: {}", self_ty.pretty_print(db), inst)
        } else if let Some(callable) = CallableTrait::of(db, self.def(db))
            && let Some(params) = callable_params(db, self)
        {
            // A callable trait whose shape lists its parameters prints as the
            // sugar that names it, `Fn(own A, B) -> R`; `-> _` when the
            // result is left open.
            let ret =
                self.bound_assoc_ty(db, AssocBinding::of(IdentId::new(db, "Out".to_string())));
            let params: Vec<_> = params
                .iter()
                .map(|param| match param {
                    Shape::Access(BorrowKind::Ref, ty) => ty.pretty_print(db).to_string(),
                    _ => param.pretty_print_product(db),
                })
                .collect();
            let name = if callable.mut_receiver { "FnMut" } else { "Fn" };
            let ret = match ret {
                Some(ret) if ret == TyId::unit(db) => String::new(),
                Some(ret) => format!(" -> {}", ret.pretty_print(db)),
                None => " -> _".to_string(),
            };
            format!("{name}({}){ret}", params.join(", "))
        } else {
            let mut s = self.mode(db).prefix().to_string();
            s.push_str(
                self.def(db)
                    .name(db)
                    .to_opt()
                    .map_or("<unknown>", |n| n.data(db).as_str()),
            );

            let mut args = self.args(db).iter().map(|ty| ty.pretty_print(db));
            // Skip the first type parameter since it's the implementor type.
            args.next();

            let mut has_generics = false;
            if let Some(first) = args.next() {
                s.push('<');
                s.push_str(first);
                for arg in args {
                    s.push_str(", ");
                    s.push_str(arg);
                }
                has_generics = true;
            }

            // Add associated type bindings
            if !self.assoc_type_bindings(db).is_empty() {
                if !has_generics {
                    s.push('<');
                } else {
                    s.push_str(", ");
                }

                let mut first_assoc = true;
                for (binding, ty) in self.assoc_type_bindings(db) {
                    if !first_assoc {
                        s.push_str(", ");
                    }
                    first_assoc = false;
                    s.push_str(&binding.pretty_print(db));
                    s.push_str(" = ");
                    s.push_str(ty.pretty_print(db));
                }
                has_generics = true;
            }

            if has_generics {
                s.push('>');
            }

            s
        }
    }

    pub fn self_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.args(db)[0]
    }
}

// Represents a trait definition.
// (TraitDef struct and impl removed)

// (TraitMethod struct and impl removed)

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;
    use common::indexmap::IndexMap;

    use super::{
        DetailedImplSelection, TraitInstId, impls_for_trait_def, resolve_selected_impl_instance,
        resolve_trait_impl_instance,
    };
    use crate::analysis::ty::adt_def::AdtRef;
    use crate::analysis::ty::trait_lower::lower_impl_trait_header;
    use crate::analysis::ty::trait_resolution::{Selection, TraitSolveCx};
    use crate::analysis::ty::ty_def::TyId;
    use crate::hir_def::{IdentId, ItemKind};
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn trait_env_collects_overlapping_constrained_impls_without_cycle() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("trait_env_collects_overlapping_constrained_impls_without_cycle.fe"),
            r#"
trait Marker {}
trait Foo {}

impl<T> Foo for T where T: Marker {}
impl<T> Foo for T where T: Marker {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let trait_ = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Trait(trait_)
                    if trait_
                        .name(&db)
                        .to_opt()
                        .is_some_and(|name| name.data(&db) == "Foo") =>
                {
                    Some(trait_)
                }
                _ => None,
            })
            .expect("missing `Foo` trait");

        let impls = impls_for_trait_def(&db, top_mod.ingot_view(&db), trait_);
        assert_eq!(impls.len(), 2);
    }

    #[test]
    fn resolved_impl_instance_preserves_default_assoc_template_and_concrete_args() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from(
                "resolved_impl_instance_preserves_default_assoc_template_and_concrete_args.fe",
            ),
            r#"
trait Projects<T> {
    type Output = T
}

struct Wrapper<T> {}

impl<T> Projects<T> for Wrapper<T> {}

fn probe(value: own Wrapper<u16>) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let trait_ = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Trait(trait_) => Some(trait_),
                _ => None,
            })
            .expect("missing Projects trait");
        let func = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(func) => Some(func),
                _ => None,
            })
            .expect("missing probe function");
        let self_ty = func
            .params(&db)
            .next()
            .expect("missing probe parameter")
            .ty(&db);
        let projected_arg = self_ty.generic_args(&db)[0];
        let inst = TraitInstId::new(
            &db,
            trait_,
            vec![self_ty, projected_arg],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let Selection::Unique(resolved) =
            resolve_trait_impl_instance(&db, TraitSolveCx::new(&db, func.scope()), inst)
        else {
            panic!("expected one concrete Projects implementation");
        };
        let output = IdentId::new(&db, "Output");
        let template = resolved
            .assoc_ty_template(&db, output)
            .expect("missing default associated type template");
        let instantiated = resolved
            .instantiated_assoc_ty(&db, output)
            .expect("missing instantiated default associated type");

        assert!(template.has_param(&db));
        assert_eq!(instantiated.pretty_print(&db).to_string(), "u16");
        assert_eq!(resolved.impl_args(&db), &[instantiated]);
    }

    #[test]
    fn resolve_selected_impl_instance_preserves_mapping_failure() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("mapping_failed_selection.fe"),
            "trait Mark {}\nstruct A {}\nstruct B {}\nimpl Mark for A {}\n",
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let mark = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Mark"))
            .unwrap();
        let b = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "B"))
            .unwrap();
        let impl_a = top_mod.all_impl_traits(&db)[0];
        let selected = lower_impl_trait_header(&db, impl_a).expect("impl header");
        let mismatched_goal = TraitInstId::new_simple(
            &db,
            mark,
            vec![TyId::adt(&db, AdtRef::Struct(b).as_adt(&db))],
        );
        assert!(matches!(
            resolve_selected_impl_instance(&db, selected, mismatched_goal),
            (DetailedImplSelection::MappingFailed(failed), _) if failed == selected
        ));
    }

    #[test]
    fn resolve_selected_impl_instance_preserves_completion_and_mapping_observations() {
        use super::instantiate_selected_impl_with_observations;
        use crate::analysis::ty::ty_def::TyData;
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
const fn peek() -> usize { unsafe { raw() } }

trait Mark<const N: usize> {
    type Out
}

struct A {}

impl Mark<{ peek() }> for A {
    type Out = [u8; peek()]
}

fn goal_types(_ ok: [u8; 1], _ bad: [u8; 2]) {}
"#
                .to_string(),
            ),
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let mark = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Mark"))
            .unwrap();
        let a = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "A"))
            .unwrap();
        let goal_types = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(func)
                    if func
                        .name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "goal_types") =>
                {
                    Some(func)
                }
                _ => None,
            })
            .expect("missing goal_types");
        let mut params = goal_types.params(&db).map(|p| {
            let ty = p.ty(&db);
            let (_, args) = ty.decompose_ty_app(&db);
            assert!(matches!(args[1].data(&db), TyData::ConstTy(_)));
            args[1]
        });
        let one = params.next().expect("missing const 1");
        let two = params.next().expect("missing const 2");
        let a_ty = TyId::adt(&db, AdtRef::Struct(a).as_adt(&db));
        let ok_goal = TraitInstId::new_simple(&db, mark, vec![a_ty, one]);
        let bad_goal = TraitInstId::new_simple(&db, mark, vec![a_ty, two]);

        let impl_a = top_mod.all_impl_traits(&db)[0];
        let selected = lower_impl_trait_header(&db, impl_a).expect("impl header");

        let (resolved, ok_obs) = resolve_selected_impl_instance(&db, selected, ok_goal);
        assert!(matches!(resolved, DetailedImplSelection::Unique(_)));
        assert!(
            !ok_obs.unsafe_consts.is_empty(),
            "unique selected impl resolution must retain completion/mapping observations"
        );

        let (failed, bad_obs) = resolve_selected_impl_instance(&db, selected, bad_goal);
        assert!(matches!(
            failed,
            DetailedImplSelection::MappingFailed(impl_id) if impl_id == selected
        ));
        assert!(
            !bad_obs.unsafe_consts.is_empty(),
            "failed selected impl resolution must retain completion/mapping observations"
        );

        let (inst_ok, inst_ok_obs) =
            instantiate_selected_impl_with_observations(&db, selected, ok_goal);
        assert!(inst_ok.is_some());
        assert!(
            !inst_ok_obs.unsafe_consts.is_empty(),
            "successful impl instantiation must retain unification observations"
        );

        let (inst_bad, inst_bad_obs) =
            instantiate_selected_impl_with_observations(&db, selected, bad_goal);
        assert!(inst_bad.is_none());
        assert!(
            !inst_bad_obs.unsafe_consts.is_empty(),
            "failed impl instantiation must retain unification observations"
        );
    }

    #[test]
    fn resolve_selected_impl_instance_isolates_completion_observations() {
        use super::instantiate_selected_impl_with_observations;
        use crate::analysis::ty::ty_def::TyData;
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
const fn peek() -> usize { unsafe { raw() } }

trait Mark<const N: usize> {
    type Out
}

struct A {}

impl Mark<1> for A {
    type Out = [u8; peek()]
}

fn goal_types(_ ok: [u8; 1], _ bad: [u8; 2]) {}
"#
                .to_string(),
            ),
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let mark = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Mark"))
            .unwrap();
        let a = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "A"))
            .unwrap();
        let goal_types = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(func)
                    if func
                        .name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "goal_types") =>
                {
                    Some(func)
                }
                _ => None,
            })
            .expect("missing goal_types");
        let mut params = goal_types.params(&db).map(|p| {
            let ty = p.ty(&db);
            let (_, args) = ty.decompose_ty_app(&db);
            assert!(matches!(args[1].data(&db), TyData::ConstTy(_)));
            args[1]
        });
        let one = params.next().expect("missing const 1");
        let two = params.next().expect("missing const 2");
        let a_ty = TyId::adt(&db, AdtRef::Struct(a).as_adt(&db));
        let ok_goal = TraitInstId::new_simple(&db, mark, vec![a_ty, one]);
        let bad_goal = TraitInstId::new_simple(&db, mark, vec![a_ty, two]);

        let impl_a = top_mod.all_impl_traits(&db)[0];
        let selected = lower_impl_trait_header(&db, impl_a).expect("impl header");

        let (inst_ok, inst_ok_obs) =
            instantiate_selected_impl_with_observations(&db, selected, ok_goal);
        assert!(inst_ok.is_some());
        assert!(
            inst_ok_obs.unsafe_consts.is_empty(),
            "literal impl header instantiation must not observe assoc binding: {inst_ok_obs:?}"
        );

        let (inst_bad, inst_bad_obs) =
            instantiate_selected_impl_with_observations(&db, selected, bad_goal);
        assert!(inst_bad.is_none());
        assert!(
            inst_bad_obs.unsafe_consts.is_empty(),
            "literal impl header failed instantiation must not observe assoc binding: {inst_bad_obs:?}"
        );

        let (resolved, ok_obs) = resolve_selected_impl_instance(&db, selected, ok_goal);
        assert!(matches!(resolved, DetailedImplSelection::Unique(_)));
        assert!(
            !ok_obs.unsafe_consts.is_empty(),
            "unique selected impl resolution must retain completion-only observations"
        );

        let (failed, bad_obs) = resolve_selected_impl_instance(&db, selected, bad_goal);
        assert!(matches!(
            failed,
            DetailedImplSelection::MappingFailed(impl_id) if impl_id == selected
        ));
        assert!(
            !bad_obs.unsafe_consts.is_empty(),
            "failed selected impl resolution must retain completion-only observations"
        );
    }

    #[test]
    fn complete_impl_assoc_ty_preserves_sibling_binding_observations() {
        use crate::analysis::ty::trait_lower::{
            complete_candidate_impl_assoc_ty_with_observations,
            complete_impl_assoc_ty_with_observations,
        };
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
const fn peek() -> usize { unsafe { raw() } }

trait Pair {
    type A
    type B
}

struct S {}

impl Pair for S {
    type A = [u8; peek()]
    type B = Self::A
}
"#
                .to_string(),
            ),
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let impl_s = top_mod.all_impl_traits(&db)[0];
        let selected = lower_impl_trait_header(&db, impl_s).expect("impl header");
        let b = IdentId::new(&db, "B");

        let (completed, obs) = complete_impl_assoc_ty_with_observations(&db, selected, b);
        assert!(completed.is_some());
        assert!(
            !obs.unsafe_consts.is_empty(),
            "sibling associated-type completion must retain observations from Self::A"
        );

        let (candidate, _) = complete_candidate_impl_assoc_ty_with_observations(&db, selected, b);
        assert!(candidate.is_some());
    }

    #[test]
    fn impls_for_ty_with_satisfied_constraints_preserves_selection_only_observations() {
        use super::impls_for_ty_with_satisfied_constraints_with_observations;
        use crate::analysis::ty::canonical::Canonical;
        use crate::analysis::ty::trait_resolution::PredicateListId;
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
const fn peek() -> usize { unsafe { raw() } }

trait Never {}
trait Reject { type Out }
struct S {}
impl Reject for S where [u8; peek()]: Never {
    type Out = u8
}

trait Tag<const N: usize> {}
trait Accept { type Out }
struct T {}
impl Tag<1> for T {}
impl Accept for T where T: Tag<{ peek() }> {
    type Out = u8
}
"#
                .to_string(),
            ),
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let view = top_mod.ingot_view(&db);
        let assumptions = PredicateListId::empty_list(&db);
        let find_struct = |name: &str| {
            top_mod
                .all_structs(&db)
                .iter()
                .copied()
                .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == name))
                .unwrap()
        };
        let find_trait = |name: &str| {
            top_mod
                .all_traits(&db)
                .iter()
                .copied()
                .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == name))
                .unwrap()
        };

        let s_ty = Canonical::new(
            &db,
            TyId::adt(&db, AdtRef::Struct(find_struct("S")).as_adt(&db)),
        );
        let reject_trait = find_trait("Reject");
        let (rejected, reject_obs) = impls_for_ty_with_satisfied_constraints_with_observations(
            &db,
            view,
            s_ty,
            assumptions,
            |t| t == reject_trait,
            || {},
            |_, _| {},
        );
        assert!(rejected.is_empty());
        assert!(
            !reject_obs.unsafe_consts.is_empty(),
            "rejected candidate constraint check must retain selection-only observations"
        );

        let t_ty = Canonical::new(
            &db,
            TyId::adt(&db, AdtRef::Struct(find_struct("T")).as_adt(&db)),
        );
        let accept_trait = find_trait("Accept");
        let (accepted, accept_obs) = impls_for_ty_with_satisfied_constraints_with_observations(
            &db,
            view,
            t_ty,
            assumptions,
            |t| t == accept_trait,
            || {},
            |_, _| {},
        );
        assert_eq!(accepted.len(), 1);
        assert!(
            !accept_obs.unsafe_consts.is_empty(),
            "satisfied candidate constraint check must retain selection-only observations"
        );
    }
}
