use salsa::SalsaValue;

use crate::{
    analysis::{
        HirAnalysisDb,
        ty::{
            corelib::{resolve_core_trait, resolve_lib_type_path},
            normalize::normalize_ty,
            trait_def::{TraitInstId, resolve_trait_impl_instance},
            trait_lower::lower_impl_trait,
            trait_resolution::{PredicateListId, Selection, TraitSolveCx, goal_holds},
            ty_check::EffectParamSite,
            ty_def::TyId,
        },
    },
    core::semantic::param_env,
    hir_def::{Contract, Func, IdentId, ImplTrait, scope_graph::ScopeId},
};

use super::{resolve_contract_root_effect_ty, resolve_func_root_effect_ty};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub enum AddressSpace {
    Memory,
    Storage,
    Transient,
    Calldata,
    Code,
}

impl AddressSpace {
    pub fn is_byte_addressed(self) -> bool {
        matches!(self, Self::Memory | Self::Calldata | Self::Code)
    }

    pub fn pretty(self) -> &'static str {
        match self {
            Self::Memory => "memory",
            Self::Storage => "storage",
            Self::Transient => "transient storage",
            Self::Calldata => "calldata",
            Self::Code => "code",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ProviderKind {
    /// The provider is an object owned by the root, passed by value.
    RootObject,
    /// The provider names a place: a capability's target or a contract
    /// field.
    Place,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ProviderSemantics<'db> {
    pub provider_ty: TyId<'db>,
    pub kind: ProviderKind,
    pub address_space: AddressSpace,
    pub target_ty: Option<TyId<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum RootProviderSiteKind {
    Func,
    Contract,
    ContractInit,
    ContractRecvArm,
}

/// The item whose root-provider registrations a root provider comes from.
///
/// Every init or recv-arm site of a contract shares the contract's
/// registrations, so a root provider's identity names the contract rather than
/// the arm that materialized it. Callees specialized to it do not depend on the
/// arm.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum RootProviderScope<'db> {
    Func(Func<'db>),
    Contract(Contract<'db>),
}

impl<'db> RootProviderScope<'db> {
    pub fn of_site(site: EffectParamSite<'db>) -> Self {
        match site {
            EffectParamSite::Func(func, _) => Self::Func(func),
            EffectParamSite::Contract(contract)
            | EffectParamSite::ContractInit { contract }
            | EffectParamSite::ContractRecvArm { contract, .. } => Self::Contract(contract),
            EffectParamSite::Closure(_) => unreachable!("a closure has no root providers"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct RootProviderRegistration<'db> {
    pub idx: u32,
    pub site_kind: RootProviderSiteKind,
    pub provider_ty: TyId<'db>,
}

impl RootProviderRegistration<'_> {
    /// A function's root providers are numbered down from the top, clear of
    /// its effects' providers, which share their effects' slots.
    pub fn func_provider_idx(&self) -> u32 {
        u32::MAX - self.idx
    }
}

pub fn registered_root_providers<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
) -> &'db [RootProviderRegistration<'db>] {
    match site {
        EffectParamSite::Func(func, _) => registered_root_providers_for_func(db, func).as_slice(),
        EffectParamSite::Closure(_) => &[],
        EffectParamSite::Contract(contract) => {
            registered_root_providers_for_contract(db, contract, RootProviderSiteKind::Contract)
                .as_slice()
        }
        EffectParamSite::ContractInit { contract } => {
            registered_root_providers_for_contract(db, contract, RootProviderSiteKind::ContractInit)
                .as_slice()
        }
        EffectParamSite::ContractRecvArm { contract, .. } => {
            registered_root_providers_for_contract(
                db,
                contract,
                RootProviderSiteKind::ContractRecvArm,
            )
            .as_slice()
        }
    }
}

#[salsa::tracked]
fn registered_root_providers_for_func<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
) -> Vec<RootProviderRegistration<'db>> {
    registered_root_providers_for_scope(db, RootProviderSiteKind::Func, func.scope())
}

#[salsa::tracked]
fn registered_root_providers_for_contract<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
    site_kind: RootProviderSiteKind,
) -> Vec<RootProviderRegistration<'db>> {
    registered_root_providers_for_scope(db, site_kind, contract.scope())
}

fn registered_root_providers_for_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    site_kind: RootProviderSiteKind,
    scope: ScopeId<'db>,
) -> Vec<RootProviderRegistration<'db>> {
    let assumptions = PredicateListId::empty_list(db);
    let provider_ty = match site_kind {
        RootProviderSiteKind::Func => resolve_func_root_effect_ty(db, scope, assumptions),
        RootProviderSiteKind::Contract
        | RootProviderSiteKind::ContractInit
        | RootProviderSiteKind::ContractRecvArm => {
            resolve_contract_root_effect_ty(db, scope, assumptions)
        }
    };
    let Some(provider_ty) = provider_ty else {
        return Vec::new();
    };
    vec![RootProviderRegistration {
        idx: 0,
        site_kind,
        provider_ty,
    }]
}

pub fn provider_semantics<'db>(
    db: &'db dyn HirAnalysisDb,
    provider_ty: TyId<'db>,
) -> ProviderSemantics<'db> {
    let (kind, target_ty) = match provider_ty.as_capability(db) {
        Some((_, inner)) => (ProviderKind::Place, Some(inner)),
        None => (ProviderKind::RootObject, None),
    };
    ProviderSemantics {
        provider_ty,
        kind,
        address_space: AddressSpace::Memory,
        target_ty,
    }
}

pub fn provider_semantics_for_specialized_call<'db>(
    db: &'db dyn HirAnalysisDb,
    provider_ty: TyId<'db>,
    target_ty: Option<TyId<'db>>,
    address_space: Option<AddressSpace>,
) -> ProviderSemantics<'db> {
    let mut semantics = provider_semantics(db, provider_ty);
    // A capability names its target's place, and so does a root object
    // specialized to its own type.
    if let Some(target_ty) = target_ty
        && (provider_ty.as_capability(db).is_some() || target_ty == provider_ty)
    {
        semantics.kind = ProviderKind::Place;
        semantics.target_ty = Some(target_ty);
    }
    // Any provider a call passes is a place, which lies in a space.
    if let Some(address_space) = address_space {
        semantics.address_space = address_space;
    }
    semantics
}

/// The state space `ty` is pinned to (`core::marker::Pinned`) under
/// `assumptions`: the one its implementation's `Space` names or forwards.
/// A collection's entries (`core::ops::StateIndex`) lie in its space.
#[salsa::tracked(returns(copy))]
pub fn pinned_space<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> Option<AddressSpace> {
    let pinned = resolve_core_trait(db, scope, &["marker", "Pinned"])?;
    let inst = TraitInstId::new_simple(db, pinned, vec![ty]);
    if !goal_holds(
        db,
        TraitSolveCx::new(db, scope).with_assumptions(assumptions),
        inst,
    ) {
        return None;
    }
    let space = inst
        .trait_ref(db)
        .project_assoc_ty(db, IdentId::new(db, "Space".to_string()))?;
    state_space(db, scope, normalize_ty(db, space, scope, assumptions))
}

/// The state space a pin's `Space` names: `core::marker::Storage` or
/// `core::marker::Transient`.
fn state_space<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
) -> Option<AddressSpace> {
    [
        ("core::marker::Storage", AddressSpace::Storage),
        ("core::marker::Transient", AddressSpace::Transient),
    ]
    .into_iter()
    .find_map(|(path, space)| (resolve_lib_type_path(db, scope, path) == Some(ty)).then_some(space))
}

/// Whether `impl_trait`, an implementation of `core::marker::Pinned`, gives
/// a state space as its `Space`, or the `Space` of a type its bounds, with
/// the ones they imply, pin: `P::Space`, which is `S` under
/// `P: Pinned<Space = S>`.
pub fn is_state_pin<'db>(db: &'db dyn HirAnalysisDb, impl_trait: ImplTrait<'db>) -> bool {
    let scope = impl_trait.scope();
    let name = IdentId::new(db, "Space".to_string());
    let (Some(pinned), Some(space)) = (
        resolve_core_trait(db, scope, &["marker", "Pinned"]),
        lower_impl_trait(db, impl_trait).and_then(|implementor| implementor.assoc_ty(db, name)),
    ) else {
        return false;
    };
    let assumptions = param_env(db, impl_trait.into());
    let space = normalize_ty(db, space, scope, assumptions);
    state_space(db, scope, space).is_some()
        || assumptions.list(db).iter().any(|bound| {
            bound.def(db) == pinned
                && bound.project_assoc_ty(db, name).is_some_and(|bound_space| {
                    normalize_ty(db, bound_space, scope, assumptions) == space
                })
        })
}

/// How a collection whose elements are places (`core::ops::StateIndex`)
/// packs its elements into lanes: its `Lanes` codec, when that codes the
/// element type (`LaneCodec<Entry>`) in at most 128 bits. An element of a
/// wider codec takes whole slots.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct StateIndexLanes<'db> {
    pub codec: TyId<'db>,
    pub bits: u16,
}

/// The lanes of a collection, with the unsafe code that finding them used:
/// the `LaneCodec` selected for its codec and entry, and the evaluation of that
/// codec's `BITS`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct StateIndexLanesEvaluated<'db> {
    pub lanes: Option<StateIndexLanes<'db>>,
    pub evidence: crate::analysis::semantic::PackageEvidence<'db>,
}

pub fn state_index_lanes<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    collection_ty: TyId<'db>,
) -> Option<StateIndexLanes<'db>> {
    state_index_lanes_evaluated(db, scope, assumptions, collection_ty).lanes
}

pub fn state_index_lanes_evaluated<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    collection_ty: TyId<'db>,
) -> StateIndexLanesEvaluated<'db> {
    let evaluated = state_index_lanes_evaluated_cached(db, scope, assumptions, collection_ty);
    evaluated.evidence.record_for_oracle(db);
    evaluated
}

#[salsa::tracked(returns(copy))]
fn state_index_lanes_evaluated_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    collection_ty: TyId<'db>,
) -> StateIndexLanesEvaluated<'db> {
    let mut evidence = crate::analysis::semantic::EvidenceSink::for_query();
    let lanes = state_index_lanes_into(db, scope, assumptions, collection_ty, &mut evidence);
    StateIndexLanesEvaluated {
        lanes,
        evidence: evidence.finish(db),
    }
}

fn state_index_lanes_into<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    collection_ty: TyId<'db>,
    evidence: &mut crate::analysis::semantic::EvidenceSink<'db>,
) -> Option<StateIndexLanes<'db>> {
    let state_index = resolve_core_trait(db, scope, &["ops", "StateIndex"])?;
    let inst = TraitInstId::new_simple(db, state_index, vec![collection_ty]);
    let assoc = |name: &str| {
        let projected = inst
            .trait_ref(db)
            .project_assoc_ty(db, IdentId::new(db, name.to_string()))?;
        Some(normalize_ty(db, projected, scope, assumptions))
    };
    let (codec, entry) = (assoc("Lanes")?, assoc("Entry")?);
    if codec == TyId::unit(db) {
        return None;
    }
    let lane_codec = resolve_core_trait(db, scope, &["ops", "LaneCodec"])?;
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    let lane_inst = TraitInstId::new_simple(db, lane_codec, vec![codec, entry]);
    let Selection::Unique(resolved) = resolve_trait_impl_instance(db, solve_cx, lane_inst) else {
        return None;
    };
    let selected = super::const_ty::const_ty_from_resolved_trait_const(
        db,
        solve_cx,
        resolved,
        IdentId::new(db, "BITS".to_string()),
    )?;
    evidence.union(
        db,
        crate::analysis::semantic::const_selection_reliance(db, solve_cx, &[lane_inst], selected),
    );
    let evaluated = selected.evaluate_with_evidence(db, Some(TyId::u256(db)));
    evidence.union(db, evaluated.evidence);
    let bits = evaluated.value.integer_value(db)?;
    let bits = u16::try_from(bits).ok()?;
    (bits > 0 && bits <= 128).then_some(StateIndexLanes { codec, bits })
}
