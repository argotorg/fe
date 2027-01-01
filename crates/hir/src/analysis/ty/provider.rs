use common::{
    compilation::Target,
    ingot::{Ingot, IngotKind},
    stdlib::{BuiltinLibrary, is_authorized_builtin_library},
};
use rustc_hash::FxHashSet;
use salsa::SalsaValue;

use crate::{
    analysis::{
        HirAnalysisDb,
        name_resolution::{PathRes, resolve_path, traits_in_scope::declared_super_traits},
        ty::{
            corelib::{resolve_core_trait, resolve_lib_type_path},
            normalize::normalize_ty,
            trait_def::{ImplementorOrigin, TraitInstId, resolve_trait_impl_instance},
            trait_lower::lower_impl_trait,
            trait_resolution::{
                GoalSatisfiability, PredicateListId, Selection, TraitSolveCx, goal_holds,
                is_goal_satisfiable,
            },
            ty_check::EffectParamSite,
            ty_def::{PrimTy, TyBase, TyData, TyId},
        },
    },
    core::{
        hir_def::{IngotView, ItemKind},
        semantic::param_env,
    },
    hir_def::{Const, Contract, Func, IdentId, ImplTrait, PathId, Trait, scope_graph::ScopeId},
};

use super::{
    resolve_const_root_effect_ty, resolve_contract_root_effect_ty, resolve_func_root_effect_ty,
};

/// Canonical item specification in a built-in ingot (`core` or `std`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct RegisteredItemSpec {
    pub ingot: IngotKind,
    pub module_path: &'static [&'static str],
    pub item_name: &'static str,
}

/// How a registered target root provider type is located.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RootProviderSource {
    /// Direct type path in a canonical built-in ingot (e.g. `std::native::Host`).
    Item(RegisteredItemSpec),
    /// `core::contracts::Target::RootEffect` associated type on the named target
    /// type (e.g. `std::evm::EvmTarget`).
    ContractTargetAssoc(RegisteredItemSpec),
}

/// Data-driven specification mapping a compilation target to its root provider.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TargetRootSpec {
    pub target: Target,
    pub source: RootProviderSource,
}

/// Data-driven specification for a target root provider restricted from
/// non-effect value, parameter, return, and field positions.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct RestrictedRootProviderSpec {
    pub item: RegisteredItemSpec,
    /// When `Some(target)`, non-effect value/parameter positions remain allowed
    /// on that target (preserving existing `mut Evm` contract capability handles
    /// on `Target::Evm` while banning cross-target smuggling).
    pub value_allowed_target: Option<Target>,
    /// Whether this root provider is compile-time-only (`core::reflect::CompileTime`).
    pub compile_time_only: bool,
}

/// Data-driven specification gating a primitive type on a target behind a
/// sealed root capability trait.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TargetGatedPrimSpec {
    pub target: Target,
    pub prim: PrimTy,
    pub capability: RegisteredItemSpec,
}

/// Registered target root providers.
///
/// Centralized here so future extensions (such as user-selected roots or
/// trust-gated external intrinsic providers) can extend the registry without
/// rewriting effect lookup or anti-shadowing logic.
pub const TARGET_ROOT_SPECS: &[TargetRootSpec] = &[
    TargetRootSpec {
        target: Target::Native,
        source: RootProviderSource::Item(RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["native"],
            item_name: "Host",
        }),
    },
    TargetRootSpec {
        target: Target::Wasm,
        source: RootProviderSource::Item(RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["wasm"],
            item_name: "Host",
        }),
    },
    TargetRootSpec {
        target: Target::Gpu,
        source: RootProviderSource::Item(RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["gpu"],
            item_name: "Host",
        }),
    },
    TargetRootSpec {
        target: Target::Evm,
        source: RootProviderSource::ContractTargetAssoc(RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["evm"],
            item_name: "EvmTarget",
        }),
    },
];

/// Registered compile-time root capability provider (`core::reflect::CompileTime`).
pub const CONST_ROOT_SPEC: RegisteredItemSpec = RegisteredItemSpec {
    ingot: IngotKind::Core,
    module_path: &["reflect"],
    item_name: "CompileTime",
};

/// Canonical `core::contracts::Target` trait used to project `RootEffect`.
const CORE_CONTRACTS_TARGET_SPEC: RegisteredItemSpec = RegisteredItemSpec {
    ingot: IngotKind::Core,
    module_path: &["contracts"],
    item_name: "Target",
};

/// Target root provider types restricted from non-effect value, parameter,
/// return, and field positions.
pub const RESTRICTED_ROOT_PROVIDER_SPECS: &[RestrictedRootProviderSpec] = &[
    RestrictedRootProviderSpec {
        item: RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["native"],
            item_name: "Host",
        },
        value_allowed_target: None,
        compile_time_only: false,
    },
    RestrictedRootProviderSpec {
        item: RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["wasm"],
            item_name: "Host",
        },
        value_allowed_target: None,
        compile_time_only: false,
    },
    RestrictedRootProviderSpec {
        item: RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["gpu"],
            item_name: "Host",
        },
        value_allowed_target: None,
        compile_time_only: false,
    },
    RestrictedRootProviderSpec {
        item: RegisteredItemSpec {
            ingot: IngotKind::Std,
            module_path: &["evm", "effects"],
            item_name: "Evm",
        },
        value_allowed_target: Some(Target::Evm),
        compile_time_only: false,
    },
    RestrictedRootProviderSpec {
        item: CONST_ROOT_SPEC,
        value_allowed_target: None,
        compile_time_only: true,
    },
];

/// Seal traits whose subtraits are root-only effect keys (cannot be shadowed
/// via `with` and resolve directly against the outermost root frame).
pub const ROOT_ONLY_SEAL_SPECS: &[RegisteredItemSpec] = &[RegisteredItemSpec {
    ingot: IngotKind::Std,
    module_path: &["root"],
    item_name: "RootOnlySeal",
}];

/// Sealed root capability trait authorizing `u64` on targets that disable bare
/// `u64` by default (such as `Target::Gpu`).
pub const U64_ROOT_CAPABILITY_SPEC: RegisteredItemSpec = RegisteredItemSpec {
    ingot: IngotKind::Std,
    module_path: &["root"],
    item_name: "U64",
};

/// Target-gated primitives that require a sealed root capability in scope.
pub const TARGET_GATED_PRIM_SPECS: &[TargetGatedPrimSpec] = &[TargetGatedPrimSpec {
    target: Target::Gpu,
    prim: PrimTy::U64,
    capability: U64_ROOT_CAPABILITY_SPEC,
}];

/// Resolves the authorized built-in `core` or `std` ingot view visible in
/// `scope` through its canonical dependency alias (`"core"` or `"std"`),
/// preserving the caller's stage when `scope` belongs to that built-in ingot
/// and using the resolved dependency view (`Stage::Prepared`) otherwise.
pub(crate) fn authorized_builtin_ingot_view_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    library: BuiltinLibrary,
) -> Option<IngotView<'db>> {
    builtin_provider_in_scope(db, scope, library)?.ok()
}

/// Keep a selected but unauthorized alias distinct from an absent dependency.
/// Only the build root decides whether the authorized provider is trusted.
pub(crate) fn builtin_provider_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    library: BuiltinLibrary,
) -> Option<Result<IngotView<'db>, IngotView<'db>>> {
    let (kind, alias_name) = match library {
        BuiltinLibrary::Core => (IngotKind::Core, "core"),
        BuiltinLibrary::Std => (IngotKind::Std, "std"),
    };
    let current = scope.ingot_view(db);
    let current_ingot = current.ingot(db);
    if current_ingot.kind(db) == kind && is_authorized_builtin_library(db, current_ingot, library) {
        return Some(Ok(current));
    }
    current
        .resolved_external_ingots_at(db)
        .iter()
        .find(|(alias, _)| alias.data(db) == alias_name)
        .map(|&(_, ext)| {
            let ingot = ext.ingot(db);
            if ingot.kind(db) == kind && is_authorized_builtin_library(db, ingot, library) {
                Ok(ext)
            } else {
                Err(ext)
            }
        })
}

/// Resolves the authorized built-in `core` or `std` ingot bound in `scope`
/// through its canonical dependency alias (`"core"` or `"std"`), verifying
/// built-in library authority rather than matching arbitrary dependencies
/// named `core` or `std` under another alias.
pub(crate) fn authorized_builtin_ingot_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    library: BuiltinLibrary,
) -> Option<Ingot<'db>> {
    authorized_builtin_ingot_view_in_scope(db, scope, library).map(|view| view.ingot(db))
}

/// Returns the canonical root module scope of built-in ingot `kind`, immune to
/// local `mod core` / `mod std` shadowing in `scope`.
pub(crate) fn builtin_ingot_root_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    kind: IngotKind,
) -> Option<ScopeId<'db>> {
    let library = match kind {
        IngotKind::Core => BuiltinLibrary::Core,
        IngotKind::Std => BuiltinLibrary::Std,
        _ => return None,
    };
    authorized_builtin_ingot_view_in_scope(db, scope, library)
        .map(|view| view.root_mod_at(db).scope())
}

/// Resolves a registered built-in item directly from its canonical ingot root
/// scope, bypassing lexical shadowing in user scopes.
fn resolve_registered_item<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    spec: RegisteredItemSpec,
) -> Option<PathRes<'db>> {
    let root_scope = builtin_ingot_root_scope(db, scope, spec.ingot)?;
    let mut path = PathId::from_ident(db, IdentId::make_ingot(db));
    for segment in spec.module_path {
        path = path.push_str(db, segment);
    }
    path = path.push_str(db, spec.item_name);
    resolve_path(db, path, root_scope, PredicateListId::empty_list(db), false).ok()
}

/// Resolves a registered built-in type directly from its canonical ingot root.
pub fn resolve_registered_item_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    spec: RegisteredItemSpec,
) -> Option<TyId<'db>> {
    match resolve_registered_item(db, scope, spec)? {
        PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) => Some(ty),
        _ => None,
    }
}

/// Resolves a registered built-in trait directly from its canonical ingot root.
pub fn resolve_registered_item_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    spec: RegisteredItemSpec,
) -> Option<Trait<'db>> {
    match resolve_registered_item(db, scope, spec)? {
        PathRes::Trait(trait_inst) => Some(trait_inst.def(db)),
        _ => None,
    }
}

/// Resolves the registered target root provider type for `target` directly from
/// canonical built-in ingot roots.
pub fn resolve_target_root_provider_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    target: Target,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    let spec = TARGET_ROOT_SPECS
        .iter()
        .find(|spec| spec.target == target)?;
    match spec.source {
        RootProviderSource::Item(item_spec) => resolve_registered_item_ty(db, scope, item_spec),
        RootProviderSource::ContractTargetAssoc(target_spec) => {
            let target_ty = resolve_registered_item_ty(db, scope, target_spec)?;
            let target_trait =
                resolve_registered_item_trait(db, scope, CORE_CONTRACTS_TARGET_SPEC)?;
            let inst_target = TraitInstId::new_simple(db, target_trait, vec![target_ty]);
            let root_ident = IdentId::new(db, "RootEffect".to_owned());
            Some(normalize_ty(
                db,
                TyId::assoc_ty(db, inst_target.trait_ref(db), root_ident),
                scope,
                assumptions,
            ))
        }
    }
}

fn matching_restricted_provider_spec<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<&'static RestrictedRootProviderSpec> {
    let inner = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    let base = inner.base_ty(db);
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return None;
    };
    let adt_ref = adt.adt_ref(db);
    let scope = adt_ref.scope();
    let ingot_kind = scope.ingot(db).kind(db);
    if !is_builtin_ingot(ingot_kind) {
        return None;
    }
    let name = adt_ref.name(db)?;
    RESTRICTED_ROOT_PROVIDER_SPECS.iter().find(|spec| {
        spec.item.ingot == ingot_kind
            && spec.item.item_name == name.data(db)
            && resolve_registered_item_ty(db, scope, spec.item)
                .is_some_and(|resolved| resolved.base_ty(db) == base)
    })
}

/// Returns `true` if `ty` is the registered compile-time root provider
/// (`core::reflect::CompileTime`).
pub fn is_compile_time_root_provider_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    matching_restricted_provider_spec(db, ty).is_some_and(|spec| spec.compile_time_only)
}

/// Returns `true` if `ty` is one of the registered target root provider types
/// restricted from non-effect value, parameter, return, and field positions on
/// the active compilation target.
pub fn is_restricted_root_provider_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    let active_target = db.compilation_settings().target(db);
    matching_restricted_provider_spec(db, ty).is_some_and(|spec| {
        !spec.compile_time_only && spec.value_allowed_target != Some(active_target)
    })
}

pub(crate) fn denies_unkeyed_provider<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> bool {
    !ty.has_invalid(db)
        && (is_restricted_root_provider_ty(db, ty)
            || ty_satisfies_root_only_seal(db, scope, assumptions, ty))
}

/// Returns `true` if `trait_def` matches `spec` by canonical ingot-root
/// resolution.
pub fn trait_matches_registered_spec<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_def: Trait<'db>,
    spec: RegisteredItemSpec,
) -> bool {
    let scope = trait_def.scope();
    if scope.ingot(db).kind(db) != spec.ingot {
        return false;
    }
    let Some(name) = trait_def.name(db).to_opt() else {
        return false;
    };
    name.data(db) == spec.item_name
        && resolve_registered_item_trait(db, scope, spec) == Some(trait_def)
}

/// Returns `true` if `trait_def` is a root-only seal trait or has any
/// registered root-only seal trait as a direct or transitive supertrait.
#[salsa::tracked(returns(copy))]
pub fn is_root_only_trait<'db>(db: &'db dyn HirAnalysisDb, trait_def: Trait<'db>) -> bool {
    implies_registered_trait(db, trait_def, ROOT_ONLY_SEAL_SPECS)
}

fn implies_registered_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_def: Trait<'db>,
    specs: &[RegisteredItemSpec],
) -> bool {
    let mut visited = FxHashSet::default();
    let mut stack = vec![trait_def];
    while let Some(current) = stack.pop() {
        if !visited.insert(current) {
            continue;
        }
        if specs
            .iter()
            .any(|&spec| trait_matches_registered_spec(db, current, spec))
        {
            return true;
        }
        for super_trait in declared_super_traits(db, current) {
            stack.push(super_trait);
        }
    }
    false
}

/// Returns `true` if `ty` satisfies any registered root-only seal trait under
/// `scope` and `assumptions`, resolving each seal trait directly from its
/// canonical ingot root (immune to local `mod std` shadowing).
pub fn ty_satisfies_root_only_seal<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> bool {
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    for &spec in ROOT_ONLY_SEAL_SPECS {
        let Some(seal_trait) = resolve_registered_item_trait(db, scope, spec) else {
            continue;
        };
        let goal = TraitInstId::new_simple(db, seal_trait, vec![ty]);
        if matches!(
            is_goal_satisfiable(db, solve_cx, goal),
            GoalSatisfiability::Satisfied(_)
        ) {
            return true;
        }
    }
    false
}

/// Returns `true` if `kind` is a built-in library ingot (`core` or `std`).
pub fn is_builtin_ingot(kind: IngotKind) -> bool {
    matches!(kind, IngotKind::Core | IngotKind::Std)
}

/// Returns `true` if `kind` is exempt from target primitive gating.
pub fn ingot_exempt_from_target_prim_gate(kind: IngotKind) -> bool {
    is_builtin_ingot(kind)
}

/// Returns the active gated-primitive specification for `prim` on the current
/// compilation target, if any.
pub fn active_gated_prim_spec(
    db: &dyn HirAnalysisDb,
    prim: PrimTy,
) -> Option<&'static TargetGatedPrimSpec> {
    let target = db.compilation_settings().target(db);
    TARGET_GATED_PRIM_SPECS
        .iter()
        .find(|spec| spec.target == target && spec.prim == prim)
}

/// Returns `true` if `prim` is permitted in `scope` (unwrapping any number of
/// nested `ItemKind::Body` scopes to find an enclosing `Func` carrying the
/// required sealed root capability).
#[salsa::tracked(returns(copy))]
pub fn scope_has_target_prim_capability<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    prim: PrimTy,
) -> bool {
    let Some(spec) = active_gated_prim_spec(db, prim) else {
        return true;
    };
    if ingot_exempt_from_target_prim_gate(scope.ingot(db).kind(db)) {
        return true;
    }
    let mut item = match scope {
        ScopeId::Item(item) => Some(item),
        _ => scope.parent_item(db),
    };
    while let Some(ItemKind::Body(body)) = item {
        item = body.scope().parent_item(db);
    }
    let Some(ItemKind::Func(func)) = item else {
        return false;
    };
    use crate::core::semantic::EffectRequirementKey;
    let requirements = func.effect_requirements(db, None);
    let supplies = |key: &EffectRequirementKey<'db>| {
        matches!(key, EffectRequirementKey::Trait(inst)
        if implies_registered_trait(db, inst.def(db), &[spec.capability]))
    };
    if requirements.iter().any(|req| supplies(&req.key)) {
        return true;
    }
    let rows = super::effects::rows::expand_rows(
        db,
        requirements,
        func.scope(),
        crate::semantic::func_body_assumptions(db, func)
            .at_mode(db, None)
            .extend_all_bounds(db),
    );
    !rows.instantiation_failed
        && rows
            .components
            .iter()
            .any(|part| !rows.is_abstract(part.path.entry) && supplies(&part.requirement.key))
}

pub(super) fn denied_primitives<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: Option<ScopeId<'db>>,
) -> impl Iterator<Item = PrimTy> + 'db {
    let target = db.compilation_settings().target(db);
    TARGET_GATED_PRIM_SPECS
        .iter()
        .filter(move |spec| {
            spec.target == target
                && !scope
                    .is_some_and(|scope| scope_has_target_prim_capability(db, scope, spec.prim))
        })
        .map(|spec| spec.prim)
}

pub fn scope_allows_all_primitives<'db>(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> bool {
    denied_primitives(db, Some(scope)).next().is_none()
}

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
    Const,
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
    Const(Const<'db>),
    ModGenerate(crate::hir_def::Mod<'db>),
    Contract(Contract<'db>),
}

impl<'db> RootProviderScope<'db> {
    pub fn of_site(site: EffectParamSite<'db>) -> Self {
        match site {
            EffectParamSite::Func(func, _) => Self::Func(func),
            EffectParamSite::Const(const_) => Self::Const(const_),
            EffectParamSite::ModGenerate(mod_) => Self::ModGenerate(mod_),
            EffectParamSite::Contract(contract)
            | EffectParamSite::ContractInit { contract }
            | EffectParamSite::ContractRecvArm { contract, .. } => Self::Contract(contract),
            EffectParamSite::Closure(_) => {
                unreachable!("closures have no root providers")
            }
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

pub(crate) fn required_root<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
) -> Result<TyId<'db>, &'static str> {
    let contract = match site {
        EffectParamSite::Func(func, _) => func.is_manual_contract_root(db),
        EffectParamSite::Contract(_)
        | EffectParamSite::ContractInit { .. }
        | EffectParamSite::ContractRecvArm { .. } => true,
        EffectParamSite::Const(_)
        | EffectParamSite::ModGenerate(_)
        | EffectParamSite::Closure(_) => false,
    };
    if contract && db.compilation_settings().target(db) != Target::Evm {
        return Err("contracts require the EVM target");
    }
    match registered_root_providers(db, site) {
        [root] if matches!(root.provider_ty.data(db), TyData::TyBase(TyBase::Adt(_))) => {
            Ok(root.provider_ty)
        }
        [] | [_] => Err("cannot resolve the root provider"),
        _ => Err("multiple root providers registered for this site"),
    }
}

pub(crate) fn root_supplies<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    assumptions: PredicateListId<'db>,
    root_ty: TyId<'db>,
    key: &crate::core::semantic::EffectRequirementKey<'db>,
) -> bool {
    use crate::core::semantic::EffectRequirementKey;
    match key {
        EffectRequirementKey::Trait(inst) => matches!(
            is_goal_satisfiable(
                db,
                TraitSolveCx::new(db, func.scope()),
                super::instantiate_trait_self(db, *inst, root_ty)
            ),
            GoalSatisfiability::Satisfied(_)
        ),
        EffectRequirementKey::Type(ty) => {
            normalize_ty(db, *ty, func.scope(), assumptions) == root_ty
        }
        EffectRequirementKey::Row(_) | EffectRequirementKey::Other => false,
    }
}

pub fn registered_root_providers<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
) -> &'db [RootProviderRegistration<'db>] {
    match site {
        EffectParamSite::Func(func, _) => registered_root_providers_for_func(db, func).as_slice(),
        EffectParamSite::Const(const_) => {
            registered_root_providers_for_const(db, const_).as_slice()
        }
        EffectParamSite::ModGenerate(mod_) => {
            registered_root_providers_for_mod_generate(db, mod_).as_slice()
        }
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
fn registered_root_providers_for_const<'db>(
    db: &'db dyn HirAnalysisDb,
    const_: Const<'db>,
) -> Vec<RootProviderRegistration<'db>> {
    registered_root_providers_for_scope(db, RootProviderSiteKind::Const, const_.scope())
}

#[salsa::tracked]
fn registered_root_providers_for_mod_generate<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: crate::hir_def::Mod<'db>,
) -> Vec<RootProviderRegistration<'db>> {
    let parent_scope = mod_.scope().parent(db).unwrap_or_else(|| mod_.scope());
    registered_root_providers_for_scope(db, RootProviderSiteKind::Const, parent_scope)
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
        RootProviderSiteKind::Const => resolve_const_root_effect_ty(db, scope, assumptions),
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
        || matches!(
            space.data(db),
            TyData::AssocTy(assoc)
                if assoc.trait_.def(db) == pinned
                    && assoc.name == name
                    && matches!(
                        resolve_trait_impl_instance(
                            db,
                            TraitSolveCx::new(db, scope).with_assumptions(assumptions),
                            assoc.trait_.as_predicate(db),
                        ),
                        Selection::Unique(resolved)
                            if matches!(
                                resolved.selected().origin(db),
                                ImplementorOrigin::Assumption
                            )
                    )
        )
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

#[salsa::tracked(returns(copy))]
pub fn state_index_lanes<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    collection_ty: TyId<'db>,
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
    let Selection::Unique(resolved) = resolve_trait_impl_instance(
        db,
        solve_cx,
        TraitInstId::new_simple(db, lane_codec, vec![codec, entry]),
    ) else {
        return None;
    };
    let bits = super::const_ty::const_ty_from_resolved_trait_const(
        db,
        solve_cx,
        resolved,
        IdentId::new(db, "BITS".to_string()),
    )?
    .evaluate(db, Some(TyId::u256(db)))
    .integer_value(db)?;
    let bits = u16::try_from(bits).ok()?;
    (bits > 0 && bits <= 128).then_some(StateIndexLanes { codec, bits })
}
