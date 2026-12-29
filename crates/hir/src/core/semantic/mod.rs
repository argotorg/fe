//! Semantic traversal surface for HIR items.
//!
//! This module hosts the externally‑facing, semantic methods that callers
//! should use when walking the HIR. Keep raw, syntactic accessors and
//! #[salsa::tracked] implementations in `item.rs`; provide ergonomic,
//! context‑aware helpers here that compose the internal lowering and
//! resolution layers.
//!
//! Design notes
//! - Prefer returning semantic IDs (`TyId`, `TraitInstId`, etc.) or diagnostic
//!   collections from here; do not expose raw HIR nodes.
//! - Avoid env/engine types (`PredicateListId`, solver tables, etc.) in the
//!   public API. Keep environment plumbing internal to semantic helpers or
//!   the analysis layer; callers should ask items/views for semantic answers
//!   instead of pushing assumption lists around.
//! - Keep methods small and capability‑oriented (e.g., generic params,
//!   where‑clauses, signature types). Push per‑node, context‑rich logic into
//!   views when a single method signature becomes unwieldy.
//! - Let the compiler guide additions: ablate public syntactic accessors in
//!   `item.rs` and replace call sites by adding only the minimal semantic
//!   method(s) here.

pub mod index;
pub mod reference;
mod storage_layout;
pub mod symbol;
use crate::analysis::HirAnalysisDb;
use crate::analysis::semantic::recv_arm_host_ty;
use crate::analysis::ty::AddressSpace;
use crate::analysis::ty::closure::closure_effect_requirements;
use crate::analysis::ty::corelib::{resolve_core_trait, resolve_lib_func_path};
use crate::analysis::ty::diagnostics::{ContractFieldLayoutIssue, ImplDiag, TyLowerDiag};
use crate::analysis::ty::effects::rows::RowKey;
use crate::analysis::ty::fold::TyFoldable;
use crate::analysis::ty::normalize::{
    impl_assoc_ty_diverges, normalize_from_assumptions,
    normalize_from_assumptions_with_observations, normalize_ty,
    normalize_ty_preserving_validity_with_observations,
};
use crate::analysis::ty::shape::{
    Shape, assoc_tys, check_param_product, check_return_shape, check_shape_value, is_param_product,
    lower_opaque_param, lower_opaque_param_with_observations, lower_param_product_with_minter,
    lower_return_shape_with_observations, lower_shape_value, may_name_shape, names_assoc_ty,
    names_shape_without_mode,
};
use crate::analysis::ty::trait_resolution::{
    GoalSatisfiability, assoc_type_implied_supertrait_bounds, is_goal_satisfiable,
};
use crate::analysis::ty::ty_def::{AssocTy, BorrowKind, Kind, ShapeMode};
use crate::analysis::ty::{
    ty_check::written_type_bounds,
    ty_error::{check_written_ty, has_non_visibility_written_ty_error},
};
use crate::hir_def::params::{FuncParamMode, KindBound as HirKindBound};
use crate::hir_def::scope_graph::ScopeId;
use crate::span::types::LazyTySpan;
use crate::span::{DesugaredOrigin, HirOrigin};
use crate::{HirDb, SpannedHirDb};
pub use reference::{
    FieldAccessView, HasReferences, MethodCallView, PathView, ReferenceView, Target, UsePathView,
};
use rustc_hash::{FxHashMap, FxHashSet};
use std::{collections::VecDeque, iter, ops::Range};
pub use storage_layout::{
    AllocatedContractStorageLayout, ContractFieldId, ContractLayoutEntry, ContractLayoutEntryKind,
    ContractLayoutError, ContractLayoutLane, ContractLayoutPath, ContractLayoutPathSegment,
    ContractLayoutReport, ContractLayoutValue, ContractStorageLayoutResult, FieldStorageLayout,
    ValidatedFieldLayoutPlan, ZeroInvalidReason, contract_field_lane, storage_lane_bytes,
};
pub(crate) use storage_layout::{storage_field_lanes, storage_slot_span};
pub use symbol::{
    IndexedReference, ReferenceIndex, SignatureWithSpan, SourceLocation, SymbolKind, SymbolView,
    item_kind_to_url_suffix, qualify_path_with_ingot_name, scope_to_doc_path,
};

pub fn lower_hir_kind_local<'db>(k: &HirKindBound) -> Kind<'db> {
    crate::analysis::ty::ty_lower::lower_kind(k)
}
use crate::analysis::ty::binder::Binder;
use crate::hir_def::*;
// When adding real methods, prefer calling internal lowering/normalization here
// rather than exposing raw syntax.
use crate::analysis::semantic::capability::array::ArrayLength;
use crate::analysis::ty::adt_def::{AdtCycleMember, AdtDef, AdtField, AdtRef};
use crate::analysis::ty::const_ty::{ConstBodyLowering, ConstTyData, LoweringContext};
use crate::analysis::ty::effects::{
    EffectKeyKind, ResolvedEffectKey, place_effect_provider_param_index_map, resolve_effect_key,
};
use crate::analysis::ty::trait_def::{
    ImplementorId, ImplementorOrigin, TraitInstId, does_impl_trait_conflict, impls_for_trait_def,
};
use crate::analysis::ty::trait_lower::{
    TraitRefLowerError, assoc_ty_mismatch_expected_kind, collect_implementor_methods,
    collect_trait_impls, lower_impl_trait, lower_trait_ref,
};
use crate::analysis::ty::trait_resolution::constraint::{
    collect_candidate_constraints, collect_constraints, collect_func_decl_constraints,
    collect_func_def_constraints,
};
use crate::analysis::ty::ty_def::{TyBase, TyData, TyParam};
use crate::analysis::ty::ty_lower::{GenericParamTypeSet, collect_generic_params};
use crate::analysis::ty::visitor::{TyVisitable, TyVisitor, walk_ty};
use crate::analysis::ty::{
    diagnostics::{TraitConstraintDiag, TyDiagCollection},
    provider::{
        ProviderKind, ProviderSemantics, RootProviderRegistration, RootProviderScope,
        provider_semantics, registered_root_providers,
    },
    trait_resolution::{PredicateListId, TraitSolveCx, WellFormedness, check_ty_wf},
    ty_check::{EffectParamSite, RecvArmResolution, recv_arm_resolution},
    ty_def::{InvalidCause, PrimTy, TyId},
    ty_error::{demanded_ground_const_cause, diag_from_invalid_cause},
    ty_lower::{
        TyAlias, lower_hir_ty, lower_hir_ty_with_minter, lower_kind_in_bounds, lower_opt_hir_ty,
        lower_type_alias, lower_type_alias_from_hir, lower_type_alias_from_hir_deferred,
    },
};
use crate::core::adt_lower::{lower_adt, lower_contract_fields};
use common::indexmap::IndexMap;
use common::ingot::IngotKind;
use indexmap::IndexSet;
use salsa::SalsaValue;
// Re-export from crate root for backwards compatibility
pub use crate::diagnosable as diagnostics;

/// Core-exposed entry point for alias lowering. Reads the HIR type_ref (core-visible)
/// and delegates to the analysis helper to keep visibility tight without shims.
pub(crate) fn lower_type_alias_body<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: TypeAlias<'db>,
) -> TyAlias<'db> {
    let hir_ty_opt = alias.type_ref(db).to_opt();
    lower_type_alias_from_hir(db, alias, hir_ty_opt)
}

/// The space a core alias's `#[pointer(space)]` retargets its `*T` into.
pub(crate) fn type_alias_pointer_space<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: TypeAlias<'db>,
) -> Option<AddressSpace> {
    if alias.top_mod(db).ingot(db).kind(db) != IngotKind::Core {
        return None;
    }
    let [arg] = alias
        .attributes(db)
        .get_attr(db, "pointer")?
        .args
        .as_slice()
    else {
        return None;
    };
    match arg.key_str(db)? {
        "storage" => Some(AddressSpace::Storage),
        "transient" => Some(AddressSpace::Transient),
        "calldata" => Some(AddressSpace::Calldata),
        "code" => Some(AddressSpace::Code),
        _ => None,
    }
}

pub(crate) fn lower_type_alias_body_deferred<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: TypeAlias<'db>,
) -> TyAlias<'db> {
    let hir_ty_opt = alias.type_ref(db).to_opt();
    lower_type_alias_from_hir_deferred(db, alias, hir_ty_opt)
}

/// The trait's implicit `Self: Trait` predicate.
pub(crate) fn trait_self_predicate<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
) -> TraitInstId<'db> {
    TraitInstId::new_simple(db, trait_, trait_.params(db).to_vec())
}

/// Appends `pred` to `preds` unless it is already present.
fn push_predicate<'db>(
    db: &'db dyn HirAnalysisDb,
    preds: PredicateListId<'db>,
    pred: TraitInstId<'db>,
) -> PredicateListId<'db> {
    if preds.list(db).contains(&pred) {
        return preds;
    }
    let mut merged = preds.list(db).to_vec();
    merged.push(pred);
    PredicateListId::new(db, merged)
}

/// Consolidated assumptions for any item kind.
pub fn constraints_for<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> PredicateListId<'db> {
    constraints_for_with_observations(db, item).0
}

pub(crate) fn constraints_for_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    use crate::analysis::semantic::access::trust::EvalObservations;
    use crate::analysis::ty::trait_resolution::constraint::collect_constraints_with_observations;

    match item {
        ItemKind::Struct(s) => {
            let (preds, obs) = collect_constraints_with_observations(db, s.into());
            (preds.instantiate_identity(), obs)
        }
        ItemKind::Enum(e) => {
            let (preds, obs) = collect_constraints_with_observations(db, e.into());
            (preds.instantiate_identity(), obs)
        }
        // Contracts have no generic parameters, so no constraints
        ItemKind::Contract(_) => (PredicateListId::empty_list(db), EvalObservations::EMPTY),
        ItemKind::Func(f) => (
            collect_func_def_constraints(db, f.into(), true).instantiate_identity(),
            crate::analysis::ty::trait_resolution::constraint::callable_bounds_observations(
                db,
                f.into(),
            ),
        ),
        ItemKind::Impl(i) => {
            let (preds, obs) = collect_constraints_with_observations(db, i.into());
            (preds.instantiate_identity(), obs)
        }
        ItemKind::Trait(t) => {
            let (preds, obs) = collect_constraints_with_observations(db, t.into());
            (
                push_predicate(
                    db,
                    preds.instantiate_identity(),
                    trait_self_predicate(db, t),
                ),
                obs,
            )
        }
        ItemKind::ImplTrait(i) => {
            let (preds, obs) = collect_constraints_with_observations(db, i.into());
            (preds.instantiate_identity(), obs)
        }
        ItemKind::TypeAlias(a) => {
            let (preds, obs) = collect_constraints_with_observations(db, a.into());
            (preds.instantiate_identity(), obs)
        }
        _ => (PredicateListId::empty_list(db), EvalObservations::EMPTY),
    }
}

/// The full assumption set in scope for proving obligations *inside* `item`:
/// the item's declared constraints (including its parents'), the implicit
/// `Self: Trait` predicate for traits and trait items, and all implied bounds
/// (super-trait closure and associated-type bounds).
///
/// Use this for well-formedness and satisfiability *checks*. Lowering an
/// item's own header (super-trait refs, where-clause subjects, generic-param
/// bounds) must use [`header_constraints_for`] instead: assuming `Self: Trait`
/// while the trait's own interface is still being lowered can recurse through
/// the in-progress definition.
pub fn param_env<'db>(db: &'db dyn HirAnalysisDb, item: ItemKind<'db>) -> PredicateListId<'db> {
    let preds = constraints_for(db, item);
    let preds = match item {
        // The trait's own self-predicate is added by `constraints_for`.
        ItemKind::Trait(_) => preds,
        _ => match item.scope().parent_item(db) {
            Some(ItemKind::Trait(trait_)) => {
                push_predicate(db, preds, trait_self_predicate(db, trait_))
            }
            _ => preds,
        },
    };
    preds.extend_all_bounds(db)
}

/// Unelaborated assumptions for checking `func`'s body: the declared
/// constraints (including the parent item's) plus the implicit
/// `Self: mut? Trait` predicate for trait methods, so a default body used at
/// `mut` calls its trait's `mut?` methods at `mut`. The `mut` body of a
/// method with one body per mode is that method at `mut`: its
/// implementation's `mut?` bounds are `mut`. Effect-derived bounds are
/// layered on separately by the body checker.
pub(crate) fn func_body_assumptions<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
) -> PredicateListId<'db> {
    func_body_assumptions_with_observations(db, func).0
}

pub(crate) fn func_body_assumptions_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let preds = collect_func_decl_constraints(db, func.into(), true).instantiate_identity();
    let obs = crate::analysis::ty::trait_resolution::constraint::callable_bounds_observations(
        db,
        func.into(),
    );
    let preds = match func.scope().parent_item(db) {
        Some(ItemKind::Trait(trait_)) => push_predicate(
            db,
            preds,
            trait_self_predicate(db, trait_).with_mode(db, ModeMarker::MaybeMut),
        ),
        Some(ItemKind::ImplTrait(_)) if func.is_mut_body(db) => {
            preds.at_mode(db, Some(BorrowKind::Mut))
        }
        _ => preds,
    };
    (preds, obs)
}

/// Trait header validation must not assume `Self: Trait` yet.
///
/// The synthetic self-predicate from [`constraints_for`] is only valid once the trait
/// interface has been established. Using it while lowering the trait's own super-traits or
/// where-predicate headers can make projection resolution recurse through the in-progress trait
/// definition.
pub(crate) fn header_constraints_for<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> PredicateListId<'db> {
    header_constraints_for_with_observations(db, item).0
}

pub(crate) fn header_constraints_for_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> (
    PredicateListId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    match item {
        ItemKind::Trait(trait_) => {
            let (preds, obs) =
                crate::analysis::ty::trait_resolution::constraint::collect_constraints_with_observations(
                    db,
                    trait_.into(),
                );
            (preds.instantiate_identity(), obs)
        }
        _ => constraints_for_with_observations(db, item),
    }
}

fn canonicalize_effect_binding_trait_inst<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_inst: TraitInstId<'db>,
) -> TraitInstId<'db> {
    let mut assoc = trait_inst
        .assoc_ty_bindings(db)
        .into_iter()
        .collect::<Vec<_>>();
    assoc.sort_by_key(|(lhs, _)| *lhs);
    TraitInstId::new(
        db,
        trait_inst.def(db),
        trait_inst.args(db).to_vec(),
        assoc.into_iter().collect::<IndexMap<_, _>>(),
        ModeMarker::None,
    )
}

/// `func`'s effects where it is used at `mode`: a `mut?` effect is `mut` at
/// `mut`.
fn func_effect_requirements_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> Vec<EffectRequirement<'db>> {
    let assumptions = collect_func_decl_constraints(db, func.into(), true).instantiate_identity();
    func.effects(db)
        .data(db)
        .iter()
        .enumerate()
        .filter_map(|(idx, effect)| {
            let key_syntax = effect.key_ty.to_opt()?;
            let binding_name = effect
                .name
                .or_else(|| key_syntax.as_path(db)?.ident(db).to_opt())
                .unwrap_or_else(|| IdentId::new(db, "_effect".to_string()));
            let key = match resolve_effect_key(db, key_syntax, func.scope(), assumptions)
                .into_requirement_key(db)
            {
                EffectRequirementKey::Trait(trait_inst) => EffectRequirementKey::Trait(
                    canonicalize_effect_binding_trait_inst(db, trait_inst),
                ),
                key => key,
            };
            Some(EffectRequirement {
                binding_name,
                key,
                is_mut: match effect.mode {
                    ModeMarker::None => false,
                    ModeMarker::Mut => true,
                    ModeMarker::MaybeMut => mode == Some(BorrowKind::Mut),
                },
                binding_site: EffectParamSite::Func(func, mode),
                binding_idx: idx as u32,
                binding_ty: key_syntax,
            })
        })
        .collect()
}

/// A function's providers: one per type-keyed or trait-keyed effect, then
/// its root's. A type key's provider is a place of the key's type, and a
/// trait key's is of the function's provider parameter for the effect.
fn func_provider_bindings_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> Vec<ProviderBinding<'db>> {
    let requirements = func.effect_requirements(db, mode);
    let provider_map = place_effect_provider_param_index_map(db, func);
    let provider_params = CallableDef::Func(func).params(db);
    let mut providers = requirements
        .iter()
        .filter_map(|requirement| {
            let provider_ty = match requirement.key {
                EffectRequirementKey::Type(key_ty) => key_ty,
                EffectRequirementKey::Trait(_) => {
                    let provider_param_idx = provider_map
                        .get(requirement.binding_idx as usize)
                        .copied()
                        .flatten()?;
                    *provider_params.get(provider_param_idx)?
                }
                EffectRequirementKey::Row(_) | EffectRequirementKey::Other => return None,
            };
            Some(ProviderBinding {
                provider_idx: requirement.binding_idx,
                provider_ty,
                is_mut: requirement.is_mut,
                source: ProviderSource::UsesParam {
                    site: EffectParamSite::Func(func, mode).slot_site(db, requirement.binding_idx),
                    requirement_idx: requirement.binding_idx,
                },
                semantics: effect_param_provider_semantics(db, provider_ty, &requirement.key),
            })
        })
        .collect::<Vec<_>>();

    providers.extend(
        registered_root_providers(db, EffectParamSite::Func(func, mode))
            .iter()
            .cloned()
            .map(|registration| {
                let provider_ty = registration.provider_ty;
                ProviderBinding {
                    provider_idx: registration.func_provider_idx(),
                    provider_ty,
                    is_mut: true,
                    source: ProviderSource::RootProvider {
                        scope: RootProviderScope::Func(func),
                        registration,
                    },
                    semantics: provider_semantics(db, provider_ty),
                }
            }),
    );
    providers
}

fn func_effect_resolutions_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> Vec<ResolvedEffectBinding> {
    let providers = provider_bindings_for_site(db, EffectParamSite::Func(func, mode));
    let explicit_provider_idx = providers
        .iter()
        .filter_map(|provider| match provider.source {
            ProviderSource::UsesParam {
                requirement_idx, ..
            } => Some((requirement_idx, provider.provider_idx)),
            ProviderSource::RootProvider { .. } | ProviderSource::ContractField { .. } => None,
        })
        .collect::<FxHashMap<_, _>>();
    let root_provider_idx = providers.iter().find_map(|provider| match provider.source {
        ProviderSource::RootProvider { .. } => Some(provider.provider_idx),
        ProviderSource::UsesParam { .. } | ProviderSource::ContractField { .. } => None,
    });

    func.effect_requirements(db, mode)
        .iter()
        .filter(|requirement| {
            matches!(
                requirement.key.kind(),
                EffectKeyKind::Type | EffectKeyKind::Trait
            )
        })
        .filter_map(|requirement| {
            explicit_provider_idx
                .get(&requirement.binding_idx)
                .copied()
                .or(root_provider_idx)
                .map(|provider_idx| ResolvedEffectBinding {
                    requirement_idx: requirement.binding_idx,
                    provider_idx,
                })
        })
        .collect()
}

fn contract_effect_requirements_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
) -> Vec<EffectRequirement<'db>> {
    let assumptions = PredicateListId::empty_list(db);
    let site = EffectParamSite::Contract(contract);
    contract
        .effects(db)
        .data(db)
        .iter()
        .enumerate()
        .filter_map(|(idx, effect)| {
            let key_syntax = effect.key_ty.to_opt()?;
            let binding_name = effect
                .name
                .or_else(|| key_syntax.as_path(db)?.ident(db).to_opt())
                .unwrap_or_else(|| IdentId::new(db, "_effect".to_string()));
            let (key_kind, key_ty, key_trait) =
                resolve_effect_key(db, key_syntax, contract.scope(), assumptions).into_parts(db);
            let key_trait = key_trait.map(|key| canonicalize_effect_binding_trait_inst(db, key));
            Some(EffectRequirement {
                binding_name,
                key: EffectRequirementKey::from_parts(key_kind, key_ty, key_trait),
                is_mut: effect.is_mut(),
                binding_site: site,
                binding_idx: idx as u32,
                binding_ty: key_syntax,
            })
        })
        .collect()
}

fn lower_self_fallback_param_ty_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    hir_ty: TypeId<'db>,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    match hir_ty.data(db) {
        TypeKind::Path(path) if path.to_opt().is_some_and(|path| path.is_self_ty(db)) => {
            let (self_ty, self_obs) = func.expected_self_ty_with_observations(db);
            if let Some(ty) = self_ty {
                return (ty, self_obs);
            }
            let (ty, lower_obs) = crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
                db,
                hir_ty,
                func.scope(),
                func.assumptions(db),
            );
            (ty, self_obs.union(db, lower_obs))
        }
        _ => crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
            db,
            hir_ty,
            func.scope(),
            func.assumptions(db),
        ),
    }
}

/// The shape of `func`'s parameter `idx` where `func` is used at `mode`, if
/// the parameter is a product (`_ (i, x): (own usize, ref T)`).
#[salsa::tracked]
fn func_param_product<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    idx: usize,
    mode: Option<BorrowKind>,
) -> (
    Option<Shape<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    use crate::analysis::semantic::access::trust::EvalObservations;

    let mut obs = EvalObservations::EMPTY;
    let Some(hir_ty) = func
        .params_list(db)
        .to_opt()
        .and_then(|list| list.data(db).get(idx))
        .and_then(|param| param.ty.to_opt())
    else {
        return (None, obs);
    };
    // A parameter naming an associated shape takes a value of it whole.
    if may_name_shape(db, hir_ty, func.is_maybe_mut(db))
        && let Some(opaque) = lower_opaque_param_with_observations(
            db,
            hir_ty,
            func.scope(),
            func.assumptions(db),
            mode,
            &mut obs,
        )
    {
        return (Some(opaque), obs);
    }
    // Decided from the written type, before the function's constraints,
    // which may need its other parameters' types.
    if !is_param_product(db, hir_ty) {
        return (None, obs);
    }
    let (scope, assumptions) = (func.scope(), func.assumptions(db));
    let cx = crate::analysis::ty::const_ty::LoweringContext::new();
    let product = lower_param_product_with_minter(db, hir_ty, scope, assumptions, mode, &cx);
    obs = obs.union(db, cx.observations());
    let Some(product) = product else {
        return (None, obs);
    };
    let (normalized, norm_obs) =
        normalize_from_assumptions_with_observations(db, product, scope, assumptions);
    (Some(normalized), obs.union(db, norm_obs))
}

#[salsa::tracked]
fn func_return_shape<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> (
    Option<Shape<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let Some(hir_ty) = func.ret_type_ref(db) else {
        return (
            None,
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    };
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let shape = lower_return_shape_with_observations(
        db,
        hir_ty,
        func.scope(),
        func.assumptions(db),
        mode,
        &mut obs,
    );
    (shape.has_access().then_some(shape), obs)
}

/// Whether `func` is a `mut?` function: its signature mentions `mut?`, in a
/// parameter, its return, an effect or a bound. Only syntax decides it, since
/// nearly every query asks for a function's modes.
#[salsa::tracked(returns(copy))]
fn func_is_maybe_mut<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>) -> bool {
    signature_mentions_maybe_mut(db, func, |_| true)
}

/// Whether `func`'s signature mentions `mut?` in a parameter, its return, a
/// bound, or an effect that `counts`.
pub(crate) fn signature_mentions_maybe_mut<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    counts: impl Fn(&EffectParam<'db>) -> bool,
) -> bool {
    let mentions = |ty: Option<TypeId<'db>>| ty.is_some_and(|ty| ty.mentions_maybe_mut(db));
    let bounds_mention = |bounds: &[TypeBound<'db>]| {
        bounds
            .iter()
            .any(|bound| matches!(bound, TypeBound::Trait(_, ModeMarker::MaybeMut)))
    };
    func.params_list(db).to_opt().is_some_and(|params| {
        params
            .data(db)
            .iter()
            .any(|param| mentions(param.ty.to_opt()))
    }) || mentions(func.ret_type_ref(db))
        || func
            .declared_effects(db)
            .data(db)
            .iter()
            .any(|effect| effect.mode == ModeMarker::MaybeMut && counts(effect))
        || func
            .generic_params(db)
            .data(db)
            .iter()
            .any(|param| match param {
                GenericParam::Type(param) => bounds_mention(&param.bounds),
                GenericParam::Const(_) => false,
            })
        || func
            .where_clause(db)
            .type_predicates(db)
            .any(|(_, predicate)| bounds_mention(&predicate.bounds))
}

/// Call checking and callee planning elaborate the same parameters repeatedly.
#[salsa::tracked]
fn func_arg_tys_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
) -> (
    Vec<Binder<'db, TyId<'db>>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let tys = func
        .params(db)
        .enumerate()
        .map(|(idx, _)| {
            let (ty, arg_obs) = func_arg_ty(db, func, idx).expect("function parameter exists");
            obs = obs.union(db, arg_obs);
            ty
        })
        .collect();
    (tys, obs)
}

#[salsa::tracked(returns(copy))]
fn func_arg_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    idx: usize,
) -> Option<(
    Binder<'db, TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
)> {
    use crate::analysis::semantic::access::trust::EvalObservations;

    let param = func.params_list(db).to_opt()?.data(db).get(idx)?;
    // A misplaced spread is reported where it is written, and lists nothing.
    if func.is_misplaced_spread(db, idx) {
        return Some((
            Binder::bind(func.into(), TyId::invalid(db, InvalidCause::Other)),
            EvalObservations::EMPTY,
        ));
    }
    // A product's type is its parts' types.
    let &(ref product, mut obs) = func_param_product(db, func, idx, None);
    if let Some(product) = product {
        return Some((Binder::bind(func.into(), product.erased_ty(db)), obs));
    }
    // The mode is the parameter's, not part of its type.
    let (ty, ty_obs) = match (
        param
            .ty
            .to_opt()
            .and_then(|ty| ty.without_mode(db).to_opt()),
        param.is_self_param(db),
        param.self_ty_fallback,
    ) {
        (Some(hir_ty), true, true) => {
            lower_self_fallback_param_ty_with_observations(db, func, hir_ty)
        }
        (Some(hir_ty), _, _) => {
            let assumptions = func.assumptions(db);
            let (lowered, lower_obs) = crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
                db,
                hir_ty,
                func.scope(),
                assumptions,
            );
            let (normalized, norm_obs) = normalize_from_assumptions_with_observations(
                db,
                lowered,
                func.scope(),
                assumptions,
            );
            (normalized, lower_obs.union(db, norm_obs))
        }
        (None, _, _) => (
            TyId::invalid(db, InvalidCause::ParseError),
            EvalObservations::EMPTY,
        ),
    };
    obs = obs.union(db, ty_obs);
    Some((Binder::bind(func.into(), ty), obs))
}

#[salsa::tracked]
fn struct_ctor_arg_tys<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: Struct<'db>,
) -> Vec<Binder<'db, TyId<'db>>> {
    struct_.as_adt(db).fields(db)[0].iter_types(db).collect()
}

#[salsa::tracked]
fn variant_ctor_arg_tys<'db>(
    db: &'db dyn HirAnalysisDb,
    enum_: Enum<'db>,
    idx: usize,
) -> Vec<Binder<'db, TyId<'db>>> {
    enum_.as_adt(db).fields(db)[idx].iter_types(db).collect()
}

// Top‑level module items ----------------------------------------------------

impl<'db> TopLevelMod<'db> {
    // Note: callers currently use `scope_graph`-based traversal for modules.
    // If we find repetition in analysis or diagnostics, consider adding
    // semantic child-iteration helpers here instead of reaching into HIR.
}

impl<'db> Mod<'db> {
    // Note: semantic child iteration and module-scoped diagnostics can be
    // added here if direct `scope_graph` traversal in analysis becomes noisy.
}

impl<'db> ScopeId<'db> {
    /// The arithmetic mode of the code in this scope, which is lexical: the
    /// innermost `#[arithmetic]` on an enclosing function or module, then the
    /// file's `#![arithmetic]`, then the ingot's, and otherwise checked. A
    /// function's covers its body, including the closures and constant
    /// expressions there, but not the constants in its signature, such as
    /// its `where` conditions.
    pub fn arithmetic_mode(self, db: &'db dyn HirDb) -> ArithmeticMode {
        self.source_arithmetic_mode(db).unwrap_or_else(|| {
            match self.top_mod(db).ingot(db).arithmetic_mode(db) {
                Some(common::config::ArithmeticMode::Unchecked) => ArithmeticMode::Unchecked,
                Some(common::config::ArithmeticMode::Checked) | None => ArithmeticMode::Checked,
            }
        })
    }

    /// The arithmetic mode this scope's source selects with an `#[arithmetic]`
    /// or `#![arithmetic]` attribute. Without one, the mode comes from
    /// configuration, which a profile or a dependent ingot can change.
    pub fn source_arithmetic_mode(self, db: &'db dyn HirDb) -> Option<ArithmeticMode> {
        let mut inner = None;
        let mut scope = Some(self);
        while let Some(current) = scope
            && !matches!(current, ScopeId::Item(ItemKind::TopMod(_)))
        {
            let attrs = match current {
                ScopeId::Item(ItemKind::Func(func))
                    if inner.is_none_or(|inner| {
                        func.body(db).is_some_and(|body| inner == body.scope())
                    }) =>
                {
                    Some(func.attributes(db))
                }
                ScopeId::Item(ItemKind::Mod(mod_)) => Some(mod_.attributes(db)),
                _ => None,
            };
            if let Some(mode) = attrs.and_then(|attrs| attrs.arithmetic_mode(db)) {
                return Some(mode);
            }
            inner = Some(current);
            scope = current.parent(db);
        }
        self.top_mod(db).attributes(db).arithmetic_mode(db)
    }
}

// Function items ------------------------------------------------------------

impl<'db> Func<'db> {
    /// Semantic predicate list (assumptions) for this function.
    pub(crate) fn assumptions(self, db: &'db dyn HirAnalysisDb) -> PredicateListId<'db> {
        constraints_for(db, self.into())
    }

    /// Returns true if this function declares an explicit return type.
    pub fn has_explicit_return_ty(self, db: &'db dyn HirDb) -> bool {
        self.ret_type_ref(db).is_some()
    }

    /// Explicit return type if annotated in source; `None` when the
    /// function has no explicit return type. A projection's return type is
    /// its shape's erased type.
    fn explicit_return_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (shape, obs) = self.return_shape_with_observations(db, self.modes(db)[0]);
        if let Some(shape) = shape {
            return (Some(shape.erased_ty(db)), obs);
        }
        let assumptions = self.assumptions(db);
        let Some(hir) = self.ret_type_ref(db) else {
            return (None, obs);
        };
        let (ty, lower_obs) = crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
            db,
            hir,
            self.scope(),
            assumptions,
        );
        (Some(ty), obs.union(db, lower_obs))
    }

    pub(crate) fn return_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (ty, obs) = self.explicit_return_ty_with_observations(db);
        (ty.unwrap_or_else(|| TyId::unit(db)), obs)
    }

    /// Semantic return type. When absent in source, this is `unit`.
    pub fn return_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.return_ty_with_observations(db).0
    }

    /// The return shape of a projection used at `mode`: a function whose
    /// return mentions `ref`, `mut` or `mut?`. `None` for ordinary
    /// functions.
    pub fn return_shape(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> Option<&'db Shape<'db>> {
        func_return_shape(db, self, mode).0.as_ref()
    }

    pub(crate) fn return_shape_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> (
        Option<&'db Shape<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (shape, obs) = func_return_shape(db, self, mode);
        (shape.as_ref(), *obs)
    }

    /// Whether the function is a projection, at every mode it has.
    pub fn is_projection(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.return_shape(db, self.modes(db)[0]).is_some()
    }

    /// Whether this is a `mut?` function, used at `ref` or at `mut`.
    pub fn is_maybe_mut(self, db: &'db dyn HirAnalysisDb) -> bool {
        func_is_maybe_mut(db, self)
    }

    /// Whether this is the `mut` body of a method its implementation gives
    /// one body per mode: the other function of its name is the `ref` body.
    pub fn is_mut_body(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.containing_impl_trait(db)
            .and_then(|impl_trait| lower_impl_trait(db, impl_trait))
            .zip(self.name(db).to_opt())
            .is_some_and(|(implementor, name)| {
                collect_implementor_methods(db, implementor)
                    .mut_bodies
                    .get(&name)
                    == Some(&self)
            })
    }

    /// The modes the function is checked and used at: `ref` and `mut` for a
    /// `mut?` function, none for any other.
    pub fn modes(self, db: &'db dyn HirAnalysisDb) -> &'static [Option<BorrowKind>] {
        if self.is_maybe_mut(db) {
            &[Some(BorrowKind::Ref), Some(BorrowKind::Mut)]
        } else {
            &[None]
        }
    }

    /// Semantic argument types bound to identity parameters.
    pub fn arg_tys(self, db: &'db dyn HirAnalysisDb) -> &'db [Binder<'db, TyId<'db>>] {
        self.arg_tys_with_observations(db).0
    }

    pub(crate) fn arg_tys_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        &'db [Binder<'db, TyId<'db>>],
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (tys, obs) = func_arg_tys_with_evidence(db, self);
        (tys.as_slice(), *obs)
    }

    /// Semantic type of argument `idx` bound to identity parameters, lowering
    /// only that parameter.
    pub fn arg_ty(self, db: &'db dyn HirAnalysisDb, idx: usize) -> Option<Binder<'db, TyId<'db>>> {
        self.arg_ty_with_observations(db, idx).map(|(b, _)| b)
    }

    pub(crate) fn arg_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        idx: usize,
    ) -> Option<(
        Binder<'db, TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    )> {
        func_arg_ty(db, self, idx)
    }

    /// Semantic receiver type if this is a method (first argument), else None.
    pub fn receiver_ty(self, db: &'db dyn HirAnalysisDb) -> Option<Binder<'db, TyId<'db>>> {
        if self.is_method(db) {
            self.arg_ty(db, 0)
        } else {
            None
        }
    }

    pub(crate) fn expected_self_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        use crate::analysis::semantic::access::trust::EvalObservations;

        match self.scope().parent(db) {
            Some(ScopeId::Item(ItemKind::Trait(tr))) => {
                (Some(tr.self_param(db)), EvalObservations::EMPTY)
            }
            Some(ScopeId::Item(ItemKind::ImplTrait(it))) => {
                let (ty, obs) = it.ty_with_observations(db);
                (Some(ty), obs)
            }
            Some(ScopeId::Item(ItemKind::Impl(im))) => {
                let (ty, obs) = im.ty_with_observations(db);
                (Some(ty), obs)
            }
            _ => (None, EvalObservations::EMPTY),
        }
    }

    /// Expected `Self` type for this function when it is an associated method.
    /// - In trait: the trait's `Self` parameter (identity instantiation)
    /// - In impl/impl_trait: the implementor type
    pub fn expected_self_ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        self.expected_self_ty_with_observations(db).0
    }

    /// The errors in the explicit return type where it is written (see
    /// [`check_written_ty`]).
    pub(crate) fn check_ret_ty(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let Some(hir_ty) = self.ret_type_ref(db) else {
            return Vec::new();
        };
        let span = self.span().sig().ret_ty();
        let mut errors =
            check_return_shape(db, hir_ty, self.scope(), span.clone(), self.assumptions(db));
        if errors.is_empty() && self.return_lacks_mode(db) {
            errors.push(TyLowerDiag::ShapeWithoutMode(span.into()).into());
        }
        errors
    }

    /// Whether the return names an associated shape without a mode, where
    /// nothing gives it one (3-0084).
    pub fn return_lacks_mode(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.return_shape(db, self.modes(db)[0])
            .is_some_and(|shape| names_shape_without_mode(db, shape))
    }

    /// Returns the containing `impl Trait` block if this function is a method
    /// inside an impl trait block.
    pub fn containing_impl_trait(self, db: &'db dyn HirDb) -> Option<ImplTrait<'db>> {
        match self.scope().parent(db)? {
            ScopeId::Item(ItemKind::ImplTrait(impl_trait)) => Some(impl_trait),
            _ => None,
        }
    }

    /// Returns the containing trait if this function is a method inside a trait definition.
    /// Whether parameter `idx` is a spread where none may stand: anywhere
    /// but last in a trait method's declaration.
    pub fn is_misplaced_spread(self, db: &'db dyn HirDb, idx: usize) -> bool {
        self.params_list(db).to_opt().is_some_and(|params| {
            let params = params.data(db);
            params.get(idx).is_some_and(|param| param.is_spread())
                && (self.body(db).is_some()
                    || self.containing_trait(db).is_none()
                    || idx + 1 != params.len())
        })
    }

    pub fn containing_trait(self, db: &'db dyn HirDb) -> Option<Trait<'db>> {
        match self.scope().parent(db)? {
            ScopeId::Item(ItemKind::Trait(trait_)) => Some(trait_),
            _ => None,
        }
    }

    /// Returns the containing inherent `impl` block if this function is a method
    /// inside an `impl` block (not an `impl Trait` block).
    pub fn containing_impl(self, db: &'db dyn HirDb) -> Option<Impl<'db>> {
        match self.scope().parent(db)? {
            ScopeId::Item(ItemKind::Impl(impl_)) => Some(impl_),
            _ => None,
        }
    }

    /// If this function is a method inside an `impl Trait` block, returns the
    /// corresponding trait method definition.
    ///
    /// Returns `None` if:
    /// - This function is not inside an impl trait block
    /// - The impl trait block's trait cannot be resolved
    /// - No matching method exists in the trait definition
    pub fn trait_method_def(self, db: &'db dyn HirAnalysisDb) -> Option<Func<'db>> {
        let impl_trait = self.containing_impl_trait(db)?;
        let trait_ = impl_trait.trait_def(db)?;
        let method_name = self.name(db).to_opt()?;

        trait_
            .methods(db)
            .find(|m| m.name(db).to_opt() == Some(method_name))
    }
}

// Call site analysis --------------------------------------------------------

/// A call site found inside a function body.
#[derive(Clone, Debug)]
pub struct CallSiteView<'db> {
    pub body: Body<'db>,
    pub expr_id: ExprId,
    pub kind: CallSiteKind<'db>,
}

/// Discriminant for the shape of a call expression.
#[derive(Clone, Debug)]
pub enum CallSiteKind<'db> {
    FnCall,
    MethodCall { method_name: Partial<IdentId<'db>> },
}

impl<'db> CallSiteView<'db> {
    /// Resolve the callee of this call site via type checking. A call of a
    /// callable value, such as a closure, has none: it runs the method of the
    /// value's `Fn` trait, which the call doesn't name.
    pub fn target(&self, db: &'db dyn HirAnalysisDb) -> Option<CallableDef<'db>> {
        use crate::analysis::ty::ty_check::check_func_body;
        let func = self.body.containing_func(db)?;
        let (_, typed_body) = check_func_body(db, func);
        if matches!(self.kind, CallSiteKind::FnCall)
            && typed_body.call_receiver(db, self.expr_id).is_some()
        {
            return None;
        }
        typed_body
            .callable_expr(self.expr_id)
            .map(|c| c.callable_def)
    }

    /// Span of the callee name at the call site (function path or method name).
    pub fn callee_span(&self) -> crate::span::DynLazySpan<'db> {
        let expr_span = self.expr_id.span(self.body);
        match &self.kind {
            CallSiteKind::FnCall => expr_span.into_call_expr().callee().into(),
            CallSiteKind::MethodCall { .. } => {
                expr_span.into_method_call_expr().method_name().into()
            }
        }
    }

    /// Span of the entire call expression.
    pub fn call_span(&self) -> crate::span::DynLazySpan<'db> {
        self.expr_id.span(self.body).into()
    }

    /// The function containing this call site.
    pub fn containing_func(&self, db: &'db dyn HirDb) -> Option<Func<'db>> {
        self.body.containing_func(db)
    }
}

impl<'db> Body<'db> {
    /// Enumerate all call sites (function calls and method calls) in this body.
    pub fn call_sites(self, db: &'db dyn HirDb) -> Vec<CallSiteView<'db>> {
        let mut sites = Vec::new();
        for (expr_id, partial_expr) in self.exprs(db).iter() {
            let Partial::Present(expr) = partial_expr else {
                continue;
            };
            match expr {
                Expr::Call(_, _) => {
                    sites.push(CallSiteView {
                        body: self,
                        expr_id,
                        kind: CallSiteKind::FnCall,
                    });
                }
                Expr::MethodCall(_, method_name, _, _) => {
                    sites.push(CallSiteView {
                        body: self,
                        expr_id,
                        kind: CallSiteKind::MethodCall {
                            method_name: *method_name,
                        },
                    });
                }
                _ => {}
            }
        }
        sites
    }
}

impl<'db> CallableDef<'db> {
    /// The declaration whose parameter schema interprets this callable's
    /// signature: the function itself, or a variant constructor's enum.
    pub fn generic_owner(self) -> GenericParamOwner<'db> {
        match self {
            Self::Func(func) => func.into(),
            Self::VariantCtor(variant) => variant.enum_.into(),
            Self::StructCtor(struct_) => struct_.into(),
        }
    }

    pub fn name_span(self) -> crate::span::DynLazySpan<'db> {
        match self {
            Self::Func(func) => func.span().name().into(),
            Self::VariantCtor(v) => v.span().name().into(),
            Self::StructCtor(s) => s.span().name().into(),
        }
    }

    pub fn is_method(self, db: &dyn HirDb) -> bool {
        match self {
            Self::Func(func) => func.is_method(db),
            Self::VariantCtor(..) | Self::StructCtor(..) => false,
        }
    }

    pub fn has_body(self, db: &dyn HirDb) -> bool {
        match self {
            Self::Func(func) => func.body(db).is_some(),
            Self::VariantCtor(..) | Self::StructCtor(..) => false,
        }
    }

    pub fn is_must_use(self, db: &'db dyn HirDb) -> bool {
        match self {
            Self::Func(func) => func.is_must_use(db),
            Self::VariantCtor(..) | Self::StructCtor(..) => false,
        }
    }

    pub fn ingot(self, db: &'db dyn HirDb) -> common::ingot::Ingot<'db> {
        match self {
            Self::Func(func) => func.top_mod(db).ingot(db),
            Self::VariantCtor(v) => v.enum_.top_mod(db).ingot(db),
            Self::StructCtor(s) => s.top_mod(db).ingot(db),
        }
    }

    pub fn ingot_view(self, db: &'db dyn HirDb) -> crate::hir_def::IngotView<'db> {
        match self {
            Self::Func(func) => func.top_mod(db).ingot_view(db),
            Self::VariantCtor(v) => v.enum_.top_mod(db).ingot_view(db),
            Self::StructCtor(s) => s.top_mod(db).ingot_view(db),
        }
    }

    pub fn scope(self) -> ScopeId<'db> {
        match self {
            Self::Func(func) => func.scope(),
            Self::VariantCtor(v) => ScopeId::Variant(v),
            Self::StructCtor(s) => s.scope(),
        }
    }

    pub fn param_list_span(self) -> crate::span::DynLazySpan<'db> {
        match self {
            Self::Func(func) => func.span().params().into(),
            Self::VariantCtor(v) => v.span().tuple_type().into(),
            Self::StructCtor(s) => s.span().fields().into(),
        }
    }

    pub fn param_span(self, idx: usize) -> crate::span::DynLazySpan<'db> {
        match self {
            Self::Func(func) => func.span().params().param(idx).into(),
            Self::VariantCtor(var) => var.span().tuple_type().elem_ty(idx).into(),
            Self::StructCtor(s) => s.span().fields().field(idx).ty().into(),
        }
    }

    pub fn params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        match self {
            Self::Func(func) => collect_generic_params(db, func.into()).params(db),
            Self::VariantCtor(var) => {
                let adt = var.enum_.as_adt(db);
                adt.params(db)
            }
            Self::StructCtor(s) => s.as_adt(db).params(db),
        }
    }

    pub fn explicit_params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        match self {
            Self::Func(func) => collect_generic_params(db, func.into()).explicit_params(db),
            Self::VariantCtor(var) => {
                let adt = var.enum_.as_adt(db);
                adt.params(db)
            }
            Self::StructCtor(s) => s.as_adt(db).params(db),
        }
    }

    pub fn offset_to_explicit_params_position(self, db: &'db dyn HirAnalysisDb) -> usize {
        match self {
            Self::Func(func) => {
                collect_generic_params(db, func.into()).offset_to_explicit_params_position(db)
            }
            // Constructors don't have implicit self parameters
            Self::VariantCtor(_) | Self::StructCtor(_) => 0,
        }
    }

    /// Callable name (if present). Variant ctors may be absent when the name is elided.
    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        match self {
            Self::Func(func) => func.name(db).to_opt(),
            Self::VariantCtor(var) => var.ident(db),
            Self::StructCtor(s) => s.name(db).to_opt(),
        }
    }

    pub fn param_label(self, db: &'db dyn HirDb, idx: usize) -> Option<IdentId<'db>> {
        match self {
            Self::Func(func) => func.param_label(db, idx),
            Self::VariantCtor(_) | Self::StructCtor(_) => None,
        }
    }

    pub fn param_label_or_name(self, db: &'db dyn HirDb, idx: usize) -> Option<FuncParamName<'db>> {
        match self {
            Self::Func(func) => func.param_label_or_name(db, idx),
            Self::VariantCtor(_) | Self::StructCtor(_) => None,
        }
    }

    pub fn arg_tys(self, db: &'db dyn HirAnalysisDb) -> &'db [Binder<'db, TyId<'db>>] {
        self.arg_tys_with_observations(db).0
    }

    pub(crate) fn arg_tys_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        &'db [Binder<'db, TyId<'db>>],
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        use crate::analysis::semantic::access::trust::EvalObservations;

        match self {
            Self::Func(func) => func.arg_tys_with_observations(db),
            Self::VariantCtor(var) => {
                let obs = var
                    .enum_
                    .as_adt(db)
                    .fields(db)
                    .get(var.idx as usize)
                    .map_or(EvalObservations::EMPTY, |fields| fields.observations(db));
                (variant_ctor_arg_tys(db, var.enum_, var.idx as usize), obs)
            }
            Self::StructCtor(s) => {
                let obs = s
                    .as_adt(db)
                    .fields(db)
                    .first()
                    .map_or(EvalObservations::EMPTY, |fields| fields.observations(db));
                (struct_ctor_arg_tys(db, s), obs)
            }
        }
    }

    /// Semantic type of argument `idx`, lowering only that argument.
    pub fn arg_ty(self, db: &'db dyn HirAnalysisDb, idx: usize) -> Option<Binder<'db, TyId<'db>>> {
        match self {
            Self::Func(func) => func.arg_ty(db, idx),
            Self::VariantCtor(var) => {
                let adt = var.enum_.as_adt(db);
                adt.fields(db)[var.idx as usize].iter_types(db).nth(idx)
            }
            Self::StructCtor(s) => s.as_adt(db).fields(db)[0].iter_types(db).nth(idx),
        }
    }

    pub fn ret_ty(self, db: &'db dyn HirAnalysisDb) -> Binder<'db, TyId<'db>> {
        self.ret_ty_with_observations(db).0
    }

    pub(crate) fn ret_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Binder<'db, TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        use crate::analysis::semantic::access::trust::EvalObservations;

        match self {
            Self::Func(func) => {
                let (ty, obs) = func.return_ty_with_observations(db);
                (Binder::bind(func.into(), ty), obs)
            }
            Self::VariantCtor(var) => {
                let adt = var.enum_.as_adt(db);
                let mut ty = TyId::adt(db, adt);
                for &param in adt.params(db) {
                    ty = TyId::app(db, ty, param);
                }
                (Binder::bind(var.enum_.into(), ty), EvalObservations::EMPTY)
            }
            Self::StructCtor(s) => {
                let adt = s.as_adt(db);
                let mut ty = TyId::adt(db, adt);
                for &param in adt.params(db) {
                    ty = TyId::app(db, ty, param);
                }
                (Binder::bind(s.into(), ty), EvalObservations::EMPTY)
            }
        }
    }

    /// The return shape of a projection callee called at `mode`.
    pub fn ret_shape(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> Option<Binder<'db, Shape<'db>>> {
        self.ret_shape_with_observations(db, mode).0
    }

    pub(crate) fn ret_shape_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> (
        Option<Binder<'db, Shape<'db>>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        use crate::analysis::semantic::access::trust::EvalObservations;

        match self {
            Self::Func(func) => {
                let (shape, obs) = func.return_shape_with_observations(db, mode);
                (
                    shape.map(|shape| Binder::bind(func.into(), shape.clone())),
                    obs,
                )
            }
            Self::VariantCtor(_) | Self::StructCtor(_) => (None, EvalObservations::EMPTY),
        }
    }

    /// Collects all evaluation observations produced while lowering the callee's
    /// signature (return type/shape, parameter types, expected `Self`, bounds,
    /// or constructor field types).
    pub(crate) fn signature_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
        use crate::analysis::semantic::access::trust::EvalObservations;

        match self {
            Self::Func(func) => {
                let mut obs =
                    crate::analysis::ty::trait_resolution::constraint::callable_bounds_observations(
                        db,
                        func.into(),
                    );
                obs = obs.union(db, func.return_ty_with_observations(db).1);
                obs = obs.union(db, func.return_shape_with_observations(db, mode).1);
                obs = obs.union(db, func.arg_tys_with_observations(db).1);
                obs = obs.union(db, func.expected_self_ty_with_observations(db).1);
                obs
            }
            Self::VariantCtor(var) => var
                .enum_
                .as_adt(db)
                .fields(db)
                .get(var.idx as usize)
                .map_or(EvalObservations::EMPTY, |fields| fields.observations(db)),
            Self::StructCtor(s) => s
                .as_adt(db)
                .fields(db)
                .first()
                .map_or(EvalObservations::EMPTY, |fields| fields.observations(db)),
        }
    }

    /// The shape of parameter `idx` in a call at `mode`, if it is a product.
    pub fn param_product(
        self,
        db: &'db dyn HirAnalysisDb,
        idx: usize,
        mode: Option<BorrowKind>,
    ) -> Option<Binder<'db, Shape<'db>>> {
        match self {
            Self::Func(func) => Some(Binder::bind(
                func.into(),
                func.params(db).nth(idx)?.product(db, mode)?.clone(),
            )),
            Self::VariantCtor(_) | Self::StructCtor(_) => None,
        }
    }

    /// The mode of parameter `idx` in a call at `mode`. Variant and tuple
    /// struct constructors take their fields by value.
    pub fn param_mode(
        self,
        db: &'db dyn HirAnalysisDb,
        idx: usize,
        mode: Option<BorrowKind>,
    ) -> FuncParamMode {
        match self {
            Self::Func(func) => func
                .params(db)
                .nth(idx)
                .map_or(FuncParamMode::View, |param| param.mode_at(db, mode)),
            Self::VariantCtor(_) | Self::StructCtor(_) => FuncParamMode::Own,
        }
    }

    /// The shape of the argument parameter `idx` takes in a call at `mode`:
    /// an owned value, a view or `mut` access, or a product's parts. `None`
    /// for a spread, whose shape lists parameters.
    pub fn param_shape(
        self,
        db: &'db dyn HirAnalysisDb,
        idx: usize,
        mode: Option<BorrowKind>,
    ) -> Option<Binder<'db, Shape<'db>>> {
        if let Some(product) = self.param_product(db, idx, mode) {
            return Some(product);
        }
        if self.spread(db) == Some(idx) {
            return None;
        }
        let param_mode = self.param_mode(db, idx, mode);
        Some(self.arg_ty(db, idx)?.map(|ty| Shape::param(param_mode, ty)))
    }

    /// The callee's parameters in a call at `mode`: the shape of each before
    /// its spread, and the spread's shape, if it has one.
    pub fn param_shapes(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> (Vec<Binder<'db, Shape<'db>>>, Option<Binder<'db, TyId<'db>>>) {
        let declared = (0..)
            .map_while(|idx| self.param_shape(db, idx, mode))
            .collect();
        (
            declared,
            self.spread(db).and_then(|idx| self.arg_ty(db, idx)),
        )
    }

    /// The index of the callee's spread parameter, `..A`, if it has one: its
    /// last, or a misplaced one, which lists nothing.
    pub fn spread(self, db: &'db dyn HirDb) -> Option<usize> {
        let Self::Func(func) = self else {
            return None;
        };
        func.params_list(db)
            .to_opt()?
            .data(db)
            .iter()
            .position(|param| param.is_spread())
    }

    /// The declared parameter a call's parameter `idx` is: itself, or the
    /// spread that lists it.
    pub fn declared_param(self, db: &'db dyn HirDb, idx: usize) -> usize {
        self.spread(db).map_or(idx, |spread| idx.min(spread))
    }

    /// The modes the callee is called at: `ref` and `mut` for a `mut?`
    /// function, none for any other.
    pub fn modes(self, db: &'db dyn HirAnalysisDb) -> &'static [Option<BorrowKind>] {
        match self {
            Self::Func(func) => func.modes(db),
            Self::VariantCtor(_) | Self::StructCtor(_) => &[None],
        }
    }

    pub fn receiver_ty(self, db: &'db dyn HirAnalysisDb) -> Option<Binder<'db, TyId<'db>>> {
        match self {
            Self::Func(func) => func.receiver_ty(db),
            Self::VariantCtor(_) | Self::StructCtor(_) => None,
        }
    }
}

// ADT items -----------------------------------------------------------------

#[derive(Clone, Copy, Debug)]
pub struct FuncParamView<'db> {
    func: Func<'db>,
    idx: usize,
}

impl<'db> FuncParamView<'db> {
    /// The parameter's declaration.
    pub fn hir(self, db: &'db dyn HirDb) -> Option<&'db FuncParam<'db>> {
        self.func.params_list(db).to_opt()?.data(db).get(self.idx)
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.hir(db)?.name()
    }

    pub fn label(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        let list = self.func.params_list(db).to_opt()?;
        let param = list.data(db).get(self.idx)?;
        (!param.is_label_suppressed && !param.is_self_param(db))
            .then(|| param.name())
            .flatten()
    }

    pub fn is_label_suppressed(self, db: &'db dyn HirDb) -> bool {
        let list = self.func.params_list(db).to_opt();
        match list.and_then(|l| l.data(db).get(self.idx)) {
            Some(p) => p.is_label_suppressed,
            None => false,
        }
    }

    pub fn label_eagerly(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        let list = self.func.params_list(db).to_opt()?;
        list.data(db).get(self.idx)?.label_eagerly()
    }

    pub fn is_self_param(self, db: &'db dyn HirDb) -> bool {
        let list = self.func.params_list(db).to_opt();
        match list.and_then(|l| l.data(db).get(self.idx)) {
            Some(p) => p.is_self_param(db),
            None => false,
        }
    }

    pub fn is_mut(self, db: &'db dyn HirDb) -> bool {
        let list = self.func.params_list(db).to_opt();
        match list.and_then(|l| l.data(db).get(self.idx)) {
            Some(p) => p.is_mut,
            None => false,
        }
    }

    /// The parameter's mode where its function is used at `mode`: a `mut?`
    /// parameter is a view at `ref` and `mut` at `mut`.
    pub fn mode_at(self, db: &'db dyn HirDb, mode: Option<BorrowKind>) -> FuncParamMode {
        let list = self.func.params_list(db).to_opt();
        match list.and_then(|l| l.data(db).get(self.idx)) {
            Some(_) if self.is_maybe_mut(db) && mode == Some(BorrowKind::Mut) => FuncParamMode::Mut,
            Some(p) => p.mode,
            None => FuncParamMode::View,
        }
    }

    /// The parameter's shape where its function is used at `mode`, if it is
    /// a product: a tuple whose parts carry modes, `(own usize, ref T)`.
    pub fn product(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> Option<&'db Shape<'db>> {
        self.product_with_observations(db, mode).0
    }

    pub(crate) fn product_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> (
        Option<&'db Shape<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (product, obs) = func_param_product(db, self.func, self.idx, mode);
        (product.as_ref(), *obs)
    }

    /// The mode and type of each input the parameter takes where its
    /// function is used at `mode`: the parameter, or each part of a product.
    pub fn input_modes(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> Vec<(FuncParamMode, TyId<'db>)> {
        match self.product(db, mode) {
            Some(product) => product.part_modes(db),
            None => vec![(self.mode_at(db, mode), self.ty(db))],
        }
    }

    /// Whether the parameter takes its function's mode: `mut? self`,
    /// `x: mut? T`.
    pub fn is_maybe_mut(self, db: &'db dyn HirDb) -> bool {
        self.hir(db).is_some_and(|p| p.is_maybe_mut(db))
    }

    pub fn span(self) -> crate::span::params::LazyFuncParamSpan<'db> {
        self.func.span().params().param(self.idx)
    }

    pub fn self_ty_fallback(self, db: &'db dyn HirDb) -> bool {
        let list = self.func.params_list(db).to_opt();
        match list.and_then(|l| l.data(db).get(self.idx)) {
            Some(p) => p.self_ty_fallback,
            None => false,
        }
    }

    /// Semantic type of this parameter, bound to identity parameters.
    pub fn ty_binder(self, db: &'db dyn HirAnalysisDb) -> Binder<'db, TyId<'db>> {
        // Delegate to the function-level lowering to keep behavior consistent.
        // `idx` was derived from the function's own parameter list.
        self.func
            .arg_ty(db, self.idx)
            .expect("parameter of its own function")
    }

    /// Semantic type of this parameter (binder removed).
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        *self.ty_binder(db).skip_binder()
    }

    /// Returns the owning function.
    pub fn func(self) -> Func<'db> {
        self.func
    }

    /// Returns the parameter index.
    pub fn index(self) -> usize {
        self.idx
    }

    /// Returns the lazy span for this parameter's type in `LazyTySpan` form.
    /// Handles self-parameter fallback span correctly.
    pub fn lazy_ty_span(self, db: &'db dyn HirDb) -> crate::span::types::LazyTySpan<'db> {
        if self.is_self_param(db) && self.self_ty_fallback(db) {
            self.span().fallback_self_ty()
        } else {
            self.span().ty()
        }
    }

    /// Returns the span for error reporting on this parameter's type.
    /// Handles self-parameter fallback span correctly.
    pub fn ty_span(self, db: &'db dyn HirDb) -> crate::span::DynLazySpan<'db> {
        if self.is_self_param(db) && self.self_ty_fallback(db) {
            self.span().name().into()
        } else {
            self.span().ty().into()
        }
    }

    /// All type-related diagnostics for this parameter.
    pub fn ty_diags(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let func = self.func;
        let assumptions = func.assumptions(db);

        let Some(param) = self
            .func
            .params_list(db)
            .to_opt()
            .and_then(|l| l.data(db).get(self.idx))
        else {
            return Vec::new();
        };
        let Some(hir_ty) = param.ty.to_opt() else {
            return Vec::new();
        };

        if self.is_self_param(db) && !param.self_ty_fallback {
            if param.has_ref_prefix {
                return vec![
                    TyLowerDiag::MixedRefSelfPrefixWithExplicitType {
                        span: self.span().ref_kw().into(),
                    }
                    .into(),
                ];
            }

            if param.has_own_prefix {
                return vec![
                    TyLowerDiag::MixedOwnSelfPrefixWithExplicitType {
                        span: self.span().own_kw().into(),
                    }
                    .into(),
                ];
            }

            // `mut self: own T`, which the parser reports, is taken as `var`.
            let is_own = matches!(hir_ty.data(db), TypeKind::Mode(TypeMode::Own, _));
            if param.has_mut_prefix && !is_own {
                let span = self.span().mut_kw().into();
                return vec![TyLowerDiag::MixedMutSelfPrefixWithExplicitType { span }.into()];
            }

            if !param.has_mut_prefix && param.is_mut && is_own && !names_self_with_args(db, hir_ty)
            {
                let span = self.span().var_kw().into();
                return vec![TyLowerDiag::InvalidVarSelfWithExplicitType { span }.into()];
            }

            if matches!(hir_ty.data(db), TypeKind::Mode(TypeMode::Ref, _)) {
                let span = self.span().ty().into();
                return vec![TyLowerDiag::RefSelfType { span }.into()];
            }
        }

        if !param.has_mut_prefix
            && param.is_mut
            && !matches!(hir_ty.data(db), TypeKind::Mode(TypeMode::Own, _))
        {
            let span = self.span().var_kw().into();
            return vec![TyLowerDiag::VarParamNotOwned { span }.into()];
        }

        // A spread lists a shape's parameters, last in a trait method's
        // declaration; its type is the shape, not a value's type.
        if param.is_spread() {
            if func.is_misplaced_spread(db, self.idx) {
                return vec![TyLowerDiag::MisplacedSpread(self.span().into()).into()];
            }
            let errors = check_written_ty(
                db,
                func.scope(),
                hir_ty,
                self.lazy_ty_span(db),
                assumptions,
                ConstBodyLowering::Eager,
            );
            if !errors.is_empty() {
                return errors;
            }
            let ty = self.ty(db);
            return if *ty.kind(db) == Kind::Shape {
                Vec::new()
            } else {
                vec![
                    TyLowerDiag::SpreadOfNonShape {
                        span: self.ty_span(db),
                        ty,
                    }
                    .into(),
                ]
            };
        }

        // A product's parts carry its modes, and its body takes it apart; an
        // associated shape is named at its mode.
        if let TypeKind::Mode(_, inner) = hir_ty.data(db)
            && let Some(inner) = inner.to_opt()
        {
            let shape = may_name_shape(db, inner, func.is_maybe_mut(db))
                && lower_opaque_param(db, inner, func.scope(), assumptions, None).is_some();
            if shape || is_param_product(db, inner) {
                let span = self.span().ty().into();
                return vec![TyLowerDiag::ModeOnProduct { span, shape }.into()];
            }
        }
        if let Some(product) = self.product(db, func.modes(db)[0]) {
            if self.is_self_param(db) {
                return vec![TyLowerDiag::ProductReceiver(self.span().into()).into()];
            }
            match product {
                // A value of an opaque shape is passed on whole.
                Shape::Opaque(_) if names_shape_without_mode(db, product) => {
                    return vec![TyLowerDiag::ShapeWithoutMode(self.span().ty().into()).into()];
                }
                Shape::Opaque(_) => {}
                _ if !param.is_destructured() && func.body(db).is_some() => {
                    let span = self.span().into();
                    return vec![
                        TyLowerDiag::ProductParamNotDestructured {
                            span,
                            closure: false,
                        }
                        .into(),
                    ];
                }
                _ => {}
            }
        }

        // Surface name-resolution errors for the parameter type first. The
        // outer mode belongs to the parameter, not to its type.
        let (inner_ty, inner_span) = match hir_ty.data(db) {
            TypeKind::Mode(_, inner) => (*inner, self.lazy_ty_span(db).into_mode_type().inner()),
            _ => (Partial::Present(hir_ty), self.lazy_ty_span(db)),
        };
        let Some(inner_ty) = inner_ty.to_opt() else {
            return Vec::new();
        };
        let errors = if self.product(db, None).is_some() {
            check_param_product(
                db,
                inner_ty,
                func.scope(),
                inner_span,
                assumptions,
                &LoweringContext::new(),
            )
        } else {
            check_written_ty(
                db,
                func.scope(),
                inner_ty,
                inner_span,
                assumptions,
                ConstBodyLowering::Eager,
            )
        };
        if !errors.is_empty() {
            return errors;
        }

        let ty = self.ty(db);
        let ty_span = self.ty_span(db);

        let mut out = Vec::new();

        // An associated shape outside a `mut?` function needs its mode.
        if matches!(ty.data(db), TyData::AssocTy(assoc) if assoc.is_shape(db)) {
            out.push(TyLowerDiag::ShapeWithoutMode(ty_span).into());
            return out;
        }
        if ty.is_const_ty(db) {
            out.push(
                TyLowerDiag::NormalTypeExpected {
                    span: ty_span.clone(),
                    given: ty,
                }
                .into(),
            );
            return out;
        }
        if !ty.is_star_kind(db) {
            out.push(TyDiagCollection::from(TyLowerDiag::ExpectedStarKind(
                ty_span.clone(),
            )));
            return out;
        }

        // Self-parameter type shape check
        if self.is_self_param(db)
            && let Some(expected) = func.expected_self_ty(db)
            && !ty.has_invalid(db)
            && !expected.has_invalid(db)
        {
            let ty_norm = normalize_ty(db, ty, func.scope(), assumptions);

            let matches_expected = |candidate: TyId<'db>| {
                let (exp_base, exp_args) = expected.decompose_ty_app(db);
                let (cand_base, cand_args) = candidate.decompose_ty_app(db);
                cand_base == exp_base
                    && cand_args.len() >= exp_args.len()
                    && exp_args.iter().zip(cand_args.iter()).all(|(a, b)| a == b)
            };

            if !matches_expected(ty_norm) {
                out.push(
                    ImplDiag::InvalidSelfType {
                        span: ty_span,
                        expected,
                        given: ty_norm,
                    }
                    .into(),
                );
            }
        }

        out
    }
}

/// Whether the owned receiver type `hir_ty` names more than bare `Self`, which
/// only the typed form can spell.
fn names_self_with_args<'db>(db: &'db dyn HirDb, hir_ty: TypeId<'db>) -> bool {
    if let TypeKind::Mode(TypeMode::Own, inner) = hir_ty.data(db)
        && let Some(inner) = inner.to_opt()
    {
        !is_bare_self_ty(db, inner)
    } else {
        false
    }
}

fn is_bare_self_ty<'db>(db: &'db dyn HirDb, hir_ty: TypeId<'db>) -> bool {
    if let TypeKind::Path(path) = hir_ty.data(db)
        && let Some(path) = path.to_opt()
    {
        path.is_self_ty(db) && path.generic_args(db).is_empty(db)
    } else {
        false
    }
}

// Effect param views --------------------------------------------------------

#[salsa::interned]
#[derive(Debug)]
pub struct RecvView<'db> {
    #[returns(copy)]
    pub contract: Contract<'db>,
    #[returns(copy)]
    pub recv_idx: u32,
}

impl<'db> RecvView<'db> {
    pub fn index(self, db: &'db dyn HirDb) -> u32 {
        self.recv_idx(db)
    }

    pub fn arm(self, db: &'db dyn HirDb, arm_idx: u32) -> Option<RecvArmView<'db>> {
        self.contract(db)
            .recv_arm(db, self.recv_idx(db) as usize, arm_idx as usize)
            .map(|_| RecvArmView::new(db, self, arm_idx))
    }

    pub fn arms(self, db: &'db dyn HirDb) -> impl Iterator<Item = RecvArmView<'db>> + 'db {
        let len = self
            .contract(db)
            .recvs(db)
            .data(db)
            .get(self.recv_idx(db) as usize)
            .map_or(0, |r| r.arms.data(db).len());
        (0..len).map(move |arm_idx| RecvArmView::new(db, self, arm_idx as u32))
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct RecvArmView<'db> {
    #[returns(copy)]
    pub recv: RecvView<'db>,
    #[returns(copy)]
    pub arm_idx: u32,
}

impl<'db> RecvArmView<'db> {
    pub fn index(self, db: &'db dyn HirDb) -> u32 {
        self.arm_idx(db)
    }

    pub fn contract(self, db: &'db dyn HirDb) -> Contract<'db> {
        self.recv(db).contract(db)
    }

    pub fn arm(self, db: &'db dyn HirDb) -> Option<ContractRecvArm<'db>> {
        let recv = self.recv(db);
        recv.contract(db)
            .recv_arm(db, recv.recv_idx(db) as usize, self.arm_idx(db) as usize)
    }

    pub fn is_fallback(self, db: &'db dyn HirDb) -> bool {
        self.arm(db).is_some_and(|arm| arm.is_fallback(db))
    }

    pub fn effects(self, db: &'db dyn HirDb) -> EffectParamListId<'db> {
        self.arm(db)
            .map_or_else(|| EffectParamListId::new(db, Vec::new()), |a| a.effects)
    }

    pub fn effective_effect_env(self, db: &'db dyn HirAnalysisDb) -> EffectEnvView<'db> {
        let contract = self.contract(db);
        let recv_idx = self.recv(db).recv_idx(db);
        let arm_idx = self.arm_idx(db);
        EffectEnvView {
            site: EffectParamSite::ContractRecvArm {
                contract,
                recv_idx,
                arm_idx,
            },
        }
    }
}

#[salsa::tracked]
impl<'db> RecvArmView<'db> {
    /// The arm's variant path, resolved once for every use of it.
    pub fn resolution(self, db: &'db dyn HirAnalysisDb) -> &'db RecvArmResolution<'db> {
        let recv = self.recv(db);
        recv_arm_resolution(db, recv.contract(db), recv.recv_idx(db), self.arm_idx(db))
    }

    pub fn variant_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.resolution(db).variant.map_or_else(
            || TyId::invalid(db, InvalidCause::Other),
            |variant| variant.ty,
        )
    }

    #[salsa::tracked(returns(clone))]
    pub fn abi_info(self, db: &'db dyn HirAnalysisDb, abi: TyId<'db>) -> RecvArmAbiInfo<'db> {
        if self.is_fallback(db) {
            return RecvArmAbiInfo {
                is_fallback: true,
                selector_value: None,
                selector_signature: None,
                args_ty: TyId::unit(db),
                ret_ty: None,
            };
        }

        let assumptions = PredicateListId::empty_list(db);
        let recv = self.recv(db);
        let contract = recv.contract(db);

        let variant_ty = self.variant_ty(db);
        let selector_info = get_variant_selector_info(db, variant_ty, contract.scope());

        let Some(msg_variant_trait) =
            resolve_core_trait(db, contract.scope(), &["message", "MsgVariant"])
        else {
            return RecvArmAbiInfo {
                is_fallback: false,
                selector_value: selector_info.value,
                selector_signature: selector_info.signature,
                args_ty: variant_ty,
                ret_ty: None,
            };
        };
        let return_ident = IdentId::new(db, "Return".to_string());

        let variant_ret_ty = if !variant_ty.has_invalid(db) && !abi.has_invalid(db) {
            let inst = TraitInstId::new_simple(db, msg_variant_trait, vec![variant_ty, abi]);
            let return_proj = TyId::assoc_ty(db, inst.trait_ref(db), return_ident);
            normalize_ty(db, return_proj, contract.scope(), assumptions)
        } else {
            TyId::invalid(db, InvalidCause::Other)
        };

        let args_ty = variant_ty;
        let ret_ty = (variant_ret_ty != TyId::unit(db)).then_some(variant_ret_ty);

        RecvArmAbiInfo {
            is_fallback: false,
            selector_value: selector_info.value,
            selector_signature: selector_info.signature,
            args_ty,
            ret_ty,
        }
    }

    pub(crate) fn borrows_fields(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.arg_bindings(db).iter().any(|arg| arg.borrowed) && self.has_generated_decoder(db)
    }

    /// A handwritten MsgVariant may have its own whole-message decoder.
    /// Only the generated fieldwise decoder can be split into projections.
    pub(crate) fn has_generated_decoder(self, db: &'db dyn HirAnalysisDb) -> bool {
        variant_struct_from_ty(db, self.variant_ty(db)).is_some_and(|s| matches!(
            s.origin(db), HirOrigin::Desugared(DesugaredOrigin::Msg(m)) if m.variant_idx.is_some()
        ))
    }

    pub(crate) fn input_ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let scope = self.contract(db).scope();
        let host = resolve_core_trait(db, scope, &["contracts", "ContractHost"])?;
        let inst = TraitInstId::new_simple(db, host, vec![recv_arm_host_ty(db, self).ok()?]);
        let input = TyId::assoc_ty(db, inst.trait_ref(db), IdentId::new(db, "Input"));
        Some(normalize_ty(
            db,
            input,
            scope,
            PredicateListId::empty_list(db),
        ))
    }

    /// The type exposed in the arm, independent of the declared wire type.
    pub(crate) fn field_view_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
    ) -> Option<TyId<'db>> {
        let scope = self.contract(db).scope();
        let assumptions = PredicateListId::empty_list(db);
        let abi = resolve_sol_abi_ty(db, scope, assumptions)?;
        let view = resolve_core_trait(db, scope, &["abi", "DecodeView"])?;
        let inst = TraitInstId::new_simple(db, view, vec![ty, abi, self.input_ty(db)?]);
        if !matches!(
            is_goal_satisfiable(db, TraitSolveCx::new(db, scope), inst),
            GoalSatisfiability::Satisfied(_)
        ) {
            return None;
        }
        let assoc = TyId::assoc_ty(db, inst.trait_ref(db), IdentId::new(db, "View"));
        let view = normalize_ty(db, assoc, scope, assumptions);
        view.is_view(db).then_some(view)
    }

    #[salsa::tracked]
    pub fn arg_bindings(self, db: &'db dyn HirAnalysisDb) -> Vec<ArgBinding<'db>> {
        if self.is_fallback(db) {
            return Vec::new();
        }

        let assumptions = PredicateListId::empty_list(db);
        let recv = self.recv(db);
        let contract = recv.contract(db);

        let Some(sol_ty) = resolve_sol_abi_ty(db, contract.scope(), assumptions) else {
            return Vec::new();
        };

        let variant_ty = self.variant_ty(db);
        let Some(variant_struct) = variant_struct_from_ty(db, variant_ty) else {
            return Vec::new();
        };

        let Some(hir_arm) = self.arm(db) else {
            return Vec::new();
        };

        let abi_info = self.abi_info(db, sol_ty);
        compute_arg_bindings(
            db,
            variant_struct,
            abi_info.args_ty,
            hir_arm.pat,
            hir_arm.body,
        )
        .unwrap_or_default()
    }

    #[salsa::tracked]
    pub fn effective_effect_requirements(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<EffectRequirement<'db>> {
        let contract = self.contract(db);
        let recv_idx = self.recv(db).recv_idx(db);
        let arm_idx = self.arm_idx(db);
        let Some(arm) = self.arm(db) else {
            return Vec::new();
        };

        let site = EffectParamSite::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        };
        contract_scoped_effect_requirements_canonical(db, contract, site, arm.effects)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub struct ContractFieldInfo<'db> {
    pub index: u32,
    pub name: IdentId<'db>,
    pub declared: TyId<'db>,
    pub is_mut: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ArgBinding<'db> {
    pub pat: PatId,
    pub tuple_index: u32,
    pub borrowed: bool,
    pub ty: TyId<'db>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub enum EffectRequirementKey<'db> {
    Type(TyId<'db>),
    Trait(TraitInstId<'db>),
    /// An associated effect row, matched by identity until it expands.
    Row(RowKey<'db>),
    Other,
}

impl<'db> TraitInstId<'db> {
    pub(crate) fn contains_denied_primitive(
        self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        include_subject: bool,
    ) -> bool {
        let denied = |ty: TyId<'db>| {
            normalize_ty(db, ty, scope, assumptions).contains_denied_primitive(db, Some(scope))
        };
        self.args(db)
            .iter()
            .skip(usize::from(!include_subject))
            .copied()
            .chain(self.assoc_ty_bindings(db).into_iter().map(|(_, ty)| ty))
            .any(denied)
    }
}
impl<'db> EffectRequirementKey<'db> {
    pub(crate) fn contains_denied_primitive(
        &self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> bool {
        use crate::analysis::ty::effects::rows::direct_row_components;

        // Inspect each distinct projected row once, including intermediate
        // subjects. Growing substitutions can generate infinitely many keys.
        const MAX_ROWS: usize = 16_384;
        let mut pending = vec![self.clone()];
        let mut seen = FxHashSet::default();
        while let Some(key) = pending.pop() {
            let denied = match key {
                Self::Type(ty) => normalize_ty(db, ty, scope, assumptions)
                    .contains_denied_primitive(db, Some(scope)),
                // A trait key's Self is supplied by the provider.
                Self::Trait(inst) => inst.contains_denied_primitive(db, scope, assumptions, false),
                Self::Row(row) => {
                    if !seen.insert(row) {
                        continue;
                    }
                    if seen.len() > MAX_ROWS
                        || row
                            .inst
                            .contains_denied_primitive(db, scope, assumptions, true)
                    {
                        return true;
                    }
                    if let Some(parts) = direct_row_components(db, row, scope, assumptions) {
                        pending.extend(parts.into_iter().map(|part| part.key));
                    }
                    continue;
                }
                Self::Other => continue,
            };
            if denied {
                return true;
            }
        }
        false
    }

    pub fn from_parts(
        key_kind: EffectKeyKind,
        key_ty: Option<TyId<'db>>,
        key_trait: Option<TraitInstId<'db>>,
    ) -> Self {
        match key_kind {
            EffectKeyKind::Type => key_ty.map_or(Self::Other, Self::Type),
            EffectKeyKind::Trait => key_trait.map_or(Self::Other, Self::Trait),
            EffectKeyKind::Row | EffectKeyKind::Other => Self::Other,
        }
    }

    pub fn kind(&self) -> EffectKeyKind {
        match self {
            Self::Type(_) => EffectKeyKind::Type,
            Self::Trait(_) => EffectKeyKind::Trait,
            Self::Row(_) => EffectKeyKind::Row,
            Self::Other => EffectKeyKind::Other,
        }
    }

    pub fn key_ty(&self) -> Option<TyId<'db>> {
        match self {
            Self::Type(ty) => Some(*ty),
            Self::Trait(_) | Self::Row(_) | Self::Other => None,
        }
    }

    pub fn key_trait(&self) -> Option<TraitInstId<'db>> {
        match self {
            Self::Trait(trait_inst) => Some(*trait_inst),
            Self::Type(_) | Self::Row(_) | Self::Other => None,
        }
    }

    pub fn key_row(&self) -> Option<RowKey<'db>> {
        match self {
            Self::Row(row) => Some(*row),
            Self::Type(_) | Self::Trait(_) | Self::Other => None,
        }
    }

    pub fn binding_ty(&self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        match self {
            Self::Type(ty) => Some(*ty),
            Self::Trait(trait_inst) => Some(trait_inst.self_ty(db)),
            Self::Row(_) | Self::Other => None,
        }
    }
}

impl<'db> TyVisitable<'db> for EffectRequirementKey<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        match self {
            Self::Type(ty) => ty.visit_with(visitor),
            Self::Trait(inst) => inst.visit_with(visitor),
            Self::Row(row) => row.visit_with(visitor),
            Self::Other => {}
        }
    }
}

impl<'db> TyFoldable<'db> for EffectRequirementKey<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: crate::analysis::ty::fold::TyFolder<'db>,
    {
        match self {
            Self::Type(ty) => Self::Type(ty.fold_with(db, folder)),
            Self::Trait(inst) => Self::Trait(inst.fold_with(db, folder)),
            Self::Row(row) => Self::Row(row.fold_with(db, folder)),
            Self::Other => Self::Other,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct EffectRequirement<'db> {
    pub binding_name: IdentId<'db>,
    pub key: EffectRequirementKey<'db>,
    pub is_mut: bool,
    pub binding_site: EffectParamSite<'db>,
    pub binding_idx: u32,
    /// The type syntax written at the binding site.
    ///
    /// This is not necessarily the semantic key. For contract-scoped named imports, it is the
    /// import name, while the resolved key is captured by `key`.
    pub binding_ty: TypeId<'db>,
}

impl<'db> EffectRequirement<'db> {
    pub fn binding_path(&self, db: &'db dyn HirDb) -> Option<PathId<'db>> {
        self.binding_ty.as_path(db)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub enum ProviderSource<'db> {
    UsesParam {
        site: EffectParamSite<'db>,
        requirement_idx: u32,
    },
    ContractField {
        field: ContractFieldId<'db>,
    },
    RootProvider {
        scope: RootProviderScope<'db>,
        registration: RootProviderRegistration<'db>,
    },
}

impl<'db> ProviderSource<'db> {
    /// The contract field this provider is, if it is one.
    pub fn contract_field(&self) -> Option<ContractFieldId<'db>> {
        match self {
            Self::ContractField { field } => Some(*field),
            Self::UsesParam { .. } | Self::RootProvider { .. } => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ProviderBinding<'db> {
    pub provider_idx: u32,
    pub provider_ty: TyId<'db>,
    pub is_mut: bool,
    pub source: ProviderSource<'db>,
    pub semantics: ProviderSemantics<'db>,
}

impl<'db> ProviderBinding<'db> {
    pub fn effective_target_ty(&self) -> TyId<'db> {
        self.semantics.target_ty.unwrap_or(self.provider_ty)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ResolvedEffectBinding {
    pub requirement_idx: u32,
    pub provider_idx: u32,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ResolvedEffectBindingInfo<'db> {
    pub requirement: EffectRequirement<'db>,
    pub provider: ProviderBinding<'db>,
}

#[salsa::interned]
pub struct EffectEnvSite<'db> {
    #[returns(copy)]
    pub site: EffectParamSite<'db>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct EffectEnvView<'db> {
    site: EffectParamSite<'db>,
}

impl<'db> EffectEnvView<'db> {
    pub fn new(site: EffectParamSite<'db>) -> Self {
        Self { site }
    }

    pub fn site(self) -> EffectParamSite<'db> {
        self.site
    }

    pub fn requirements(self, db: &'db dyn HirAnalysisDb) -> Vec<EffectRequirement<'db>> {
        effect_requirements_for_site(db, self.site)
    }

    pub fn resolved_binding(
        self,
        db: &'db dyn HirAnalysisDb,
        idx: usize,
    ) -> Option<ResolvedEffectBindingInfo<'db>> {
        resolved_effect_binding_infos_for_site(db, EffectEnvSite::new(db, self.site))
            .get(idx)
            .and_then(|binding| binding.clone())
    }

    /// Returns the type of the effect binding as it is visible in the body.
    ///
    /// For a type-key effect like `uses (evm: Evm)`, this is the visible key
    /// type `Evm`. For a trait-key effect, the binding's value has the hidden
    /// provider type that implements the trait key.
    pub fn visible_effect_binding_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        idx: usize,
    ) -> Option<TyId<'db>> {
        let requirement = self
            .requirements(db)
            .into_iter()
            .find(|binding| binding.binding_idx as usize == idx)?;
        let provider = self
            .resolved_binding(db, idx)
            .map(|binding| binding.provider);

        match requirement.key {
            EffectRequirementKey::Trait(_) => provider
                .map(|binding| binding.provider_ty)
                .or_else(|| requirement.key.binding_ty(db)),
            EffectRequirementKey::Type(_)
            | EffectRequirementKey::Row(_)
            | EffectRequirementKey::Other => requirement
                .key
                .binding_ty(db)
                .or_else(|| provider.map(|binding| binding.provider_ty)),
        }
    }

    /// Returns the hidden provider type associated with an effect binding.
    pub fn hidden_provider_binding_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        idx: usize,
    ) -> Option<TyId<'db>> {
        self.resolved_binding(db, idx)
            .map(|binding| binding.provider.provider_ty)
    }

    pub fn providers(self, db: &'db dyn HirAnalysisDb) -> Vec<ProviderBinding<'db>> {
        provider_bindings_for_site(db, self.site).to_vec()
    }

    pub fn resolutions(self, db: &'db dyn HirAnalysisDb) -> Vec<ResolvedEffectBinding> {
        effect_resolutions_for_site(db, self.site).to_vec()
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct RecvArmAbiInfo<'db> {
    pub is_fallback: bool,
    pub selector_value: Option<u32>,
    pub selector_signature: Option<String>,
    pub args_ty: TyId<'db>,
    pub ret_ty: Option<TyId<'db>>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct VariantSelectorInfo {
    pub(crate) value: Option<u32>,
    pub(crate) signature: Option<String>,
}

fn variant_struct_from_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<Struct<'db>> {
    match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Adt(adt)) => match adt.adt_ref(db) {
            AdtRef::Struct(struct_) => Some(struct_),
            _ => None,
        },
        _ => None,
    }
}

#[salsa::tracked]
impl<'db> Contract<'db> {
    pub fn recv(self, db: &'db dyn HirDb, recv_idx: u32) -> Option<RecvView<'db>> {
        self.recvs(db)
            .data(db)
            .get(recv_idx as usize)
            .map(|_| RecvView::new(db, self, recv_idx))
    }

    pub fn init_effect_env(self, db: &'db dyn HirDb) -> Option<EffectEnvView<'db>> {
        self.init(db).map(|_| EffectEnvView {
            site: EffectParamSite::ContractInit { contract: self },
        })
    }

    pub fn recv_views(self, db: &'db dyn HirDb) -> impl Iterator<Item = RecvView<'db>> + 'db {
        let len = self.recvs(db).data(db).len();
        (0..len).map(move |idx| RecvView::new(db, self, idx as u32))
    }

    pub fn effect_params(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = EffectParamView<'db>> + 'db {
        let len = self.effects(db).data(db).len();
        let owner = EffectParamOwner::Contract(self);
        (0..len).map(move |idx| EffectParamView { owner, idx })
    }

    pub fn storage_layout(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> &'db ContractStorageLayoutResult<'db> {
        storage_layout::build_contract_storage_layout(db, self)
    }

    pub fn layout_report(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Option<&'db ContractLayoutReport<'db>> {
        storage_layout::build_contract_layout_report(db, self).as_ref()
    }

    /// Total code-address-space high-water mark. Invalid contracts publish no
    /// provisional allocation and therefore have no deployable immutable
    /// buffer size.
    pub fn code_address_space_slot_count(self, db: &'db dyn HirAnalysisDb) -> usize {
        self.storage_layout(db)
            .allocated
            .as_ref()
            .map_or(0, |layout| layout.code_slot_count)
    }

    #[salsa::tracked]
    pub fn fields(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> IndexMap<IdentId<'db>, ContractFieldInfo<'db>> {
        self.storage_layout(db)
            .valid_fields()
            .map(|field| {
                (
                    field.name,
                    ContractFieldInfo {
                        index: field.field.index,
                        name: field.name,
                        declared: field.declared,
                        is_mut: field.is_mut,
                    },
                )
            })
            .collect()
    }

    #[salsa::tracked(returns(copy))]
    pub fn init_args_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        let Some(init) = self.init(db) else {
            return TyId::unit(db);
        };

        let assumptions = PredicateListId::empty_list(db);
        let param_tys: Vec<TyId<'db>> = init
            .params(db)
            .data(db)
            .iter()
            .map(|p| match p.ty.to_opt() {
                Some(hir_ty) => {
                    lower_opt_hir_ty(db, Partial::Present(hir_ty), self.scope(), assumptions)
                }
                None => TyId::invalid(db, InvalidCause::ParseError),
            })
            .collect();

        let base = TyId::new(
            db,
            TyData::TyBase(TyBase::Prim(PrimTy::Tuple(param_tys.len()))),
        );
        param_tys
            .into_iter()
            .fold(base, |acc, elem| TyId::app(db, acc, elem))
    }

    #[salsa::tracked]
    pub fn effect_requirements(self, db: &'db dyn HirAnalysisDb) -> Vec<EffectRequirement<'db>> {
        contract_effect_requirements_canonical(db, self)
    }

    #[salsa::tracked]
    pub fn init_effect_requirements(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<EffectRequirement<'db>> {
        let Some(init) = self.init(db) else {
            return Vec::new();
        };
        contract_scoped_effect_requirements_canonical(
            db,
            self,
            EffectParamSite::ContractInit { contract: self },
            init.effects(db),
        )
    }
}

#[salsa::tracked]
impl<'db> Func<'db> {
    /// The function's effects where it is used at `mode`.
    #[salsa::tracked]
    pub fn effect_requirements(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: Option<BorrowKind>,
    ) -> Vec<EffectRequirement<'db>> {
        func_effect_requirements_canonical(db, self, mode)
    }
}

fn contract_effect_decl_map<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
) -> FxHashMap<IdentId<'db>, EffectRequirement<'db>> {
    contract
        .effect_requirements(db)
        .iter()
        .cloned()
        .map(|binding| (binding.binding_name, binding))
        .collect()
}

#[derive(Clone, Copy)]
enum ContractResolutionSource {
    RootProvider,
    Field(u32),
    Unresolved,
}

fn const_effect_requirements_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    const_: Const<'db>,
) -> Vec<EffectRequirement<'db>> {
    let assumptions = PredicateListId::empty_list(db);
    const_
        .effects(db)
        .data(db)
        .iter()
        .enumerate()
        .filter_map(|(idx, effect)| {
            let key_syntax = effect.key_ty.to_opt()?;
            let binding_name = effect
                .name
                .or_else(|| key_syntax.as_path(db)?.ident(db).to_opt())
                .unwrap_or_else(|| IdentId::new(db, "_effect".to_string()));
            let key = match resolve_effect_key(db, key_syntax, const_.scope(), assumptions)
                .into_requirement_key(db)
            {
                EffectRequirementKey::Trait(trait_inst) => EffectRequirementKey::Trait(
                    canonicalize_effect_binding_trait_inst(db, trait_inst),
                ),
                key => key,
            };
            Some(EffectRequirement {
                binding_name,
                key,
                is_mut: matches!(effect.mode, ModeMarker::Mut),
                binding_site: EffectParamSite::Const(const_),
                binding_idx: idx as u32,
                binding_ty: key_syntax,
            })
        })
        .collect()
}

fn const_provider_bindings_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    const_: Const<'db>,
) -> Vec<ProviderBinding<'db>> {
    registered_root_providers(db, EffectParamSite::Const(const_))
        .iter()
        .cloned()
        .map(|registration| {
            let provider_ty = registration.provider_ty;
            ProviderBinding {
                provider_idx: registration.idx,
                provider_ty,
                is_mut: false,
                source: ProviderSource::RootProvider {
                    scope: RootProviderScope::Const(const_),
                    registration,
                },
                semantics: provider_semantics(db, provider_ty),
            }
        })
        .collect()
}

pub fn effect_requirements_for_site<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
) -> Vec<EffectRequirement<'db>> {
    match site {
        EffectParamSite::Func(func, mode) => func.effect_requirements(db, mode).clone(),
        EffectParamSite::Const(const_) => const_effect_requirements_canonical(db, const_),
        EffectParamSite::Contract(contract) => contract.effect_requirements(db).clone(),
        EffectParamSite::ContractInit { contract } => contract.init_effect_requirements(db).clone(),
        EffectParamSite::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => {
            let recv = RecvView::new(db, contract, recv_idx);
            let arm = RecvArmView::new(db, recv, arm_idx);
            arm.effective_effect_requirements(db).clone()
        }
        EffectParamSite::Closure(def) => closure_effect_requirements(db, def),
    }
}

/// The canonical provider of `requirement`, a component of a row the body at
/// `owner` is generic over (the closure's at `closure`, if any): a place of
/// a type key's type, or of the provider parameter the body's instances
/// substitute for a trait key.
pub(crate) fn row_effect_provider<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: ScopeId<'db>,
    closure: Option<ExprId>,
    requirement: &EffectRequirement<'db>,
) -> ProviderBinding<'db> {
    let provider_ty = requirement.key.key_ty().unwrap_or_else(|| {
        TyParam::row_effect_provider(
            requirement.binding_name,
            requirement.binding_idx as usize,
            owner,
            closure,
        )
        .ty(db)
    });
    ProviderBinding {
        provider_idx: requirement.binding_idx,
        provider_ty,
        is_mut: requirement.is_mut,
        source: ProviderSource::UsesParam {
            site: requirement
                .binding_site
                .slot_site(db, requirement.binding_idx),
            requirement_idx: requirement.binding_idx,
        },
        semantics: effect_param_provider_semantics(db, provider_ty, &requirement.key),
    }
}

/// The semantics of `provider_ty`, the parameter a body is generic over for
/// the provider of an effect keyed by `key`: a place of the key's type, so it
/// lies where that type's places do. A state-only type is never in memory.
pub(crate) fn effect_param_provider_semantics<'db>(
    db: &'db dyn HirAnalysisDb,
    provider_ty: TyId<'db>,
    key: &EffectRequirementKey<'db>,
) -> ProviderSemantics<'db> {
    let mut semantics = provider_semantics(db, provider_ty);
    if semantics.kind == ProviderKind::RootObject
        && let EffectRequirementKey::Type(key_ty) = key
    {
        semantics.address_space = key_ty.default_space(db);
    }
    semantics
}

pub fn provider_bindings_for_site<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
) -> &'db [ProviderBinding<'db>] {
    provider_bindings_for_site_query(db, EffectEnvSite::new(db, site)).as_slice()
}

#[salsa::tracked]
fn provider_bindings_for_site_query<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectEnvSite<'db>,
) -> Vec<ProviderBinding<'db>> {
    let site = site.site(db);
    match site {
        EffectParamSite::Func(func, mode) => func_provider_bindings_canonical(db, func, mode),
        EffectParamSite::Const(const_) => const_provider_bindings_canonical(db, const_),
        EffectParamSite::Contract(contract)
        | EffectParamSite::ContractInit { contract }
        | EffectParamSite::ContractRecvArm { contract, .. } => {
            contract_provider_bindings_canonical(db, contract, site)
        }
        EffectParamSite::Closure(def) => closure_effect_requirements(db, def)
            .iter()
            .map(|requirement| {
                row_effect_provider(db, def.body.scope(), Some(def.expr), requirement)
            })
            .collect(),
    }
}

pub fn effect_resolutions_for_site<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
) -> &'db [ResolvedEffectBinding] {
    effect_resolutions_for_site_query(db, EffectEnvSite::new(db, site)).as_slice()
}

#[salsa::tracked]
fn effect_resolutions_for_site_query<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectEnvSite<'db>,
) -> Vec<ResolvedEffectBinding> {
    let site = site.site(db);
    match site {
        EffectParamSite::Func(func, mode) => func_effect_resolutions_canonical(db, func, mode),
        EffectParamSite::Const(const_) => const_effect_requirements_canonical(db, const_)
            .iter()
            .map(|requirement| ResolvedEffectBinding {
                requirement_idx: requirement.binding_idx,
                provider_idx: 0,
            })
            .collect(),
        EffectParamSite::Contract(contract) => {
            contract_effect_resolutions_canonical(db, contract, site, contract.effects(db))
        }
        EffectParamSite::ContractInit { contract } => {
            let Some(init) = contract.init(db) else {
                return Vec::new();
            };
            contract_effect_resolutions_canonical(db, contract, site, init.effects(db))
        }
        EffectParamSite::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => {
            let Some(arm) = contract.recv_arm(db, recv_idx as usize, arm_idx as usize) else {
                return Vec::new();
            };
            contract_effect_resolutions_canonical(db, contract, site, arm.effects)
        }
        EffectParamSite::Closure(def) => closure_effect_requirements(db, def)
            .iter()
            .map(|requirement| ResolvedEffectBinding {
                requirement_idx: requirement.binding_idx,
                provider_idx: requirement.binding_idx,
            })
            .collect(),
    }
}

#[salsa::tracked]
pub fn resolved_effect_binding_infos_for_site<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectEnvSite<'db>,
) -> Vec<Option<ResolvedEffectBindingInfo<'db>>> {
    let site = site.site(db);
    let requirements = effect_requirements_for_site(db, site);
    let resolutions = effect_resolutions_for_site(db, site);
    let providers = provider_bindings_for_site(db, site);
    let max_idx = requirements
        .iter()
        .map(|requirement| requirement.binding_idx as usize)
        .max()
        .map_or(0, |idx| idx + 1);
    let mut requirements_by_idx = vec![None; max_idx];
    for requirement in requirements {
        let idx = requirement.binding_idx as usize;
        requirements_by_idx[idx] = Some(requirement);
    }
    let providers_by_idx = providers
        .iter()
        .cloned()
        .map(|provider| (provider.provider_idx, provider))
        .collect::<FxHashMap<_, _>>();
    let mut resolved = vec![None; requirements_by_idx.len()];
    for resolution in resolutions {
        let idx = resolution.requirement_idx as usize;
        let Some(requirement) = requirements_by_idx
            .get(idx)
            .and_then(|requirement| requirement.clone())
        else {
            continue;
        };
        let Some(provider) = providers_by_idx.get(&resolution.provider_idx).cloned() else {
            continue;
        };
        resolved[idx] = Some(ResolvedEffectBindingInfo {
            requirement,
            provider,
        });
    }
    resolved
}

fn contract_scoped_effect_requirements_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
    list_site: EffectParamSite<'db>,
    list: EffectParamListId<'db>,
) -> Vec<EffectRequirement<'db>> {
    if matches!(list_site, EffectParamSite::Func(..)) {
        unreachable!("contract-scoped effect bindings require a contract init/recv/decl site");
    }

    let fields = contract.fields(db);
    let contract_named_effects = contract_effect_decl_map(db, contract);
    let assumptions = PredicateListId::empty_list(db);

    let mut out = Vec::new();
    for (idx, effect) in list.data(db).iter().enumerate() {
        let Some(key_syntax) = effect.key_ty.to_opt() else {
            continue;
        };
        let key_path = key_syntax.as_path(db);

        if let Some(binding_name) = effect.name {
            let forwarded_key =
                key_path
                    .filter(|key_path| key_path.len(db) == 1)
                    .and_then(|key_path| {
                        key_path
                            .ident(db)
                            .to_opt()
                            .and_then(|name| contract_named_effects.get(&name))
                            .map(|binding| binding.key.clone())
                    });
            let (key_kind, key_ty, key_trait) = forwarded_key.as_ref().map_or_else(
                || {
                    let (kind, ty, key_trait) =
                        resolve_effect_key(db, key_syntax, contract.scope(), assumptions)
                            .into_parts(db);
                    let key_trait =
                        key_trait.map(|key| canonicalize_effect_binding_trait_inst(db, key));
                    (kind, ty, key_trait)
                },
                |key| (key.kind(), key.key_ty(), key.key_trait()),
            );

            out.push(EffectRequirement {
                binding_name,
                key: EffectRequirementKey::from_parts(key_kind, key_ty, key_trait),
                is_mut: effect.is_mut(),
                binding_site: list_site,
                binding_idx: idx as u32,
                binding_ty: key_syntax,
            });
            continue;
        }

        let Some(key_path) = key_path else {
            out.push(EffectRequirement {
                binding_name: IdentId::new(db, "_effect".to_string()),
                key: EffectRequirementKey::Other,
                is_mut: effect.is_mut(),
                binding_site: list_site,
                binding_idx: idx as u32,
                binding_ty: key_syntax,
            });
            continue;
        };

        if key_path.len(db) == 1
            && let Some(name) = key_path.ident(db).to_opt()
            && let Some(key) = fields
                .get(&name)
                .map(|field| EffectRequirementKey::Type(field.declared))
                .or_else(|| {
                    contract_named_effects
                        .get(&name)
                        .map(|binding| binding.key.clone())
                })
        {
            out.push(EffectRequirement {
                binding_name: name,
                key,
                is_mut: effect.is_mut(),
                binding_site: list_site,
                binding_idx: idx as u32,
                binding_ty: key_syntax,
            });
            continue;
        }

        // Unlabeled contract-scoped effects are either references (field/contract effect) or
        // invalid. Diagnostics are emitted by the type checker; keep lowering conservative.
        let binding_name = key_path
            .ident(db)
            .to_opt()
            .unwrap_or_else(|| IdentId::new(db, "_effect".to_string()));

        out.push(EffectRequirement {
            binding_name,
            key: EffectRequirementKey::Other,
            is_mut: effect.is_mut(),
            binding_site: list_site,
            binding_idx: idx as u32,
            binding_ty: key_syntax,
        });
    }

    out
}

fn contract_provider_bindings_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
    site: EffectParamSite<'db>,
) -> Vec<ProviderBinding<'db>> {
    let is_init_site = matches!(site, EffectParamSite::ContractInit { .. });
    let mut providers = contract
        .storage_layout(db)
        .valid_fields()
        .enumerate()
        .map(|(idx, field)| {
            let provider_ty = field.declared;
            ProviderBinding {
                provider_idx: idx as u32,
                provider_ty,
                // Immutable contract fields (i.e. code-backed) are writable during `init`.
                // They are materialized into memory during initialization and later embedded into code.
                is_mut: field.is_mut || (is_init_site && field.address_space == AddressSpace::Code),
                source: ProviderSource::ContractField { field: field.field },
                semantics: ProviderSemantics {
                    provider_ty,
                    kind: ProviderKind::Place,
                    address_space: if is_init_site && field.address_space == AddressSpace::Code {
                        AddressSpace::Memory
                    } else {
                        field.address_space
                    },
                    target_ty: Some(provider_ty),
                },
            }
        })
        .collect::<Vec<_>>();

    let base_provider_idx = providers.len();
    providers.extend(
        registered_root_providers(db, site)
            .iter()
            .cloned()
            .enumerate()
            .map(|(idx, registration)| {
                let provider_ty = registration.provider_ty;
                ProviderBinding {
                    provider_idx: (base_provider_idx + idx) as u32,
                    provider_ty,
                    is_mut: true,
                    source: ProviderSource::RootProvider {
                        scope: RootProviderScope::of_site(site),
                        registration,
                    },
                    semantics: provider_semantics(db, provider_ty),
                }
            }),
    );
    providers
}

fn contract_effect_decl_resolution_sources<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
) -> FxHashMap<IdentId<'db>, ContractResolutionSource> {
    contract
        .effect_requirements(db)
        .iter()
        .map(|requirement| {
            (
                requirement.binding_name,
                if matches!(requirement.key, EffectRequirementKey::Other) {
                    ContractResolutionSource::Unresolved
                } else {
                    ContractResolutionSource::RootProvider
                },
            )
        })
        .collect()
}

fn contract_effect_resolutions_canonical<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
    site: EffectParamSite<'db>,
    list: EffectParamListId<'db>,
) -> Vec<ResolvedEffectBinding> {
    let providers = provider_bindings_for_site(db, site);
    let root_provider_idx = providers.iter().find_map(|provider| {
        matches!(provider.source, ProviderSource::RootProvider { .. })
            .then_some(provider.provider_idx)
    });
    let field_provider_idx = providers
        .iter()
        .filter_map(|provider| match provider.source {
            ProviderSource::ContractField { field } => Some((field.index, provider.provider_idx)),
            ProviderSource::UsesParam { .. } | ProviderSource::RootProvider { .. } => None,
        })
        .collect::<FxHashMap<_, _>>();
    let contract_named_sources = contract_effect_decl_resolution_sources(db, contract);
    let fields = contract.fields(db);

    effect_requirements_for_site(db, site)
        .iter()
        .filter_map(|requirement| {
            let effect = list.data(db).get(requirement.binding_idx as usize)?;
            let key_path = effect.key_ty.to_opt()?.as_path(db)?;
            let source = if effect.name.is_some() {
                ContractResolutionSource::RootProvider
            } else if key_path.len(db) == 1
                && let Some(name) = key_path.ident(db).to_opt()
                && let Some(field) = fields.get(&name)
            {
                ContractResolutionSource::Field(field.index)
            } else if key_path.len(db) == 1
                && let Some(name) = key_path.ident(db).to_opt()
            {
                contract_named_sources
                    .get(&name)
                    .copied()
                    .unwrap_or(ContractResolutionSource::Unresolved)
            } else {
                ContractResolutionSource::Unresolved
            };

            let provider_idx = match source {
                ContractResolutionSource::RootProvider => root_provider_idx?,
                ContractResolutionSource::Field(field_idx) => {
                    *field_provider_idx.get(&field_idx)?
                }
                ContractResolutionSource::Unresolved => return None,
            };
            Some(ResolvedEffectBinding {
                requirement_idx: requirement.binding_idx,
                provider_idx,
            })
        })
        .collect()
}

fn compute_arg_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    variant_struct: Struct<'db>,
    args_ty: TyId<'db>,
    arm_pat: PatId,
    arm_body: Body<'db>,
) -> Option<Vec<ArgBinding<'db>>> {
    let Partial::Present(pat) = arm_pat.data(db, arm_body) else {
        return None;
    };

    let elem_tys = args_ty.field_types(db);

    let bindings = match pat {
        Pat::Record(_, fields) => {
            let mut out = Vec::new();
            for f in fields {
                let Some(label) = f.label(db, arm_body) else {
                    continue;
                };
                let Some(field_idx) = variant_struct.hir_fields(db).field_idx(db, label) else {
                    continue;
                };
                let Some(elem_ty) = elem_tys.get(field_idx).copied() else {
                    continue;
                };
                out.push(ArgBinding {
                    pat: f.pat,
                    tuple_index: field_idx as u32,
                    borrowed: matches!(
                        f.pat.data(db, arm_body),
                        Partial::Present(Pat::Path(_, BindingMarker::Ref))
                    ),
                    ty: elem_ty,
                });
            }
            out
        }
        Pat::PathTuple(_, pats) | Pat::Tuple(pats) => pats
            .iter()
            .enumerate()
            .filter_map(|(idx, pat)| {
                let ty = elem_tys.get(idx).copied()?;
                Some(ArgBinding {
                    pat: *pat,
                    tuple_index: idx as u32,
                    borrowed: false,
                    ty,
                })
            })
            .collect(),
        _ => Vec::new(),
    };

    Some(bindings)
}

fn resolve_sol_abi_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    use crate::analysis::name_resolution::{PathRes, resolve_path};

    let ingot = scope.ingot(db);
    let std_root = if ingot.kind(db) == IngotKind::Std {
        IdentId::make_ingot(db)
    } else {
        IdentId::new(db, "std".to_string())
    };

    let sol_path = PathId::from_ident(db, std_root)
        .push_ident(db, IdentId::new(db, "abi".to_string()))
        .push_ident(db, IdentId::new(db, "Sol".to_string()));

    match resolve_path(db, sol_path, scope, assumptions, false).ok()? {
        PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) => Some(ty),
        _ => None,
    }
}

pub(crate) fn get_variant_selector_info<'db>(
    db: &'db dyn HirAnalysisDb,
    variant_ty: TyId<'db>,
    scope: ScopeId<'db>,
) -> VariantSelectorInfo {
    use crate::analysis::semantic::{
        EvalOutcome, GenericSubst, SemConstScalar, SemConstValue, eval_body_owner_const,
    };
    use crate::analysis::ty::{
        canonical::Canonical,
        corelib::resolve_core_trait,
        trait_def::impls_for_ty,
        ty_def::{PrimTy, TyBase, TyData},
    };
    use num_traits::ToPrimitive;

    let Some(msg_variant_trait) = resolve_core_trait(db, scope, &["message", "MsgVariant"]) else {
        return VariantSelectorInfo {
            value: None,
            signature: None,
        };
    };
    let canonical_ty = Canonical::new(db, variant_ty);
    let scope_view = scope.ingot_view(db);
    let search_views = [
        Some(scope_view),
        variant_ty.ingot_view(db).filter(|&view| view != scope_view),
    ];

    let Some(impl_) = search_views.into_iter().flatten().find_map(|view| {
        impls_for_ty(db, view, canonical_ty)
            .iter()
            .find(|impl_| impl_.trait_def(db).eq(&msg_variant_trait))
            .copied()
    }) else {
        return VariantSelectorInfo {
            value: None,
            signature: None,
        };
    };

    let selector_name = IdentId::new(db, "SELECTOR".to_string());
    let hir_impl = impl_.hir_impl_trait(db);
    let Some(selector_const) = hir_impl
        .hir_consts(db)
        .iter()
        .find(|c| c.name.to_opt() == Some(selector_name))
    else {
        return VariantSelectorInfo {
            value: None,
            signature: None,
        };
    };

    let Some(body) = selector_const.value.to_opt() else {
        return VariantSelectorInfo {
            value: None,
            signature: None,
        };
    };
    if matches!(
        body.expr(db).data(db, body),
        crate::hir_def::Partial::Absent
    ) {
        return VariantSelectorInfo {
            value: None,
            signature: None,
        };
    }
    let signature = selector_signature_from_body(db, body, hir_impl.scope());
    let expected_ty = TyId::new(db, TyData::TyBase(TyBase::Prim(PrimTy::U32)));
    let value = match eval_body_owner_const(
        db,
        crate::analysis::ty::ty_check::BodyOwner::AnonConstBody {
            body,
            expected: expected_ty,
        },
        GenericSubst::none(db),
    ) {
        EvalOutcome::Ready(value) => match value.value(db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Int { value },
                ..
            } => value.to_u32(),
            _ => None,
        },
        EvalOutcome::Blocked(_) | EvalOutcome::Failed(_) => None,
    };

    VariantSelectorInfo { value, signature }
}

fn selector_signature_from_body<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    scope: ScopeId<'db>,
) -> Option<String> {
    use crate::analysis::ty::ty_def::{PrimTy, TyBase, TyData};

    let expected_ty = TyId::new(db, TyData::TyBase(TyBase::Prim(PrimTy::U32)));
    let (_, typed_body) =
        crate::analysis::ty::ty_check::check_anon_const_body(db, body, expected_ty);
    let mut visited = SelectorSearchVisited::new();

    selector_signature_from_typed_body(db, body, scope, typed_body, &mut visited)
}

/// Tracks already-visited items to prevent cycles when following const/fn references.
struct SelectorSearchVisited<'db> {
    consts: FxHashSet<Const<'db>>,
    inherent_consts: FxHashSet<Body<'db>>,
    funcs: FxHashSet<Func<'db>>,
    locals: FxHashSet<PatId>,
}

impl<'db> SelectorSearchVisited<'db> {
    fn new() -> Self {
        Self {
            consts: FxHashSet::default(),
            inherent_consts: FxHashSet::default(),
            funcs: FxHashSet::default(),
            locals: FxHashSet::default(),
        }
    }
}

fn selector_signature_from_typed_body<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    scope: ScopeId<'db>,
    typed_body: &crate::analysis::ty::ty_check::TypedBody<'db>,
    visited: &mut SelectorSearchVisited<'db>,
) -> Option<String> {
    let expr_id = body.expr(db);
    selector_signature_from_expr(db, body, scope, typed_body, visited, expr_id)
}

fn selector_signature_from_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    scope: ScopeId<'db>,
    typed_body: &crate::analysis::ty::ty_check::TypedBody<'db>,
    visited: &mut SelectorSearchVisited<'db>,
    expr_id: ExprId,
) -> Option<String> {
    match expr_id.data(db, body) {
        Partial::Present(Expr::Call(_callee, args)) => {
            if args.len() == 1
                && args[0].label.is_none()
                && let Partial::Present(Expr::Lit(LitKind::String(signature))) =
                    args[0].expr.data(db, body)
            {
                let resolved_sol = resolve_lib_func_path(db, scope, "std::abi::sol")?;
                if let crate::hir_def::CallableDef::Func(func) =
                    typed_body.callable_expr(expr_id)?.callable_def
                    && func == resolved_sol
                {
                    return Some(signature.data(db).to_string());
                }
            }

            // Follow selector helpers regardless of their const qualifier.
            if let Some(callable) = typed_body.callable_expr(expr_id)
                && let crate::hir_def::CallableDef::Func(func) = callable.callable_def
                && !func.is_extern(db)
                && visited.funcs.insert(func)
            {
                let (_, func_typed_body) = crate::analysis::ty::ty_check::check_func_body(db, func);
                if let Some(func_body) = func_typed_body.body() {
                    return selector_signature_from_typed_body(
                        db,
                        func_body,
                        func.scope(),
                        func_typed_body,
                        visited,
                    );
                }
            }
        }
        Partial::Present(Expr::Block(stmts, _)) => {
            if let Some(last_stmt) = stmts.last()
                && let Partial::Present(Stmt::Expr(inner_expr)) = last_stmt.data(db, body)
            {
                return selector_signature_from_expr(
                    db,
                    body,
                    scope,
                    typed_body,
                    visited,
                    *inner_expr,
                );
            }
        }
        _ => {}
    }

    if let Some(signature) =
        selector_signature_from_local_binding(db, body, scope, typed_body, visited, expr_id)
    {
        return Some(signature);
    }

    match typed_body.expr_const_ref(expr_id)? {
        crate::analysis::ty::ty_check::ConstRef::Const(const_) => {
            if !visited.consts.insert(const_) {
                return None;
            }
            let (_, const_typed_body) = crate::analysis::ty::ty_check::check_const_body(db, const_);
            let const_body = const_typed_body.body()?;
            selector_signature_from_typed_body(
                db,
                const_body,
                const_.scope(),
                const_typed_body,
                visited,
            )
        }
        crate::analysis::ty::ty_check::ConstRef::InherentConst(use_) => {
            // Follow the inherent const's value body so a selector that
            // delegates to `Selectors::TRANSFER` resolves the underlying
            // `sol("...")` signature, mirroring the top-level `Const` branch.
            let (const_body, _) = crate::analysis::ty::const_ty::inherent_const_body_and_impl_args(
                db,
                use_.impl_(),
                use_.receiver_ty(),
                use_.name(),
            )?;
            if !visited.inherent_consts.insert(const_body) {
                return None;
            }
            let expected = crate::analysis::ty::const_ty::inherent_const_expected_ty(
                db,
                use_.impl_(),
                use_.receiver_ty(),
                use_.name(),
            )?;
            let (_, const_typed_body) =
                crate::analysis::ty::ty_check::check_anon_const_body(db, const_body, expected);
            selector_signature_from_typed_body(
                db,
                const_body,
                use_.impl_().scope(),
                const_typed_body,
                visited,
            )
        }
        crate::analysis::ty::ty_check::ConstRef::TraitConst { .. } => None,
    }
}

fn selector_signature_from_local_binding<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    scope: ScopeId<'db>,
    typed_body: &crate::analysis::ty::ty_check::TypedBody<'db>,
    visited: &mut SelectorSearchVisited<'db>,
    expr_id: ExprId,
) -> Option<String> {
    let crate::analysis::ty::ty_check::LocalBinding::Local { pat, .. } =
        typed_body.expr_binding(expr_id)?
    else {
        return None;
    };

    if !visited.locals.insert(pat) {
        return None;
    }

    let init_expr = selector_local_binding_init_expr(db, body, pat)?;
    selector_signature_from_expr(db, body, scope, typed_body, visited, init_expr)
}

fn selector_local_binding_init_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    pat: PatId,
) -> Option<ExprId> {
    for (_, stmt) in body.stmts(db).iter() {
        if let Partial::Present(Stmt::Let(stmt_pat, _, Some(init_expr), _)) = stmt
            && *stmt_pat == pat
        {
            return Some(*init_expr);
        }
    }

    None
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum EffectParamOwner<'db> {
    Func(Func<'db>),
    Contract(Contract<'db>),
    RecvArm(RecvArmView<'db>),
}
impl<'db> EffectParamOwner<'db> {
    pub fn scope(self, db: &'db dyn HirDb) -> ScopeId<'db> {
        match self {
            EffectParamOwner::Func(func) => func.scope(),
            EffectParamOwner::Contract(contract) => contract.scope(),
            EffectParamOwner::RecvArm(arm) => arm.contract(db).scope(),
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct EffectParamView<'db> {
    pub owner: EffectParamOwner<'db>,
    idx: usize,
}

impl<'db> EffectParamView<'db> {
    fn effect(self, db: &'db dyn HirAnalysisDb) -> &'db crate::core::hir_def::EffectParam<'db> {
        match self.owner {
            EffectParamOwner::Func(func) => &func.effects(db).data(db)[self.idx],
            EffectParamOwner::Contract(contract) => &contract.effects(db).data(db)[self.idx],
            EffectParamOwner::RecvArm(arm) => &arm.effects(db).data(db)[self.idx],
        }
    }

    /// Optional name for this effect parameter.
    pub fn name(self, db: &'db dyn HirAnalysisDb) -> Option<IdentId<'db>> {
        self.effect(db).name
    }

    /// The type syntax identifying the effect key.
    pub fn key_ty(self, db: &'db dyn HirAnalysisDb) -> Option<TypeId<'db>> {
        self.effect(db).key_ty.to_opt()
    }

    /// The path identifying a nominal effect key, if the key is path-shaped.
    pub fn key_path(self, db: &'db dyn HirAnalysisDb) -> Option<PathId<'db>> {
        self.key_ty(db)?
            .as_path(db)
            .filter(|path| path.ident(db).is_present())
    }

    /// Whether this effect requires mutation.
    pub fn is_mut(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.effect(db).is_mut()
    }

    /// Index of this effect in the function's effect list.
    pub fn index(self) -> usize {
        self.idx
    }
}

/// A function's effects with an implementation's rows spliced in, and the
/// declared `uses` entry each comes from.
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct SplicedEffects<'db> {
    pub list: EffectParamListId<'db>,
    origins: Vec<usize>,
    /// Each implementation row spliced in, with the effects it became.
    splices: Vec<(IdentId<'db>, usize, usize)>,
}

/// In an implementation of a trait, a `uses E` or `uses Self::E` entry naming
/// one of the trait's rows stands for the effects the implementation gives
/// that row, none if it gives none.
#[salsa::tracked]
fn spliced_func_effects<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>) -> SplicedEffects<'db> {
    let declared = func.declared_effects(db);
    let impl_trait = match func.scope().parent(db) {
        Some(ScopeId::Item(ItemKind::ImplTrait(impl_trait))) => Some(impl_trait),
        _ => None,
    };
    let trait_rows = impl_trait
        .and_then(|impl_trait| impl_trait.candidate_trait_inst_result(db).ok())
        .map(|inst| inst.def(db).rows(db).as_slice())
        .unwrap_or_default();
    let mut list = Vec::new();
    let mut origins = Vec::new();
    let mut splices = Vec::new();
    for (idx, effect) in declared.data(db).iter().enumerate() {
        let row = effect
            .name
            .is_none()
            .then(|| effect.key_ty.to_opt()?.as_path(db))
            .flatten()
            .and_then(|path| own_row_name(db, path))
            .filter(|name| {
                trait_rows
                    .iter()
                    .any(|row| row.name.to_opt() == Some(*name))
            });
        let spliced = match (row, impl_trait) {
            (Some(name), Some(impl_trait)) => impl_trait
                .rows(db)
                .iter()
                .find(|row| row.name.to_opt() == Some(name))
                .and_then(|row| row.effects)
                .map_or_else(Vec::new, |effects| effects.data(db).clone()),
            _ => vec![effect.clone()],
        };
        if let Some(name) = row {
            splices.push((name, list.len(), list.len() + spliced.len()));
        }
        origins.extend(std::iter::repeat_n(idx, spliced.len()));
        list.extend(spliced);
    }
    SplicedEffects {
        list: EffectParamListId::new(db, list),
        origins,
        splices,
    }
}

/// The row `path` names as `E` or `Self::E`.
fn own_row_name<'db>(db: &'db dyn HirAnalysisDb, path: PathId<'db>) -> Option<IdentId<'db>> {
    match path.parent(db) {
        None => path.as_ident(db),
        Some(parent) if parent.is_self_ty(db) && path.generic_args(db).is_empty(db) => {
            path.ident(db).to_opt()
        }
        Some(_) => None,
    }
}

impl<'db> Func<'db> {
    /// The function's effects: its `uses` entries, with an implementation's
    /// rows spliced in.
    pub fn effects(self, db: &'db dyn HirAnalysisDb) -> EffectParamListId<'db> {
        spliced_func_effects(db, self).list
    }

    /// Whether effect `idx` is given by an implementation's row.
    pub fn effect_from_row(self, db: &'db dyn HirAnalysisDb, idx: usize) -> bool {
        spliced_func_effects(db, self)
            .splices
            .iter()
            .any(|(_, start, end)| (*start..*end).contains(&idx))
    }

    /// The effects the implementation's row `row` became, if the function
    /// splices it.
    pub fn row_splice(self, db: &'db dyn HirAnalysisDb, row: IdentId<'db>) -> Option<Range<usize>> {
        spliced_func_effects(db, self)
            .splices
            .iter()
            .find(|(name, ..)| *name == row)
            .map(|(_, start, end)| *start..*end)
    }

    /// The declared `uses` entry that effect `idx` comes from.
    pub fn effect_origin(self, db: &'db dyn HirAnalysisDb, idx: usize) -> usize {
        spliced_func_effects(db, self)
            .origins
            .get(idx)
            .copied()
            .unwrap_or(idx)
    }

    /// Iterate parameters as contextual views (semantic traversal helper).
    pub fn params(self, db: &'db dyn HirDb) -> impl Iterator<Item = FuncParamView<'db>> + 'db {
        let len = self
            .params_list(db)
            .to_opt()
            .map_or(0, |l| l.data(db).len());
        (0..len).map(move |idx| FuncParamView { func: self, idx })
    }

    /// Iterate effect parameters as contextual views.
    pub fn effect_params(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = EffectParamView<'db>> + 'db {
        let len = self.effects(db).data(db).len();
        let owner = EffectParamOwner::Func(self);
        (0..len).map(move |idx| EffectParamView { owner, idx })
    }

    /// Returns true if this function has any effect parameters.
    pub fn has_effects(self, db: &'db dyn HirAnalysisDb) -> bool {
        !self.effects(db).data(db).is_empty()
    }

    /// Whether `effect`, an entry of the function's `uses`, names a row,
    /// whose components carry their own modes.
    pub fn names_row(self, db: &'db dyn HirAnalysisDb, effect: &EffectParam<'db>) -> bool {
        let assumptions =
            collect_func_decl_constraints(db, self.into(), true).instantiate_identity();
        effect.key_ty.to_opt().is_some_and(|key| {
            matches!(
                resolve_effect_key(db, key, self.scope(), assumptions),
                ResolvedEffectKey::Row(_)
            )
        })
    }
}

/// Helper to check if a type's base matches a given ADT.
fn matches_adt<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, adt: AdtDef<'db>) -> bool {
    match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Adt(ty_adt)) => *ty_adt == adt,
        _ => false,
    }
}

impl<'db> Enum<'db> {
    pub fn len_variants(&self, db: &'db dyn HirDb) -> usize {
        self.variants_list(db).data(db).len()
    }

    /// Iterates variants as contextual views (structural traversal helper).
    pub fn variants(self, db: &'db dyn HirDb) -> impl Iterator<Item = VariantView<'db>> + 'db {
        let list = self.variants_list(db);
        list.data(db)
            .iter()
            .enumerate()
            .map(move |(idx, _)| VariantView { owner: self, idx })
    }

    /// Semantic ADT definition for this enum (cached via tracked query).
    pub fn as_adt(self, db: &'db dyn HirAnalysisDb) -> AdtDef<'db> {
        lower_adt(db, AdtRef::from(self))
    }

    /// Returns all inherent `impl` blocks for this enum within the same ingot.
    pub fn all_impls(self, db: &'db dyn HirAnalysisDb) -> Vec<Impl<'db>> {
        let adt = self.as_adt(db);
        self.top_mod(db)
            .ingot(db)
            .all_impls(db)
            .iter()
            .copied()
            .filter(|impl_| matches_adt(db, impl_.ty(db), adt))
            .collect()
    }

    /// Returns all `impl Trait for Enum` blocks for this enum within the same ingot.
    pub fn all_impl_traits(self, db: &'db dyn HirAnalysisDb) -> Vec<ImplTrait<'db>> {
        let adt = self.as_adt(db);
        self.top_mod(db)
            .ingot(db)
            .all_impl_traits(db)
            .iter()
            .copied()
            .filter(|impl_trait| matches_adt(db, impl_trait.ty(db), adt))
            .collect()
    }
}

impl<'db> Struct<'db> {
    /// Returns semantic types of all fields, bound to identity parameters.
    pub fn field_tys(self, db: &'db dyn HirAnalysisDb) -> Vec<Binder<'db, TyId<'db>>> {
        use crate::analysis::ty::ty_def::{InvalidCause, TyId};
        use crate::analysis::ty::ty_lower::lower_hir_ty;

        let scope = self.scope();
        let assumptions =
            collect_constraints(db, GenericParamOwner::Struct(self)).instantiate_identity();
        let fields = self.fields(db);

        fields
            .data(db)
            .iter()
            .map(|field| {
                let ty = match field.type_ref.to_opt() {
                    Some(hir_ty) => lower_hir_ty(db, hir_ty, scope, assumptions),
                    None => TyId::invalid(db, InvalidCause::ParseError),
                };
                Binder::bind(self.into(), ty)
            })
            .collect()
    }

    /// Semantic ADT definition for this struct (cached via tracked query).
    pub fn as_adt(self, db: &'db dyn HirAnalysisDb) -> AdtDef<'db> {
        lower_adt(db, AdtRef::from(self))
    }

    /// Returns all inherent `impl` blocks for this struct within the same ingot.
    pub fn all_impls(self, db: &'db dyn HirAnalysisDb) -> Vec<Impl<'db>> {
        let adt = self.as_adt(db);
        self.top_mod(db)
            .ingot(db)
            .all_impls(db)
            .iter()
            .copied()
            .filter(|impl_| matches_adt(db, impl_.ty(db), adt))
            .collect()
    }

    /// Returns all `impl Trait for Struct` blocks for this struct within the same ingot.
    pub fn all_impl_traits(self, db: &'db dyn HirAnalysisDb) -> Vec<ImplTrait<'db>> {
        let adt = self.as_adt(db);
        self.top_mod(db)
            .ingot(db)
            .all_impl_traits(db)
            .iter()
            .copied()
            .filter(|impl_trait| matches_adt(db, impl_trait.ty(db), adt))
            .collect()
    }
}

#[derive(Clone, Copy, Debug)]
pub struct WhereClauseView<'db> {
    pub owner: WhereClauseOwner<'db>,
    pub id: WhereClauseId<'db>,
}

#[derive(Clone, Copy, Debug)]
pub struct WherePredicateView<'db> {
    pub clause: WhereClauseView<'db>,
    /// The predicate's position among all the clause's predicates.
    pub idx: usize,
    predicate: &'db WherePredicate<'db>,
}

impl<'db> WhereClauseOwner<'db> {
    /// Semantic where-clause view for this owner.
    pub fn clause(self, db: &'db dyn HirDb) -> WhereClauseView<'db> {
        WhereClauseView {
            owner: self,
            id: self.where_clause(db),
        }
    }
}

impl<'db> WhereClauseView<'db> {
    pub fn predicates(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = WherePredicateView<'db>> + 'db {
        self.id
            .type_predicates(db)
            .map(move |(idx, predicate)| WherePredicateView {
                clause: self,
                idx,
                predicate,
            })
    }

    pub fn span(self) -> crate::span::params::LazyWhereClauseSpan<'db> {
        match self.owner {
            WhereClauseOwner::Func(f) => f.span().where_clause(),
            WhereClauseOwner::Struct(s) => s.span().where_clause(),
            WhereClauseOwner::Enum(e) => e.span().where_clause(),
            WhereClauseOwner::Impl(i) => i.span().where_clause(),
            WhereClauseOwner::Trait(t) => t.span().where_clause(),
            WhereClauseOwner::ImplTrait(i) => i.span().where_clause(),
        }
    }
}

impl<'db> WherePredicateView<'db> {
    pub(crate) fn hir_pred(self, _db: &'db dyn HirDb) -> &'db WherePredicate<'db> {
        self.predicate
    }

    fn owner_item(self) -> ItemKind<'db> {
        ItemKind::from(self.clause.owner)
    }

    /// If this predicate's subject is one of the owner's generic parameters,
    /// returns its original index (0-based within the owner).
    pub fn param_original_index(self, db: &'db dyn HirDb) -> Option<usize> {
        use crate::core::hir_def::types::TypeKind as HirTyKind;
        let hir_ty = self.hir_pred(db).ty.to_opt()?;
        let path = match hir_ty.data(db) {
            HirTyKind::Path(p) => p.to_opt()?,
            _ => return None,
        };

        let ident = path.as_ident(db)?;
        let owner = GenericParamOwner::from_item_opt(self.owner_item())?;
        let params = owner.params_list(db).data(db);
        params.iter().position(|p| match p {
            GenericParam::Type(t) => t.name.to_opt() == Some(ident),
            GenericParam::Const(c) => c.name.to_opt() == Some(ident),
        })
    }

    /// Lowered kind bound sourced from the where-clause, if present.
    pub fn kind(self, db: &'db dyn HirAnalysisDb) -> Option<Kind<'db>> {
        use crate::hir_def::Partial;
        for b in &self.hir_pred(db).bounds {
            if let TypeBound::Kind(Partial::Present(kb)) = b {
                return Some(crate::analysis::ty::ty_lower::lower_kind_in_scope(
                    db,
                    self.clause.owner.scope(),
                    kb,
                ));
            }
        }
        None
    }

    pub fn span(self) -> crate::span::params::LazyWherePredicateSpan<'db> {
        self.clause.span().predicate(self.idx)
    }

    /// Iterate trait bounds as per-bound semantic views.
    pub fn bounds(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = WherePredicateBoundView<'db>> + 'db {
        let idxs: Vec<usize> = self
            .hir_pred(db)
            .bounds
            .iter()
            .enumerate()
            .filter_map(|(i, b)| matches!(b, TypeBound::Trait(..)).then_some(i))
            .collect();
        idxs.into_iter()
            .map(move |idx| WherePredicateBoundView { pred: self, idx })
    }

    /// True if this predicate's subject type is `Self` (within a trait).
    pub fn is_self_subject(self, db: &'db dyn HirDb) -> bool {
        self.hir_pred(db)
            .ty
            .to_opt()
            .map(|ty| ty.is_self_ty(db))
            .unwrap_or_default()
    }

    /// Lower the subject type of this where-predicate into a semantic `TyId`.
    /// Returns `None` if the HIR type is missing or invalid.
    pub fn subject_ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        self.subject_ty_with_observations(db).0
    }

    pub(crate) fn subject_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        use crate::analysis::semantic::access::trust::EvalObservations;

        let Some(hir_ty) = self.hir_pred(db).ty.to_opt() else {
            return (None, EvalObservations::EMPTY);
        };
        let owner_item = ItemKind::from(self.clause.owner);
        let (assumptions, obs) = header_constraints_for_with_observations(db, owner_item);
        let (ty, ty_obs) = crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
            db,
            hir_ty,
            owner_item.scope(),
            assumptions,
        );
        (Some(ty), obs.union(db, ty_obs))
    }

    /// True if the lowered subject type is a const type.
    pub fn subject_is_const(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.subject_ty(db).is_some_and(|t| t.is_const_ty(db))
    }

    /// True if the lowered subject type is concrete (no generic params) and not invalid.
    pub fn subject_is_concrete(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.subject_ty(db)
            .is_some_and(|t| !t.has_invalid(db) && !t.has_param(db))
    }

    /// Diagnostics for all bounds (trait and kind) of this predicate.
    pub fn bound_diags(
        self,
        db: &'db dyn HirAnalysisDb,
        subject: TyId<'db>,
    ) -> Vec<TyDiagCollection<'db>> {
        let mut out = Vec::new();
        let hir = self.predicate;

        for (i, bound) in hir.bounds.iter().enumerate() {
            match bound {
                TypeBound::Trait(..) => {
                    let bview = WherePredicateBoundView::new(self, i);
                    out.extend(bview.diags(db));
                }
                TypeBound::Kind(crate::hir_def::Partial::Present(kb)) => {
                    let span = self.span().bounds().bound(i).kind_bound();
                    out.extend(kb.bound_diag(db, self.clause.owner.scope(), subject, span.into()));
                }
                _ => {}
            }
        }
        out
    }
}

#[derive(Clone, Copy, Debug)]
pub struct WherePredicateBoundView<'db> {
    pub pred: WherePredicateView<'db>,
    pub idx: usize,
}

impl<'db> WherePredicateBoundView<'db> {
    pub fn new(pred: WherePredicateView<'db>, idx: usize) -> Self {
        Self { pred, idx }
    }
    pub fn trait_ref(self, db: &'db dyn HirDb) -> TraitRefId<'db> {
        match &self.pred.hir_pred(db).bounds[self.idx] {
            TypeBound::Trait(tr, _) => *tr,
            _ => unreachable!(),
        }
    }

    /// The mode written before the bound's trait: `mut` in `T: mut Trait`.
    pub fn mode(self, db: &'db dyn HirDb) -> ModeMarker {
        match &self.pred.hir_pred(db).bounds[self.idx] {
            TypeBound::Trait(_, mode) => *mode,
            _ => unreachable!(),
        }
    }

    pub fn span(self) -> crate::span::params::LazyTypeBoundSpan<'db> {
        self.pred.span().bounds().bound(self.idx)
    }

    pub fn trait_ref_span(self) -> crate::span::params::LazyTraitRefSpan<'db> {
        self.span().trait_bound()
    }

    /// Lower this bound into a semantic trait instance using the predicate's subject type.
    pub(crate) fn as_trait_inst_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<TraitInstId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (subject, mut obs) = self.pred.subject_ty_with_observations(db);
        let Some(subject) = subject else {
            return (None, obs);
        };
        let owner_item = ItemKind::from(self.pred.clause.owner);
        let (assumptions, header_obs) = header_constraints_for_with_observations(db, owner_item);
        obs = obs.union(db, header_obs);
        let scope = owner_item.scope();
        let (inst, lower_obs) = crate::analysis::ty::trait_lower::lower_trait_ref_with_observations(
            db,
            subject,
            self.trait_ref(db),
            scope,
            assumptions,
            None,
        );
        obs = obs.union(db, lower_obs);
        (inst.ok().map(|inst| inst.with_mode(db, self.mode(db))), obs)
    }
}

impl<'db> TypeAlias<'db> {
    /// Semantic alias target type (convenience over lower_type_alias).
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        let ta = lower_type_alias(db, self);
        ta.alias_to(db).instantiate_identity()
    }

    /// Type lowering errors for the alias target type.
    pub fn ty_errors(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let Some(target) = self.target(db).to_opt() else {
            return Vec::new();
        };
        let hir_ty = target.ty();
        let assumptions = constraints_for(db, self.into());
        let diags = check_written_ty(
            db,
            self.scope(),
            hir_ty,
            self.span().ty(),
            assumptions,
            ConstBodyLowering::Eager,
        );
        if !diags.is_empty() {
            return diags;
        }
        let ty = lower_hir_ty(db, hir_ty, self.scope(), assumptions);
        // A whole-target type splice must be complete. A written alias can
        // name a constructor, including a captured parameter.
        if matches!(target, TypeSource::Spliced(_)) && !ty.has_invalid(db) && !ty.is_star_kind(db) {
            return vec![TyLowerDiag::ExpectedStarKind(self.span().ty().into()).into()];
        }
        demanded_ground_const_cause(db, ty)
            .and_then(|cause| diag_from_invalid_cause(self.span().ty().into(), &cause))
            .into_iter()
            .collect()
    }
}

// Trait / Impl items --------------------------------------------------------

impl<'db> Trait<'db> {
    pub fn params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        collect_generic_params(db, self.into()).params(db)
    }

    pub fn param_set(self, db: &'db dyn HirAnalysisDb) -> GenericParamTypeSet<'db> {
        collect_generic_params(db, self.into())
    }

    pub fn self_param(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        collect_generic_params(db, self.into())
            .trait_self(db)
            .unwrap()
    }

    pub fn original_params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        collect_generic_params(db, self.into()).explicit_params(db)
    }

    pub fn method_defs(self, db: &'db dyn HirAnalysisDb) -> IndexMap<IdentId<'db>, Func<'db>> {
        let mut methods = IndexMap::default();
        for method in self.methods(db) {
            if let Some(name) = method.name(db).to_opt() {
                methods.insert(name, method);
            }
        }
        methods
    }

    pub fn ingot(self, db: &'db dyn HirDb) -> common::ingot::Ingot<'db> {
        self.top_mod(db).ingot(db)
    }

    pub fn ingot_view(self, db: &'db dyn HirDb) -> crate::hir_def::IngotView<'db> {
        self.top_mod(db).ingot_view(db)
    }

    /// Iterate associated types as contextual views.
    pub fn assoc_types(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = TraitAssocTypeView<'db>> + 'db {
        let len = self.types(db).len();
        (0..len).map(move |idx| TraitAssocTypeView { owner: self, idx })
    }

    /// Iterate associated consts as contextual views.
    pub fn assoc_consts(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = TraitAssocConstView<'db>> + 'db {
        let len = self.consts(db).len();
        (0..len).map(move |idx| TraitAssocConstView { owner: self, idx })
    }

    /// Get an associated const view by name, if it exists.
    pub fn const_(
        self,
        db: &'db dyn HirDb,
        name: IdentId<'db>,
    ) -> Option<TraitAssocConstView<'db>> {
        self.assoc_consts(db).find(|c| c.name(db) == Some(name))
    }

    /// Get the index of an associated const by name, if it exists.
    pub fn const_index(self, db: &'db dyn HirDb, name: IdentId<'db>) -> Option<usize> {
        self.assoc_consts(db)
            .enumerate()
            .find_map(|(idx, c)| (c.name(db) == Some(name)).then_some(idx))
    }

    /// Get an associated const view by its index.
    pub fn const_by_index(self, idx: usize) -> TraitAssocConstView<'db> {
        TraitAssocConstView { owner: self, idx }
    }

    /// Iterate declared super-trait references as contextual views.
    pub fn super_trait_refs(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = SuperTraitRefView<'db>> + 'db {
        let len = self.super_traits_refs(db).len();
        (0..len).map(move |idx| SuperTraitRefView { owner: self, idx })
    }

    /// Semantic super-trait bounds using the trait's own `Self` as subject.
    pub fn super_trait_bounds(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = TraitInstId<'db>> + 'db {
        self.super_trait_bounds_with_observations(db).0.into_iter()
    }

    pub(crate) fn super_trait_bounds_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        IndexSet<TraitInstId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let self_param = self.self_param(db);
        let scope = self.scope();
        let (constraints, mut obs) =
            crate::analysis::ty::trait_resolution::constraint::collect_constraints_with_observations(
                db,
                self.into(),
            );
        let assumptions = constraints.instantiate_identity();

        let mut super_traits = IndexSet::new();
        for view in self.super_trait_refs(db) {
            let super_ref = view.trait_ref(db);
            let (inst, lower_obs) =
                crate::analysis::ty::trait_lower::lower_trait_ref_with_observations(
                    db,
                    self_param,
                    super_ref,
                    scope,
                    assumptions,
                    None,
                );
            obs = obs.union(db, lower_obs);
            if let Ok(inst) = inst {
                super_traits.insert(inst);
            }
        }

        for pred in WhereClauseOwner::Trait(self).clause(db).predicates(db) {
            if !pred.is_self_subject(db) {
                continue;
            }
            for bound in pred.bounds(db) {
                let (inst, bound_obs) = bound.as_trait_inst_with_observations(db);
                obs = obs.union(db, bound_obs);
                if let Some(inst) = inst {
                    super_traits.insert(inst);
                }
            }
        }

        (super_traits, obs)
    }

    pub(crate) fn super_traits(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> IndexSet<Binder<'db, TraitInstId<'db>>> {
        self.super_traits_with_observations(db).0
    }

    pub(crate) fn super_traits_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        IndexSet<Binder<'db, TraitInstId<'db>>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (bounds, obs) = self.super_trait_bounds_with_observations(db);
        (
            bounds
                .into_iter()
                .map(|bound| Binder::bind(self.into(), bound))
                .collect(),
            obs,
        )
    }

    /// Returns all `impl Trait for Type` blocks that implement this trait
    /// within the same ingot.
    pub fn all_impl_traits(self, db: &'db dyn HirAnalysisDb) -> Vec<ImplTrait<'db>> {
        self.ingot(db)
            .all_impl_traits(db)
            .iter()
            .copied()
            .filter(|impl_trait| impl_trait.trait_def(db) == Some(self))
            .collect()
    }

    /// Returns all implementations of a specific method from this trait.
    ///
    /// Given a method name, finds all `impl Trait for Type` blocks that implement
    /// this trait and returns the corresponding method implementations.
    pub fn method_implementations(
        self,
        db: &'db dyn HirAnalysisDb,
        method_name: IdentId<'db>,
    ) -> Vec<Func<'db>> {
        self.all_impl_traits(db)
            .into_iter()
            .filter_map(|impl_trait| {
                impl_trait
                    .methods(db)
                    .find(|m| m.name(db).to_opt() == Some(method_name))
            })
            .collect()
    }

    /// Returns the method definition in this trait with the given name.
    pub fn method(self, db: &'db dyn HirDb, name: IdentId<'db>) -> Option<Func<'db>> {
        self.methods(db).find(|m| m.name(db).to_opt() == Some(name))
    }
}

// ADT recursion (semantic) --------------------------------------------------

impl<'db> AdtDef<'db> {
    /// Detects a recursive ADT cycle that no pointer breaks, including one a
    /// generic ADT keeps its argument behind, as `Box<T>` does: a value of
    /// the ADT would contain itself. Returns the cycle members if the ADT is
    /// part of a cycle; otherwise returns None.
    pub fn recursive_cycle(self, db: &'db dyn HirAnalysisDb) -> Option<Vec<AdtCycleMember<'db>>> {
        self.cycle(db, false)
    }

    /// As `recursive_cycle`, but through every argument of a generic ADT,
    /// wherever its value keeps it: an ABI type or a storage layout holds its
    /// arguments', as `DynArray<T>`'s ABI type holds `T`'s.
    pub fn recursive_cycle_through_arguments(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Option<Vec<AdtCycleMember<'db>>> {
        self.cycle(db, true)
    }

    fn cycle(
        self,
        db: &'db dyn HirAnalysisDb,
        every_argument: bool,
    ) -> Option<Vec<AdtCycleMember<'db>>> {
        fn impl_check<'db>(
            db: &'db dyn HirAnalysisDb,
            root: AdtDef<'db>,
            adt: AdtDef<'db>,
            chain: &[AdtCycleMember<'db>],
            every_argument: bool,
        ) -> Option<Vec<AdtCycleMember<'db>>> {
            if adt == root && !chain.is_empty() {
                return Some(chain.to_vec());
            } else if chain.iter().any(|member| member.adt == adt) || adt.fields(db).is_empty() {
                return None;
            }

            let mut chain = chain.to_vec();
            for (field_idx, field) in adt.fields(db).iter().enumerate() {
                for (ty_idx, ty) in field.iter_types(db).enumerate() {
                    let mut adts = FxHashSet::default();
                    visit_in_place(db, ty.instantiate_identity(), every_argument, &mut |ty| {
                        if let Some(adt) = ty.adt_def(db) {
                            adts.insert(adt.adt_ref(db));
                        }
                    });
                    for field_adt_ref in adts {
                        chain.push(AdtCycleMember {
                            adt,
                            field_idx,
                            ty_idx,
                        });

                        if let Some(cycle) = impl_check(
                            db,
                            root,
                            lower_adt(db, field_adt_ref),
                            &chain,
                            every_argument,
                        ) {
                            return Some(cycle);
                        }
                        chain.pop();
                    }
                }
            }
            None
        }

        impl_check(db, self, self, &[], every_argument)
    }
}

/// Finds the growing recursive cycles of `ingot`'s ADTs: cycles of fields
/// that pass a generic argument back to its own position inside a larger
/// one, as `Grow<T>` does through a field of type `*Grow<[T; 1]>`.
/// Indirection keeps such a type finitely sized, but each instantiation
/// reaches infinitely many distinct types.
///
/// One search covers the ingot, so a long chain of definitions is explored
/// once rather than once per member, and each cycle is reported once, at its
/// first ADT in item order. Only growth by type constructors written in field
/// types is found: an argument computed by a trait projection or a const
/// expression is left to the borrow checker's referent limit. Reachability follows only builtin arguments and
/// exposed ADT arguments, with array elements requiring known positive lengths.
/// Other heads and symbolic lengths rely on the referent limit. Containment
/// inside an ADT argument still counts every constructor, including `[T; 0]`.
/// Shared binary type subterms and parameter states give linear-size reach
/// clauses and growth flows, solved separately before reconstructing a witness.
#[salsa::tracked(cycle_initial = ingot_growing_cycles_cycle_initial)]
pub fn ingot_growing_cycles<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> GrowingCycles<'db> {
    struct Edge<'db> {
        from: usize,
        to: usize,
        grows: bool,
        member: Option<AdtCycleMember<'db>>,
    }

    let adts: Vec<_> = view
        .all_modules_at(db)
        .iter()
        .flat_map(|top_mod| top_mod.scope_graph(db).items_dfs())
        .filter_map(AdtRef::try_from_item)
        .map(|adt| lower_adt(db, adt))
        .collect();
    let mut fields = IndexMap::default();
    let mut params: IndexSet<TyId<'db>> = IndexSet::default();
    // Postorder over the binary type DAG; cache the head and application
    // position without repeatedly flattening shared application prefixes.
    let mut terms: IndexMap<TyId<'db>, (TyId<'db>, usize)> = IndexMap::default();
    let mut pending = adts.clone();
    while let Some(adt) = pending.pop() {
        if fields.contains_key(&adt) {
            continue;
        }
        params.extend(adt.params(db));
        let adt_fields: Vec<_> = adt
            .fields(db)
            .iter()
            .enumerate()
            .flat_map(|(field_idx, field)| {
                field.iter_types(db).enumerate().map(move |(ty_idx, ty)| {
                    let member = AdtCycleMember {
                        adt,
                        field_idx,
                        ty_idx,
                    };
                    (member, ty.instantiate_identity())
                })
            })
            .collect();
        let mut stack: Vec<_> = adt_fields
            .iter()
            .map(|(_, ty)| (*ty, false))
            .chain(adt.params(db).iter().map(|ty| (*ty, false)))
            .collect();
        while let Some((ty, ready)) = stack.pop() {
            if terms.contains_key(&ty) {
                continue;
            }
            if let TyData::TyApp(lhs, rhs) = ty.data(db) {
                if ready {
                    let (head, arity) = terms[lhs];
                    terms.insert(ty, (head, arity + 1));
                } else {
                    stack.extend([(ty, true), (*rhs, false), (*lhs, false)]);
                }
            } else {
                if let TyData::TyBase(TyBase::Adt(applied)) = ty.data(db) {
                    pending.push(*applied);
                }
                terms.insert(ty, (ty, 0));
            }
        }
        fields.insert(adt, adt_fields);
    }

    let mut computed = vec![false; terms.len()];
    for (idx, (&ty, _)) in terms.iter().enumerate() {
        computed[idx] = match ty.data(db) {
            TyData::AssocTy(_) | TyData::QualifiedTy(_) => true,
            TyData::ConstTy(value) => {
                !matches!(value.data(db), ConstTyData::TyParam(..)) && ty.has_param(db)
            }
            TyData::TyApp(lhs, rhs) => {
                computed[terms.get_index_of(lhs).unwrap()]
                    || computed[terms.get_index_of(rhs).unwrap()]
            }
            _ => false,
        };
    }

    // Reach and exposure share facts, but never edges with the flow graph.
    // A reachable application reaches each argument iff that ADT parameter
    // is exposed. Binary prefixes keep every clause to at most two premises.
    let term_node = |ty: TyId<'db>| params.len() + terms.get_index_of(&ty).unwrap();
    let nodes = params.len() + terms.len();
    let mut conclusions = Vec::new();
    let mut unmet = Vec::new();
    let mut waiting = vec![Vec::new(); nodes];
    let mut clause = |from: usize, to: usize, gate: Option<usize>| {
        waiting[from].push(conclusions.len());
        if let Some(gate) = gate {
            waiting[gate].push(conclusions.len());
        }
        conclusions.push((from, to));
        unmet.push(1 + usize::from(gate.is_some()));
    };
    let mut edges = Vec::new();
    for (state, &param) in params.iter().enumerate() {
        let term = term_node(param);
        clause(term, state, None);
        edges.push(Edge {
            from: state,
            to: term,
            grows: false,
            member: None,
        });
    }
    for (&ty, &(head, arity)) in &terms {
        let TyData::TyApp(lhs, rhs) = ty.data(db) else {
            continue;
        };
        let parent = term_node(ty);
        for child in [*lhs, *rhs] {
            edges.push(Edge {
                from: term_node(child),
                to: parent,
                grows: true,
                member: None,
            });
        }
        let gate = match head.data(db) {
            TyData::TyBase(TyBase::Adt(applied)) => {
                Some(params.get_index_of(&applied.params(db)[arity - 1]).unwrap())
            }
            // A family head exposes all its arguments, as a builtin one does.
            TyData::TyBase(TyBase::Prim(_) | TyBase::TraitFamily(_)) => None,
            _ => continue,
        };
        let array = head.is_array(db) && arity == 2;
        if matches!(lhs.data(db), TyData::TyApp(..))
            && (!array
                || matches!(ArrayLength::from_ty(db, *rhs), Some(ArrayLength::Known(n)) if n > 0))
        {
            clause(parent, term_node(*lhs), None);
        }
        clause(parent, term_node(*rhs), gate);
    }
    let mut facts: Vec<_> = fields
        .values()
        .flatten()
        .map(|(member, ty)| (term_node(*ty), *member))
        .collect();
    let mut reached = vec![None; nodes];
    while let Some((fact, member)) = facts.pop() {
        if reached[fact].is_some() {
            continue;
        }
        reached[fact] = Some(member);
        for &clause in &waiting[fact] {
            unmet[clause] -= 1;
            if unmet[clause] == 0 {
                let (from, to) = conclusions[clause];
                facts.push((to, reached[from].unwrap()));
            }
        }
    }
    for (&ty, &(head, arity)) in &terms {
        if let TyData::TyApp(_, arg) = ty.data(db)
            && let TyData::TyBase(TyBase::Adt(applied)) = head.data(db)
            && let Some(member) = reached[term_node(ty)]
            && !computed[terms.get_index_of(arg).unwrap()]
        {
            edges.push(Edge {
                from: term_node(*arg),
                to: params.get_index_of(&applied.params(db)[arity - 1]).unwrap(),
                grows: false,
                member: Some(member),
            });
        }
    }

    let mut outgoing = vec![Vec::new(); nodes];
    let mut incoming = vec![Vec::new(); nodes];
    for (idx, edge) in edges.iter().enumerate() {
        outgoing[edge.from].push(idx);
        incoming[edge.to].push(idx);
    }
    // Kosaraju: finish order on the flows, then components on the reverse.
    let mut finished = Vec::with_capacity(nodes);
    let mut visited = vec![false; nodes];
    for root in 0..nodes {
        if visited[root] {
            continue;
        }
        visited[root] = true;
        let mut stack = vec![(root, 0)];
        while let Some(&(state, next)) = stack.last() {
            if let Some(&edge) = outgoing[state].get(next) {
                stack.last_mut().expect("the stack is not empty").1 += 1;
                let to = edges[edge].to;
                if !visited[to] {
                    visited[to] = true;
                    stack.push((to, 0));
                }
            } else {
                finished.push(state);
                stack.pop();
            }
        }
    }
    let mut component = vec![usize::MAX; nodes];
    let mut components = 0;
    for &root in finished.iter().rev() {
        if component[root] != usize::MAX {
            continue;
        }
        component[root] = components;
        let mut stack = vec![root];
        while let Some(state) = stack.pop() {
            for &edge in &incoming[state] {
                let from = edges[edge].from;
                if component[from] == usize::MAX {
                    component[from] = components;
                    stack.push(from);
                }
            }
        }
        components += 1;
    }
    // Arguments only ever wrap parameters here, so a component grows exactly
    // when one of its inner flows does.
    let mut growing = vec![None; components];
    for (idx, edge) in edges.iter().enumerate() {
        if edge.grows && component[edge.from] == component[edge.to] {
            growing[component[edge.from]].get_or_insert(idx);
        }
    }

    // The shortest walk of edges between two states of one component.
    let walk = |from: usize, to: usize| {
        let mut entered = FxHashMap::from_iter([(from, None)]);
        let mut pending = VecDeque::from([from]);
        while let Some(state) = pending.pop_front()
            && state != to
        {
            for &edge in &outgoing[state] {
                let next = edges[edge].to;
                if component[next] == component[from] && !entered.contains_key(&next) {
                    entered.insert(next, Some(edge));
                    pending.push_back(next);
                }
            }
        }
        let mut path: Vec<_> =
            iter::successors(entered[&to], |edge| entered[&edges[*edge].from]).collect();
        path.reverse();
        path
    };
    // Report each growing component once, at its first ADT, through a closed
    // walk from one of its parameters across a growing flow.
    let mut reported = vec![false; components];
    let mut cycles = IndexMap::default();
    let growing_adts = adts
        .iter()
        .copied()
        .filter(|adt| {
            adt.params(db)
                .iter()
                .filter_map(|param| params.get_index_of(param))
                .any(|state| growing[component[state]].is_some())
        })
        .collect();
    for adt in adts {
        let Some((state, edge)) = adt
            .params(db)
            .iter()
            .filter_map(|param| params.get_index_of(param))
            .find_map(|state| {
                growing[component[state]]
                    .filter(|_| !reported[component[state]])
                    .map(|edge| (state, edge))
            })
        else {
            continue;
        };
        reported[component[state]] = true;
        let mut seen = FxHashSet::default();
        let cycle = walk(state, edges[edge].from)
            .into_iter()
            .chain([edge])
            .chain(walk(edges[edge].to, state))
            .filter_map(|edge| edges[edge].member)
            .filter(|member| seen.insert(*member))
            .collect();
        cycles.insert(adt, cycle);
    }
    GrowingCycles {
        cycles,
        adts: growing_adts,
    }
}

// Type checking a field type's const body asks which ADTs grow; until the
// fields are known, none does.
fn ingot_growing_cycles_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: crate::hir_def::IngotView<'db>,
) -> GrowingCycles<'db> {
    GrowingCycles {
        cycles: IndexMap::default(),
        adts: IndexSet::default(),
    }
}

/// An ingot's growing recursive cycles; see `ingot_growing_cycles`.
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub struct GrowingCycles<'db> {
    /// A cycle of each growing component, at its first ADT.
    pub cycles: IndexMap<AdtDef<'db>, Vec<AdtCycleMember<'db>>>,
    /// The ADTs with a parameter in a growing component.
    pub adts: IndexSet<AdtDef<'db>>,
}

/// Whether `adt` is part of a growing recursive cycle, so its applications
/// reach infinitely many distinct types through their fields.
#[salsa::tracked(returns(copy))]
pub(crate) fn adt_grows<'db>(db: &'db dyn HirAnalysisDb, adt: AdtDef<'db>) -> bool {
    ingot_growing_cycles(db, adt.ingot_view(db))
        .adts
        .contains(&adt)
}

/// Calls `f` on `ty` and on each type a value of `ty` holds in place: not
/// behind a pointer, nor, unless `every_argument`, as an argument its ADT
/// keeps behind one. A head other than an ADT, such as the parameter `W`
/// of `W<u8>`, may be given an ADT that holds its arguments, so it is
/// visited too.
fn visit_in_place<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    every_argument: bool,
    f: &mut impl FnMut(TyId<'db>),
) {
    f(ty);
    let (head, args) = ty.decompose_ty_app(db);
    match head.data(db) {
        TyData::TyBase(TyBase::Prim(PrimTy::Ptr(_))) => {}
        TyData::TyBase(TyBase::Adt(adt)) if !every_argument => {
            for (arg, &held) in args.iter().zip(adt_params_held_in_place(db, *adt)) {
                if held {
                    visit_in_place(db, *arg, every_argument, f);
                }
            }
        }
        _ => {
            if head != ty {
                f(head);
            }
            for arg in args {
                visit_in_place(db, *arg, every_argument, f);
            }
        }
    }
}

/// Which of `adt`'s type parameters its values hold in place. A type may
/// hold itself through a parameter kept behind a pointer, as `Box<T>`'s is,
/// and stay finite. An associated type held in place, such as `T::Out`, may
/// name any type, so it holds each parameter it mentions.
#[salsa::tracked(cycle_initial = adt_params_held_in_place_cycle_initial)]
pub(crate) fn adt_params_held_in_place<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
) -> Vec<bool> {
    struct Mentioned<'a, 'db> {
        db: &'db dyn HirAnalysisDb,
        params: &'a [TyId<'db>],
        held: Vec<bool>,
    }
    impl<'db> TyVisitor<'db> for Mentioned<'_, 'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if let Some(index) = self.params.iter().position(|param| *param == ty) {
                self.held[index] = true;
            }
            walk_ty(self, ty)
        }
    }

    let params = adt.params(db);
    let mut mentioned = Mentioned {
        db,
        params,
        held: vec![false; params.len()],
    };
    for field in adt.fields(db) {
        for ty in field.iter_types(db) {
            visit_in_place(db, ty.instantiate_identity(), false, &mut |ty| {
                if matches!(ty.data(db), TyData::AssocTy(_) | TyData::QualifiedTy(_)) {
                    ty.visit_with(&mut mentioned);
                } else if let Some(index) = params.iter().position(|param| *param == ty) {
                    mentioned.held[index] = true;
                }
            });
        }
    }
    mentioned.held
}

fn adt_params_held_in_place_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    adt: AdtDef<'db>,
) -> Vec<bool> {
    vec![false; adt.params(db).len()]
}

#[derive(Clone, Copy, Debug)]
pub struct SuperTraitRefView<'db> {
    pub owner: Trait<'db>,
    pub idx: usize,
}

impl<'db> SuperTraitRefView<'db> {
    pub fn span(self) -> crate::span::params::LazyTraitRefSpan<'db> {
        self.owner.span().super_traits().super_trait(self.idx)
    }

    pub(crate) fn trait_ref(self, db: &'db dyn HirDb) -> TraitRefId<'db> {
        self.owner.super_traits_refs(db)[self.idx]
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum InherentImplAdmissibility<'db> {
    Admissible {
        ty: TyId<'db>,
    },
    NotAllowed {
        ty: TyId<'db>,
        is_nominal: bool,
    },
    InvalidTy {
        ty: TyId<'db>,
    },
    IllFormed {
        ty: TyId<'db>,
        wf: WellFormedness<'db>,
    },
}

impl<'db> Impl<'db> {
    /// Semantic implementor type of this inherent impl, normalized (see
    /// [`normalize_impl_self_ty`]).
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.ty_with_observations(db).0
    }

    pub(crate) fn ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut obs = crate::analysis::ty::trait_resolution::constraint::decl_bounds_observations(
            db,
            self.into(),
        );
        let assumptions = constraints_for(db, self.into());
        let Some(hir_ty) = self.type_ref(db).to_opt() else {
            return (TyId::invalid(db, InvalidCause::ParseError), obs);
        };
        let (ty, ty_obs) = crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
            db,
            hir_ty,
            self.scope(),
            assumptions,
        );
        obs = obs.union(db, ty_obs);
        let (ty, norm_obs) =
            normalize_impl_self_ty_with_observations(db, ty, self.scope(), assumptions);
        obs = obs.union(db, norm_obs);
        (ty, obs)
    }

    /// The errors in the implementor type where it is written (see
    /// [`check_written_ty`]): the impl is for its normalized type, which no
    /// longer shows a projection written in it.
    pub(crate) fn check_ty(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let Some(hir_ty) = self.type_ref(db).to_opt() else {
            return Vec::new();
        };
        check_written_ty(
            db,
            self.scope(),
            hir_ty,
            self.span().target_ty(),
            constraints_for(db, self.into()),
            ConstBodyLowering::Eager,
        )
    }

    /// Whether the implementor type has a part whose bounds don't hold, as
    /// the impl's written types report (see [`written_type_bounds`]).
    pub(crate) fn ty_is_ill_formed(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.type_ref(db)
            .to_opt()
            .is_some_and(|hir_ty| written_type_bounds(db, self.into()).is_ill_formed(hir_ty))
    }

    /// Iterate associated const definitions in this inherent impl block as views.
    pub fn assoc_consts(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = InherentAssocConstView<'db>> + 'db {
        let len = self.hir_consts(db).len();
        (0..len).map(move |idx| InherentAssocConstView { owner: self, idx })
    }

    /// Get an associated const view by name, if it exists in this impl block.
    pub fn const_(
        self,
        db: &'db dyn HirDb,
        name: IdentId<'db>,
    ) -> Option<InherentAssocConstView<'db>> {
        self.assoc_consts(db).find(|c| c.name(db) == Some(name))
    }

    /// Get the index of an associated const by name, if it exists. Mirrors
    /// `Trait::const_index` so `ScopeId::ImplConst` indices are computed in one
    /// place instead of open-coded `hir_consts().position()` scans.
    pub fn const_index(self, db: &'db dyn HirDb, name: IdentId<'db>) -> Option<usize> {
        self.assoc_consts(db)
            .enumerate()
            .find_map(|(idx, c)| (c.name(db) == Some(name)).then_some(idx))
    }

    /// Get an associated const view by its index. Mirrors `Trait::const_by_index`
    /// so `ScopeId::ImplConst` resolution routes through one helper instead of an
    /// open-coded `hir_consts()[idx]` slice access.
    pub fn const_by_index(self, idx: usize) -> InherentAssocConstView<'db> {
        InherentAssocConstView { owner: self, idx }
    }

    pub(crate) fn inherent_impl_admissibility(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> InherentImplAdmissibility<'db> {
        let ty = self.ty(db);
        if ty.has_invalid(db) {
            return InherentImplAdmissibility::InvalidTy { ty };
        }
        let ingot = self.top_mod(db).ingot(db);
        if !ty.is_inherent_impl_allowed(db, ingot) {
            let base = ty.base_ty(db);
            return InherentImplAdmissibility::NotAllowed {
                ty,
                is_nominal: !base.is_param(db),
            };
        }
        match check_ty_wf(
            db,
            TraitSolveCx::new(db, self.scope()).with_assumptions(param_env(db, self.into())),
            ty,
        ) {
            WellFormedness::WellFormed => InherentImplAdmissibility::Admissible { ty },
            wf => InherentImplAdmissibility::IllFormed { ty, wf },
        }
    }

    pub(crate) fn admissible_inherent_impl_ty(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Option<TyId<'db>> {
        match self.inherent_impl_admissibility(db) {
            InherentImplAdmissibility::Admissible { ty } => Some(ty),
            InherentImplAdmissibility::NotAllowed { .. }
            | InherentImplAdmissibility::InvalidTy { .. }
            | InherentImplAdmissibility::IllFormed { .. } => None,
        }
    }

    pub(crate) fn admissible_inherent_impl_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (ty, mut obs) = self.ty_with_observations(db);
        if ty.has_invalid(db) || !ty.is_inherent_impl_allowed(db, self.top_mod(db).ingot(db)) {
            return (None, obs);
        }
        let (wf, wf_obs) = crate::analysis::ty::trait_resolution::check_ty_wf_with_observations(
            db,
            TraitSolveCx::new(db, self.scope()).with_assumptions(param_env(db, self.into())),
            ty,
        );
        obs = obs.union(db, wf_obs);
        (wf.is_wf().then_some(ty), obs)
    }

    /// Returns the pretty-printed target type name from this impl block.
    /// This is useful for documentation generation.
    /// Returns None if the type reference is missing or malformed.
    pub fn target_type_name(self, db: &dyn HirDb) -> Option<String> {
        self.type_ref(db).to_opt().map(|ty| ty.pretty_print(db))
    }
}

/// Qualified path for a scope, resolving inherent-impl consts to their target
/// type's actual path. For `ScopeId::ImplConst` this yields e.g. `a::Foo::X`
/// even when the impl is written in module `b` via `use a::Foo` — something
/// `ScopeId::pretty_path` (which only has `HirDb`) cannot do, because the
/// target type needs name resolution. Tooling (goto, LSIF monikers, SCIP) must
/// use this instead of `scope.pretty_path` for inherent-const scopes.
pub fn scope_qualified_path<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Option<String> {
    if let ScopeId::ImplConst(impl_, _) = scope {
        let self_ty = impl_.ty(db);
        let name = scope.name(db)?;
        let (_, args) = self_ty.decompose_ty_app(db);
        // Build the target type's path. Named types keep their module-qualified
        // path; specialized impls (`impl Foo<1>`) include their type arguments
        // so distinct definitions don't collapse to the same path; primitives
        // (`impl u256`) have no scope, so fall back to the type print.
        let type_path = match self_ty.as_scope(db).and_then(|s| s.pretty_path(db)) {
            Some(base) if args.is_empty() => base,
            Some(base) => {
                let arg_list = args
                    .iter()
                    .map(|arg| arg.pretty_print(db).to_string())
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{base}<{arg_list}>")
            }
            None => self_ty.pretty_print(db).to_string(),
        };
        return Some(format!("{type_path}::{}", name.data(db)));
    }
    scope.pretty_path(db)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ImplTraitLowerError<'db> {
    ParseError,
    TraitRef(TraitRefLowerError<'db>),
    Conflict {
        primary: ImplTrait<'db>,
        conflict: ImplTrait<'db>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TraitImplAdmissibility {
    Admissible,
    ExternalTraitForExternalType,
    UnsafeLocalBoundBlanketImpl,
}

/// Whether `ty` is an associated type, possibly applied.
fn is_assoc_ty_projection<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    matches!(
        ty.base_ty(db).data(db),
        TyData::AssocTy(_) | TyData::QualifiedTy(_)
    )
}

/// An impl is for its normalized self type: with `type Out = u256`,
/// `impl Tr for <S as Get>::Out` is `impl Tr for u256` and
/// `impl Foo<<S as Get>::Out>` is `impl Foo<u256>`, to its ingot check,
/// overlap checks, impl selection, method lookup and `Self` alike.
fn normalize_impl_self_ty_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if ty.has_projection(db) {
        crate::analysis::ty::normalize::normalize_ty_with_observations(db, ty, scope, assumptions)
    } else {
        (
            ty,
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        )
    }
}

impl<'db> ImplTrait<'db> {
    /// Semantic self type of this impl-trait block.
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.ty_with_observations(db).0
    }

    pub(crate) fn ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut obs = crate::analysis::ty::trait_resolution::constraint::decl_bounds_observations(
            db,
            self.into(),
        );
        let assumptions = constraints_for(db, self.into());
        let Some(hir_ty) = self.type_ref(db).to_opt() else {
            return (TyId::invalid(db, InvalidCause::ParseError), obs);
        };
        let (ty, ty_obs) = crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
            db,
            hir_ty,
            self.scope(),
            assumptions,
        );
        obs = obs.union(db, ty_obs);
        let (ty, norm_obs) =
            normalize_impl_self_ty_with_observations(db, ty, self.scope(), assumptions);
        obs = obs.union(db, norm_obs);
        (ty, obs)
    }

    /// The errors in the implementor type where it is written (see
    /// [`check_written_ty`]): the impl is for its normalized type, which no
    /// longer shows a projection written in it.
    pub(crate) fn check_ty(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let Some(hir_ty) = self.type_ref(db).to_opt() else {
            return Vec::new();
        };
        check_written_ty(
            db,
            self.scope(),
            hir_ty,
            self.span().ty(),
            constraints_for(db, self.into()),
            ConstBodyLowering::Eager,
        )
    }

    /// Lowers this impl-trait to a semantic implementor view, performing
    /// conflict detection and kind checks.
    pub(crate) fn lowered_implementor(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Result<ImplementorId<'db>, ImplTraitLowerError<'db>> {
        // Early return if the implementor type is syntactically missing or invalid.
        if matches!(
            self.ty(db).data(db),
            TyData::Invalid(InvalidCause::ParseError)
        ) {
            return Err(ImplTraitLowerError::ParseError);
        }
        // Note: we do NOT check ty.has_invalid(db) here universally, because
        // we want to proceed with lowering (and potentially report unrelated
        // errors) unless it's a hard parse error. Diagnostics code will check
        // validity separately.

        // Lower trait inst
        let trait_inst = match self.trait_inst_result(db) {
            Ok(inst) => inst,
            Err(err) => return Err(ImplTraitLowerError::TraitRef(err)),
        };

        // Build implementor view
        let params = self.impl_params(db);
        let types = self.assoc_type_bindings_for_trait_inst(db, trait_inst);
        let implementor =
            ImplementorId::new(db, trait_inst, params, types, ImplementorOrigin::Hir(self));

        // Conflict check
        let trait_ = implementor.trait_(db);
        for &cand_view in impls_for_trait_def(db, self.top_mod(db).ingot_view(db), trait_.def(db)) {
            let cand_impl_trait = cand_view.hir_impl_trait(db);
            if cand_impl_trait == self {
                continue;
            }
            if does_impl_trait_conflict(db, cand_view, implementor)
                && !Self::impl_trait_conflict_is_sealed_marker_disjoint(db, cand_impl_trait, self)
            {
                return Err(ImplTraitLowerError::Conflict {
                    primary: cand_impl_trait,
                    conflict: self,
                });
            }
        }

        Ok(implementor)
    }

    /// Internal helper that lowers the trait reference of this `impl trait`
    /// block to a semantic trait instance, preserving detailed error
    /// information.
    ///
    /// This is the canonical entry point for trait‑ref lowering from
    /// `impl trait` items. All callers that care about diagnostics should
    /// prefer this over re‑invoking `lower_trait_ref` directly.
    pub(crate) fn trait_inst_result(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Result<TraitInstId<'db>, TraitRefLowerError<'db>> {
        self.trait_inst_result_with_observations(db).0
    }

    pub(crate) fn trait_inst_result_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        self.trait_inst_result_in_mode(db, false)
    }

    /// Candidate signatures retain anonymous const bodies without checking
    /// them. This keeps trait-environment lookup below body type checking;
    /// normal item diagnostics still use [`Self::trait_inst_result`].
    pub(crate) fn candidate_trait_inst_result(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Result<TraitInstId<'db>, TraitRefLowerError<'db>> {
        self.trait_inst_result_in_mode(db, true).0
    }

    pub(crate) fn candidate_trait_inst_result_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        self.trait_inst_result_in_mode(db, true)
    }

    fn trait_inst_result_in_mode(
        self,
        db: &'db dyn HirAnalysisDb,
        defer_const_bodies: bool,
    ) -> (
        Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        let assumptions = if defer_const_bodies {
            obs = obs.union(
                db,
                crate::analysis::ty::trait_resolution::constraint::candidate_bounds_observations(
                    db,
                    self.into(),
                ),
            );
            collect_candidate_constraints(db, self.into()).instantiate_identity()
        } else {
            constraints_for(db, self.into())
        };
        let ty = if defer_const_bodies {
            let Some(hir_ty) = self.type_ref(db).to_opt() else {
                return (Err(TraitRefLowerError::Ignored), obs);
            };
            let (ty, ty_obs) = crate::analysis::ty::ty_lower::lower_hir_ty_deferred_with_evidence(
                db,
                hir_ty,
                self.scope(),
                assumptions,
            );
            obs = obs.union(db, ty_obs);
            let (ty, norm_obs) =
                normalize_impl_self_ty_with_observations(db, ty, self.scope(), assumptions);
            obs = obs.union(db, norm_obs);
            ty
        } else {
            let (ty, ty_obs) = self.ty_with_observations(db);
            obs = obs.union(db, ty_obs);
            ty
        };

        // Preserve the existing "parse error / invalid type -> early return
        // with no diags from this helper" behavior.
        if matches!(ty.data(db), TyData::Invalid(InvalidCause::ParseError)) {
            return (Err(TraitRefLowerError::Ignored), obs);
        }
        if ty.has_invalid(db) && !(defer_const_bodies && ty.has_pending(db)) {
            return (Err(TraitRefLowerError::Ignored), obs);
        }

        // No trait-ref in source: nothing to report here.
        let Some(trait_ref) = self.trait_ref(db).to_opt() else {
            return (Err(TraitRefLowerError::Ignored), obs);
        };

        let (trait_res, tr_obs) = if defer_const_bodies {
            crate::analysis::ty::trait_lower::lower_trait_ref_deferred_with_observations(
                db,
                ty,
                trait_ref,
                self.scope(),
                assumptions,
                None,
            )
        } else {
            crate::analysis::ty::trait_lower::lower_trait_ref_with_observations(
                db,
                ty,
                trait_ref,
                self.scope(),
                assumptions,
                None,
            )
        };
        obs = obs.union(db, tr_obs);
        let trait_inst = match trait_res {
            Ok(inst) => inst,
            Err(err) => return (Err(err), obs),
        };
        let trait_inst = if trait_inst
            .args(db)
            .get(1..)
            .is_some_and(|args| args.iter().any(|arg| arg.has_projection(db)))
        {
            let mut args = trait_inst.args(db).clone();
            for arg in &mut args[1..] {
                if arg.has_projection(db) {
                    let (normalized, norm_obs) = normalize_ty_preserving_validity_with_observations(
                        db,
                        *arg,
                        self.scope(),
                        assumptions,
                    );
                    *arg = normalized;
                    obs = obs.union(db, norm_obs);
                }
            }
            TraitInstId::new(
                db,
                trait_inst.def(db),
                args,
                trait_inst.assoc_type_bindings(db).clone(),
                trait_inst.mode(db),
            )
        } else {
            trait_inst
        };

        if defer_const_bodies
            && (ty.has_pending(db)
                || crate::analysis::ty::trait_resolution::constraint::candidate_bounds_pending(
                    db,
                    self.into(),
                )
                .is_some())
        {
            return (Ok(trait_inst), obs);
        }
        match self.trait_impl_admissibility(db, ty, trait_inst, assumptions) {
            TraitImplAdmissibility::Admissible => {}
            TraitImplAdmissibility::ExternalTraitForExternalType => {
                return (Err(TraitRefLowerError::Ignored), obs);
            }
            TraitImplAdmissibility::UnsafeLocalBoundBlanketImpl => {
                return (Err(TraitRefLowerError::UnsafeLocalBoundBlanketImpl), obs);
            }
        }

        (Ok(trait_inst), obs)
    }

    fn trait_impl_admissibility(
        self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        trait_inst: TraitInstId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> TraitImplAdmissibility {
        let impl_trait_ingot = self.top_mod(db).ingot(db);
        // `ty` is normalized (`normalize_impl_self_ty`), and a projection
        // that stays one belongs to no ingot.
        if !is_assoc_ty_projection(db, ty) && Some(impl_trait_ingot) == ty.ingot(db)
            || impl_trait_ingot == trait_inst.def(db).ingot(db)
        {
            return TraitImplAdmissibility::Admissible;
        }

        if !matches!(ty.data(db), TyData::TyParam(_)) {
            return TraitImplAdmissibility::ExternalTraitForExternalType;
        }

        if assumptions.list(db).iter().any(|pred| {
            pred.self_ty(db) == ty
                && Self::is_sealed_local_marker_anchor(db, pred.def(db), impl_trait_ingot)
        }) {
            TraitImplAdmissibility::Admissible
        } else {
            TraitImplAdmissibility::UnsafeLocalBoundBlanketImpl
        }
    }

    fn is_sealed_local_marker_anchor(
        db: &'db dyn HirAnalysisDb,
        marker: Trait<'db>,
        impl_trait_ingot: common::ingot::Ingot<'db>,
    ) -> bool {
        if marker.ingot(db) != impl_trait_ingot
            || marker.scope().data(db).vis.is_pub()
            || !marker.original_params(db).is_empty()
            || marker.methods(db).next().is_some()
            || !marker.types(db).is_empty()
            || !marker.consts(db).is_empty()
            || marker.super_trait_bounds(db).next().is_some()
        {
            return false;
        }

        Self::marker_impls(db, marker).all(|impl_| {
            (impl_.top_mod(db).stage(db) == common::ingot::Stage::InterfaceInput
                && impl_.ty(db).has_pending(db))
                || Self::impl_trait_targets_local_nominal_root(db, impl_, impl_trait_ingot)
        })
    }

    /// Impls of `marker` in its own ingot. The raw trait index narrows the
    /// candidates to impls whose trait path resolves to `marker`.
    fn marker_impls(
        db: &'db dyn HirAnalysisDb,
        marker: Trait<'db>,
    ) -> impl Iterator<Item = ImplTrait<'db>> {
        collect_trait_impls(db, marker.ingot_view(db))
            .by_trait
            .get(&marker)
            .into_iter()
            .flatten()
            .copied()
            .filter(move |&impl_| Self::impl_trait_implements_marker(db, impl_, marker))
    }

    fn impl_trait_implements_marker(
        db: &'db dyn HirAnalysisDb,
        impl_trait: ImplTrait<'db>,
        marker: Trait<'db>,
    ) -> bool {
        let Some(trait_ref) = impl_trait.trait_ref(db).to_opt() else {
            return false;
        };
        let assumptions = constraints_for(db, impl_trait.into());
        lower_trait_ref(
            db,
            impl_trait.ty(db),
            trait_ref,
            impl_trait.scope(),
            assumptions,
            None,
        )
        .is_ok_and(|inst| inst.def(db) == marker)
    }

    fn impl_trait_conflict_is_sealed_marker_disjoint(
        db: &'db dyn HirAnalysisDb,
        a: ImplTrait<'db>,
        b: ImplTrait<'db>,
    ) -> bool {
        let Some(a_roots) = Self::sealed_marker_possible_target_roots(db, a) else {
            return false;
        };
        let Some(b_roots) = Self::sealed_marker_possible_target_roots(db, b) else {
            return false;
        };

        a_roots.is_disjoint(&b_roots)
    }

    fn sealed_marker_possible_target_roots(
        db: &'db dyn HirAnalysisDb,
        impl_trait: ImplTrait<'db>,
    ) -> Option<FxHashSet<TyBase<'db>>> {
        let markers = Self::sealed_local_marker_anchors(db, impl_trait);
        let (&first, rest) = markers.split_first()?;
        let mut roots = Self::sealed_marker_target_roots(db, first);

        for &marker in rest {
            let marker_roots = Self::sealed_marker_target_roots(db, marker);
            roots.retain(|root| marker_roots.contains(root));
        }

        Some(roots)
    }

    fn sealed_local_marker_anchors(
        db: &'db dyn HirAnalysisDb,
        impl_trait: ImplTrait<'db>,
    ) -> Vec<Trait<'db>> {
        let impl_trait_ingot = impl_trait.top_mod(db).ingot(db);
        let ty = impl_trait.ty(db);
        constraints_for(db, impl_trait.into())
            .list(db)
            .iter()
            .filter_map(|pred| {
                let marker = pred.def(db);
                (pred.self_ty(db) == ty
                    && Self::is_sealed_local_marker_anchor(db, marker, impl_trait_ingot))
                .then_some(marker)
            })
            .collect()
    }

    fn sealed_marker_target_roots(
        db: &'db dyn HirAnalysisDb,
        marker: Trait<'db>,
    ) -> FxHashSet<TyBase<'db>> {
        Self::marker_impls(db, marker)
            .filter_map(|impl_| Self::impl_trait_local_nominal_root(db, impl_))
            .collect()
    }

    fn impl_trait_targets_local_nominal_root(
        db: &'db dyn HirAnalysisDb,
        impl_trait: ImplTrait<'db>,
        impl_trait_ingot: common::ingot::Ingot<'db>,
    ) -> bool {
        Self::impl_trait_local_nominal_root(db, impl_trait).is_some_and(|root| match root {
            TyBase::Adt(adt) => adt.ingot(db) == impl_trait_ingot,
            TyBase::Contract(contract) => contract.top_mod(db).ingot(db) == impl_trait_ingot,
            TyBase::Prim(_)
            | TyBase::Func(_)
            | TyBase::Closure(_)
            | TyBase::Shape(_)
            | TyBase::TraitFamily(_)
            | TyBase::TypeVal(_) => false,
        })
    }

    fn impl_trait_local_nominal_root(
        db: &'db dyn HirAnalysisDb,
        impl_trait: ImplTrait<'db>,
    ) -> Option<TyBase<'db>> {
        match impl_trait.ty(db).base_ty(db).data(db) {
            TyData::TyBase(root @ (TyBase::Adt(_) | TyBase::Contract(_))) => Some(*root),
            _ => None,
        }
    }

    /// Semantic generic parameter types for this `impl trait` block, in
    /// definition order (including `Self` when present).
    ///
    /// This is a thin wrapper over the generic-param collector used elsewhere
    /// and keeps the param‑set semantics rooted on the item.
    pub(crate) fn impl_params(self, db: &'db dyn HirAnalysisDb) -> Vec<TyId<'db>> {
        collect_generic_params(db, self.into()).params(db).to_vec()
    }

    /// Semantic associated-type bindings for this `impl trait` block, given the
    /// lowered trait instance.
    ///
    /// This mirrors the logic used in `lower_impl_trait`:
    /// - start from the explicitly provided associated types in the impl block;
    /// - then merge in defaults from the trait definition, instantiated with the
    ///   concrete generic arguments of `trait_inst` (including `Self`).
    ///
    /// Kept crate‑internal so that engine code (trait env, implementor IR) can
    /// reuse the same semantics without re‑implementing the merge.
    pub(crate) fn assoc_type_bindings_for_trait_inst(
        self,
        db: &'db dyn HirAnalysisDb,
        trait_inst: TraitInstId<'db>,
    ) -> IndexMap<IdentId<'db>, TyId<'db>> {
        self.assoc_type_bindings_for_trait_inst_with_observations(db, trait_inst)
            .0
    }

    pub(crate) fn assoc_type_bindings_for_trait_inst_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        trait_inst: TraitInstId<'db>,
    ) -> (
        IndexMap<IdentId<'db>, TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        self.assoc_type_bindings_for_trait_inst_in_mode(db, trait_inst, false)
    }

    pub(crate) fn candidate_assoc_type_bindings_for_trait_inst(
        self,
        db: &'db dyn HirAnalysisDb,
        trait_inst: TraitInstId<'db>,
    ) -> IndexMap<IdentId<'db>, TyId<'db>> {
        self.candidate_assoc_type_bindings_for_trait_inst_with_observations(db, trait_inst)
            .0
    }

    pub(crate) fn candidate_assoc_type_bindings_for_trait_inst_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        trait_inst: TraitInstId<'db>,
    ) -> (
        IndexMap<IdentId<'db>, TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        self.assoc_type_bindings_for_trait_inst_in_mode(db, trait_inst, true)
    }

    fn assoc_type_bindings_for_trait_inst_in_mode(
        self,
        db: &'db dyn HirAnalysisDb,
        trait_inst: TraitInstId<'db>,
        defer_const_bodies: bool,
    ) -> (
        IndexMap<IdentId<'db>, TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
        let trait_def = trait_inst.def(db);
        if self.is_pending_derive(db) {
            let pending = TyId::invalid(
                db,
                InvalidCause::PendingDependency(
                    crate::analysis::ty::trait_resolution::PendingReason::Derive,
                    None,
                ),
            );
            return (
                trait_def
                    .assoc_types(db)
                    .filter_map(|assoc| assoc.name(db).map(|name| (name, pending)))
                    .collect(),
                obs,
            );
        }
        let sanitize = |name, ty| match assoc_ty_mismatch_expected_kind(db, trait_def, name, ty) {
            Some(expected) => TyId::invalid(
                db,
                InvalidCause::KindMismatch {
                    expected: Some(expected),
                    given: ty,
                },
            ),
            None => ty,
        };
        // Semantic associated type implementations in this impl-trait block.
        let mut types: IndexMap<_, _> = self
            .assoc_types(db)
            .filter_map(|view| {
                let (ty, view_obs) = if defer_const_bodies {
                    view.candidate_ty_with_observations(db)
                } else {
                    view.ty_with_observations(db)
                };
                obs = obs.union(db, view_obs);
                let (name, ty) = view.name(db).zip(ty)?;
                Some((name, sanitize(name, ty)))
            })
            .collect();

        // Merge trait associated type defaults into the implementor, but evaluated in
        // the trait's own scope and then instantiated with this impl's concrete args
        // (including Self). This ensures defaults like `type Output = Self` resolve
        // to the implementor's concrete self type rather than remaining as `Self`.
        for view in trait_def.assoc_types(db) {
            let (default, default_obs) = if defer_const_bodies {
                view.candidate_default_ty_with_observations(db)
            } else {
                view.default_ty_with_observations(db)
            };
            obs = obs.union(db, default_obs);
            let (Some(name), Some(default)) = (view.name(db), default) else {
                continue;
            };

            types.entry(name).or_insert_with(|| {
                let instantiated = Binder::bind(trait_inst.def(db).into(), default)
                    .instantiate(db, trait_inst.args(db));
                sanitize(name, instantiated)
            });
        }

        (types, obs)
    }

    /// Semantic trait instance implemented by this `impl trait` block, if well-formed.
    ///
    /// This delegates to [`ImplTrait::trait_inst_result`], which preserves
    /// detailed error information for diagnostics while providing a
    /// traversal‑friendly entry point rooted on the HIR item.
    pub fn trait_inst(self, db: &'db dyn HirAnalysisDb) -> Option<TraitInstId<'db>> {
        self.trait_inst_result(db).ok()
    }

    /// Trait definition implemented by this `impl trait` block, if well-formed.
    pub fn trait_def(self, db: &'db dyn HirAnalysisDb) -> Option<Trait<'db>> {
        self.trait_inst(db).map(|inst| inst.def(db))
    }

    /// Returns the ADT (struct or enum) that this `impl Trait` block implements for,
    /// if the implementor type resolves to a concrete ADT.
    pub fn implementing_adt(self, db: &'db dyn HirAnalysisDb) -> Option<AdtRef<'db>> {
        self.ty(db).adt_ref(db)
    }

    /// Iterate associated type definitions in this impl-trait block as views.
    pub fn assoc_types(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = ImplAssocTypeView<'db>> + 'db {
        let len = self.types(db).len();
        (0..len).map(move |idx| ImplAssocTypeView { owner: self, idx })
    }

    /// Iterate associated const definitions in this impl-trait block as views.
    pub fn assoc_consts(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = ImplAssocConstView<'db>> + 'db {
        let len = self.consts(db).len();
        (0..len).map(move |idx| ImplAssocConstView { owner: self, idx })
    }

    /// Get an associated const view by name, if it exists in this impl-trait block.
    pub fn const_(self, db: &'db dyn HirDb, name: IdentId<'db>) -> Option<ImplAssocConstView<'db>> {
        self.assoc_consts(db).find(|c| c.name(db) == Some(name))
    }

    /// Diagnostics for implementor lowering failures.
    /// Returns `(Some(implementor), diags)` when the implementor lowers
    /// (carrying any non-fatal written-type errors such as visibility errors on
    /// an otherwise valid target), or `(None, diags)` on failure.
    pub(crate) fn implementor_with_errors(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (Option<ImplementorId<'db>>, Vec<TyDiagCollection<'db>>) {
        use crate::analysis::name_resolution::{
            ExpectedPathKind, PathResErrorKind, diagnostics::PathResDiag,
        };
        use crate::analysis::ty::diagnostics::TraitLowerDiag;

        // First check the written implementor type. A visibility error leaves
        // the target type usable for lowering and later impl checks; any other
        // written-type error (or an invalid/function target) stops here.
        let mut errors = self.check_ty(db);
        let ty = self.ty(db);
        if has_non_visibility_written_ty_error(&errors) || ty.has_invalid(db) || ty.is_func(db) {
            if errors.is_empty() {
                errors.extend(ty.emit_diag(db, self.span().ty().into()));
            }
            return (None, errors);
        }
        // An implementor type whose bounds don't hold is reported with the
        // impl's written types, and nothing about the impl follows from it.
        if let Some(hir_ty) = self.type_ref(db).to_opt()
            && written_type_bounds(db, self.into()).is_ill_formed(hir_ty)
        {
            return (None, errors);
        }
        // A normalized self type can expose bounds not visible on the written
        // projection (e.g. `T::F<bool>` where `T: Family<F = Box>`).
        if let Some(diag) = check_ty_wf(
            db,
            TraitSolveCx::new(db, self.scope()).with_assumptions(param_env(db, self.into())),
            ty,
        )
        .diag(db, self.span().ty().into(), true)
        {
            errors.push(diag);
            return (None, errors);
        }

        match self.lowered_implementor(db) {
            Ok(implementor) => (Some(implementor), errors),
            Err(err) => {
                let mut diags = errors;
                match err {
                    ImplTraitLowerError::ParseError => {}
                    ImplTraitLowerError::TraitRef(lower_err) => match lower_err {
                        // The header's argument diagnostics report a path
                        // written in an argument that names no type, or an
                        // ill-kinded associated type binding.
                        TraitRefLowerError::PathResError(err) => {
                            if !matches!(
                                err.kind,
                                PathResErrorKind::TraitGenericArgType { .. }
                                    | PathResErrorKind::AssocArgKindMismatch { .. }
                            ) && let Some(path) = self
                                .trait_ref(db)
                                .to_opt()
                                .and_then(|tr| tr.path(db).to_opt())
                            {
                                diags.extend(err.into_diag(
                                    db,
                                    path,
                                    self.span().trait_ref().path(),
                                    ExpectedPathKind::Trait,
                                ));
                            }
                        }
                        TraitRefLowerError::InvalidDomain(res) => {
                            if let Some(trait_ref) = self.trait_ref(db).to_opt() {
                                diags.push(
                                    PathResDiag::ExpectedTrait(
                                        self.span().trait_ref().path().into(),
                                        trait_ref.path(db).unwrap().ident(db).unwrap(),
                                        res.kind_name(),
                                    )
                                    .into(),
                                );
                            }
                        }
                        TraitRefLowerError::SelfKindMismatch { expected, actual } => {
                            diags.push(
                                TraitConstraintDiag::TraitArgKindMismatch {
                                    span: self.span().trait_ref(),
                                    expected,
                                    actual,
                                }
                                .into(),
                            );
                        }
                        TraitRefLowerError::Cycle => {
                            diags.push(TraitLowerDiag::CyclicTraitRef(self).into());
                        }
                        TraitRefLowerError::UnsafeLocalBoundBlanketImpl => {
                            diags.push(TraitLowerDiag::UnsafeLocalBoundBlanketImpl(self).into());
                        }
                        TraitRefLowerError::Ignored => {
                            diags.push(TraitLowerDiag::ExternalTraitForExternalType(self).into());
                        }
                    },
                    ImplTraitLowerError::Conflict { primary, conflict } => {
                        let local_impls = self.top_mod(db).ingot(db).all_impl_traits(db);
                        let primary_idx = local_impls.iter().position(|&item| item == primary);
                        let conflict_idx = local_impls.iter().position(|&item| item == conflict);
                        // An implementor type whose bounds don't hold may
                        // resolve through an impl that doesn't apply, so it
                        // conflicts with nothing.
                        let ill_formed = [primary, conflict].into_iter().any(|impl_| {
                            impl_.type_ref(db).to_opt().is_some_and(|hir_ty| {
                                written_type_bounds(db, impl_.into()).is_ill_formed(hir_ty)
                            })
                        });
                        if !ill_formed
                            && !matches!(
                                (primary_idx, conflict_idx),
                                (Some(primary_idx), Some(conflict_idx)) if primary_idx > conflict_idx
                            )
                        {
                            diags.push(
                                TraitLowerDiag::ConflictTraitImpl {
                                    primary,
                                    conflict_with: conflict,
                                }
                                .into(),
                            );
                        }
                    }
                }
                (None, diags)
            }
        }
    }

    /// Returns the pretty-printed trait name from this impl trait block.
    /// This is useful for documentation generation.
    /// Returns None if the trait reference is missing or malformed.
    pub fn trait_name(self, db: &dyn HirDb) -> Option<String> {
        self.trait_ref(db).to_opt().map(|tr| tr.pretty_print(db))
    }

    /// Returns the pretty-printed target type name from this impl trait block.
    /// This is useful for documentation generation.
    /// Returns None if the type reference is missing or malformed.
    pub fn target_type_name(self, db: &dyn HirDb) -> Option<String> {
        self.type_ref(db).to_opt().map(|ty| ty.pretty_print(db))
    }
}

#[derive(Clone, Copy, Debug)]
pub struct ImplAssocTypeView<'db> {
    owner: ImplTrait<'db>,
    idx: usize,
}

impl<'db> ImplAssocTypeView<'db> {
    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.owner.types(db)[self.idx].name.to_opt()
    }

    pub fn span(self) -> crate::span::item::LazyTraitTypeSpan<'db> {
        self.owner.span().associated_type(self.idx)
    }

    /// The owning impl-trait block.
    pub fn owner(self) -> ImplTrait<'db> {
        self.owner
    }

    /// Semantic type of this associated type implementation.
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        self.ty_with_observations(db).0
    }

    pub(crate) fn ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let obs = crate::analysis::ty::trait_resolution::constraint::decl_bounds_observations(
            db,
            self.owner.into(),
        );
        let assumptions = constraints_for(db, self.owner.into());
        let (ty, lower_obs) = self.lower_with_observations(db, assumptions, LoweringContext::new());
        (ty, obs.union(db, lower_obs))
    }

    pub(crate) fn candidate_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let obs = crate::analysis::ty::trait_resolution::constraint::candidate_bounds_observations(
            db,
            self.owner.into(),
        );
        let assumptions =
            collect_candidate_constraints(db, self.owner.into()).instantiate_identity();
        let (ty, lower_obs) =
            self.lower_with_observations(db, assumptions, LoweringContext::deferred());
        (ty, obs.union(db, lower_obs))
    }

    /// The type or, for `shape Step = ..`, the shape term the impl gives.
    fn lower_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
        lowering_cx: LoweringContext<'db>,
    ) -> (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let Some(hir) = self.owner.types(db)[self.idx].type_ref.to_opt() else {
            return (
                None,
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            );
        };
        let def = self.owner.types(db)[self.idx];
        let lowering_cx = lowering_cx.for_impl_assoc_type(self.owner);
        let scope = self.owner.scope();
        let ty = if def.is_shape {
            lower_shape_value(db, hir, scope, assumptions, &lowering_cx)
        } else {
            lower_hir_ty_with_minter(db, hir, scope, assumptions, &lowering_cx)
        };
        (Some(ty), lowering_cx.observations())
    }

    /// All type-related diagnostics for this associated type.
    pub fn ty_diags(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        let def = self.owner.types(db)[self.idx];
        let (Some(hir), Some(ty)) = (def.type_ref.to_opt(), self.ty(db)) else {
            return Vec::new();
        };
        let ty_span = self.span().ty();
        let trait_ = self.owner.trait_def(db);
        let decl = trait_.and_then(|trait_| {
            trait_
                .assoc_types(db)
                .find(|assoc| assoc.name(db) == def.name.to_opt())
        });
        let mut diags = assoc_ty_value_diags(
            db,
            self.owner.into(),
            decl,
            def.is_shape,
            hir,
            ty,
            ty_span.clone(),
        );
        // A definition that can't be normalized is reported here, and not
        // where a projection resolves through it, even when the value also has
        // another lowering error.
        if let Some(name) = def.name.to_opt()
            && impl_assoc_ty_diverges(db, self.owner, name)
            && !diags.iter().any(|diag| {
                matches!(
                    diag,
                    TyDiagCollection::Ty(TyLowerDiag::TypeNormalizationLimit(_))
                )
            })
        {
            diags.push(TyLowerDiag::TypeNormalizationLimit(ty_span.clone().into()).into());
        }
        if !diags.is_empty() {
            return diags;
        }
        // A definition whose bounds don't hold is reported with the impl's
        // written types, and what it must satisfy isn't checked.
        if written_type_bounds(db, self.owner.into()).is_ill_formed(hir) {
            return Vec::new();
        }

        if def.is_shape
            && let Some(name) = def.name.to_opt()
            && let Some(diag) = shape_contract_diag(
                db,
                trait_,
                name,
                ty,
                param_env(db, self.owner.into()),
                ty_span.into(),
            )
        {
            return vec![diag];
        }

        Vec::new()
    }
}

/// Diagnostics for an associated type's value, `ty` written as `hir` in
/// `owner`: an impl's, or a trait's default. What lowering the written type
/// reports (see [`check_written_ty`]), and else a type that is invalid or
/// not of the kind `decl` declares (`*`, unless a bound gives another).
pub(crate) fn assoc_ty_value_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: ItemKind<'db>,
    decl: Option<TraitAssocTypeView<'db>>,
    is_shape: bool,
    hir: TypeId<'db>,
    ty: TyId<'db>,
    span: LazyTySpan<'db>,
) -> Vec<TyDiagCollection<'db>> {
    let scope = owner.scope();
    let assumptions = constraints_for(db, owner);
    let errors = if is_shape {
        check_shape_value(
            db,
            hir,
            scope,
            span.clone(),
            assumptions,
            &LoweringContext::new(),
        )
    } else {
        check_written_ty(
            db,
            scope,
            hir,
            span.clone(),
            assumptions,
            ConstBodyLowering::Eager,
        )
    };
    if !errors.is_empty() {
        return errors;
    }

    if let Some(diag) = ty.emit_diag(db, span.clone().into()) {
        return vec![diag];
    }
    let normalized = normalize_ty(db, ty, scope, assumptions);
    if !crate::analysis::ty::ingot_exempt_from_target_prim_gate(scope.ingot(db).kind(db)) {
        // An open associated definition is a type template. Its projection
        // can grow without bound until substitution. Keep the obligation at
        // each use, where the concrete shape must be proven admissible.
        use crate::analysis::ty::adt_def::Search;
        let forbidden = match normalized.root_provider_search(db) {
            Search::Found => true,
            Search::Absent => false,
            Search::Unknown => !normalized.has_param(db),
        };
        if forbidden {
            return vec![
                TyLowerDiag::RootEffectTypeInValuePosition {
                    span: span.into(),
                    ty: normalized,
                    position: "an associated type",
                }
                .into(),
            ];
        }
        if normalized.contains_denied_primitive(db, Some(scope)) {
            return vec![TyLowerDiag::GpuU64RequiresCapability { span: span.into() }.into()];
        }
    }
    if !is_shape
        && let Some(decl) = decl
        && !decl.is_shape(db)
    {
        let expected = lower_kind_in_bounds(decl.bounds_raw(db)).unwrap_or(Kind::Star);
        if !ty.kind(db).does_match(&expected) {
            return vec![
                TyLowerDiag::InvalidTypeArgKind {
                    span: span.into(),
                    expected: Some(expected),
                    given: ty,
                }
                .into(),
            ];
        }
    }
    Vec::new()
}

/// The contract an associated shape's value `ty`, given for the shape `name`
/// of `trait_` under `assumptions`, keeps: named at `ref`, it grants no
/// `mut`, and a shape a method of the trait returns has an access in every
/// impl.
pub(crate) fn shape_contract_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Option<Trait<'db>>,
    name: IdentId<'db>,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
    primary: crate::span::DynLazySpan<'db>,
) -> Option<TyDiagCollection<'db>> {
    let at_ref = ty.at_shape_mode(db, ShapeMode::Ref).as_shape_part(db);
    if let Some(param) = mut_grant(db, &at_ref) {
        return Some(
            ImplDiag::ShapeGrantsMut {
                primary,
                name,
                param,
                bound: false,
            }
            .into(),
        );
    }
    let trait_ = trait_?;
    (trait_returns_shape(db, trait_, name) && !has_access_in_every_impl(db, assumptions, &at_ref))
        .then(|| {
            ImplDiag::ShapeWithoutAccess {
                primary,
                name,
                trait_,
            }
            .into()
        })
}

/// What in `shape` grants `mut`, if anything does: a part written `mut` or an
/// associated shape (`None`), or else a shape parameter, whose accesses are
/// not known.
pub(crate) fn mut_grant<'db>(
    db: &'db dyn HirAnalysisDb,
    shape: &Shape<'db>,
) -> Option<Option<TyId<'db>>> {
    match shape {
        Shape::Owned(_) => None,
        Shape::Access(kind, _) => (*kind == BorrowKind::Mut).then_some(None),
        Shape::Tuple(elems) => {
            let grants: Vec<_> = elems
                .iter()
                .filter_map(|elem| mut_grant(db, elem))
                .collect();
            grants
                .iter()
                .find(|grant| grant.is_none())
                .or(grants.first())
                .copied()
        }
        Shape::Sum { payload, .. } => mut_grant(db, payload),
        Shape::Opaque(term) => match term.data(db) {
            TyData::AssocTy(_) => shape.has_access_of(db, BorrowKind::Mut).then_some(None),
            _ if term.has_invalid(db) => None,
            _ => Some(Some(*term)),
        },
    }
}

/// Whether a method of `trait_` returns its associated shape `name`, which
/// makes the method a projection in every impl.
pub(crate) fn trait_returns_shape<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    name: IdentId<'db>,
) -> bool {
    trait_.methods(db).any(|method| {
        method
            .return_shape(db, method.modes(db)[0])
            .is_some_and(|shape| {
                names_assoc_ty(db, shape, |assoc| {
                    assoc.name == name && assoc.trait_.def(db) == trait_
                })
            })
    })
}

/// The associated shapes the methods of `inst`'s trait return, for `inst`
/// and without a mode: each method is a projection in every impl of the
/// trait, so a shape it returns, the trait's or a super-trait's, has an
/// access there.
pub(crate) fn returned_shapes<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
) -> IndexSet<AssocTy<'db>> {
    let trait_ = inst.def(db);
    trait_
        .methods(db)
        .filter_map(|method| method.return_shape(db, method.modes(db)[0]))
        .flat_map(|shape| {
            let shape = Binder::bind(trait_.into(), shape.clone()).instantiate(db, inst.args(db));
            assoc_tys(db, &shape)
        })
        .filter(|assoc| assoc.is_shape(db))
        .map(|assoc| AssocTy {
            mode: None,
            ..assoc
        })
        .collect()
}

/// Whether `shape` grants an access whatever its opaque parts turn out to
/// be: an opaque part does if its own trait returns it, or a trait it is
/// bound by in `assumptions` does.
pub(crate) fn has_access_in_every_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    assumptions: PredicateListId<'db>,
    shape: &Shape<'db>,
) -> bool {
    match shape {
        Shape::Owned(_) => false,
        Shape::Access(..) => true,
        Shape::Tuple(elems) => elems
            .iter()
            .any(|elem| has_access_in_every_impl(db, assumptions, elem)),
        Shape::Sum { payload, .. } => has_access_in_every_impl(db, assumptions, payload),
        Shape::Opaque(term) => {
            let TyData::AssocTy(assoc) = term.data(db) else {
                return false;
            };
            // Inherited shapes can introduce projections in the declaring
            // trait's arguments. Compare those arguments without resolving
            // the opaque shape itself or considering its mode.
            let decl = assoc.trait_.def(db);
            let normalize =
                |trait_ref| normalize_from_assumptions(db, trait_ref, decl.scope(), assumptions);
            let returns_target = |pred| {
                returned_shapes(db, pred).into_iter().any(|returned| {
                    returned.name == assoc.name
                        && returned.trait_.def(db) == decl
                        && normalize(returned.trait_) == normalize(assoc.trait_)
                })
            };
            if trait_returns_shape(db, decl, assoc.name)
                || assumptions.list(db).iter().copied().any(returns_target)
            {
                return true;
            }

            // Pure bounds on nested projections are omitted from the environment.
            // Any ancestor can return the target through its associated types.
            // Walk the original, finite projection chain, normalizing only bounds.
            let mut subject = assoc.trait_.self_ty(db);
            let mut checked: FxHashSet<_> = assumptions.list(db).iter().copied().collect();
            while let TyData::AssocTy(receiver) = subject.data(db) {
                let owner = receiver.trait_.def(db);
                for &bound in
                    assoc_type_implied_supertrait_bounds(db, owner, receiver.name).list(db)
                {
                    let bound =
                        Binder::bind(owner.into(), bound).instantiate(db, receiver.trait_.args(db));
                    let bound = normalize_from_assumptions(db, bound, owner.scope(), assumptions);
                    if checked.insert(bound) && returns_target(bound) {
                        return true;
                    }
                }
                subject = receiver.trait_.self_ty(db);
            }
            false
        }
    }
}

// Const / Use ---------------------------------------------------------------

impl<'db> Const<'db> {
    pub fn hir_ty(self, db: &'db dyn HirDb) -> Option<TypeId<'db>> {
        self.type_ref(db).to_opt()
    }

    // Planned semantic surface:
    // - additional const semantics/diags as needed

    /// Semantic type of this const definition.
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        self.ty_with_observations(db).0
    }

    pub(crate) fn ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        use crate::analysis::semantic::access::trust::EvalObservations;

        let Some(hir_ty) = self.type_ref(db).to_opt() else {
            return (
                TyId::invalid(db, InvalidCause::ParseError),
                EvalObservations::EMPTY,
            );
        };
        crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
            db,
            hir_ty,
            self.scope(),
            PredicateListId::empty_list(db),
        )
    }
}

impl<'db> Use<'db> {
    // Planned semantic surface:
    // - resolved target summary / simple diags (optional)
}

// Shared capability hints ---------------------------------------------------

impl<'db> ItemKind<'db> {
    // Planned semantic surface:
    // - semantic helpers to opt into capabilities (HasGenericParams/HasWhereClause)
}

// Note:
// Avoid adding tracked methods here. Keep tracked queries in lowering and call
// them from small, semantic helpers only. This module should remain the
// ergonomic public surface for traversal without leaking syntax.

impl<'db> GenericParamOwner<'db> {
    pub fn param_view(self, db: &'db dyn HirDb, idx: usize) -> GenericParamView<'db> {
        self.params(db)
            .nth(idx)
            .expect("failed to get the generic param")
    }

    pub fn params(self, db: &'db dyn HirDb) -> impl Iterator<Item = GenericParamView<'db>> + 'db {
        let params_list = self.params_list(db);
        params_list
            .iter_with_ast_indices(db)
            .enumerate()
            .map(move |(idx, (ast_idx, param))| GenericParamView {
                owner: self,
                param,
                idx,
                ast_idx,
            })
    }
}

impl<'db> GenericParamView<'db> {
    /// Lazy span of this generic parameter in its owner's parameter list.
    ///
    /// Exposes a context-free handle that can be resolved to a concrete
    /// source span via `SpannedHirDb`, without requiring callers to manually
    /// cross-link list spans with indices.
    pub fn span(&self) -> crate::span::params::LazyGenericParamSpan<'db> {
        self.owner.params_span().param(self.ast_idx)
    }

    /// Lazy span atom for the parameter's name token.
    ///
    /// Returns the span for the ident of a type, const, or shape generic param.
    pub fn name_span(&self) -> crate::span::LazySpanAtom<'db> {
        self.span().name()
    }
}

// Associated type views -----------------------------------------------------

#[derive(Clone, Copy, Debug)]
pub struct TraitAssocTypeView<'db> {
    owner: Trait<'db>,
    idx: usize,
}

impl<'db> TraitAssocTypeView<'db> {
    fn decl(self, db: &'db dyn HirDb) -> &'db crate::core::hir_def::AssocTyDecl<'db> {
        &self.owner.types(db)[self.idx]
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.decl(db).name.to_opt()
    }

    pub fn span(self) -> crate::span::item::LazyTraitTypeSpan<'db> {
        self.owner.span().item_list().assoc_type(self.idx)
    }

    /// Whether this is an associated shape, `shape Step`.
    pub fn is_shape(self, db: &'db dyn HirDb) -> bool {
        self.decl(db).is_shape()
    }

    /// Raw bounds for this associated type (HIR). Prefer semantic checks where possible.
    pub(in crate::core) fn bounds_raw(self, db: &'db dyn HirDb) -> &'db [TypeBound<'db>] {
        &self.decl(db).bounds
    }

    /// The default as written, if any.
    pub(crate) fn default_hir(self, db: &'db dyn HirDb) -> Option<TypeId<'db>> {
        self.decl(db).default
    }

    /// Semantic default type for this associated type, lowered in the trait's
    /// scope using the trait's own constraints. Returns None if no default.
    pub fn default_ty(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Option<crate::analysis::ty::ty_def::TyId<'db>> {
        self.default_ty_with_observations(db).0
    }

    pub(crate) fn default_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<crate::analysis::ty::ty_def::TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let Some(hir) = self.default_hir(db) else {
            return (
                None,
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            );
        };
        let trait_ = self.owner;
        let obs = crate::analysis::ty::trait_resolution::constraint::decl_bounds_observations(
            db,
            trait_.into(),
        );
        let assumptions = constraints_for(db, trait_.into());
        let (ty, lower_obs) = if self.is_shape(db) {
            let lowering_cx = LoweringContext::new();
            let ty = lower_shape_value(db, hir, trait_.scope(), assumptions, &lowering_cx);
            (ty, lowering_cx.observations())
        } else {
            crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
                db,
                hir,
                trait_.scope(),
                assumptions,
            )
        };
        (Some(ty), obs.union(db, lower_obs))
    }

    pub(crate) fn candidate_default_ty_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Option<crate::analysis::ty::ty_def::TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let Some(hir) = self.default_hir(db) else {
            return (
                None,
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            );
        };
        let trait_ = self.owner;
        let obs = crate::analysis::ty::trait_resolution::constraint::candidate_bounds_observations(
            db,
            trait_.into(),
        );
        let assumptions = collect_candidate_constraints(db, trait_.into()).instantiate_identity();
        let (ty, lower_obs) = if self.is_shape(db) {
            let lowering_cx = LoweringContext::deferred();
            let ty = lower_shape_value(db, hir, trait_.scope(), assumptions, &lowering_cx);
            (ty, lowering_cx.observations())
        } else {
            crate::analysis::ty::ty_lower::lower_hir_ty_deferred_with_evidence(
                db,
                hir,
                trait_.scope(),
                assumptions,
            )
        };
        (Some(ty), obs.union(db, lower_obs))
    }

    /// Semantic trait bounds using the trait's own `Self` as the subject.
    pub fn bounds_on_self(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = TraitInstId<'db>> + 'db {
        let self_ty = self.owner.self_param(db);
        self.bounds_on_subject(db, self_ty)
    }

    /// Semantic trait bounds for an explicit subject, using the owner's `Self`
    /// in the trait arguments.
    pub fn bounds_on_subject(
        self,
        db: &'db dyn HirAnalysisDb,
        subject: TyId<'db>,
    ) -> impl Iterator<Item = TraitInstId<'db>> + 'db {
        self.bounds_on_subject_with_observations(db, subject)
            .0
            .into_iter()
    }

    pub(crate) fn bounds_on_subject_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        subject: TyId<'db>,
    ) -> (
        Vec<TraitInstId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let owner_self = self.owner.self_param(db);
        AssocTypeBounds {
            base: self,
            subject,
            owner_self,
        }
        .bounds_with_observations(db)
    }

    /// Semantic trait bounds for an explicit subject with an explicit owner
    /// `Self` override (e.g., impl-trait analysis).
    pub fn bounds_on_subject_with_owner(
        self,
        db: &'db dyn HirAnalysisDb,
        subject: TyId<'db>,
        owner_self: TyId<'db>,
    ) -> impl Iterator<Item = TraitInstId<'db>> + 'db {
        AssocTypeBounds {
            base: self,
            subject,
            owner_self,
        }
        .bounds(db)
    }
}

#[derive(Clone, Copy, Debug)]
pub struct AssocTypeBoundView<'db> {
    owner: TraitAssocTypeView<'db>,
    idx: usize,
}

impl<'db> TraitAssocTypeView<'db> {
    /// Iterate trait bounds as per-bound semantic views.
    pub fn bounds(self, db: &'db dyn HirDb) -> impl Iterator<Item = AssocTypeBoundView<'db>> + 'db {
        let len = self.bounds_raw(db).len();
        let idxs: Vec<usize> = (0..len)
            .filter(|&i| matches!(self.bounds_raw(db)[i], TypeBound::Trait(..)))
            .collect();
        idxs.into_iter()
            .map(move |idx| AssocTypeBoundView { owner: self, idx })
    }

    /// Iterate written kind bounds with their positions in the associated type's bound list.
    ///
    /// Associated `shape` declarations carry a synthetic `KindBound::Shape` with no AST bound
    /// list and are excluded so every emitted diagnostic has a source span.
    pub(crate) fn raw_kind_bounds(
        self,
        db: &'db dyn HirDb,
    ) -> impl Iterator<Item = (usize, &'db crate::hir_def::KindBound)> + 'db {
        let synthetic = self.is_shape(db);
        self.bounds_raw(db)
            .iter()
            .enumerate()
            .filter_map(move |(idx, bound)| match bound {
                TypeBound::Kind(crate::hir_def::Partial::Present(kb)) if !synthetic => {
                    Some((idx, kb))
                }
                _ => None,
            })
    }
}

impl<'db> AssocTypeBoundView<'db> {
    /// Position of this bound in the associated type's bound list.
    pub(crate) fn index(self) -> usize {
        self.idx
    }

    pub(crate) fn trait_ref(self, db: &'db dyn HirDb) -> TraitRefId<'db> {
        match self.owner.bounds_raw(db)[self.idx] {
            TypeBound::Trait(tr, _) => tr,
            _ => unreachable!(),
        }
    }

    /// The mode written before the bound's trait: `mut` in
    /// `type Item: mut Trait`.
    pub(crate) fn mode(self, db: &'db dyn HirDb) -> ModeMarker {
        match self.owner.bounds_raw(db)[self.idx] {
            TypeBound::Trait(_, mode) => mode,
            _ => unreachable!(),
        }
    }
}

#[derive(Clone, Copy, Debug)]
struct AssocTypeBounds<'db> {
    base: TraitAssocTypeView<'db>,
    subject: TyId<'db>,
    owner_self: TyId<'db>,
}

impl<'db> AssocTypeBounds<'db> {
    fn bounds(self, db: &'db dyn HirAnalysisDb) -> impl Iterator<Item = TraitInstId<'db>> + 'db {
        self.bounds_with_observations(db).0.into_iter()
    }

    fn bounds_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Vec<TraitInstId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let owner_trait = self.base.owner;
        let scope = owner_trait.scope();
        let (assumptions, mut obs) = constraints_for_with_observations(db, owner_trait.into());
        let mut out = Vec::new();
        for b in self.base.bounds(db) {
            let (inst, bound_obs) = b.to_trait_inst_with_observations(
                db,
                self.subject,
                self.owner_self,
                scope,
                assumptions,
            );
            obs = obs.union(db, bound_obs);
            if let Some(inst) = inst {
                out.push(inst);
            }
        }
        (out, obs)
    }
}

impl<'db> AssocTypeBoundView<'db> {
    /// Lower this bound to a trait instance for the given subject and owner `Self`.
    fn to_trait_inst_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        subject: TyId<'db>,
        owner_self: TyId<'db>,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> (
        Option<TraitInstId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (inst, obs) = crate::analysis::ty::trait_lower::lower_trait_ref_with_observations(
            db,
            subject,
            self.trait_ref(db),
            scope,
            assumptions,
            Some(owner_self),
        );
        (inst.ok().map(|inst| inst.with_mode(db, self.mode(db))), obs)
    }
}

#[derive(Clone, Copy, Debug)]
pub struct ImplementorAssocTypeView<'db> {
    implementor: ImplementorId<'db>,
    assoc: TraitAssocTypeView<'db>,
    impl_ty: TyId<'db>,
}

impl<'db> ImplementorAssocTypeView<'db> {
    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.assoc.name(db)
    }

    pub fn bounds(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = TraitInstId<'db>> + 'db {
        self.assoc
            .bounds_on_subject_with_owner(db, self.impl_ty, self.implementor.self_ty(db))
    }

    pub fn impl_ty(self) -> TyId<'db> {
        self.impl_ty
    }
}

impl<'db> ImplementorId<'db> {
    /// Contextual assoc-type views for this implementor, pairing each trait associated
    /// type with the implemented type (if provided).
    pub fn assoc_type_views(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = ImplementorAssocTypeView<'db>> + 'db {
        let trait_hir = self.trait_def(db);
        let impl_types = self.types(db);
        trait_hir.assoc_types(db).filter_map(move |assoc| {
            let name = assoc.name(db)?;
            let &impl_ty = impl_types.get(&name)?;
            Some(ImplementorAssocTypeView {
                implementor: self,
                assoc,
                impl_ty,
            })
        })
    }
}

impl<'db> TyId<'db> {
    /// Type-rooted entry to associated-type bounds: attach this type as subject.
    pub fn assoc_type_bounds(
        self,
        db: &'db dyn HirAnalysisDb,
        assoc: TraitAssocTypeView<'db>,
    ) -> impl Iterator<Item = TraitInstId<'db>> + 'db {
        assoc.bounds_on_subject(db, self)
    }

    pub(crate) fn assoc_type_bounds_with_observations(
        self,
        db: &'db dyn HirAnalysisDb,
        assoc: TraitAssocTypeView<'db>,
    ) -> (
        Vec<TraitInstId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        assoc.bounds_on_subject_with_observations(db, self)
    }
}

// Associated const views ----------------------------------------------------

#[derive(Clone, Copy, Debug)]
pub struct TraitAssocConstView<'db> {
    owner: Trait<'db>,
    idx: usize,
}

impl<'db> TraitAssocConstView<'db> {
    fn decl(self, db: &'db dyn HirDb) -> &'db crate::core::hir_def::AssocConstDecl<'db> {
        &self.owner.consts(db)[self.idx]
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.decl(db).name.to_opt()
    }

    pub fn span(self) -> crate::span::item::LazyTraitConstSpan<'db> {
        self.owner.span().item_list().assoc_const(self.idx)
    }

    /// Returns true if this associated const has a default value in the trait.
    pub fn has_default(self, db: &'db dyn HirDb) -> bool {
        self.decl(db).default.is_some()
    }

    pub fn default_body(self, db: &'db dyn HirDb) -> Option<crate::core::hir_def::Body<'db>> {
        self.decl(db).default.and_then(|body| body.to_opt())
    }

    pub fn hir_ty(self, db: &'db dyn HirDb) -> Option<TypeId<'db>> {
        self.decl(db).ty.to_opt()
    }

    /// Semantic type of this associated const, lowered in the trait's scope.
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let hir = self.hir_ty(db)?;
        let trait_ = self.owner;
        let assumptions = constraints_for(db, trait_.into());
        Some(lower_hir_ty(db, hir, trait_.scope(), assumptions))
    }

    /// Semantic type of this associated const as a Binder, suitable for
    /// instantiation with trait args.
    pub fn ty_binder(self, db: &'db dyn HirAnalysisDb) -> Option<Binder<'db, TyId<'db>>> {
        self.ty(db).map(|ty| Binder::bind(self.owner.into(), ty))
    }
}

#[derive(Clone, Copy, Debug)]
pub struct ImplAssocConstView<'db> {
    owner: ImplTrait<'db>,
    idx: usize,
}

#[derive(Clone, Copy, Debug)]
pub struct InherentAssocConstView<'db> {
    owner: Impl<'db>,
    idx: usize,
}

impl<'db> InherentAssocConstView<'db> {
    fn def(self, db: &'db dyn HirDb) -> &'db crate::core::hir_def::AssocConstDef<'db> {
        &self.owner.hir_consts(db)[self.idx]
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.def(db).name.to_opt()
    }

    pub fn span(self) -> crate::span::item::LazyTraitConstSpan<'db> {
        self.owner.span().associated_const(self.idx)
    }

    /// Returns true if this associated const has a value defined.
    pub fn has_value(self, db: &'db dyn HirDb) -> bool {
        self.def(db).value.to_opt().is_some()
    }

    pub fn value_body(self, db: &'db dyn HirDb) -> Option<crate::core::hir_def::Body<'db>> {
        self.def(db).value.to_opt()
    }

    /// The HIR type annotation of this associated const.
    pub fn hir_ty(self, db: &'db dyn HirDb) -> Option<crate::core::hir_def::TypeId<'db>> {
        self.def(db).ty.to_opt()
    }

    /// Semantic type of this associated const, referencing the impl's own
    /// generic parameters.
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let hir = self.def(db).ty.to_opt()?;
        let assumptions = constraints_for(db, self.owner.into());
        Some(lower_hir_ty(db, hir, self.owner.scope(), assumptions))
    }
}

impl<'db> ImplAssocConstView<'db> {
    fn def(self, db: &'db dyn HirDb) -> &'db crate::core::hir_def::AssocConstDef<'db> {
        &self.owner.consts(db)[self.idx]
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.def(db).name.to_opt()
    }

    pub fn span(self) -> crate::span::item::LazyTraitConstSpan<'db> {
        self.owner.span().associated_const(self.idx)
    }

    pub fn docs(self, db: &'db dyn HirDb) -> Option<String> {
        symbol::docs_from_attrs(db, self.def(db).attributes)
    }

    pub fn signature_with_span(self, db: &'db dyn SpannedHirDb) -> Option<SignatureWithSpan> {
        symbol::get_assoc_const_signature_with_span(db, self.span())
    }

    /// Returns true if this associated const has a value defined.
    pub fn has_value(self, db: &'db dyn HirDb) -> bool {
        self.def(db).value.to_opt().is_some()
    }

    pub fn value_body(self, db: &'db dyn HirDb) -> Option<crate::core::hir_def::Body<'db>> {
        self.def(db).value.to_opt()
    }

    /// Semantic type of this associated const implementation.
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let hir = self.def(db).ty.to_opt()?;
        let assumptions = constraints_for(db, self.owner.into());
        Some(lower_hir_ty(db, hir, self.owner.scope(), assumptions))
    }

    /// HIR type annotation of this associated const implementation.
    pub fn hir_ty(self, db: &'db dyn HirDb) -> Option<TypeId<'db>> {
        self.def(db).ty.to_opt()
    }
}

#[derive(Clone, Copy, Debug)]
pub struct VariantView<'db> {
    pub owner: Enum<'db>,
    pub idx: usize,
}

impl<'db> VariantView<'db> {
    pub(crate) fn attrs(self, db: &'db dyn HirDb) -> AttrListId<'db> {
        self.owner.variants_list(db).data(db)[self.idx].attributes
    }

    pub fn kind(self, db: &'db dyn HirDb) -> VariantKind<'db> {
        self.owner.variants_list(db).data(db)[self.idx].kind
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        self.owner.variants_list(db).data(db)[self.idx]
            .name
            .to_opt()
    }

    pub fn span(self) -> crate::span::item::LazyVariantDefSpan<'db> {
        self.owner.span().variants().variant(self.idx)
    }

    /// Returns semantic types of this variant's fields (empty for unit variants).
    pub fn field_tys(self, db: &'db dyn HirAnalysisDb) -> Vec<Binder<'db, TyId<'db>>> {
        use crate::analysis::ty::ty_def::{InvalidCause, TyId};
        use crate::analysis::ty::ty_lower::lower_hir_ty;

        let enum_ = self.owner;
        let var = EnumVariant::new(enum_, self.idx);
        let scope = var.scope();
        let assumptions =
            collect_constraints(db, GenericParamOwner::Enum(enum_)).instantiate_identity();

        match self.kind(db) {
            VariantKind::Unit => Vec::new(),
            VariantKind::Record(_) => {
                let parent = FieldParent::Variant(var);
                let fields = parent.fields_list(db);
                fields
                    .data(db)
                    .iter()
                    .map(|field| {
                        let ty = match field.type_ref.to_opt() {
                            Some(hir_ty) => lower_hir_ty(db, hir_ty, scope, assumptions),
                            None => TyId::invalid(db, InvalidCause::ParseError),
                        };
                        Binder::bind(enum_.into(), ty)
                    })
                    .collect()
            }
            VariantKind::Tuple(tuple_id) => tuple_id
                .data(db)
                .iter()
                .map(|p| {
                    let ty = match p.to_opt() {
                        Some(hir_ty) => lower_hir_ty(db, hir_ty, scope, assumptions),
                        None => TyId::invalid(db, InvalidCause::ParseError),
                    };
                    Binder::bind(enum_.into(), ty)
                })
                .collect(),
        }
    }

    /// Semantic field-set for this variant.
    pub fn as_adt_fields(self, db: &'db dyn HirAnalysisDb) -> &'db AdtField<'db> {
        let def = lower_adt(db, AdtRef::from(self.owner));
        &def.fields(db)[self.idx]
    }

    /// Diagnostics for tuple-variant element types: star-kind and non-const checks.
    /// Returns an empty list if this is not a tuple variant.
    /// Iterates record fields (empty for non-record variants) as contextual views.
    pub fn fields(self, db: &'db dyn HirDb) -> impl Iterator<Item = FieldView<'db>> + 'db {
        let parent = FieldParent::Variant(EnumVariant::new(self.owner, self.idx));
        let len = match self.kind(db) {
            VariantKind::Record(_) => parent.fields_list(db).data(db).len(),
            _ => 0,
        };
        (0..len).map(move |idx| FieldView { parent, idx })
    }
}

// Field views --------------------------------------------------------------

#[derive(Clone, Copy, Debug)]
pub struct FieldView<'db> {
    pub parent: FieldParent<'db>,
    pub idx: usize,
}

impl<'db> FieldView<'db> {
    pub(crate) fn attrs(self, db: &'db dyn HirDb) -> AttrListId<'db> {
        self.parent.fields_list(db).data(db)[self.idx].attributes
    }

    pub fn name(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        let list = self.parent.fields_list(db);
        list.data(db)[self.idx].name.to_opt()
    }

    pub fn vis(self, db: &dyn HirDb) -> Visibility {
        self.parent.fields_list(db).data(db)[self.idx].vis
    }

    /// Whether this is an `unsafe` field, whose value its type's safe
    /// methods trust.
    pub fn is_unsafe(self, db: &'db dyn HirDb) -> bool {
        self.parent.fields_list(db).data(db)[self.idx].is_unsafe
    }

    /// The argument of a contract field's `#[slot(e)]`.
    pub fn slot(self, db: &'db dyn HirDb) -> Option<Body<'db>> {
        self.parent.fields_list(db).data(db)[self.idx].slot
    }

    pub fn contract_field_id(self, db: &'db dyn HirDb) -> Option<ContractFieldId<'db>> {
        let FieldParent::Contract(contract) = self.parent else {
            return None;
        };
        self.name(db)?;
        let index = self
            .parent
            .fields(db)
            .take(self.idx + 1)
            .filter(|field| field.name(db).is_some())
            .count()
            .checked_sub(1)?;
        Some(ContractFieldId {
            contract,
            index: index as u32,
        })
    }

    /// Returns the semantic type of this field.
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        let (adt_field, idx) = self.as_adt_field(db);
        *adt_field.ty(db, idx).skip_binder()
    }

    /// Returns the semantic ADT field-set and index for this field.
    pub fn as_adt_field(self, db: &'db dyn HirAnalysisDb) -> (AdtField<'db>, usize) {
        (self.parent.as_adt_fields(db), self.idx)
    }

    pub fn ty_span(self) -> crate::span::DynLazySpan<'db> {
        match self.parent {
            FieldParent::Struct(s) => s.span().fields().field(self.idx).ty().into(),
            FieldParent::Contract(c) => c.span().fields().field(self.idx).ty().into(),
            FieldParent::Variant(v) => v.span().fields().field(self.idx).ty().into(),
        }
    }

    /// The written field declaration, re-anchored to source syntax for
    /// desugared structs.
    pub(crate) fn source_span(self) -> crate::span::item::LazyFieldDefSpan<'db> {
        match self.parent {
            FieldParent::Struct(struct_) => struct_.span().source_field(self.idx),
            FieldParent::Contract(contract) => contract.span().fields().field(self.idx),
            FieldParent::Variant(variant) => variant.span().fields().field(self.idx),
        }
    }

    /// The span of a contract field's `#[slot(e)]` argument, or of its type
    /// when it has none.
    fn slot_span(self, db: &'db dyn HirDb) -> crate::span::DynLazySpan<'db> {
        let FieldParent::Contract(contract) = self.parent else {
            return self.ty_span();
        };
        self.parent.fields_list(db).data(db)[self.idx]
            .attributes
            .data(db)
            .iter()
            .position(|attr| {
                matches!(attr, Attr::Normal(attr) if attr
                    .path
                    .to_opt()
                    .and_then(|path| path.as_ident(db))
                    .is_some_and(|ident| ident.data(db) == "slot"))
            })
            .map_or_else(
                || self.ty_span(),
                |idx| {
                    contract
                        .span()
                        .fields()
                        .field(self.idx)
                        .attributes()
                        .attr(idx)
                        .into_normal_attr()
                        .args()
                        .into()
                },
            )
    }

    /// Returns the lazy span for this field's type in `LazyTySpan` form.
    pub fn lazy_ty_span(self) -> crate::span::types::LazyTySpan<'db> {
        match self.parent {
            FieldParent::Struct(s) => s.span().fields().field(self.idx).ty(),
            FieldParent::Contract(c) => c.span().fields().field(self.idx).ty(),
            FieldParent::Variant(v) => v.span().fields().field(self.idx).ty(),
        }
    }

    /// Returns the scope for type resolution in this field.
    pub fn scope(self) -> ScopeId<'db> {
        match self.parent {
            FieldParent::Struct(s) => s.scope(),
            FieldParent::Contract(c) => c.scope(),
            FieldParent::Variant(v) => v.enum_.scope(),
        }
    }

    /// Returns the owning item for constraint collection.
    pub fn owner_item(self) -> ItemKind<'db> {
        match self.parent {
            FieldParent::Struct(s) => ItemKind::Struct(s),
            FieldParent::Contract(c) => ItemKind::Contract(c),
            FieldParent::Variant(v) => ItemKind::Enum(v.enum_),
        }
    }

    /// Whether the field's type has a part whose bounds don't hold, as the
    /// owner's written types report (see [`written_type_bounds`]).
    pub(crate) fn ty_is_ill_formed(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.parent.fields_list(db).data(db)[self.idx]
            .type_ref
            .to_opt()
            .is_some_and(|hir_ty| written_type_bounds(db, self.owner_item()).is_ill_formed(hir_ty))
    }

    /// All type-related diagnostics for this field.
    pub fn ty_diags(self, db: &'db dyn HirAnalysisDb) -> Vec<TyDiagCollection<'db>> {
        use crate::analysis::name_resolution::{PathRes, resolve_path};
        use crate::analysis::ty::ty_def::TyData;
        use crate::analysis::ty::ty_error::diag_from_invalid_cause;

        let mut out = Vec::new();

        // First, surface name-resolution errors for the field's HIR type path.
        let owner_item = self.owner_item();
        let hir_ty = self.parent.fields_list(db).data(db)[self.idx].type_ref;
        let errors = hir_ty.to_opt().map_or_else(Vec::new, |hir_ty| {
            check_written_ty(
                db,
                self.scope(),
                hir_ty,
                self.lazy_ty_span(),
                constraints_for(db, owner_item),
                ConstBodyLowering::Eager,
            )
        });
        if !errors.is_empty() {
            return errors;
        }

        let ty = self.ty(db);
        let normalized_ty =
            normalize_ty(db, ty, self.parent.scope(), constraints_for(db, owner_item));
        let span = self.ty_span();

        if ty.is_const_ty(db) {
            out.push(
                TyLowerDiag::NormalTypeExpected {
                    span: span.clone(),
                    given: ty,
                }
                .into(),
            );
            return out;
        }
        if !ty.is_star_kind(db) {
            out.push(TyLowerDiag::ExpectedStarKind(span.clone()).into());
            return out;
        }
        if ty.is_view(db) {
            out.push(
                TyLowerDiag::ViewTypeMode {
                    span: span.clone(),
                    ty,
                    mode: "a field",
                }
                .into(),
            );
            return out;
        }
        let is_core_meta_carrier_struct = matches!(self.parent, FieldParent::Struct(s)
            if s.top_mod(db).ingot(db).kind(db) == common::ingot::IngotKind::Core
                && s.top_mod(db).name(db).data(db) == "meta");
        let shape = normalized_ty.runtime_shape(db, constraints_for(db, owner_item));
        if shape != crate::analysis::ty::adt_def::RuntimeShape::Representable
            && !is_core_meta_carrier_struct
        {
            out.push(
                TyLowerDiag::CompileTimeOnlyType {
                    shape,
                    span: span.clone(),
                    ty: normalized_ty,
                    position: "a field",
                }
                .into(),
            );
            return out;
        }
        if normalized_ty.contains_root_only_provider(db) {
            out.push(
                TyLowerDiag::RootEffectTypeInValuePosition {
                    span: span.clone(),
                    ty: normalized_ty,
                    position: "a field",
                }
                .into(),
            );
            return out;
        }
        if normalized_ty.contains_denied_primitive(db, Some(self.parent.scope())) {
            out.push(TyLowerDiag::GpuU64RequiresCapability { span: span.clone() }.into());
            return out;
        }
        // An immutable contract field lives in code, where no storage
        // collection can.
        if let FieldParent::Contract(_) = self.parent
            && !self.parent.fields_list(db).data(db)[self.idx].is_mut
            && let Some(collection) = ty.pinned_part(db)
        {
            out.push(
                TyLowerDiag::StateOnlyValue {
                    span: span.clone(),
                    ty,
                    collection,
                    position: "an immutable contract field, which lives in code",
                }
                .into(),
            );
            return out;
        }

        // A field type whose bounds don't hold is reported with the owner's
        // written types, and has no layout.
        if self.ty_is_ill_formed(db) {
            return out;
        }

        // Contract-field layout rejections: a field whose storage placement
        // cannot be determined is an error rather than a silent mis-assignment.
        // At most one fires per field.
        if let Some(field) = self.contract_field_id(db)
            && let Some(error) = field
                .contract
                .storage_layout(db)
                .field_errors_for_id(field)
                .and_then(|errors| errors.first())
        {
            if let ContractLayoutError::InvalidConcreteArrayLength { invalid } = error {
                if let Some(diag) = invalid
                    .invalid_cause(db)
                    .and_then(|cause| diag_from_invalid_cause(span.clone(), &cause))
                {
                    return vec![diag];
                }
                return vec![
                    TyLowerDiag::ContractFieldLayoutInvariant {
                        span,
                        ty,
                        issue: ContractFieldLayoutIssue::IncompleteProjection,
                    }
                    .into(),
                ];
            }
            let diag = match error {
                ContractLayoutError::CallPointerInState { pointer } => {
                    TyLowerDiag::ContractFieldCallPointer {
                        span,
                        ty,
                        pointer: *pointer,
                    }
                }
                ContractLayoutError::PersistentUnderTransient { collection } => {
                    TyLowerDiag::ContractFieldPersistentUnderTransient {
                        span,
                        ty,
                        collection: *collection,
                    }
                }
                ContractLayoutError::ZeroInvalidInState { invalid, reason } => {
                    TyLowerDiag::ContractFieldZeroInvalid {
                        span,
                        ty,
                        invalid: *invalid,
                        reason: *reason,
                    }
                }
                ContractLayoutError::EntryLayout { entry, reason } => {
                    TyLowerDiag::ContractFieldEntryLayout {
                        span,
                        ty,
                        entry: *entry,
                        reason,
                    }
                }
                ContractLayoutError::ExplicitSlotInCode => TyLowerDiag::ContractFieldSlotInCode {
                    span: self.slot_span(db),
                },
                ContractLayoutError::ExplicitSlotOverlap { other } => {
                    let Some(field) = self.name(db) else {
                        return out;
                    };
                    TyLowerDiag::ContractFieldSlotOverlap {
                        span: self.slot_span(db),
                        field,
                        other: *other,
                    }
                }
                // `check_contract_field_slots` reports the slot's own errors.
                ContractLayoutError::InvalidFieldType
                | ContractLayoutError::InvalidExplicitSlot => {
                    return out;
                }
                ContractLayoutError::LayoutExtentOverflow => {
                    TyLowerDiag::ContractFieldLayoutInvariant {
                        span,
                        ty,
                        issue: ContractFieldLayoutIssue::ExtentOverflow,
                    }
                }
                ContractLayoutError::IncompleteAdtLayoutProjection { .. } => {
                    TyLowerDiag::ContractFieldLayoutInvariant {
                        span,
                        ty,
                        issue: ContractFieldLayoutIssue::IncompleteProjection,
                    }
                }
                ContractLayoutError::InconsistentConcreteArrayLength { .. } => {
                    TyLowerDiag::ContractFieldLayoutInvariant {
                        span,
                        ty,
                        issue: ContractFieldLayoutIssue::InconsistentArrayLength,
                    }
                }
                ContractLayoutError::InvalidConcreteArrayLength { .. } => unreachable!(),
            };
            out.push(diag.into());
            return out;
        }

        // Const type parameter mismatch check: if field name matches a const type parameter.
        if let Some(name) = self.name(db)
            && let Ok(PathRes::Ty(t)) = resolve_path(
                db,
                PathId::from_ident(db, name),
                crate::hir_def::scope_graph::ScopeId::Field(self.parent, self.idx as u16),
                PredicateListId::empty_list(db),
                true,
            )
            && let TyData::ConstTy(const_ty) = t.data(db)
        {
            let expected = *const_ty;
            let expected_ty = expected.ty(db);
            if !expected_ty.has_invalid(db) && !ty.has_invalid(db) && ty != expected_ty {
                out.push(
                    TyLowerDiag::ConstTyMismatch {
                        span,
                        expected: expected_ty,
                        given: ty,
                    }
                    .into(),
                );
                return out;
            }
        }

        out
    }
}

impl<'db> FieldParent<'db> {
    /// Iterates fields as contextual views. For variants, only record variants have fields.
    pub fn fields(self, db: &'db dyn HirDb) -> impl Iterator<Item = FieldView<'db>> + 'db {
        let len = self.fields_list(db).data(db).len();
        (0..len).map(move |idx| FieldView { parent: self, idx })
    }

    /// Semantic field-set for this parent.
    pub fn as_adt_fields(self, db: &'db dyn HirAnalysisDb) -> AdtField<'db> {
        match self {
            FieldParent::Struct(s) => s.as_adt(db).fields(db)[0].clone(),
            FieldParent::Contract(c) => lower_contract_fields(db, c).clone(),
            FieldParent::Variant(v) => v.as_adt_fields(db).clone(),
        }
    }
}

impl<'db> EnumVariant<'db> {
    /// Semantic field-set for this variant.
    pub fn as_adt_fields(self, db: &'db dyn HirAnalysisDb) -> &'db AdtField<'db> {
        let def = lower_adt(db, AdtRef::from(self.enum_));
        &def.fields(db)[self.idx as usize]
    }
}

// Type traversal helpers ----------------------------------------------------

impl<'db> TyId<'db> {
    /// Returns the field parent for this type if it's a struct or contract.
    /// This provides access to fields via `field_parent.fields(db)`.
    pub fn field_parent(self, db: &'db dyn HirAnalysisDb) -> Option<FieldParent<'db>> {
        // Check for contract first
        if let Some(contract) = self.as_contract(db) {
            return Some(FieldParent::Contract(contract));
        }
        // Check for struct
        match self.adt_ref(db)? {
            AdtRef::Struct(s) => Some(FieldParent::Struct(s)),
            AdtRef::Enum(_) => None, // Enums don't have direct field access
        }
    }
}
