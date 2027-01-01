use crate::analysis::ty::diagnostics::BodyDiag;
use crate::analysis::ty::effects::{ResolvedEffectKey, resolve_effect_key};
use crate::analysis::ty::trait_resolution::{
    GoalSatisfiability, PredicateListId, TraitSolveCx, goal_holds, is_goal_satisfiable,
};
use crate::analysis::ty::ty_check::EffectParamOwner;
use crate::core::adt_lower::lower_adt;
use crate::core::hir_def::{
    GenericParamOwner, IdentId, ItemKind, TopLevelMod, Trait, TypeAlias,
    scope_graph::{ScopeGraph, ScopeId},
};
use adt_def::{AdtDef, AdtRef};
use common::compilation::Target;
use diagnostics::{DefConflictError, TraitLowerDiag, TyLowerDiag};
use fold::{TyFoldable, TyFolder};
use rustc_hash::{FxHashMap, FxHashSet};
use smallvec1::SmallVec;
use trait_def::impls_for_trait_def;
use trait_resolution::constraint::super_trait_cycle;
use ty_def::{BorrowKind, InvalidCause, TyData, TyId};
use ty_lower::{collect_generic_params, lower_hir_ty, lower_type_alias};

use crate::analysis::semantic::ConstUsePolicy;
use crate::analysis::{
    HirAnalysisDb, analysis_pass::ModuleAnalysisPass, diagnostics::DiagnosticVoucher,
};
use crate::semantic::diagnostics::Diagnosable;
use crate::semantic::ingot_growing_cycles;
use crate::span::{DesugaredOrigin, EventDesugared, HirOrigin};

pub mod abi_ty;
pub mod adt_def;
pub mod assoc_const;
pub mod binder;
pub mod canonical;
pub(crate) mod clearable;
pub(crate) mod closure;
pub(crate) mod const_check;
pub mod const_expr;
pub mod const_ty;
pub(crate) mod core_contract;
pub mod corelib;
pub mod effects;
pub mod evidence;
pub mod msg_selector;

pub mod decision_tree;
pub mod diagnostics;
pub(crate) mod disposal;
pub mod drop_glue;
pub(crate) mod family_fault;
pub mod fold;
pub(crate) mod generic_defaults;

pub(crate) mod method_cmp;
pub mod method_table;
pub mod normalize;
pub(crate) mod ownership;
pub mod pattern_analysis;
pub mod pattern_ir;
pub mod pattern_types;
pub mod provider;
pub(crate) mod scratch;
pub mod shape;
pub(crate) mod sol_codec;
pub(crate) mod subst;
pub mod trait_def;
pub mod trait_lower;
pub mod trait_resolution; // This line was previously 'pub mod name_resolution;'
pub mod ty_check;
pub mod ty_def;
pub mod ty_error;
pub mod ty_lower;
pub mod unify;
pub(crate) mod unsafe_check;
pub mod visitor;

pub use msg_selector::MsgAnalysisPass;
pub(crate) use provider::denies_unkeyed_provider;
pub use provider::{
    AddressSpace, CONST_ROOT_SPEC, ProviderKind, ProviderSemantics, RootProviderRegistration,
    RootProviderScope, RootProviderSiteKind, active_gated_prim_spec,
    ingot_exempt_from_target_prim_gate, is_builtin_ingot, is_compile_time_root_provider_ty,
    is_restricted_root_provider_ty, is_root_only_trait, provider_semantics,
    registered_root_providers, resolve_registered_item_ty, resolve_target_root_provider_ty,
    scope_allows_all_primitives, scope_has_target_prim_capability, ty_satisfies_root_only_seal,
};

pub fn ty_is_borrow<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<(BorrowKind, TyId<'db>)> {
    match ty.as_capability(db) {
        Some((ty_def::CapabilityKind::Mut, inner)) => Some((BorrowKind::Mut, inner)),
        Some((ty_def::CapabilityKind::Ref | ty_def::CapabilityKind::View, inner)) => {
            Some((BorrowKind::Ref, inner))
        }
        None => None,
    }
}

pub fn ty_is_copy<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
) -> bool {
    let ty = normalize::normalize_ty(db, ty, scope, assumptions);

    // Borrow/view handles (`mut`/`ref`/`view`) are always copyable, even without an explicit
    // `Copy` impl.
    if ty.as_capability(db).is_some() {
        return true;
    }

    // Built-in primitives are always `Copy`, independent of trait solving.
    if ty == TyId::unit(db)
        || ty.is_bool(db)
        || ty.is_integral(db)
        || ty.as_ptr(db).is_some()
        || ty.is_type_val(db).is_some()
    {
        return true;
    }

    ty_is_copy_query(db, scope, ty, assumptions)
}

/// Whether a view parameter takes a value of `ty` by copy, a *snapshot*: a
/// primitive scalar, a raw pointer, or a `core::marker::Snapshot` type such
/// as `Address`. Every other value, `Copy` or not, is viewed in place
/// (`ViewTransport`).
pub fn ty_is_snapshot<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
) -> bool {
    let ty = normalize::normalize_ty(db, ty, scope, assumptions);
    if ty == TyId::unit(db)
        || ty.is_bool(db)
        || ty.is_integral(db)
        || ty.is_string(db)
        || ty.as_ptr(db).is_some()
        || ty.is_type_val(db).is_some()
    {
        return true;
    }
    corelib::resolve_core_trait(db, scope, &["marker", "Snapshot"]).is_some_and(|snapshot| {
        goal_holds(
            db,
            TraitSolveCx::new(db, scope).with_assumptions(assumptions),
            trait_def::TraitInstId::new_simple(db, snapshot, vec![ty]),
        )
    })
}

/// The key and element types of a collection whose elements are places
/// (`core::ops::StateIndex`): for such a `ty`, `c[k]` is a path step, an
/// entry, rather than a call.
pub fn state_index_tys<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<(TyId<'db>, TyId<'db>)> {
    let ty = normalize::normalize_ty(db, ty, scope, assumptions);
    let state_index = corelib::resolve_core_trait(db, scope, &["ops", "StateIndex"])?;
    let inst = trait_def::TraitInstId::new_simple(db, state_index, vec![ty]);
    if !goal_holds(
        db,
        TraitSolveCx::new(db, scope).with_assumptions(assumptions),
        inst,
    ) {
        return None;
    }
    let assoc = |name: &str| {
        let projected = inst
            .trait_ref(db)
            .project_assoc_ty(db, IdentId::new(db, name.to_string()))?;
        Some(normalize::normalize_ty(db, projected, scope, assumptions))
    };
    Some((assoc("Key")?, assoc("Entry")?))
}

#[salsa::tracked(returns(copy))]
fn ty_is_copy_query<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
) -> bool {
    let Some(copy_trait) = corelib::resolve_core_trait(db, scope, &["marker", "Copy"]) else {
        return false;
    };
    let inst = trait_def::TraitInstId::new_simple(db, copy_trait, vec![ty]);
    let inst = inst.normalize(db, scope, assumptions);
    // Normalization keeps a predicate's trait, so only Copy predicates can match.
    if assumptions
        .list(db)
        .iter()
        .any(|&pred| pred.def(db) == copy_trait && pred.normalize(db, scope, assumptions) == inst)
    {
        return true;
    }
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    if !copy_goal_has_possible_impl(db, solve_cx, inst) {
        return false;
    }
    goal_holds(db, solve_cx, inst)
}

fn copy_goal_has_possible_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    inst: trait_def::TraitInstId<'db>,
) -> bool {
    if closure::structural_copy_implementor(db, inst).is_some() {
        return true;
    }
    let Some(self_base) = concrete_copy_candidate_base(db, inst.self_ty(db)) else {
        return true;
    };

    let trait_def = inst.def(db);
    let (primary, secondary) = solve_cx.search_ingots_for_trait_inst(db, inst);
    [Some(primary), secondary]
        .into_iter()
        .flatten()
        .any(|ingot| {
            impls_for_trait_def(db, ingot, trait_def)
                .iter()
                .any(|implementor| {
                    let impl_self = implementor.self_ty(db);
                    copy_impl_self_may_match(db, impl_self, self_base)
                })
        })
}

fn concrete_copy_candidate_base<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<TyId<'db>> {
    if ty.has_param(db) || ty.has_var(db) {
        return None;
    }
    let base = ty.base_ty(db);
    match base.data(db) {
        TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_) => None,
        _ => Some(base),
    }
}

fn copy_impl_self_may_match<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_self: TyId<'db>,
    target_base: TyId<'db>,
) -> bool {
    let impl_base = impl_self.base_ty(db);
    if impl_base.has_param(db)
        || impl_base.has_var(db)
        || matches!(
            impl_base.data(db),
            TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_)
        )
    {
        return true;
    }
    impl_base == target_base
}

/// An analysis pass for type definitions.
pub struct AdtDefAnalysisPass {}

impl ModuleAnalysisPass for AdtDefAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let adts = top_mod
            .all_structs(db)
            .iter()
            .copied()
            .map(AdtRef::from)
            .chain(top_mod.all_enums(db).iter().copied().map(AdtRef::from));

        let mut diags = vec![];
        let mut cycle_participants = FxHashSet::<AdtDef<'db>>::default();
        let growing = ingot_growing_cycles(db, top_mod.ingot_view(db));

        for adt_ref in adts {
            diags.extend(adt_ref.diags(db).into_iter().map(|d| d.to_voucher()));
            let adt = lower_adt(db, adt_ref);
            if cycle_participants.contains(&adt) {
                continue;
            }
            let cycle = adt_reported_recursive_cycle(db, adt);
            if let Some(cycle) = cycle {
                diags.push(Box::new(TyLowerDiag::RecursiveType(cycle.clone())) as _);
                cycle_participants.extend(cycle.iter().map(|m| m.adt));
            } else if let Some(cycle) = growing.cycles.get(&adt) {
                diags.push(Box::new(TyLowerDiag::GrowingRecursiveType(cycle.clone())) as _);
            }
        }
        diags
    }
}

/// The recursion cycle `AdtDefAnalysisPass` reports at `adt`'s definition, if any.
pub(crate) fn adt_reported_recursive_cycle<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
) -> Option<Vec<adt_def::AdtCycleMember<'db>>> {
    // An `#[abi]` struct's ABI type holds its fields' wherever their values keep them.
    match adt.adt_ref(db) {
        AdtRef::Struct(struct_)
            if matches!(
                struct_.origin(db),
                HirOrigin::Desugared(DesugaredOrigin::AbiStruct(_))
            ) =>
        {
            adt.recursive_cycle_through_arguments(db)
        }
        _ => adt.recursive_cycle(db),
    }
}

/// Checks for name conflicts of item definitions.
pub struct DefConflictAnalysisPass {}

impl ModuleAnalysisPass for DefConflictAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let graph = top_mod.scope_graph(db);

        walk(db, graph, top_mod.scope())
            .into_iter()
            .map(|d| Box::new(d) as _)
            .collect()
    }
}

fn walk<'db>(
    db: &'db dyn HirAnalysisDb,
    graph: &ScopeGraph<'db>,
    scope: ScopeId<'db>,
) -> Vec<DefConflictError<'db>> {
    let mut work: Vec<ScopeId<'db>> = vec![scope];

    #[derive(Hash, PartialEq, Eq)]
    enum Domain {
        Type,
        Val,
    }

    let mut defs = FxHashMap::<(Domain, IdentId<'db>), SmallVec<[ItemKind<'db>; 2]>>::default();
    let mut diags = vec![];

    while let Some(scope) = work.pop() {
        for item in graph.child_items(scope).filter(|i| i.name(db).is_some()) {
            let domain = match item {
                ItemKind::Func(_) | ItemKind::Const(_) => Domain::Val,

                ItemKind::Mod(_)
                | ItemKind::Struct(_)
                | ItemKind::Contract(_)
                | ItemKind::Enum(_)
                | ItemKind::TypeAlias(_)
                | ItemKind::Trait(_) => Domain::Type,

                ItemKind::TopMod(_)
                | ItemKind::StaticAssert(_)
                | ItemKind::Use(_)
                | ItemKind::Impl(_)
                | ItemKind::ImplTrait(_)
                | ItemKind::Body(_) => continue,
            };
            defs.entry((domain, item.name(db).unwrap()))
                .or_default()
                .push(item);
            if matches!(item, ItemKind::Mod(_)) {
                work.push(item.scope());
            }
        }
        diags.extend(
            defs.drain()
                .filter_map(|(_k, v)| (v.len() > 1).then_some(v))
                .map(DefConflictError),
        )
    }
    diags
}

pub struct BodyAnalysisPass {}

fn events_with_indexed_dynamic_fields<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> FxHashSet<EventDesugared> {
    let mut events = FxHashSet::default();

    for &impl_trait in top_mod.all_impl_traits(db) {
        let HirOrigin::Desugared(DesugaredOrigin::Event(event_origin)) = impl_trait.origin(db)
        else {
            continue;
        };
        let Some(self_ty) = impl_trait.type_ref(db).to_opt() else {
            continue;
        };
        let self_ty = lower_hir_ty(
            db,
            self_ty,
            impl_trait.scope(),
            crate::semantic::constraints_for(db, impl_trait.into()),
        );
        let Some(AdtRef::Struct(event_struct)) = self_ty.adt_ref(db) else {
            continue;
        };
        let assumptions = crate::semantic::constraints_for(db, event_struct.into());
        if event_struct.hir_fields(db).data(db).iter().any(|field| {
            field.is_event_indexed
                && field.type_ref().to_opt().is_some_and(|field_ty| {
                    let field_ty = lower_hir_ty(db, field_ty, event_struct.scope(), assumptions);
                    abi_ty::is_dynamic_event_ty(db, field_ty)
                        || abi_ty::is_composite_event_ty(db, field_ty)
                })
        }) {
            events.insert(event_origin.clone());
        }
    }

    events
}

/// A field of an `#[abi]` struct whose type lacks ABI traits that the
/// generated codec needs.
#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) struct UnsupportedAbiStructField<'db> {
    pub(crate) ast_struct: parser::ast::AstPtr<parser::ast::Struct>,
    pub(crate) field_idx: usize,
    pub(crate) field_ty: TyId<'db>,
    pub(crate) missing: Vec<&'static str>,
}

/// How the fields of the module's `#[abi]` structs meet the requirements of
/// their generated impls.
#[derive(Debug, Default, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) struct AbiStructFieldChecks<'db> {
    /// Fields lacking a codec trait, each reported once at the field.
    pub(crate) unsupported: Vec<UnsupportedAbiStructField<'db>>,
    /// Structs whose generated impls go undiagnosed, because their fields or
    /// their recursive type are reported instead.
    pub(crate) reported_at_source: Vec<DesugaredOrigin>,
    /// Structs with a field that has no Solidity type name. Their generated
    /// `SolCompat` impl does not apply, which is only an error where a type
    /// name is needed, such as for an event field.
    pub(crate) without_sol_compat: Vec<DesugaredOrigin>,
}

#[salsa::tracked]
pub(crate) fn abi_struct_field_checks<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> AbiStructFieldChecks<'db> {
    let mut checks = AbiStructFieldChecks::default();
    for struct_ in top_mod.all_structs(db).iter().copied() {
        let HirOrigin::Desugared(origin @ DesugaredOrigin::AbiStruct(abi_origin)) =
            struct_.origin(db)
        else {
            continue;
        };
        let fields = struct_.hir_fields(db).data(db);
        // Lowering generates no impls for these and reports why.
        if GenericParamOwner::Struct(struct_)
            .params(db)
            .next()
            .is_some()
            || fields
                .iter()
                .any(|field| field.name.to_opt().is_none() || field.type_ref().to_opt().is_none())
        {
            continue;
        }
        if AdtRef::from(struct_)
            .as_adt(db)
            .recursive_cycle_through_arguments(db)
            .is_some()
        {
            checks.reported_at_source.push(origin.clone());
            continue;
        }
        let scope = struct_.scope();
        let (
            Some(sol_ty),
            Some(abi_size),
            Some(abi_span),
            Some(encode),
            Some(decode),
            Some(sol_compat),
        ) = (
            corelib::resolve_lib_type_path(db, scope, "std::abi::Sol"),
            corelib::resolve_core_trait(db, scope, &["abi", "AbiSize"]),
            corelib::resolve_core_trait(db, scope, &["abi", "AbiSpan"]),
            corelib::resolve_core_trait(db, scope, &["abi", "Encode"]),
            corelib::resolve_core_trait(db, scope, &["abi", "Decode"]),
            corelib::resolve_lib_trait_path(db, scope, "std::abi::SolCompat"),
        )
        else {
            continue;
        };
        let solve_cx = TraitSolveCx::new(db, scope);
        let unsat = |trait_, args| {
            matches!(
                is_goal_satisfiable(
                    db,
                    solve_cx,
                    trait_def::TraitInstId::new_simple(db, trait_, args),
                ),
                GoalSatisfiability::UnSat(_) | GoalSatisfiability::NeedsConfirmation { .. }
            )
        };
        let assumptions = crate::semantic::constraints_for(db, struct_.into());
        let mut reported_at_source = false;
        let mut sol_compatible = true;
        for (field_idx, field) in fields.iter().enumerate() {
            let Some(hir_ty) = field.type_ref().to_opt() else {
                continue;
            };
            let field_ty = lower_hir_ty(db, hir_ty, scope, assumptions);
            // Invalid or compile-time-only types are reported on their own.
            if field_ty.has_invalid(db)
                || field_ty.runtime_shape(db, assumptions)
                    != crate::analysis::ty::adt_def::RuntimeShape::Representable
            {
                reported_at_source = true;
                continue;
            }
            let missing: Vec<_> = [
                ("AbiSize", abi_size, vec![field_ty]),
                ("AbiSpan<Sol>", abi_span, vec![field_ty, sol_ty]),
                ("Encode<Sol>", encode, vec![field_ty, sol_ty]),
                ("Decode<Sol>", decode, vec![field_ty, sol_ty]),
            ]
            .into_iter()
            .filter(|(_, trait_, args)| unsat(*trait_, args.clone()))
            .map(|(name, ..)| name)
            .collect();
            if missing.is_empty() {
                sol_compatible &= !unsat(sol_compat, vec![field_ty]);
            } else {
                reported_at_source = true;
                checks.unsupported.push(UnsupportedAbiStructField {
                    ast_struct: abi_origin.abi_struct.clone(),
                    field_idx,
                    field_ty,
                    missing,
                });
            }
        }
        if reported_at_source {
            checks.reported_at_source.push(origin.clone());
        } else if !sol_compatible {
            checks.without_sol_compat.push(origin.clone());
        }
    }
    checks
}

/// Origins of generated ABI code whose failures are reported at the source
/// struct or msg variant instead: at its fields, or at its recursive type.
fn generated_abi_reported_at_source<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> FxHashSet<&'db DesugaredOrigin> {
    let msg_variants = top_mod.all_structs(db).iter().filter_map(|&struct_| {
        let HirOrigin::Desugared(origin @ DesugaredOrigin::Msg(_)) = struct_.origin(db) else {
            return None;
        };
        msg_selector::msg_variant_reported_at_source(db, struct_).then_some(origin)
    });
    abi_struct_field_checks(db, top_mod)
        .reported_at_source
        .iter()
        .chain(msg_variants)
        .collect()
}

/// The generated `SolCompat` impl of an `#[abi]` struct with a field that has
/// no Solidity type name does not apply, so it is not diagnosed.
fn is_inapplicable_sol_compat_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    impl_trait: crate::hir_def::ImplTrait<'db>,
) -> bool {
    matches!(
        impl_trait.origin(db),
        HirOrigin::Desugared(origin)
            if abi_struct_field_checks(db, top_mod).without_sol_compat.contains(origin)
    ) && trait_lower::lower_impl_trait(db, impl_trait).is_some_and(|implementor| {
        corelib::resolve_lib_trait_path(db, impl_trait.scope(), "std::abi::SolCompat")
            == Some(implementor.trait_def(db))
    })
}

impl ModuleAnalysisPass for BodyAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        // Check function and const bodies; contract-specific analysis is handled separately.
        let mut diags: Vec<Box<dyn DiagnosticVoucher + 'db>> = Vec::new();
        let indexed_dynamic_events = events_with_indexed_dynamic_fields(db, top_mod);
        let reported_at_source = generated_abi_reported_at_source(db, top_mod);
        let keep = |origin: &DesugaredOrigin| !reported_at_source.contains(origin);
        for func in top_mod
            .all_funcs(db)
            .iter()
            // Generated ABI body failures are diagnosed once at their source declarations.
            .filter(|func| match func.origin(db) {
                HirOrigin::Desugared(origin @ DesugaredOrigin::Event(event)) => {
                    !indexed_dynamic_events.contains(event) && keep(origin)
                }
                HirOrigin::Desugared(origin) => keep(origin),
                _ => true,
            })
        {
            let (body_diags, _) = ty_check::check_func_body(db, *func);
            diags.extend(body_diags.iter().map(|diag| diag.to_voucher()));
        }

        diags.extend(
            top_mod
                .all_items(db)
                .iter()
                .filter_map(|item| crate::hir_def::WhereClauseOwner::from_item_opt(*item))
                .flat_map(|owner| ty_check::check_where_const_predicates(db, owner))
                .map(|diag| diag.to_voucher()),
        );

        diags.extend(
            ty_check::check_declared_type_requirements(db, top_mod)
                .iter()
                .map(|diag| diag.to_voucher()),
        );

        diags.extend(
            top_mod
                .all_items(db)
                .iter()
                .filter_map(|item| match item {
                    ItemKind::Const(const_) => Some(*const_),
                    _ => None,
                })
                .flat_map(|const_| {
                    ty_check::check_const_body(db, const_)
                        .0
                        .iter()
                        .chain(ty_check::check_const_value(db, const_))
                })
                .map(|diag| diag.to_voucher()),
        );

        diags.extend(
            top_mod
                .all_items(db)
                .iter()
                .filter_map(|item| match item {
                    ItemKind::Mod(mod_) if mod_.generate_body_item(db).is_some() => Some(*mod_),
                    _ => None,
                })
                .flat_map(|mod_| ty_check::check_mod_generate_body(db, mod_).0.iter())
                .map(|diag| diag.to_voucher()),
        );

        diags.extend(
            top_mod
                .all_impl_traits(db)
                .iter()
                .filter(|impl_trait| {
                    !impl_trait.is_pending_derive(db)
                        && match impl_trait.origin(db) {
                            HirOrigin::Desugared(origin) => {
                                keep(origin)
                                    && !is_inapplicable_sol_compat_impl(db, top_mod, **impl_trait)
                            }
                            _ => true,
                        }
                })
                .flat_map(|impl_trait| ty_check::check_impl_trait_const_bodies(db, *impl_trait))
                .map(|diag| diag.to_voucher()),
        );

        diags.extend(
            top_mod
                .all_traits(db)
                .iter()
                .flat_map(|trait_| ty_check::check_trait_const_default_bodies(db, *trait_))
                .map(|diag| diag.to_voucher()),
        );

        diags.extend(
            top_mod
                .all_items(db)
                .iter()
                .filter_map(|item| GenericParamOwner::from_item_opt(*item))
                .flat_map(|owner| ty_check::check_generic_default_bodies(db, owner))
                .map(|diag| diag.to_voucher()),
        );

        diags.extend(
            top_mod
                .all_static_asserts(db)
                .iter()
                .flat_map(|assert_| ty_check::check_static_assert(db, *assert_).iter())
                .map(|diag| diag.to_voucher()),
        );

        // Associated const bodies in inherent impl blocks live inside the impl
        // rather than as standalone items, so check them here. A value/declared-type
        // mismatch surfaces as a plain `TypeMismatch`, same as a top-level `const`.
        // (Trait impl consts are not included: desugared `#[event]`/`#[error]`
        // impls rely on cascaded body errors being suppressed.)
        for &impl_ in top_mod.all_impls(db) {
            // Consts on generic impls have legitimately parametric values
            // (e.g. `256 / BITS`), validated per instantiation; only flag a
            // non-evaluable body, not a type-level result.
            let policy = if collect_generic_params(db, impl_.into())
                .params(db)
                .is_empty()
            {
                ConstUsePolicy::RequireValue
            } else {
                ConstUsePolicy::AllowDependent
            };
            for c in impl_.assoc_consts(db) {
                let (Some(body), Some(expected_ty)) = (c.value_body(db), c.ty(db)) else {
                    continue;
                };
                let expected_ty = if c.hir_ty(db).is_some_and(|hir_ty| {
                    ty_check::written_type_bounds(db, impl_.into()).is_ill_formed(hir_ty)
                }) {
                    TyId::invalid(db, InvalidCause::Other)
                } else {
                    expected_ty
                };
                let (body_diags, _) = ty_check::check_anon_const_body(db, body, expected_ty);
                diags.extend(body_diags.iter().map(|diag| diag.to_voucher()));
                // CTFE-validate the value, but only when it type-checks cleanly
                // (otherwise the type error is the real diagnostic).
                if body_diags.is_empty() {
                    diags.extend(
                        ty_check::const_body_ctfe_diags(db, body, expected_ty, policy)
                            .iter()
                            .map(|diag| diag.to_voucher()),
                    );
                }
            }
        }

        diags
    }
}

/// An analysis pass for contract definitions.
/// This pass handles all contract-specific analysis:
/// - Contract field type validation
/// - Contract effects validation
/// - Recv blocks validation
pub struct ContractAnalysisPass {}

impl ModuleAnalysisPass for ContractAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let mut diags: Vec<Box<dyn DiagnosticVoucher + 'db>> = vec![];

        for &contract in top_mod.all_contracts(db) {
            // 1. Validate contract field types
            diags.extend(contract.diags(db).into_iter().map(|d| d.to_voucher()));

            // 2. Validate contract-level effects (`contract Foo uses (ctx: Ctx)`).
            let assumptions = PredicateListId::empty_list(db);
            let root_effect_ty =
                match provider::required_root(db, ty_check::EffectParamSite::Contract(contract)) {
                    Ok(root) => root,
                    Err(reason) => {
                        diags.push(Box::new(BodyDiag::RootUnavailable {
                            primary: contract.span().into(),
                            reason,
                        }));
                        continue;
                    }
                };
            for (idx, effect) in contract.effects(db).data(db).iter().enumerate() {
                // A contract has no mode.
                if effect.mode == crate::hir_def::ModeMarker::MaybeMut {
                    diags.push(Box::new(BodyDiag::MaybeMutWithoutMode {
                        primary: contract.span().effects().param_idx(idx).into(),
                    }) as _);
                }
                let Some(key_ty) = effect.key_ty.to_opt() else {
                    continue;
                };

                // Its bounds are reported with the contract's written types.
                if EffectParamOwner::Contract(contract).key_is_ill_formed(db, key_ty) {
                    continue;
                }
                let key = resolve_effect_key(db, key_ty, contract.scope(), assumptions);
                if let Some(diag) = ty_check::effect_key_wf_diag(
                    db,
                    EffectParamOwner::Contract(contract),
                    idx,
                    key_ty,
                    &key,
                    (
                        contract.scope(),
                        TraitSolveCx::new(db, contract.scope()).with_assumptions(assumptions),
                    ),
                    |diag| diags.push(diag.to_voucher()),
                ) {
                    diags.push(diag.to_voucher());
                    continue;
                }
                match key {
                    ResolvedEffectKey::Trait(schema) => {
                        let trait_req =
                            instantiate_trait_self(db, schema.into_trait_inst(db), root_effect_ty);
                        if !matches!(
                            is_goal_satisfiable(
                                db,
                                TraitSolveCx::new(db, contract.scope())
                                    .with_assumptions(assumptions),
                                trait_req
                            ),
                            GoalSatisfiability::Satisfied(_)
                                | GoalSatisfiability::PendingDependency(_)
                        ) {
                            diags.push(Box::new(BodyDiag::ContractRootEffectTraitNotImplemented {
                                owner: EffectParamOwner::Contract(contract),

                                idx,
                                root_ty: root_effect_ty,
                                trait_req,
                            }) as _);
                        }
                    }
                    ResolvedEffectKey::Type(schema) => {
                        let given = normalize::normalize_ty(
                            db,
                            schema.carrier,
                            contract.scope(),
                            assumptions,
                        );
                        if given != root_effect_ty {
                            diags.push(Box::new(BodyDiag::ContractRootEffectTypeMismatch {
                                owner: EffectParamOwner::Contract(contract),
                                key: key_ty,
                                idx,
                                given,
                            }) as _);
                        }
                    }
                    ResolvedEffectKey::Row(_) => {
                        diags.push(Box::new(BodyDiag::InvalidEffectKey {
                            owner: EffectParamOwner::Contract(contract),
                            key: key_ty,
                            idx,
                        }) as _);
                    }
                    ResolvedEffectKey::AmbiguousRow(candidates) => {
                        diags.push(Box::new(BodyDiag::AmbiguousEffectRow {
                            owner: EffectParamOwner::Contract(contract),
                            key: key_ty,
                            idx,
                            candidates,
                        }) as _);
                    }
                    ResolvedEffectKey::Invalid | ResolvedEffectKey::Other => {
                        diags.extend(
                            ty_check::invalid_effect_key_diags(
                                db,
                                EffectParamOwner::Contract(contract),
                                idx,
                                key_ty,
                                contract.scope(),
                                assumptions,
                            )
                            .iter()
                            .map(|diag| diag.to_voucher()),
                        );
                    }
                }
            }

            // A contract's, its `init`'s and each arm's `uses` bind each
            // name once.
            let span = contract.span();
            let lists = [(contract.effects(db), span.clone().effects())]
                .into_iter()
                .chain(
                    contract
                        .init(db)
                        .map(|init| (init.effects(db), span.clone().init_block().effects())),
                )
                .chain(contract.recvs(db).data(db).iter().enumerate().flat_map(
                    |(recv_idx, recv)| {
                        let span = span.clone();
                        recv.arms
                            .data(db)
                            .iter()
                            .enumerate()
                            .map(move |(arm_idx, arm)| {
                                (
                                    arm.effects,
                                    span.clone().recv(recv_idx).arms().arm(arm_idx).effects(),
                                )
                            })
                    },
                ));
            for (effects, list_span) in lists {
                let names: Vec<_> = effects
                    .data(db)
                    .iter()
                    .map(|effect| effect.binding_name(db))
                    .collect();
                for (idx, name) in names.iter().enumerate() {
                    if let Some(name) = *name
                        && let Some(first) =
                            names[..idx].iter().position(|other| *other == Some(name))
                    {
                        diags.push(Box::new(TyLowerDiag::EffectNameBoundTwice {
                            span: list_span.clone().param_idx(idx).into(),
                            first: list_span.clone().param_idx(first).into(),
                            name,
                        }) as _);
                    }
                }
            }

            // 3. Validate recv blocks
            diags.extend(
                ty_check::check_contract_recv_blocks(db, contract)
                    .iter()
                    .map(|diag| diag.to_voucher()),
            );

            diags.extend(
                ty_check::check_contract_field_address_spaces(db, contract)
                    .iter()
                    .map(|diag| diag.to_voucher()),
            );

            diags.extend(
                ty_check::check_contract_field_slots(db, contract)
                    .iter()
                    .map(|diag| diag.to_voucher()),
            );

            diags.extend(
                ty_check::check_contract_immutable_fields_initialized(db, contract)
                    .iter()
                    .map(|diag| diag.to_voucher()),
            );

            if contract.init(db).is_some() {
                let (body_diags, _) = ty_check::check_contract_init_body(db, contract);
                diags.extend(body_diags.iter().map(|diag| diag.to_voucher()));
            }

            let recvs = contract.recvs(db);
            for (recv_idx, recv) in recvs.data(db).iter().enumerate() {
                diags.extend(
                    ty_check::check_contract_recv_block(db, contract, recv_idx as u32)
                        .iter()
                        .map(|diag| diag.to_voucher()),
                );

                for (arm_idx, _) in recv.arms.data(db).iter().enumerate() {
                    let (body_diags, _) = ty_check::check_contract_recv_arm_body(
                        db,
                        contract,
                        recv_idx as u32,
                        arm_idx as u32,
                    );
                    diags.extend(body_diags.iter().map(|diag| diag.to_voucher()));
                }
            }
        }

        diags
    }
}

/// The type contracts take their EVM capabilities from: the `RootEffect` of
/// `std::evm::EvmTarget`, whatever the compilation target.
#[salsa::tracked(returns(copy))]
pub fn resolve_contract_root_effect_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    let target = db.compilation_settings().target(db);
    if target != Target::Evm {
        return None;
    }
    resolve_target_root_provider_ty(db, target, scope, assumptions)
}

/// The type entries take their target capabilities from, resolved via the
/// data-driven target root provider registry (`std::native::Host`,
/// `std::wasm::Host`, `std::gpu::Host`, or `std::evm::EvmTarget::RootEffect`).
pub fn resolve_func_root_effect_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    resolve_target_root_provider_ty(db, db.compilation_settings().target(db), scope, assumptions)
}

/// The compile-time root capability provider supplied to `const ... uses (...)`
/// items: `core::reflect::CompileTime`.
pub fn resolve_const_root_effect_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    _assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    resolve_registered_item_ty(db, scope, CONST_ROOT_SPEC)
}

/// `inst`, an effect key, as the predicate `self_ty` provides. A key leaves
/// its `Self`, the provider, open, and a default naming `Self` names it as the
/// trait's own `Self`, which `self_ty` replaces too.
pub(crate) fn instantiate_trait_self<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: trait_def::TraitInstId<'db>,
    self_ty: TyId<'db>,
) -> trait_def::TraitInstId<'db> {
    struct TraitSelf<'db> {
        trait_self: TyId<'db>,
        self_ty: TyId<'db>,
    }
    impl<'db> TyFolder<'db> for TraitSelf<'db> {
        fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
            if ty == self.trait_self {
                self.self_ty
            } else {
                ty.super_fold_with(db, self)
            }
        }
    }
    let trait_self = inst.def(db).self_param(db);
    inst.fold_with(
        db,
        &mut TraitSelf {
            trait_self,
            self_ty,
        },
    )
    .with_self_ty(db, self_ty)
}

/// An analysis pass for trait definitions.
pub struct TraitAnalysisPass {}

impl ModuleAnalysisPass for TraitAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let mut diags = vec![];
        let mut cycle_participants = FxHashSet::<Trait<'db>>::default();

        for hir_trait in top_mod.all_traits(db) {
            let trait_ = *hir_trait;
            if !cycle_participants.contains(&trait_)
                && let Some(cycle) = super_trait_cycle(db, trait_)
            {
                diags.push(Box::new(TraitLowerDiag::CyclicSuperTraits(cycle.clone())) as _);
                cycle_participants.extend(cycle.iter());
            }
            diags.extend(hir_trait.diags(db).into_iter().map(|d| d.to_voucher()))
        }
        diags
    }
}

pub struct ImplAnalysisPass {}

impl ModuleAnalysisPass for ImplAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        top_mod
            .all_impls(db)
            .iter()
            .flat_map(|impl_| impl_.diags(db))
            .map(|diag| diag.to_voucher())
            .collect()
    }
}

/// An analysis pass for `ImplTrait'.
pub struct ImplTraitAnalysisPass {}

impl ModuleAnalysisPass for ImplTraitAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let reported_at_source = generated_abi_reported_at_source(db, top_mod);
        top_mod
            .all_impl_traits(db)
            .iter()
            .filter(|&&impl_trait| reports_impl_trait(db, top_mod, &reported_at_source, impl_trait))
            .flat_map(|impl_trait| {
                let row_diags = if impl_trait.is_pending_derive(db) {
                    Vec::new()
                } else {
                    ty_check::check_impl_trait_row_effect_keys(db, *impl_trait)
                };
                impl_trait
                    .diags(db)
                    .into_iter()
                    .map(|diag| diag.to_voucher())
                    .chain(row_diags.into_iter().map(|diag| diag.to_voucher()))
            })
            .collect()
    }
}

/// Whether an impl's own diagnostics are reported: a generated ABI impl's
/// failures are reported once at its source declaration.
fn reports_impl_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    reported_at_source: &FxHashSet<&'db DesugaredOrigin>,
    impl_trait: crate::hir_def::ImplTrait<'db>,
) -> bool {
    match impl_trait.origin(db) {
        HirOrigin::Desugared(origin) => {
            !reported_at_source.contains(origin)
                && !is_inapplicable_sol_compat_impl(db, top_mod, impl_trait)
        }
        _ => true,
    }
}

/// An analysis pass for the bounds of the types each item writes outside its
/// bodies (`written_type_bounds`). No site that writes a type checks its
/// bounds, so none can forget to; a body's are checked with the body.
pub struct WrittenTypeBoundsPass {}

impl ModuleAnalysisPass for WrittenTypeBoundsPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let reported_at_source = generated_abi_reported_at_source(db, top_mod);
        top_mod
            .all_items(db)
            .iter()
            .filter(|item| match item {
                ItemKind::ImplTrait(impl_trait) => {
                    reports_impl_trait(db, top_mod, &reported_at_source, *impl_trait)
                }
                _ => true,
            })
            .flat_map(|&item| &ty_check::written_type_bounds(db, item).diags)
            .map(|diag| diag.to_voucher())
            .collect()
    }
}

/// An analysis pass for function definitions.
pub struct FuncAnalysisPass {}

impl ModuleAnalysisPass for FuncAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        // Function diagnostics are handled here; contract-specific diagnostics are separate.
        top_mod
            .all_funcs(db)
            .iter()
            .flat_map(|func| func.diags(db))
            .map(|diag| diag.to_voucher())
            .collect()
    }
}

/// An analysis pass for type aliases.
pub struct TypeAliasAnalysisPass {}

/// This function implements analysis for the type alias definition.
/// The analysis includes the following:
/// - Check if the type alias is not recursive.
/// - Check if the type in the type alias is well-formed.
///
/// NOTE: This function doesn't check the satisfiability of the type since our
/// type system treats the alias as kind of macro, meaning type alias isn't
/// included in the type system. Satisfiability is checked where the type alias
/// is used.
impl ModuleAnalysisPass for TypeAliasAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let mut diags = vec![];
        let mut cycle_participants = FxHashSet::<TypeAlias>::default();

        for &alias in top_mod.all_type_aliases(db) {
            if cycle_participants.contains(&alias) {
                continue;
            }

            let ta = lower_type_alias(db, alias);
            let ty = ta.alias_to(db).instantiate_identity();
            if let TyData::Invalid(InvalidCause::AliasCycle(cycle)) = ty.data(db) {
                if let Some(diag) = ty.emit_diag(db, alias.span().ty().into()) {
                    diags.push(diag.to_voucher());
                }
                cycle_participants.extend(cycle.iter());
            } else {
                // Delegate to semantic alias diagnostics
                diags.extend(alias.diags(db).into_iter().map(|d| Box::new(d) as _));
            }
        }
        diags
    }
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;
    use common::indexmap::IndexMap;

    use super::{
        PredicateListId, TraitSolveCx, adt_def::AdtRef, copy_goal_has_possible_impl,
        corelib::resolve_core_trait, trait_def::TraitInstId, ty_def::TyId, ty_is_copy,
    };
    use crate::{hir_def::ItemKind, test_db::HirAnalysisTestDb};

    fn named_struct_ty<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: crate::hir_def::TopLevelMod<'db>,
        name: &str,
    ) -> TyId<'db> {
        let struct_ = top_mod
            .children_non_nested(db)
            .find_map(|item| match item {
                ItemKind::Struct(struct_)
                    if struct_
                        .name(db)
                        .to_opt()
                        .is_some_and(|ident| ident.data(db) == name) =>
                {
                    Some(struct_)
                }
                _ => None,
            })
            .unwrap_or_else(|| panic!("missing `{name}` struct"));
        TyId::adt(db, AdtRef::from(struct_).as_adt(db))
    }

    #[test]
    fn copy_prefilter_rejects_concrete_noncopy_struct() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("copy_prefilter_rejects_concrete_noncopy_struct.fe"),
            r#"
struct Plain {
    value: u256,
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let copy_trait = resolve_core_trait(&db, top_mod.scope(), &["marker", "Copy"])
            .expect("missing Copy trait");
        let plain = named_struct_ty(&db, top_mod, "Plain");
        let copy_plain = TraitInstId::new(
            &db,
            copy_trait,
            vec![plain],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let assumptions = PredicateListId::empty_list(&db);
        let solve_cx = TraitSolveCx::new(&db, top_mod.scope()).with_assumptions(assumptions);

        assert!(!copy_goal_has_possible_impl(&db, solve_cx, copy_plain));
        assert!(!ty_is_copy(&db, top_mod.scope(), plain, assumptions));
    }

    #[test]
    fn copy_prefilter_preserves_explicit_copy_struct() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("copy_prefilter_preserves_explicit_copy_struct.fe"),
            r#"
struct Explicit {
    value: u256,
}

impl Copy for Explicit {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let copy_trait = resolve_core_trait(&db, top_mod.scope(), &["marker", "Copy"])
            .expect("missing Copy trait");
        let explicit = named_struct_ty(&db, top_mod, "Explicit");
        let copy_explicit = TraitInstId::new(
            &db,
            copy_trait,
            vec![explicit],
            IndexMap::new(),
            crate::hir_def::ModeMarker::None,
        );
        let assumptions = PredicateListId::empty_list(&db);
        let solve_cx = TraitSolveCx::new(&db, top_mod.scope()).with_assumptions(assumptions);

        assert!(copy_goal_has_possible_impl(&db, solve_cx, copy_explicit));
        assert!(ty_is_copy(&db, top_mod.scope(), explicit, assumptions));
    }
}
