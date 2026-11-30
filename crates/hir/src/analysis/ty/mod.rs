use crate::analysis::name_resolution::Tier;
use crate::analysis::ty::diagnostics::BodyDiag;
use crate::analysis::ty::effects::{ResolvedEffectKey, resolve_effect_key};
use crate::analysis::ty::trait_resolution::{
    GoalSatisfiability, PredicateListId, TraitSolveCx, goal_holds, is_goal_satisfiable,
};
use crate::analysis::ty::ty_check::EffectParamOwner;
use crate::core::adt_lower::lower_adt;
use crate::core::hir_def::{
    GenericParamOwner, HirIngot, IdentId, ItemKind, TopLevelMod, Trait, TypeAlias,
    scope_graph::{ScopeGraph, ScopeId},
};
use adt_def::{AdtDef, AdtRef};
use common::compilation::Target;
use common::ingot::Ingot;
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
pub mod corelib;
pub mod effects;
pub mod evidence;
pub mod msg_selector;

pub mod decision_tree;
pub mod diagnostics;
pub mod drop_glue;
pub mod fold;
pub(crate) mod generic_defaults;

pub(crate) mod method_cmp;
pub mod method_table;
pub mod normalize;
pub mod pattern_analysis;
pub mod pattern_ir;
pub mod pattern_types;
pub mod provider;
pub(crate) mod route_text;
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
pub use provider::{
    AddressSpace, ProviderKind, ProviderSemantics, RootProviderRegistration, RootProviderScope,
    RootProviderSiteKind, provider_semantics, registered_root_providers,
};

const EVM_TARGET_TY_PATH: &str = "std::evm::EvmTarget";
const NATIVE_ROOT_EFFECT_TY_PATH: &str = "std::native::Host";
const WASM_ROOT_EFFECT_TY_PATH: &str = "std::wasm::Host";

/// The types of the fields before a projected field, in declaration order,
/// as the tree that `core::ops::Field` documents: `()` for none, `(A,)` for
/// one, and `(L, R)` for the fields of `L` followed by those of `R`. Two or
/// more fields split where the tree of the first fields is also the tree
/// that a later field of the same record has before it, so that the trees
/// of a record's fields share their subtrees: after `n - p` fields, where
/// `p` is the largest power of two dividing `n`, or in halves when `n` is a
/// power of two. The depth grows with the logarithm of the field count.
pub fn fields_before_ty<'db>(db: &'db dyn HirAnalysisDb, tys: &[TyId<'db>]) -> TyId<'db> {
    match tys {
        [] => TyId::unit(db),
        [ty] => TyId::tuple_with_elems(db, &[*ty]),
        _ => {
            let split = field_tree_split(tys.len());
            let left = fields_before_ty(db, &tys[..split]);
            let right = fields_before_ty(db, &tys[split..]);
            TyId::tuple_with_elems(db, &[left, right])
        }
    }
}

pub(crate) fn field_tree_split(n: usize) -> usize {
    debug_assert!(n >= 2);
    let low = 1 << n.trailing_zeros();
    if low == n { n / 2 } else { n - low }
}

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

/// Whether a value of `ty` is copied. Every implementation counts: a
/// generated implementation of `Copy`, or one that would make a written
/// implementation apply to more types, is refused where it is requested (see
/// `presence_decision`), so none changes the answer for a type written in the
/// package.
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
    if ty == TyId::unit(db) || ty.is_bool(db) || ty.is_integral(db) || ty.as_ptr(db).is_some() {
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
    {
        return true;
    }
    corelib::presence_trait(db, scope, "core::marker::Snapshot").is_some_and(|snapshot| {
        goal_holds(
            db,
            TraitSolveCx::new(db, scope, Tier::All).with_assumptions(assumptions),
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
    let state_index = corelib::presence_trait(db, scope, "core::ops::StateIndex")?;
    let inst = trait_def::TraitInstId::new_simple(db, state_index, vec![ty]);
    if !goal_holds(
        db,
        TraitSolveCx::new(db, scope, Tier::All).with_assumptions(assumptions),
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

/// The type whose fields `h.f` names for an `h: ty` that has no visible
/// field `f`: `<ty as core::ops::Project>::Target`, when `ty` implements it.
pub fn project_target_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    let ty = normalize::normalize_ty(db, ty, scope, assumptions);
    let project = corelib::resolve_core_trait(db, scope, &["ops", "Project"])?;
    let inst = trait_def::TraitInstId::new_simple(db, project, vec![ty]);
    if !goal_holds(
        db,
        TraitSolveCx::new(db, scope, Tier::All).with_assumptions(assumptions),
        inst,
    ) {
        return None;
    }
    let target = inst
        .trait_ref(db)
        .project_assoc_ty(db, IdentId::new(db, "Target".to_string()))?;
    Some(normalize::normalize_ty(db, target, scope, assumptions))
}

#[salsa::tracked(returns(copy))]
fn ty_is_copy_query<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
) -> bool {
    let Some(copy_trait) = corelib::presence_trait(db, scope, "core::marker::Copy") else {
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
    let solve_cx = TraitSolveCx::new(db, scope, Tier::All).with_assumptions(assumptions);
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
    let Some(self_base) = concrete_copy_candidate_base(db, inst.self_ty(db)) else {
        return true;
    };

    let trait_def = inst.def(db);
    let (primary, secondary) = solve_cx.search_ingots_for_trait_inst(db, inst);
    [Some(primary), secondary]
        .into_iter()
        .flatten()
        .any(|ingot| {
            impls_for_trait_def(db, ingot, trait_def, solve_cx.table_tier(db, ingot))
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
        TyData::AssocTy(_) | TyData::QualifiedTy(_) => None,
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
            TyData::AssocTy(_) | TyData::QualifiedTy(_)
        )
    {
        return true;
    }
    impl_base == target_base
}

pub(crate) fn adt_cycle_diagnostic<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
) -> Option<TyLowerDiag<'db>> {
    // An `#[abi]` struct's ABI type holds its fields' wherever their
    // values keep them.
    let cycle = match adt.adt_ref(db) {
        AdtRef::Struct(struct_)
            if matches!(
                struct_.origin(db),
                HirOrigin::Desugared(DesugaredOrigin::AbiStruct(_))
            ) =>
        {
            adt.recursive_cycle_through_arguments(db)
        }
        _ => adt.recursive_cycle(db),
    };
    if let Some(cycle) = cycle {
        Some(TyLowerDiag::RecursiveType(cycle))
    } else {
        ingot_growing_cycles(db, adt.ingot(db))
            .cycles
            .get(&adt)
            .map(|cycle| TyLowerDiag::GrowingRecursiveType(cycle.clone()))
    }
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

        for adt_ref in adts {
            diags.extend(adt_ref.diags(db).into_iter().map(|d| d.to_voucher()));
            let adt = lower_adt(db, adt_ref);
            if cycle_participants.contains(&adt) {
                continue;
            }
            if let Some(diagnostic) = adt_cycle_diagnostic(db, adt) {
                if let TyLowerDiag::RecursiveType(cycle) = &diagnostic {
                    cycle_participants.extend(cycle.iter().map(|m| m.adt));
                }
                diags.push(Box::new(diagnostic) as _);
            }
        }
        diags
    }
}

/// Reports the diagnostics of every module's `with` declaration. The frame of
/// a module is built by `ty_check::module_with`.
pub struct ModuleWithAnalysisPass {}

impl ModuleAnalysisPass for ModuleWithAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        std::iter::once(top_mod.scope())
            .chain(top_mod.all_mods(db).iter().map(|module| module.scope()))
            .flat_map(|module| ty_check::module_with::module_with_check(db, module).iter())
            .map(|diag| diag.to_voucher())
            .collect()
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
            .chain(local_implementation_name_conflicts(db, top_mod))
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
        /// The names of named trait implementations.
        Impl,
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

                // Only a named implementation has a name here.
                ItemKind::ImplTrait(_) => Domain::Impl,

                ItemKind::TopMod(_)
                | ItemKind::StaticAssert(_)
                | ItemKind::With(_)
                | ItemKind::Use(_)
                | ItemKind::Impl(_)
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

/// Two named implementations with one name in one block of a body: the
/// declaration rule of the implementation-name domain, which `walk` checks
/// for module scopes, applied to the scopes of bodies.
fn local_implementation_name_conflicts<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> Vec<DefConflictError<'db>> {
    let mut defs = common::indexmap::IndexMap::<
        (ScopeId<'db>, IdentId<'db>),
        SmallVec<[ItemKind<'db>; 2]>,
    >::default();
    for item in top_mod.all_items(db) {
        if !matches!(item, ItemKind::ImplTrait(_)) {
            continue;
        }
        let (Some(name), Some(parent)) = (item.name(db), item.scope().parent(db)) else {
            continue;
        };
        if matches!(
            parent,
            ScopeId::Item(ItemKind::Mod(_) | ItemKind::TopMod(_))
        ) {
            continue;
        }
        defs.entry((parent, name)).or_default().push(*item);
    }
    defs.into_iter()
        .map(|(_, items)| items)
        .filter(|items| items.len() > 1)
        .map(DefConflictError)
        .collect()
}

pub struct BodyAnalysisPass {}

/// The ABI traits of `ty` that an `#[event]` data field needs, which the
/// event provider's output requires of it and `ty` does not implement:
/// `AbiSize` and `Encode<Sol>`, from `push_record_field` and
/// `abi_field_head_size` in `std/src/derive`.
pub(crate) fn missing_event_field_traits<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> Vec<&'static str> {
    if ty.has_invalid(db) {
        return Vec::new();
    }
    let (Some(sol_ty), Some(abi_size), Some(encode)) = (
        corelib::resolve_lib_type_path(db, scope, "std::abi::Sol"),
        corelib::resolve_core_trait(db, scope, &["abi", "AbiSize"]),
        corelib::resolve_core_trait(db, scope, &["abi", "Encode"]),
    ) else {
        return Vec::new();
    };
    let solve_cx = TraitSolveCx::new(db, scope, Tier::All).with_assumptions(assumptions);
    [
        ("AbiSize", abi_size, vec![ty]),
        ("Encode<Sol>", encode, vec![ty, sol_ty]),
    ]
    .into_iter()
    .filter(|(_, trait_, args)| {
        matches!(
            is_goal_satisfiable(
                db,
                solve_cx,
                trait_def::TraitInstId::new_simple(db, *trait_, args.clone()),
            ),
            GoalSatisfiability::UnSat(_) | GoalSatisfiability::NeedsConfirmation { .. }
        )
    })
    .map(|(name, ..)| name)
    .collect()
}

/// Whether `ty`, the type of an `#[indexed]` event field, has to implement
/// `TopicValue` and does not: the event provider's output calls `as_topic` on
/// the field. Dynamic and composite types are refused for their own reason
/// and never reach the provider, so they are not judged here.
pub(crate) fn indexed_field_lacks_topic_value<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    ty: TyId<'db>,
) -> bool {
    if ty.has_invalid(db)
        || abi_ty::is_dynamic_event_ty(db, ty)
        || abi_ty::is_composite_event_ty(db, ty)
    {
        return false;
    }
    let Some(topic_value) = corelib::resolve_lib_trait_path(db, scope, "std::evm::TopicValue")
    else {
        return false;
    };
    let solve_cx = TraitSolveCx::new(db, scope, Tier::All).with_assumptions(assumptions);
    matches!(
        is_goal_satisfiable(
            db,
            solve_cx,
            trait_def::TraitInstId::new_simple(db, topic_value, vec![ty]),
        ),
        GoalSatisfiability::UnSat(_) | GoalSatisfiability::NeedsConfirmation { .. }
    )
}

/// The `#[event]` structs of the module with a field that the event
/// provider's output cannot handle: an indexed field that has no topic form
/// (dynamic, composite, or without `TopicValue`), or a data field without the
/// ABI traits the provider needs. Each is reported at the field.
#[salsa::tracked(returns(ref))]
fn events_with_unsupported_fields<'db>(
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
            field.type_ref().to_opt().is_some_and(|field_ty| {
                let field_ty = lower_hir_ty(db, field_ty, event_struct.scope(), assumptions);
                if field.is_event_indexed {
                    abi_ty::is_dynamic_event_ty(db, field_ty)
                        || abi_ty::is_composite_event_ty(db, field_ty)
                        || indexed_field_lacks_topic_value(
                            db,
                            event_struct.scope(),
                            assumptions,
                            field_ty,
                        )
                } else {
                    !missing_event_field_traits(db, event_struct.scope(), assumptions, field_ty)
                        .is_empty()
                }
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
        let solve_cx = TraitSolveCx::new(db, scope, Tier::All);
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
            // Invalid types are reported on their own.
            if field_ty.has_invalid(db) {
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

/// The ordinary checker reports these failures at the declaration or field.
/// The driver can leave its codec requests unprepared until the source is valid.
pub fn abi_short_form_has_authored_errors<'db>(
    db: &'db dyn HirAnalysisDb,
    request: crate::hir_def::ImplTrait<'db>,
) -> bool {
    let HirOrigin::Desugared(
        origin @ (DesugaredOrigin::AbiStruct(_)
        | DesugaredOrigin::Msg(_)
        | DesugaredOrigin::Event(_)),
    ) = request.origin(db)
    else {
        return false;
    };
    generated_abi_reported_at_source(db, request.top_mod(db), AbiFieldCheck::CodecAdmission)
        .contains(origin)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
enum AbiFieldCheck {
    CodecAdmission,
    Diagnostics,
}

/// Origins of generated ABI code whose failures are reported at the source
/// struct or msg variant instead: at its fields, or at its recursive type.
/// This is the module's part of `abi_short_form_exclusions`.
#[salsa::tracked(returns(ref))]
fn generated_abi_reported_at_source<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    check: AbiFieldCheck,
) -> FxHashSet<DesugaredOrigin> {
    abi_short_form_exclusions(db, top_mod.ingot(db), check)
        .iter()
        .filter(|exclusion| exclusion.top_mod == top_mod)
        .map(|exclusion| exclusion.origin.clone())
        .collect()
}

/// The origins in `top_mod` that a short-form request must not run its
/// provider for, before containment is considered: the structs, msg variants
/// and events with a field reported at the source.
#[salsa::tracked(returns(ref))]
fn directly_reported_at_source<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    check: AbiFieldCheck,
) -> FxHashSet<DesugaredOrigin> {
    let msg_variants = top_mod.all_structs(db).iter().filter_map(|&struct_| {
        let HirOrigin::Desugared(origin @ DesugaredOrigin::Msg(_)) = struct_.origin(db) else {
            return None;
        };
        msg_selector::msg_variant_reported_at_source(db, struct_, check).then_some(origin)
    });
    let invalid_events = events_with_unsupported_fields(db, top_mod)
        .iter()
        .cloned()
        .map(DesugaredOrigin::Event);
    abi_struct_field_checks(db, top_mod)
        .reported_at_source
        .iter()
        .chain(msg_variants)
        .cloned()
        .chain(invalid_events)
        .collect()
}

/// A short-form request that `abi_short_form_exclusions` excludes.
#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
struct ShortFormExclusion<'db> {
    top_mod: TopLevelMod<'db>,
    origin: DesugaredOrigin,
}

/// The short-form requests of an ingot (`#[abi]` structs, msg variants and
/// events) whose provider must not run, each with its module: the ones with
/// a field reported at the source, and the ones that contain such a request's
/// target in a field type, however deeply. In the input view a declared
/// header counts as an implementor, so the field check alone admits a struct
/// whose field type is excluded; its provider's output would then fail
/// inside `std/src/derive`, away from the user's code.
#[salsa::tracked(returns(ref))]
fn abi_short_form_exclusions<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    check: AbiFieldCheck,
) -> Vec<ShortFormExclusion<'db>> {
    let mut excluded: FxHashSet<(TopLevelMod<'db>, DesugaredOrigin)> = FxHashSet::default();
    // The requests not yet excluded, with the structs their fields mention.
    let mut pending = Vec::new();
    for &top_mod in ingot.all_modules(db) {
        excluded.extend(
            directly_reported_at_source(db, top_mod, check)
                .iter()
                .map(|origin| (top_mod, origin.clone())),
        );
        for &struct_ in top_mod.all_structs(db) {
            let HirOrigin::Desugared(
                origin @ (DesugaredOrigin::AbiStruct(_)
                | DesugaredOrigin::Msg(_)
                | DesugaredOrigin::Event(_)),
            ) = struct_.origin(db)
            else {
                continue;
            };
            if excluded.contains(&(top_mod, origin.clone())) {
                continue;
            }
            let contained = structs_in_fields(db, struct_);
            if !contained.is_empty() {
                pending.push((top_mod, origin.clone(), contained));
            }
        }
    }
    loop {
        let (hit, rest): (Vec<_>, Vec<_>) = pending.into_iter().partition(|(_, _, contained)| {
            contained.iter().any(|inner| {
                matches!(
                    inner.origin(db),
                    HirOrigin::Desugared(inner_origin)
                        if excluded.contains(&(inner.top_mod(db), inner_origin.clone()))
                )
            })
        });
        if hit.is_empty() {
            break;
        }
        excluded.extend(
            hit.into_iter()
                .map(|(top_mod, origin, _)| (top_mod, origin)),
        );
        pending = rest;
    }
    excluded
        .into_iter()
        .map(|(top_mod, origin)| ShortFormExclusion { top_mod, origin })
        .collect()
}

/// The structs that the field types of `struct_` mention.
fn structs_in_fields<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: crate::hir_def::Struct<'db>,
) -> Vec<crate::hir_def::Struct<'db>> {
    struct Collector<'db> {
        db: &'db dyn HirAnalysisDb,
        structs: Vec<crate::hir_def::Struct<'db>>,
    }
    impl<'db> visitor::TyVisitor<'db> for Collector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_adt(&mut self, adt: AdtDef<'db>) {
            if let AdtRef::Struct(inner) = adt.adt_ref(self.db)
                && !self.structs.contains(&inner)
            {
                self.structs.push(inner);
            }
        }
    }

    let assumptions = crate::semantic::constraints_for(db, struct_.into());
    let mut collector = Collector {
        db,
        structs: Vec::new(),
    };
    for field in struct_.hir_fields(db).data(db) {
        if let Some(hir_ty) = field.type_ref().to_opt() {
            let field_ty = lower_hir_ty(db, hir_ty, struct_.scope(), assumptions);
            visitor::TyVisitable::visit_with(&field_ty, &mut collector);
        }
    }
    collector.structs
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
        let reported_at_source =
            generated_abi_reported_at_source(db, top_mod, AbiFieldCheck::Diagnostics);
        let keep = |origin: &DesugaredOrigin| !reported_at_source.contains(origin);
        for func in top_mod
            .all_funcs(db)
            .iter()
            // Generated ABI body failures are diagnosed once at their source declarations.
            .filter(|func| match func.origin(db) {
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
                .all_impl_traits(db)
                .iter()
                .filter(|impl_trait| match impl_trait.origin(db) {
                    HirOrigin::Desugared(origin) => {
                        keep(origin) && !is_inapplicable_sol_compat_impl(db, top_mod, **impl_trait)
                    }
                    _ => true,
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
            for ty_check::AssocConstBody {
                body,
                expected: expected_ty,
                ..
            } in ty_check::inherent_const_bodies(db, impl_)
            {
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
        let parse_errors = !crate::lower::parse_file_impl(db, top_mod).errors.is_empty();

        for &contract in top_mod.all_contracts(db) {
            // 1. Validate contract field types
            diags.extend(contract.diags(db).into_iter().map(|d| d.to_voucher()));

            // 2. Validate contract-level effects (`contract Foo uses (ctx: Ctx)`).
            let assumptions = PredicateListId::empty_list(db);
            let root_effect_ty = registered_root_providers(
                db,
                crate::analysis::ty::ty_check::EffectParamSite::Contract(contract),
            )
            .first()
            .map(|registration| registration.provider_ty);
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

                let key = resolve_effect_key(db, key_ty, contract.scope(), assumptions);
                if let Some(diag) = ty_check::effect_key_wf_diag(
                    db,
                    EffectParamOwner::Contract(contract),
                    idx,
                    &key,
                    TraitSolveCx::new(db, contract.scope(), Tier::All)
                        .with_assumptions(assumptions),
                ) {
                    diags.push(diag.to_voucher());
                    continue;
                }
                match key {
                    ResolvedEffectKey::Trait(schema) => {
                        let Some(root_effect_ty) = root_effect_ty else {
                            continue;
                        };

                        let trait_req =
                            instantiate_trait_self(db, schema.into_trait_inst(db), root_effect_ty);
                        if matches!(
                            is_goal_satisfiable(
                                db,
                                TraitSolveCx::new(db, contract.scope(), Tier::All)
                                    .with_assumptions(assumptions),
                                trait_req
                            ),
                            GoalSatisfiability::UnSat(_) | GoalSatisfiability::ContainsInvalid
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
                        if !given.is_zero_sized(db) {
                            diags.push(Box::new(BodyDiag::ContractRootEffectTypeNotZeroSized {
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

            // A file with parse errors is not prepared, so the implementations
            // that its short forms (`msg`, `#[abi]`) rely on do not exist and
            // the entry code is not judged beside the parse errors.
            if !parse_errors {
                diags.extend(
                    ty_check::contract_entry_failures(db, contract)
                        .into_iter()
                        .map(|failure| Box::new(failure) as Box<dyn DiagnosticVoucher + 'db>),
                );
            }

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
    let target_ty = corelib::resolve_lib_type_path(db, scope, EVM_TARGET_TY_PATH)?;
    let target_trait = corelib::resolve_core_trait(db, scope, &["contracts", "Target"])?;
    let inst_target = trait_def::TraitInstId::new_simple(db, target_trait, vec![target_ty]);
    let root_ident = IdentId::new(db, "RootEffect".to_owned());
    Some(normalize::normalize_ty(
        db,
        TyId::assoc_ty(db, inst_target.trait_ref(db), root_ident),
        scope,
        assumptions,
    ))
}

/// The type entries take their target capabilities from: `std::native::Host`
/// for native `main` and tests, `std::wasm::Host` for WebAssembly exports and
/// tests, else the contracts' root effect. Built-in libraries (core, std)
/// register none.
pub fn resolve_func_root_effect_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    match db.compilation_settings().target(db) {
        Target::Native => corelib::resolve_lib_type_path(db, scope, NATIVE_ROOT_EFFECT_TY_PATH),
        Target::Evm => resolve_contract_root_effect_ty(db, scope, assumptions),
        Target::Wasm => corelib::resolve_lib_type_path(db, scope, WASM_ROOT_EFFECT_TY_PATH),
    }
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
        // A file with parse errors is not prepared; its headers are not
        // reported as unprepared beside the parse errors.
        let parse_errors = !crate::lower::parse_file_impl(db, top_mod).errors.is_empty();
        top_mod
            .all_impls(db)
            .iter()
            .flat_map(|impl_| {
                // An inherent header has no members before preparation and no
                // trait to conform to, so its own diagnostics (its target,
                // binders and bounds) stand beside the missing members.
                let mut diags = impl_.diags(db);
                if !parse_errors
                    && crate::core::meta::is_unfulfilled_inherent_derive_request(db, *impl_)
                {
                    diags.push(diagnostics::TyDiagCollection::Impl(
                        diagnostics::ImplDiag::UnfulfilledDeriveRequest {
                            primary: impl_.span().into(),
                        },
                    ));
                }
                diags
            })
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
        let reported_at_source =
            generated_abi_reported_at_source(db, top_mod, AbiFieldCheck::Diagnostics);
        // A file with parse errors is not prepared; its headers are not
        // reported as unprepared beside the parse errors.
        let parse_errors = !crate::lower::parse_file_impl(db, top_mod).errors.is_empty();
        top_mod
            .all_impl_traits(db)
            .iter()
            // Generated ABI impl failures are diagnosed once at their source declarations.
            .filter(|impl_trait| match impl_trait.origin(db) {
                HirOrigin::Desugared(origin) => {
                    !reported_at_source.contains(origin)
                        && !is_inapplicable_sol_compat_impl(db, top_mod, **impl_trait)
                        // A file with parse errors is not prepared, so the
                        // implementations that its short forms (`msg`,
                        // `#[abi]`, `#[event]`, `#[error]`) rely on do not
                        // exist; what is written on top of them is not judged
                        // beside the parse errors.
                        && !(parse_errors && !matches!(origin, DesugaredOrigin::Use(_)))
                }
                _ => true,
            })
            .flat_map(|impl_trait| {
                if crate::core::meta::is_unfulfilled_derive_request(db, *impl_trait) {
                    if parse_errors {
                        return Vec::new();
                    }
                    vec![diagnostics::TyDiagCollection::Impl(
                        diagnostics::ImplDiag::UnfulfilledDeriveRequest {
                            primary: impl_trait.span().into(),
                        },
                    )]
                } else {
                    impl_trait.diags(db)
                }
            })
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
            let ty = ta.alias_to.skip_binder();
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
    use crate::analysis::name_resolution::Tier;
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
        let solve_cx =
            TraitSolveCx::new(&db, top_mod.scope(), Tier::All).with_assumptions(assumptions);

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
        let solve_cx =
            TraitSolveCx::new(&db, top_mod.scope(), Tier::All).with_assumptions(assumptions);

        assert!(copy_goal_has_possible_impl(&db, solve_cx, copy_explicit));
        assert!(ty_is_copy(&db, top_mod.scope(), explicit, assumptions));
    }
}
