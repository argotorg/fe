//! Trait and `unsafe impl` reliance checking for semantic instances.

use common::ingot::Ingot;
use rustc_hash::{FxHashMap, FxHashSet};

use super::TrustSite;
use crate::{
    analysis::{
        HirAnalysisDb,
        semantic::{
            SemanticInstance, SemanticInstanceKey,
            ctfe::{
                EvidenceBuilder, PackageEvidence, Reliance, graph_unsafe_impl_ingots,
                instance_in_embedded_libraries,
            },
            instance::row_expansion_for_key,
            instantiated_effect_env,
        },
        ty::{
            adt_def::{AdtRef, collect_concrete_adts},
            const_ty::AssocProjection,
            evidence::{Evidence, EvidenceId, instance_evidence, prove},
            fold::TyFoldable,
            subst::substitute_complete,
            trait_def::{ImplementorOrigin, TraitInstId},
            trait_lower::impl_declaration_obligations,
            trait_resolution::{TraitSolveCx, constraint::collect_constraints},
            ty_check::{
                BodyOwner, ConstRef, Members, TypedBody, is_candidate_header_body,
                written_type_trust_goals,
            },
            ty_def::{TyFlags, TyId},
            ty_lower::CompleteSubst,
            visitor::collect_flags,
        },
    },
    hir_def::{GenericParamOwner, HirIngot, IdentId, ImplTrait, ItemKind},
    semantic::param_env,
    visitor::ItemMember,
};

fn instance_impl_reliance_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    PackageEvidence::default()
}

/// The `unsafe impl`s that `instance` relies on, across:
/// - its signature bounds and `Self: Trait` (`instance_evidence`);
/// - bounds that effects put on their providers, including row expansions
///   (`forwarded_witnesses` of the instantiated effect environment);
/// - bounds declared on concrete struct and enum types used by the body;
/// - type-alias bounds and written associated-type projections;
/// - and, for each implementation these select, the proofs of its conditions,
///   of its trait's supertraits, and of the bounds its trait puts on its
///   associated types, as instantiated by the implementation.
///
/// The proofs form a graph that shares its parts, so each is read once. An
/// assumption of a generic caller proves nothing here: it is judged at the
/// call that supplies the implementation. The embedded libraries are trusted
/// for every root and are not recorded.
pub(crate) fn instance_impl_reliance<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    let evidence = instance_impl_reliance_cached(db, instance);
    evidence.record_for_oracle(db);
    evidence
}

#[salsa::tracked(returns(copy), cycle_initial = instance_impl_reliance_cycle_initial)]
fn instance_impl_reliance_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> PackageEvidence<'db> {
    if instance_in_embedded_libraries(db, instance) {
        return PackageEvidence::default();
    }
    let impl_ingots = graph_unsafe_impl_ingots(db, db.dependency_graph());
    if impl_ingots.is_empty() {
        return PackageEvidence::default();
    }
    let user = instance.key(db).owner(db);
    let mut relied = EvidenceBuilder::default();
    if walk_selected_impls(db, instance, false, &[], |implementation, _, _| {
        push_unsafe_impls(db, impl_ingots, user, implementation, &mut relied);
    }) {
        relied.mark_incomplete_recursive_type();
    }
    relied.finish(db)
}

/// Records `implementation`, and the implementations that its obligations
/// select, when they are `unsafe impl`s of a package that wrote some.
pub(super) fn push_unsafe_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_ingots: &FxHashSet<Ingot<'db>>,
    user: BodyOwner<'db>,
    implementation: ImplTrait<'db>,
    relied: &mut EvidenceBuilder<'db>,
) {
    let (closure, truncated) = impl_obligation_closure(db, implementation);
    if *truncated {
        relied.mark_incomplete_recursive_type();
    }
    let selected = std::iter::once(implementation)
        .chain(closure.iter().map(|&(implementation, _)| implementation));
    for implementation in selected {
        let author = implementation.top_mod(db).ingot(db);
        if implementation.is_unsafe(db) && impl_ingots.contains(&author) {
            relied.push(Reliance {
                author,
                user,
                site: TrustSite::UnsafeImpl(implementation),
                via: None,
            });
        }
    }
}

/// The implementations that proving what `implementation` obliges its trait to
/// prove selects (`impl_declaration_obligations`). The obligations are proved
/// as the declaration's check proves them, once, with the parameters of
/// `implementation` abstract: an assumption proves nothing here, and a use
/// that supplies the parameters is judged by the conditions of its own proof.
#[salsa::tracked(returns(ref))]
fn direct_impl_obligations<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> (Vec<(ImplTrait<'db>, Vec<TyId<'db>>)>, bool) {
    let solve_cx = TraitSolveCx::new(db, implementation.scope())
        .with_assumptions(param_env(db, implementation.into()));
    let mut pending = Vec::new();
    let mut pending_projections = Vec::new();
    for (goal, _) in impl_declaration_obligations(db, implementation) {
        prove_goal(
            db,
            solve_cx,
            goal,
            true,
            &mut pending,
            &mut pending_projections,
        );
    }
    // Bounded associated types are part of the impl's declaration obligations:
    // proving their bounds relies on the written type-alias bounds and
    // projections in the associated-type definition (or inherited default).
    if let Ok(trait_inst) = implementation.trait_inst_result(db) {
        let trait_ = trait_inst.def(db);
        for assoc in trait_.assoc_types(db) {
            if assoc.bounds(db).next().is_none() {
                continue;
            }
            if let Some(name) = assoc.name(db) {
                collect_assoc_type_written_goals(
                    db,
                    implementation,
                    &[],
                    trait_inst,
                    name,
                    solve_cx,
                    true,
                    &mut pending,
                    &mut pending_projections,
                );
            }
        }
    }
    let mut seen = FxHashSet::default();
    let mut direct = Vec::new();
    let truncated = drain_proofs_and_projections(
        db,
        solve_cx,
        pending,
        pending_projections,
        true,
        &mut |selected, args| {
            let entry = (selected, args.to_vec());
            if seen.insert(entry.clone()) {
                direct.push(entry);
            }
        },
    );
    (direct, truncated)
}

#[salsa::tracked(returns(ref))]
pub(super) fn impl_obligation_closure<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> (Vec<(ImplTrait<'db>, Vec<TyId<'db>>)>, bool) {
    let mut expanded = FxHashSet::default();
    expanded.insert(implementation);
    let mut pending = vec![implementation];
    let mut seen = FxHashSet::default();
    let mut found = Vec::new();
    let mut truncated = false;
    while let Some(current) = pending.pop() {
        let (direct, current_truncated) = direct_impl_obligations(db, current);
        truncated |= *current_truncated;
        for (selected, args) in direct {
            let entry = (*selected, args.clone());
            if seen.insert(entry.clone()) {
                found.push(entry);
            }
            if expanded.insert(*selected) {
                pending.push(*selected);
            }
        }
    }
    // Which implementation a cycle is entered from decides the order they were
    // found in; the order that is kept is structural, so the one relied on
    // first for a package does not depend on the request order.
    found.sort_by_cached_key(|(selected, _)| implementation_position(db, *selected));
    (found, truncated)
}

#[salsa::tracked(returns(ref))]
fn ingot_impl_trait_positions<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
) -> FxHashMap<ImplTrait<'db>, (usize, usize)> {
    let mut positions = FxHashMap::default();
    for (module_idx, &top_mod) in ingot.all_modules(db).iter().enumerate() {
        for (item_idx, &item) in top_mod.all_items(db).iter().enumerate() {
            if let ItemKind::ImplTrait(implementation) = item {
                positions.insert(implementation, (module_idx, item_idx));
            }
        }
    }
    positions
}

/// Where `implementation` is written: its package, its module in the package
/// and its place among the module's items.
fn implementation_position<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> (String, usize, usize) {
    let ingot = implementation.top_mod(db).ingot(db);
    let (module, item) = ingot_impl_trait_positions(db, ingot)
        .get(&implementation)
        .copied()
        .unwrap_or((usize::MAX, usize::MAX));
    (ingot.base(db).to_string(), module, item)
}

pub(super) fn walk_selected_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    with_const_reads: bool,
    supplied: &[(TraitInstId<'db>, TraitInstId<'db>)],
    mut visit: impl FnMut(ImplTrait<'db>, Option<TraitInstId<'db>>, &[TyId<'db>]),
) -> bool {
    let key = instance.key(db);
    let solve_cx = TraitSolveCx::new(db, key.impl_env(db).normalization_scope(db));
    let typed_body = key.typed_body(db);
    let goals = typed_body.signature();
    let proofs = instance_evidence(db, goals, key.evidence(db), solve_cx, key.owner(db));
    let mut pending = Vec::new();
    let mut pending_projections = Vec::new();
    let mut truncated = false;
    let expand_assoc_bindings = !with_const_reads;
    // Preserve the root through the proof's conditions. Other roots can
    // independently reach the same declaration and still own its evidence.
    for (&goal, &proof) in goals.list(db).iter().zip(proofs.entries(db)) {
        let Some(proof) = proof else { continue };
        if supplied.iter().any(|&(_, bound)| bound == goal) {
            let mut root_projections = Vec::new();
            if expand_assoc_bindings {
                record_goal_assoc_bindings(db, goal, &mut root_projections);
            }
            truncated |= drain_proofs_and_projections(
                db,
                solve_cx,
                vec![proof],
                root_projections,
                expand_assoc_bindings,
                &mut |implementation, args| {
                    visit(implementation, Some(goal), args);
                },
            );
        } else {
            pending.push(proof);
            if expand_assoc_bindings {
                record_goal_assoc_bindings(db, goal, &mut pending_projections);
            }
        }
    }
    if let Some(env) = instantiated_effect_env(db, instance) {
        for &witness in env.forwarded_witnesses(db) {
            prove_goal(
                db,
                solve_cx,
                witness,
                expand_assoc_bindings,
                &mut pending,
                &mut pending_projections,
            );
        }
    }
    for row_key in &row_expansion_for_key(db, key).expanded_rows {
        if collect_flags(db, row_key.inst).contains(TyFlags::HAS_INVALID) {
            continue;
        }
        let Some(proof) = prove(db, solve_cx, row_key.inst) else {
            continue;
        };
        pending.push(proof);
        if expand_assoc_bindings {
            record_goal_assoc_bindings(db, row_key.inst, &mut pending_projections);
        }
        if let Evidence::Impl {
            selected,
            instantiated,
            ..
        } = proof.data(db)
            && let ImplementorOrigin::Hir(impl_trait) = selected.origin(db)
        {
            collect_assoc_row_written_goals(
                db,
                impl_trait,
                instantiated.params(db),
                instantiated.trait_(db),
                row_key.row,
                row_key.name(db),
                solve_cx,
                expand_assoc_bindings,
                &mut pending,
                &mut pending_projections,
            );
        }
    }
    truncated |= concrete_adt_bound_proofs(
        db,
        solve_cx,
        typed_body,
        expand_assoc_bindings,
        &mut pending,
        &mut pending_projections,
    );
    path_and_written_trust_proofs(
        db,
        solve_cx,
        key,
        typed_body,
        expand_assoc_bindings,
        &mut pending,
        &mut pending_projections,
    );
    if with_const_reads {
        pending.extend(
            typed_body
                .const_refs()
                .filter_map(|const_ref| match const_ref {
                    ConstRef::TraitConst { evidence, .. } => evidence,
                    ConstRef::Const(_) | ConstRef::InherentConst(_) => None,
                }),
        );
    }
    truncated |= drain_proofs_and_projections(
        db,
        solve_cx,
        pending,
        pending_projections,
        expand_assoc_bindings,
        &mut |implementation, args| {
            visit(implementation, None, args);
        },
    );
    truncated
}

/// Visits each implementation that the closure of `pending` selects: the
/// proofs and those of the conditions of each selected implementation, each
/// read once.
pub(super) fn walk_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    mut pending: Vec<EvidenceId<'db>>,
    visit: &mut impl FnMut(ImplTrait<'db>, TraitInstId<'db>, &[TyId<'db>]),
) {
    // Depth first, in the order the proofs are listed.
    pending.reverse();
    let mut visited = FxHashSet::default();
    while let Some(proof) = pending.pop() {
        if !visited.insert(proof) {
            continue;
        }
        let Evidence::Impl {
            selected,
            instantiated,
            conds,
        } = proof.data(db)
        else {
            continue;
        };
        let trait_inst = instantiated.trait_(db);
        if let ImplementorOrigin::Hir(implementation) = selected.origin(db) {
            visit(implementation, trait_inst, instantiated.params(db));
        }
        pending.extend(conds.iter().rev());
    }
}

/// Cutoff on distinct associated-type projections expanded per instance or
/// impl obligation walk so type-growing recursive projections terminate.
pub(super) const MAX_PROJECTION_EXPANSIONS: usize = 1024;

/// Proves `goal`, pushing its proof and any associated-type equality bindings
/// it carries.
fn prove_goal<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    goal: TraitInstId<'db>,
    expand_assoc_bindings: bool,
    proofs: &mut Vec<EvidenceId<'db>>,
    pending_projections: &mut Vec<AssocProjection<'db>>,
) {
    if collect_flags(db, goal).contains(TyFlags::HAS_INVALID) {
        return;
    }
    let Some(proof) = prove(db, solve_cx, goal) else {
        return;
    };
    proofs.push(proof);
    if expand_assoc_bindings {
        record_goal_assoc_bindings(db, goal, pending_projections);
    }
}

fn record_goal_assoc_bindings<'db>(
    db: &'db dyn HirAnalysisDb,
    goal: TraitInstId<'db>,
    pending_projections: &mut Vec<AssocProjection<'db>>,
) {
    for binding in goal.assoc_type_bindings(db).keys() {
        pending_projections.push(AssocProjection {
            inst: goal,
            name: binding.name,
        });
    }
}

/// Visits every implementation selected by `pending_proofs` and
/// `pending_projections` to a fixpoint:
/// - for each `Evidence::Impl`, visits the selected impl, inspects its
///   instantiated `where`-clause constraints and header written trust goals
///   (preserving associated-type equalities and projections across
///   `Evidence::Impl::conds`), and queues its condition proofs;
/// - for each `AssocProjection`, proves its trait instance and expands the
///   written trust goals of the selected associated-type definition or trait
///   default, without judging unrelated unused associated types.
///
/// Returns `true` if `MAX_PROJECTION_EXPANSIONS` was reached and remaining
/// projections were truncated.
pub(super) fn drain_proofs_and_projections<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    mut pending_proofs: Vec<EvidenceId<'db>>,
    mut pending_projections: Vec<AssocProjection<'db>>,
    expand_assoc_bindings: bool,
    visit: &mut impl FnMut(ImplTrait<'db>, &[TyId<'db>]),
) -> bool {
    // Depth first, in the order the proofs are listed.
    pending_proofs.reverse();
    let mut visited_proofs = FxHashSet::default();
    let mut visited_projections = FxHashSet::default();
    let mut truncated = false;
    while !pending_proofs.is_empty() || !pending_projections.is_empty() {
        while let Some(proof) = pending_proofs.pop() {
            if !visited_proofs.insert(proof) {
                continue;
            }
            let Evidence::Impl {
                selected,
                instantiated,
                conds,
            } = proof.data(db)
            else {
                continue;
            };
            if let ImplementorOrigin::Hir(impl_trait) = selected.origin(db) {
                let impl_args = instantiated.params(db);
                visit(impl_trait, impl_args);
                if expand_assoc_bindings {
                    for &cond_goal in instantiated.constraints(db).list(db) {
                        if !collect_flags(db, cond_goal).contains(TyFlags::HAS_INVALID) {
                            record_goal_assoc_bindings(db, cond_goal, &mut pending_projections);
                        }
                    }
                }
                prove_written_goals(
                    db,
                    solve_cx,
                    ItemKind::ImplTrait(impl_trait),
                    Members::Header,
                    Some(impl_trait.into()),
                    impl_args,
                    expand_assoc_bindings,
                    &mut pending_proofs,
                    &mut pending_projections,
                );
            }
            pending_proofs.extend(conds.iter().rev());
        }
        while let Some(proj) = pending_projections.pop() {
            if visited_projections.len() >= MAX_PROJECTION_EXPANSIONS {
                truncated = true;
                pending_projections.clear();
                break;
            }
            if collect_flags(db, proj.inst).contains(TyFlags::HAS_INVALID)
                || !visited_projections.insert(proj)
            {
                continue;
            }
            let Some(proof) = prove(db, solve_cx, proj.inst) else {
                continue;
            };
            pending_proofs.push(proof);
            if expand_assoc_bindings {
                record_goal_assoc_bindings(db, proj.inst, &mut pending_projections);
            }
            if let Evidence::Impl {
                selected,
                instantiated,
                ..
            } = proof.data(db)
                && let ImplementorOrigin::Hir(impl_trait) = selected.origin(db)
            {
                collect_assoc_type_written_goals(
                    db,
                    impl_trait,
                    instantiated.params(db),
                    instantiated.trait_(db),
                    proj.name,
                    solve_cx,
                    expand_assoc_bindings,
                    &mut pending_proofs,
                    &mut pending_projections,
                );
            }
        }
    }
    truncated
}

/// The proofs of trait bounds declared on concrete struct and enum types that
/// `typed_body` uses (directly or through fields of those types), plus any
/// type-alias bounds and written associated-type projections written in those
/// concrete struct and enum declarations.
///
/// Returns `true` if `collect_concrete_adts` hit its recursion/expansion cutoff.
fn concrete_adt_bound_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    typed_body: &TypedBody<'db>,
    expand_assoc_bindings: bool,
    proofs: &mut Vec<EvidenceId<'db>>,
    pending_projections: &mut Vec<AssocProjection<'db>>,
) -> bool {
    let mut seen = FxHashSet::default();
    let mut adts = Vec::new();
    let truncated = collect_concrete_adts(db, typed_body, false, &mut seen, &mut adts);
    for (adt, ty) in adts {
        let args = ty.generic_args(db);
        let owner = adt.as_generic_param_owner(db);
        if !args.is_empty() {
            let bounds = collect_constraints(db, owner).instantiate(db, args);
            for &goal in bounds.list(db) {
                prove_goal(
                    db,
                    solve_cx,
                    goal,
                    expand_assoc_bindings,
                    proofs,
                    pending_projections,
                );
            }
        }
        let item = match adt.adt_ref(db) {
            AdtRef::Struct(s) => ItemKind::Struct(s),
            AdtRef::Enum(e) => ItemKind::Enum(e),
        };
        prove_written_goals(
            db,
            solve_cx,
            item,
            Members::All,
            Some(owner),
            args,
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
    }
    truncated
}

/// The proofs of type-alias bounds and written associated-type projections
/// appearing in `typed_body`'s resolved paths and in the written types of
/// `key`'s body and declaring item.
fn path_and_written_trust_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    key: SemanticInstanceKey<'db>,
    typed_body: &TypedBody<'db>,
    expand_assoc_bindings: bool,
    proofs: &mut Vec<EvidenceId<'db>>,
    pending_projections: &mut Vec<AssocProjection<'db>>,
) {
    for &goal in typed_body.path_trust_goals() {
        prove_goal(
            db,
            solve_cx,
            goal,
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
    }
    pending_projections.extend(typed_body.path_trust_projections().iter().copied());
    let args = key.subst(db).generic_args(db);
    let (param_owner, items) = written_sources(db, key.owner(db));
    for item in items {
        let members = declared_members(db, key.owner(db), item);
        prove_written_goals(
            db,
            solve_cx,
            item,
            members,
            param_owner,
            args,
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
        // An impl method that splices an associated effect row (`uses Row`)
        // relies on the written types in that row's definition.
        if let (BodyOwner::Func(func, _), ItemKind::ImplTrait(impl_trait)) = (key.owner(db), item) {
            for (idx, row) in impl_trait.rows(db).iter().enumerate() {
                if row.effects.is_some()
                    && row
                        .name
                        .to_opt()
                        .is_some_and(|name| func.row_splice(db, name).is_some())
                {
                    prove_written_goals(
                        db,
                        solve_cx,
                        ItemKind::ImplTrait(impl_trait),
                        Members::Only(ItemMember::AssocRow(idx as u16)),
                        param_owner,
                        args,
                        expand_assoc_bindings,
                        proofs,
                        pending_projections,
                    );
                }
            }
        }
    }
}

/// The items whose written types `owner`'s code uses, with the generic
/// parameters that the instance's arguments supply: its body, then the item
/// that declares it.
pub(super) fn written_sources<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> (Option<GenericParamOwner<'db>>, Vec<ItemKind<'db>>) {
    let param_owner = match owner {
        BodyOwner::Func(func, _) => Some(GenericParamOwner::Func(func)),
        BodyOwner::AnonConstBody { body, .. } => body
            .scope()
            .parent_item(db)
            .and_then(GenericParamOwner::from_item_opt),
        BodyOwner::Closure { def, .. } => def
            .body
            .scope()
            .parent_item(db)
            .and_then(GenericParamOwner::from_item_opt),
        BodyOwner::Const(_)
        | BodyOwner::ContractInit { .. }
        | BodyOwner::ContractRecvArm { .. } => None,
    };
    let mut items = Vec::new();
    if let Some(body) = owner.body(db) {
        items.push(ItemKind::Body(body));
    }
    match owner {
        BodyOwner::Func(func, _) => items.push(ItemKind::Func(func)),
        BodyOwner::Const(c) => items.push(ItemKind::Const(c)),
        BodyOwner::ContractInit { contract } | BodyOwner::ContractRecvArm { contract, .. } => {
            items.push(ItemKind::Contract(contract))
        }
        BodyOwner::AnonConstBody { .. } | BodyOwner::Closure { .. } => {}
    }
    // The impl or trait that declares a method or an associated constant
    // value writes types of its own (its header, its associated types).
    let declaring = match owner {
        BodyOwner::Func(func, _) => func.scope().parent_item(db),
        // A header constant is already being checked with the caller's
        // bindings. Reopening the declaration here would check its entire
        // header again with identity arguments, including sibling predicates.
        BodyOwner::AnonConstBody { body, .. } => body.scope().parent_item(db).filter(|item| {
            // A default is judged with its trait. Retain the constant body
            // itself above without charging the enclosing header again.
            if let Some(owner @ GenericParamOwner::Trait(_)) = param_owner
                && crate::analysis::ty::generic_defaults::default_param_of_body(db, owner, body)
                    .is_some()
            {
                return false;
            }
            !matches!(GenericParamOwner::from_item_opt(*item),
                Some(owner @ (GenericParamOwner::ImplTrait(_) | GenericParamOwner::Impl(_)))
                    if is_candidate_header_body(db, owner, body))
        }),
        _ => None,
    };
    items.extend(declaring.filter(|item| {
        matches!(
            item,
            ItemKind::Impl(_) | ItemKind::ImplTrait(_) | ItemKind::Trait(_)
        )
    }));
    (param_owner, items)
}

/// Which members of `item` `owner` reads: for an impl or trait, its header and
/// any associated constant it computes; for any other item, all members.
pub(super) fn declared_members<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    item: ItemKind<'db>,
) -> Members {
    let body = match owner {
        BodyOwner::AnonConstBody { body, .. } => Some(body),
        _ => None,
    };
    let idx = match item {
        ItemKind::ImplTrait(impl_trait) => impl_trait
            .hir_consts(db)
            .iter()
            .position(|c| body.is_some() && c.value.to_opt() == body),
        ItemKind::Impl(impl_) => impl_
            .hir_consts(db)
            .iter()
            .position(|c| body.is_some() && c.value.to_opt() == body),
        ItemKind::Trait(trait_) => trait_
            .assoc_consts(db)
            .position(|c| body.is_some() && c.default_body(db) == body),
        _ => return Members::All,
    };
    match idx {
        Some(idx) => Members::HeaderAnd(ItemMember::AssocConst(idx as u16)),
        None => Members::Header,
    }
}

/// Builds a `CompleteSubst` for `param_owner` and `args` when both are present.
pub(super) fn subst_for_owner<'db>(
    db: &'db dyn HirAnalysisDb,
    param_owner: Option<GenericParamOwner<'db>>,
    args: &[TyId<'db>],
) -> Option<CompleteSubst<'db>> {
    param_owner
        .filter(|_| !args.is_empty())
        .and_then(|owner| CompleteSubst::for_owner(db, owner, args.to_vec()).ok())
}

/// Substitutes `items` through `subst_for_owner(db, param_owner, args)`,
/// dropping items whose substitution fails.
fn substitute_slice_for_owner<'db, T: TyFoldable<'db>>(
    db: &'db dyn HirAnalysisDb,
    items: impl IntoIterator<Item = T>,
    param_owner: Option<GenericParamOwner<'db>>,
    args: &[TyId<'db>],
) -> Vec<T> {
    let subst = subst_for_owner(db, param_owner, args);
    items
        .into_iter()
        .filter_map(|item| match &subst {
            Some(subst) => substitute_complete(db, item, subst).ok(),
            None => Some(item),
        })
        .collect()
}

#[allow(clippy::too_many_arguments)]
pub(super) fn prove_written_goals<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    item: ItemKind<'db>,
    members: Members,
    param_owner: Option<GenericParamOwner<'db>>,
    args: &[TyId<'db>],
    expand_assoc_bindings: bool,
    proofs: &mut Vec<EvidenceId<'db>>,
    pending_projections: &mut Vec<AssocProjection<'db>>,
) {
    let goals = written_type_trust_goals(db, item, members);
    if goals.is_empty() {
        return;
    }
    for goal in substitute_slice_for_owner(db, goals.bounds, param_owner, args) {
        prove_goal(
            db,
            solve_cx,
            goal,
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
    }
    pending_projections.extend(substitute_slice_for_owner(
        db,
        goals.projections,
        param_owner,
        args,
    ));
}

#[allow(clippy::too_many_arguments)]
fn collect_assoc_type_written_goals<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
    impl_args: &[TyId<'db>],
    trait_inst: TraitInstId<'db>,
    name: IdentId<'db>,
    solve_cx: TraitSolveCx<'db>,
    expand_assoc_bindings: bool,
    proofs: &mut Vec<EvidenceId<'db>>,
    pending_projections: &mut Vec<AssocProjection<'db>>,
) {
    if let Some(idx) = impl_trait
        .types(db)
        .iter()
        .position(|assoc| assoc.name.to_opt() == Some(name))
    {
        prove_written_goals(
            db,
            solve_cx,
            ItemKind::ImplTrait(impl_trait),
            Members::Only(ItemMember::AssocTypeDef(idx as u16)),
            Some(impl_trait.into()),
            impl_args,
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
        return;
    }
    let trait_ = trait_inst.def(db);
    if let Some(idx) = trait_
        .assoc_types(db)
        .position(|assoc| assoc.name(db) == Some(name) && assoc.default_hir(db).is_some())
    {
        prove_written_goals(
            db,
            solve_cx,
            ItemKind::Trait(trait_),
            Members::Only(ItemMember::AssocTypeDefault(idx as u16)),
            Some(trait_.into()),
            trait_inst.args(db),
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
    }
}

#[allow(clippy::too_many_arguments)]
fn collect_assoc_row_written_goals<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
    impl_args: &[TyId<'db>],
    trait_inst: TraitInstId<'db>,
    row_idx: u16,
    name: Option<IdentId<'db>>,
    solve_cx: TraitSolveCx<'db>,
    expand_assoc_bindings: bool,
    proofs: &mut Vec<EvidenceId<'db>>,
    pending_projections: &mut Vec<AssocProjection<'db>>,
) {
    if let Some(name) = name
        && let Some(idx) = impl_trait
            .rows(db)
            .iter()
            .position(|row| row.name.to_opt() == Some(name) && row.effects.is_some())
    {
        prove_written_goals(
            db,
            solve_cx,
            ItemKind::ImplTrait(impl_trait),
            Members::Only(ItemMember::AssocRow(idx as u16)),
            Some(impl_trait.into()),
            impl_args,
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
        return;
    }
    let trait_ = trait_inst.def(db);
    if trait_
        .rows(db)
        .get(row_idx as usize)
        .is_some_and(|row| row.effects.is_some())
    {
        prove_written_goals(
            db,
            solve_cx,
            ItemKind::Trait(trait_),
            Members::Only(ItemMember::AssocRow(row_idx)),
            Some(trait_.into()),
            trait_inst.args(db),
            expand_assoc_bindings,
            proofs,
            pending_projections,
        );
    }
}

/// The `AssocRow` members (on selected `ImplTrait`s or default `Trait` rows)
/// expanded by `key`, together with the substitution for their enclosing item.
pub(super) fn expanded_row_members<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
) -> Vec<(ItemKind<'db>, ItemMember, Option<CompleteSubst<'db>>)> {
    let solve_cx = TraitSolveCx::new(db, key.impl_env(db).normalization_scope(db));
    let mut out = Vec::new();
    for row_key in &row_expansion_for_key(db, key).expanded_rows {
        if collect_flags(db, row_key.inst).contains(TyFlags::HAS_INVALID) {
            continue;
        }
        let Some(proof) = prove(db, solve_cx, row_key.inst) else {
            continue;
        };
        let Evidence::Impl {
            selected,
            instantiated,
            ..
        } = proof.data(db)
        else {
            continue;
        };
        if let ImplementorOrigin::Hir(impl_trait) = selected.origin(db) {
            let impl_args = instantiated.params(db);
            let trait_inst = instantiated.trait_(db);
            if let Some(name) = row_key.name(db)
                && let Some(idx) = impl_trait
                    .rows(db)
                    .iter()
                    .position(|row| row.name.to_opt() == Some(name) && row.effects.is_some())
            {
                out.push((
                    ItemKind::ImplTrait(impl_trait),
                    ItemMember::AssocRow(idx as u16),
                    subst_for_owner(db, Some(impl_trait.into()), impl_args),
                ));
                continue;
            }
            let trait_ = trait_inst.def(db);
            if trait_
                .rows(db)
                .get(row_key.row as usize)
                .is_some_and(|row| row.effects.is_some())
            {
                out.push((
                    ItemKind::Trait(trait_),
                    ItemMember::AssocRow(row_key.row),
                    subst_for_owner(db, Some(trait_.into()), trait_inst.args(db)),
                ));
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn impl_obligation_closure_traverses_obligation_chain_in_order() {
        let mut db = HirAnalysisTestDb::default();
        let mut src = String::new();
        for i in 0..39 {
            let next = i + 1;
            src.push_str(&format!("pub trait T{i} {{ type Next: T{next} }}\n"));
        }
        src.push_str("pub trait T39 {}\n");
        for i in 0..40 {
            src.push_str(&format!("pub struct S{i} {{}}\n"));
        }
        for i in 0..39 {
            let next = i + 1;
            src.push_str(&format!("impl T{i} for S{i} {{ type Next = S{next} }}\n"));
        }
        src.push_str("impl T39 for S39 {}\n");

        let file = db.new_stand_alone("obligation_chain.fe".into(), &src);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let impls = module.all_impl_traits(&db);
        assert_eq!(impls.len(), 40);
        let (closure, truncated) = impl_obligation_closure(&db, impls[0]);
        assert!(!truncated);
        let closed_impls: Vec<_> = closure.iter().map(|&(selected, _)| selected).collect();
        assert_eq!(closed_impls, impls[1..]);
    }
}
