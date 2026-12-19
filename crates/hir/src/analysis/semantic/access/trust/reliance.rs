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
            instantiated_effect_env,
        },
        ty::{
            adt_def::{AdtRef, collect_concrete_adts},
            evidence::{Evidence, EvidenceId, instance_evidence, prove},
            fold::TyFoldable,
            subst::substitute_complete,
            trait_def::ImplementorOrigin,
            trait_lower::impl_declaration_obligations,
            trait_resolution::{TraitSolveCx, constraint::collect_constraints},
            ty_check::{BodyOwner, Members, TypedBody, written_type_trust_goals},
            ty_def::{TyFlags, TyId},
            ty_lower::CompleteSubst,
            visitor::collect_flags,
        },
    },
    hir_def::{GenericParamOwner, HirIngot, ImplTrait, ItemKind},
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
#[salsa::tracked(returns(copy), cycle_initial = instance_impl_reliance_cycle_initial)]
pub(crate) fn instance_impl_reliance<'db>(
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
    walk_selected_impls(db, instance, |implementation| {
        push_unsafe_impls(db, impl_ingots, user, implementation, &mut relied);
    });
    relied.finish(db)
}

/// Records `implementation`, and the implementations that its obligations
/// select, when they are `unsafe impl`s of a package that wrote some.
fn push_unsafe_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_ingots: &FxHashSet<Ingot<'db>>,
    user: BodyOwner<'db>,
    implementation: ImplTrait<'db>,
    relied: &mut EvidenceBuilder<'db>,
) {
    let selected = std::iter::once(implementation)
        .chain(impl_obligation_closure(db, implementation).iter().copied());
    for implementation in selected {
        let author = implementation.top_mod(db).ingot(db);
        if implementation.is_unsafe(db) && impl_ingots.contains(&author) {
            relied.push(Reliance {
                author,
                user,
                site: TrustSite::UnsafeImpl(implementation),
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
) -> Vec<ImplTrait<'db>> {
    let solve_cx = TraitSolveCx::new(db, implementation.scope())
        .with_assumptions(param_env(db, implementation.into()));
    let pending = impl_declaration_obligations(db, implementation)
        .into_iter()
        .filter(|(goal, _)| !collect_flags(db, *goal).contains(TyFlags::HAS_INVALID))
        .filter_map(|(goal, _)| prove(db, solve_cx, goal))
        .collect();
    let mut seen = FxHashSet::default();
    let mut direct = Vec::new();
    walk_proofs(db, pending, &mut |selected| {
        if seen.insert(selected) {
            direct.push(selected);
        }
    });
    direct
}

#[salsa::tracked(returns(ref))]
fn impl_obligation_closure<'db>(
    db: &'db dyn HirAnalysisDb,
    implementation: ImplTrait<'db>,
) -> Vec<ImplTrait<'db>> {
    let mut expanded = FxHashSet::default();
    expanded.insert(implementation);
    let mut pending = vec![implementation];
    let mut seen = FxHashSet::default();
    let mut found = Vec::new();
    while let Some(current) = pending.pop() {
        for &selected in direct_impl_obligations(db, current) {
            if seen.insert(selected) {
                found.push(selected);
            }
            if expanded.insert(selected) {
                pending.push(selected);
            }
        }
    }
    // Which implementation a cycle is entered from decides the order they were
    // found in; the order that is kept is structural, so the one relied on
    // first for a package does not depend on the request order.
    found.sort_by_cached_key(|&selected| implementation_position(db, selected));
    found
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

fn walk_selected_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    mut visit: impl FnMut(ImplTrait<'db>),
) {
    let key = instance.key(db);
    let solve_cx = TraitSolveCx::new(db, key.impl_env(db).normalization_scope(db));
    let typed_body = key.typed_body(db);
    let goals = typed_body.signature();
    let proofs = instance_evidence(db, goals, key.evidence(db), solve_cx);
    let mut pending: Vec<EvidenceId<'db>> = proofs.entries(db).iter().flatten().copied().collect();
    if let Some(env) = instantiated_effect_env(db, instance) {
        pending.extend(
            env.forwarded_witnesses(db)
                .iter()
                .filter_map(|&witness| prove(db, solve_cx, witness)),
        );
    }
    pending.extend(concrete_adt_bound_proofs(db, solve_cx, typed_body));
    pending.extend(path_and_written_trust_proofs(db, solve_cx, key, typed_body));
    walk_proofs(db, pending, &mut visit);
}

/// Visits each implementation that the closure of `pending` selects: the
/// proofs and those of the conditions of each selected implementation, each
/// read once. What an implementation obliges its trait to prove (its
/// supertraits and the bounds on its associated types) is read once for each
/// implementation (`impl_obligation_closure`), not at each instantiation.
fn walk_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    mut pending: Vec<EvidenceId<'db>>,
    visit: &mut impl FnMut(ImplTrait<'db>),
) {
    // Depth first, in the order the proofs are listed.
    pending.reverse();
    let mut visited = FxHashSet::default();
    while let Some(proof) = pending.pop() {
        if !visited.insert(proof) {
            continue;
        }
        let Evidence::Impl {
            selected, conds, ..
        } = proof.data(db)
        else {
            continue;
        };
        if let ImplementorOrigin::Hir(implementation) = selected.origin(db) {
            visit(implementation);
        }
        pending.extend(conds.iter().rev());
    }
}

/// The proofs of trait bounds declared on concrete struct and enum types that
/// `typed_body` uses (directly or through fields of those types), plus any
/// type-alias bounds and written associated-type projections written in those
/// concrete struct and enum declarations.
fn concrete_adt_bound_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    typed_body: &TypedBody<'db>,
) -> Vec<EvidenceId<'db>> {
    let mut seen = FxHashSet::default();
    let mut adts = Vec::new();
    let _ = collect_concrete_adts(db, typed_body, false, &mut seen, &mut adts);
    let mut proofs = Vec::new();
    for (adt, ty) in adts {
        let args = ty.generic_args(db);
        let owner = adt.as_generic_param_owner(db);
        if !args.is_empty() {
            let bounds = collect_constraints(db, owner).instantiate(db, args);
            for &goal in bounds.list(db) {
                proofs.extend(prove(db, solve_cx, goal));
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
            &mut proofs,
        );
    }
    proofs
}

/// The proofs of type-alias bounds and written associated-type projections
/// appearing in `typed_body`'s resolved paths and in the written types of
/// `key`'s body and declaring item.
fn path_and_written_trust_proofs<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    key: SemanticInstanceKey<'db>,
    typed_body: &TypedBody<'db>,
) -> Vec<EvidenceId<'db>> {
    let mut proofs = Vec::new();
    for &goal in typed_body.path_trust_goals() {
        if !collect_flags(db, goal).contains(TyFlags::HAS_INVALID) {
            proofs.extend(prove(db, solve_cx, goal));
        }
    }
    let args = key.subst(db).generic_args(db);
    let (param_owner, items) = written_sources(db, key.owner(db));
    for item in items {
        let members = declared_members(db, key.owner(db), item);
        prove_written_goals(db, solve_cx, item, members, param_owner, args, &mut proofs);
    }
    proofs
}

/// The items whose written types `owner`'s code uses, with the generic
/// parameters that the instance's arguments supply: its body, then the item
/// that declares it.
fn written_sources<'db>(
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
        BodyOwner::AnonConstBody { body, .. } => body.scope().parent_item(db),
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
fn declared_members<'db>(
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
pub(super) fn substitute_slice_for_owner<'db, T: TyFoldable<'db>>(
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

fn prove_written_goals<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: TraitSolveCx<'db>,
    item: ItemKind<'db>,
    members: Members,
    param_owner: Option<GenericParamOwner<'db>>,
    args: &[TyId<'db>],
    proofs: &mut Vec<EvidenceId<'db>>,
) {
    let goals = written_type_trust_goals(db, item, members);
    if goals.is_empty() {
        return;
    }
    for goal in substitute_slice_for_owner(db, goals, param_owner, args) {
        if !collect_flags(db, goal).contains(TyFlags::HAS_INVALID) {
            proofs.extend(prove(db, solve_cx, goal));
        }
    }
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
        let closure = impl_obligation_closure(&db, impls[0]);
        assert_eq!(closure.as_slice(), &impls[1..]);
    }
}
