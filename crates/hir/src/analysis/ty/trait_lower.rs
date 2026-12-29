//! This module implements the trait and impl trait lowering process.

use crate::hir_def::ModeMarker;
use crate::{
    core::hir_def::{
        AssocTypeGenericArg, IdentId, ImplTrait, ItemKind, Partial, PathId, Trait, TraitRefId,
        TypeId as HirTyId, TypeKind as HirTyKind, TypeMode,
        params::{FuncParamMode, GenericArg},
        scope_graph::ScopeId,
    },
    hir_def::Func,
};
use common::indexmap::IndexMap;
use rustc_hash::FxHashMap;
use salsa::SalsaValue;

use super::{
    binder::Binder,
    const_ty::{ConstBodyLowering, LoweringContext},
    fold::{TyFoldable, TyFolder},
    generic_defaults::DefaultApplication,
    provider::AddressSpace,
    shape::{Shape, lower_shape_value},
    trait_def::{AssocBinding, ImplementorId, ImplementorOrigin, TraitInstId},
    trait_resolution::PredicateListId,
    ty_def::{BorrowKind, InvalidCause, PrimTy, ShapeMode, TyBase, TyId},
    ty_lower::{CompleteSubst, lower_generic_arg_list, lower_hir_ty_with_minter},
};
use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        NameResKind, PathRes, PathResError, PathResErrorKind, resolve_trait_path_definition,
        resolve_trait_path_with_observer_and_minter, resolve_type_path_definition,
    },
    ty::ty_def::{Kind, TyData},
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum ImplSelfKey<'db> {
    Prim(PrimTy),
    Item(ScopeId<'db>),
}

#[derive(Debug, Clone, PartialEq, Eq, Default, SalsaValue)]
pub(crate) struct TraitImplTable<'db> {
    pub(crate) pending_trait_impls: Vec<ImplTrait<'db>>,
    pub(crate) by_trait: FxHashMap<Trait<'db>, Vec<ImplTrait<'db>>>,
    pub(crate) by_self: FxHashMap<ImplSelfKey<'db>, Vec<ImplTrait<'db>>>,
    pub(crate) unindexed_self: Vec<ImplTrait<'db>>,
}

fn raw_impl_self_key<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Option<ImplSelfKey<'db>> {
    fn lower<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: HirTyId<'db>,
        scope: ScopeId<'db>,
    ) -> Option<ImplSelfKey<'db>> {
        match ty.data(db) {
            HirTyKind::Ptr(_) => Some(ImplSelfKey::Prim(PrimTy::Ptr(AddressSpace::Memory))),
            HirTyKind::Mode(TypeMode::Mut, _) => Some(ImplSelfKey::Prim(PrimTy::BorrowMut)),
            HirTyKind::Mode(TypeMode::Ref, _) => Some(ImplSelfKey::Prim(PrimTy::BorrowRef)),
            HirTyKind::Mode(TypeMode::MaybeMut, _) => None,
            HirTyKind::Mode(TypeMode::Own, inner) => lower(db, inner.to_opt()?, scope),
            HirTyKind::Path(path) => match resolve_type_path_definition(db, path.to_opt()?, scope)?
            {
                NameResKind::Prim(prim) => match TyBase::from_hir_prim_ty(db, prim) {
                    TyBase::Prim(prim) => Some(ImplSelfKey::Prim(prim)),
                    TyBase::TypeVal(_) => None,
                    TyBase::Adt(_)
                    | TyBase::Contract(_)
                    | TyBase::Func(_)
                    | TyBase::Closure(_)
                    | TyBase::Shape(_)
                    | TyBase::TraitFamily(_) => unreachable!(),
                },
                NameResKind::Scope(
                    scope @ ScopeId::Item(
                        ItemKind::Struct(_) | ItemKind::Enum(_) | ItemKind::Contract(_),
                    ),
                ) => Some(ImplSelfKey::Item(scope)),
                NameResKind::Scope(_) => None,
            },
            HirTyKind::Tuple(tuple) => Some(ImplSelfKey::Prim(PrimTy::Tuple(tuple.data(db).len()))),
            HirTyKind::Array(..) => Some(ImplSelfKey::Prim(PrimTy::Array)),
            HirTyKind::Never | HirTyKind::TraitFamily(_) | HirTyKind::Expr(..) => None,
        }
    }

    lower(db, impl_trait.type_ref(db).to_opt()?, impl_trait.scope())
}

/// Collect all local trait implementors in the ingot.
///
/// This query is intentionally a syntax-only indexing pass:
/// - it only records impls defined in `ingot`
/// - it does not pull in external ingot impls
/// - it does not lower self types, trait arguments, associated types, or
///   perform overlap/conflict checking
///
/// Generic const expressions in any of those positions can type-check
/// operators through the trait environment. Keeping collection entirely free
/// of semantic type lowering is therefore the boundary that prevents query
/// cycles. Visible candidates are semantically lowered only after this index
/// has been assembled by [`TraitEnv`](super::trait_def::TraitEnv).
#[salsa::tracked]
pub(crate) fn collect_trait_impls<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> TraitImplTable<'db> {
    let mut impl_table = TraitImplTable::default();
    for &impl_ in view.all_impl_traits_at(db).iter() {
        if let Some(path) = impl_
            .hir_trait_ref(db)
            .to_opt()
            .and_then(|r| r.path(db).to_opt())
        {
            use crate::analysis::name_resolution::path_resolver::{
                PathResErrorKind, early_type_definition,
            };
            match early_type_definition(db, path, impl_.scope(), true) {
                Ok(Some(NameResKind::Scope(ScopeId::Item(ItemKind::Trait(trait_def))))) => {
                    impl_table
                        .by_trait
                        .entry(trait_def)
                        .or_default()
                        .push(impl_);
                }
                Err(PathResErrorKind::PendingDependency(_)) => {
                    impl_table.pending_trait_impls.push(impl_)
                }
                _ => {}
            }
        }
        if let Some(self_key) = raw_impl_self_key(db, impl_) {
            impl_table.by_self.entry(self_key).or_default().push(impl_);
        } else {
            impl_table.unindexed_self.push(impl_);
        }
    }

    impl_table
}

/// Returns the corresponding implementors for the given [`ImplTrait`].
/// If the implementor type or the trait reference is ill-formed, returns
/// `None`.
pub(crate) fn lower_impl_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Option<ImplementorId<'db>> {
    lower_impl_trait_with_observations(db, impl_trait).0
}

pub(crate) fn lower_impl_trait_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> (
    Option<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let (trait_res, mut obs) = impl_trait.trait_inst_result_with_observations(db);
    let Ok(trait_inst) = trait_res else {
        return (None, obs);
    };
    let params = impl_trait.impl_params(db);

    // This is the checked item-signature path used after candidate lookup or by
    // diagnostics. Raw candidate enumeration uses the deferred path below.
    let (types, types_obs) =
        impl_trait.assoc_type_bindings_for_trait_inst_with_observations(db, trait_inst);
    obs = obs.union(db, types_obs);

    (
        Some(ImplementorId::new(
            db,
            trait_inst,
            params,
            types,
            ImplementorOrigin::Hir(impl_trait),
        )),
        obs,
    )
}

pub(crate) fn complete_selected_impl_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    selected: ImplementorId<'db>,
) -> (
    Option<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    match selected.origin(db) {
        ImplementorOrigin::Hir(impl_trait) => lower_impl_trait_with_observations(db, impl_trait),
        ImplementorOrigin::VirtualContract(_)
        | ImplementorOrigin::Assumption
        | ImplementorOrigin::Callable
        | ImplementorOrigin::Structural => (
            Some(selected),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        ),
    }
}

pub(crate) fn assoc_ty_mismatch_expected_kind<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_def: Trait<'db>,
    name: IdentId<'db>,
    ty: TyId<'db>,
) -> Option<Kind<'db>> {
    if ty.has_invalid(db) {
        return None;
    }
    let decl = trait_def.assoc_ty(db, name)?;
    if decl.is_shape() {
        return None;
    }
    let expected = super::ty_lower::lower_kind_in_bounds(&decl.bounds).unwrap_or(Kind::Star);
    (!ty.kind(db).does_match(&expected)).then_some(expected)
}

/// Re-lowers one associated-type binding after candidate enumeration has
/// finished. This is deliberately narrower than completing the whole impl:
/// normalizing one projection must not validate unrelated impl headers or
/// constraints while a trait-solver query is active.
pub(crate) fn complete_impl_assoc_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    implementor: ImplementorId<'db>,
    name: IdentId<'db>,
) -> Option<ImplementorId<'db>> {
    complete_impl_assoc_ty_with_observations(db, implementor, name).0
}

pub(crate) fn complete_impl_assoc_ty_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    implementor: ImplementorId<'db>,
    name: IdentId<'db>,
) -> (
    Option<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let ImplementorOrigin::Hir(impl_trait) = implementor.origin(db) else {
        return (
            implementor.assoc_ty(db, name).map(|_| implementor),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    };
    let (ty, obs) = lower_checked_impl_assoc_ty_with_observations(db, impl_trait, name);
    let Some(ty) = ty else {
        return (None, obs);
    };
    if assoc_ty_mismatch_expected_kind(db, implementor.trait_def(db), name, ty).is_some() {
        return (None, obs);
    }
    (Some(with_impl_assoc_ty(db, implementor, name, ty)), obs)
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = lower_impl_assoc_ty_cycle_initial,
    cycle_fn = lower_impl_assoc_ty_cycle_fn
)]
pub(crate) fn lower_checked_impl_assoc_ty_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
    name: IdentId<'db>,
) -> (
    Option<TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if impl_trait.is_pending_derive(db) {
        return (
            Some(TyId::invalid(
                db,
                InvalidCause::PendingDependency(
                    crate::analysis::ty::trait_resolution::PendingReason::Derive,
                    None,
                ),
            )),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    if let Some(assoc) = impl_trait
        .assoc_types(db)
        .find(|assoc| assoc.name(db) == Some(name))
    {
        let (ty, obs) = assoc.ty_with_observations(db);
        return (ty.map(|ty| without_cycle(db, ty)), obs);
    }

    let (trait_res, mut obs) = impl_trait.trait_inst_result_with_observations(db);
    let Ok(trait_inst) = trait_res else {
        return (None, obs);
    };
    let Some(assoc) = trait_inst
        .def(db)
        .assoc_types(db)
        .find(|assoc| assoc.name(db) == Some(name))
    else {
        return (None, obs);
    };
    let (default, default_obs) = assoc.default_ty_with_observations(db);
    obs = obs.union(db, default_obs);
    let Some(default) = default else {
        return (None, obs);
    };
    let ty = Binder::bind(trait_inst.def(db).into(), default).instantiate(db, trait_inst.args(db));
    (Some(without_cycle(db, ty)), obs)
}

pub(crate) fn complete_candidate_impl_assoc_ty_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    implementor: ImplementorId<'db>,
    name: IdentId<'db>,
) -> (
    Option<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let ImplementorOrigin::Hir(impl_trait) = implementor.origin(db) else {
        return (
            implementor.assoc_ty(db, name).map(|_| implementor),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    };
    let (ty, obs) = lower_candidate_impl_assoc_ty_with_observations(db, impl_trait, name);
    let Some(ty) = ty else {
        return (None, obs);
    };
    if assoc_ty_mismatch_expected_kind(db, implementor.trait_def(db), name, ty).is_some() {
        return (None, obs);
    }
    (Some(with_impl_assoc_ty(db, implementor, name, ty)), obs)
}

fn with_impl_assoc_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    implementor: ImplementorId<'db>,
    name: IdentId<'db>,
    ty: TyId<'db>,
) -> ImplementorId<'db> {
    let mut types = implementor.types(db).clone();
    types.insert(name, ty);
    ImplementorId::new(
        db,
        implementor.trait_(db),
        implementor.params(db).to_vec(),
        types,
        implementor.origin(db),
    )
}

fn lower_impl_assoc_ty_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _impl_trait: ImplTrait<'db>,
    _name: IdentId<'db>,
) -> (
    Option<TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        Some(TyId::invalid(db, InvalidCause::TypeLoweringCycle)),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn lower_impl_assoc_ty_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        Option<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _impl_trait: ImplTrait<'db>,
    _name: IdentId<'db>,
) -> (
    Option<TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

/// `ty`, an associated type's definition, unless it holds its own cycle's
/// placeholder: one naming itself inside another type, `type A = (u8,
/// Self::A)`, would grow each round, so it is the cycle, which then
/// converges.
fn without_cycle<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
    if ty.has_invalid(db) && super::visitor::has_lowering_cycle(db, ty) {
        TyId::invalid(db, InvalidCause::TypeLoweringCycle)
    } else {
        ty
    }
}

/// Lowers one associated-type definition for candidate use without checking
/// anonymous const bodies. Keeping this query per binding lets sibling
/// references such as `type B = Self::A` resolve locally without completing
/// every associated type or recursively re-entering the trait environment.
#[salsa::tracked(
    returns(copy),
    cycle_initial = lower_impl_assoc_ty_cycle_initial,
    cycle_fn = lower_impl_assoc_ty_cycle_fn
)]
pub(crate) fn lower_candidate_impl_assoc_ty_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
    name: IdentId<'db>,
) -> (
    Option<TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if impl_trait.is_pending_derive(db) {
        return (
            Some(TyId::invalid(
                db,
                InvalidCause::PendingDependency(
                    crate::analysis::ty::trait_resolution::PendingReason::Derive,
                    None,
                ),
            )),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    if let Some(assoc) = impl_trait
        .assoc_types(db)
        .find(|assoc| assoc.name(db) == Some(name))
    {
        let (ty, obs) = assoc.candidate_ty_with_observations(db);
        return (ty.map(|ty| without_cycle(db, ty)), obs);
    }

    let (trait_res, mut obs) = impl_trait.candidate_trait_inst_result_with_observations(db);
    let Ok(trait_inst) = trait_res else {
        return (None, obs);
    };
    let Some(assoc) = trait_inst
        .def(db)
        .assoc_types(db)
        .find(|assoc| assoc.name(db) == Some(name))
    else {
        return (None, obs);
    };
    let (default, default_obs) = assoc.candidate_default_ty_with_observations(db);
    obs = obs.union(db, default_obs);
    let Some(default) = default else {
        return (None, obs);
    };
    let ty = Binder::bind(trait_inst.def(db).into(), default).instantiate(db, trait_inst.args(db));
    (Some(without_cycle(db, ty)), obs)
}

/// Complete a semantically lowered candidate header with its associated type
/// definitions after the syntax-only impl index has been assembled.
pub(crate) fn complete_impl_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    implementor: ImplementorId<'db>,
) -> ImplementorId<'db> {
    match implementor.origin(db) {
        ImplementorOrigin::Hir(impl_trait) => lower_impl_trait_candidate(db, impl_trait)
            .expect("a collected impl header must remain lowerable"),
        ImplementorOrigin::VirtualContract(_)
        | ImplementorOrigin::Assumption
        | ImplementorOrigin::Callable
        | ImplementorOrigin::Structural => implementor,
    }
}

fn lower_impl_trait_candidate<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Option<ImplementorId<'db>> {
    let implementor = lower_impl_trait_header(db, impl_trait)?;
    let types = impl_trait.candidate_assoc_type_bindings_for_trait_inst(db, implementor.trait_(db));
    Some(ImplementorId::new(
        db,
        implementor.trait_(db),
        implementor.params(db).to_vec(),
        types,
        implementor.origin(db),
    ))
}

/// Lower only the part of an impl needed to index and select it.
///
/// This phase must stay independent of trait solving. In particular, associated
/// type definitions are not lowered here: a definition such as
/// `type Target = Slot<{ ROOT + 1 }>` type-checks `+` through `core::ops::Add`,
/// which needs the completed trait environment.
///
/// Every trait-environment lookup visits the headers of all candidate impls,
/// so the lowered header is cached per impl. The sealed-marker admissibility
/// check lowers marker impls eagerly; if that re-enters this header, the impl
/// is not a candidate until the cycle converges.
pub(crate) fn lower_impl_trait_header<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Option<ImplementorId<'db>> {
    lower_impl_trait_header_with_evidence(db, impl_trait).0
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = lower_impl_trait_header_cycle_initial,
    cycle_fn = lower_impl_trait_header_cycle_fn
)]
pub(crate) fn lower_impl_trait_header_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> (
    Option<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    // Delegate trait-ref lowering and ingot checks to the semantic helper on
    // `ImplTrait`. If lowering fails or the ingot rule is violated, this
    // returns `None`.
    let (res, obs) = impl_trait.candidate_trait_inst_result_with_observations(db);
    let Ok(trait_inst) = res else {
        return (None, obs);
    };

    // Semantic generic parameters for this impl-trait block.
    let params = impl_trait.impl_params(db);

    let implementor = ImplementorId::new(
        db,
        trait_inst,
        params,
        IndexMap::new(),
        ImplementorOrigin::Hir(impl_trait),
    );

    (Some(implementor), obs)
}

fn lower_impl_trait_header_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _impl_trait: ImplTrait<'db>,
) -> (
    Option<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        None,
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn lower_impl_trait_header_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        Option<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        Option<ImplementorId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _impl_trait: ImplTrait<'db>,
) -> (
    Option<ImplementorId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

/// Lower a trait reference to a trait instance implemented by `self_ty`.
///
/// `Self` in the written generic arguments and associated type bindings is the
/// use site's `Self`. Inside a trait, that is the trait's own `Self`; when
/// `owner_self` is provided, it is instantiated as `owner_self`, as when the
/// bounds of `type Assoc: Encode<Self>` are read for an implementation.
/// Defaults omitted from the reference, such as `Rhs = Self`, are completed
/// against `self_ty`.
pub(crate) fn lower_trait_ref<'db>(
    db: &'db dyn HirAnalysisDb,
    self_ty: TyId<'db>,
    trait_ref: TraitRefId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    owner_self: Option<TyId<'db>>,
) -> Result<TraitInstId<'db>, TraitRefLowerError<'db>> {
    lower_trait_ref_with_observations(db, self_ty, trait_ref, scope, assumptions, owner_self).0
}

#[salsa::tracked(
    returns(clone),
    cycle_initial = lower_trait_ref_cycle_initial,
    cycle_fn = lower_trait_ref_cycle_fn
)]
pub(crate) fn lower_trait_ref_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    self_ty: TyId<'db>,
    trait_ref: TraitRefId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    owner_self: Option<TyId<'db>>,
) -> (
    Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if !trait_ref.path(db).is_present() {
        return (
            Err(TraitRefLowerError::Ignored),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    let lowering_cx = LoweringContext::for_const_bodies(ConstBodyLowering::Eager);
    let res = lower_trait_ref_with_minter(
        db,
        self_ty,
        trait_ref,
        scope,
        assumptions,
        owner_self,
        &lowering_cx,
    );
    (res, lowering_cx.observations())
}

pub(crate) fn lower_trait_ref_deferred_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    self_ty: TyId<'db>,
    trait_ref: TraitRefId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    owner_self: Option<TyId<'db>>,
) -> (
    Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if !trait_ref.path(db).is_present() {
        return (
            Err(TraitRefLowerError::Ignored),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    }
    let lowering_cx = LoweringContext::for_const_bodies(ConstBodyLowering::Deferred);
    let res = lower_trait_ref_with_minter(
        db,
        self_ty,
        trait_ref,
        scope,
        assumptions,
        owner_self,
        &lowering_cx,
    );
    (res, lowering_cx.observations())
}

pub(crate) fn lower_trait_ref_with_minter<'db>(
    db: &'db dyn HirAnalysisDb,
    self_ty: TyId<'db>,
    trait_ref: TraitRefId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    owner_self: Option<TyId<'db>>,
    lowering_cx: &LoweringContext<'db>,
) -> Result<TraitInstId<'db>, TraitRefLowerError<'db>> {
    let Partial::Present(path) = trait_ref.path(db) else {
        return Err(TraitRefLowerError::Ignored);
    };
    match resolve_trait_path_with_observer_and_minter(
        db,
        path,
        scope,
        assumptions,
        &mut |_, _| {},
        lowering_cx,
    ) {
        Ok(PathRes::Trait(t)) => {
            let expected = t.def(db).self_param(db).kind(db);
            if !expected.does_match(self_ty.kind(db)) {
                return Err(TraitRefLowerError::SelfKindMismatch {
                    expected: expected.clone(),
                    actual: self_ty,
                });
            }

            // Instantiates the use site's trait `Self` as `owner_self`.
            struct OwnerSelf<'db>(TyId<'db>);
            impl<'db> TyFolder<'db> for OwnerSelf<'db> {
                fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
                    match ty.data(db) {
                        TyData::TyParam(p) if p.is_trait_self() => self.0,
                        _ => ty.super_fold_with(db, self),
                    }
                }
            }
            let written_self = |ty: TyId<'db>| {
                owner_self.map_or(ty, |owner| ty.fold_with(db, &mut OwnerSelf(owner)))
            };

            // The resolved instance completes its defaults against the trait's
            // own `Self`. Keep only the written arguments and complete the
            // defaults again against the implementor.
            let written = path
                .generic_args(db)
                .data(db)
                .iter()
                .filter(|arg| !matches!(arg, GenericArg::AssocType(_)))
                .count();
            let explicit: Vec<_> = t.args(db)[1..=written]
                .iter()
                .map(|&ty| written_self(ty))
                .collect();
            let args = complete_trait_args(db, t.def(db), self_ty, &explicit, lowering_cx)
                .map_err(|err| {
                    TraitRefLowerError::PathResError(PathResError::new(err.into(), path))
                })?;
            let assoc_bindings: IndexMap<_, _> = t
                .assoc_type_bindings(db)
                .iter()
                .map(|(&name, &ty)| (name, written_self(ty)))
                .collect();

            Ok(TraitInstId::new(
                db,
                t.def(db),
                args,
                assoc_bindings,
                t.mode(db),
            ))
        }
        Ok(res) => Err(TraitRefLowerError::InvalidDomain(res)),
        Err(e) => {
            if matches!(e.kind, PathResErrorKind::AssocArgKindMismatch { .. })
                && let Some(trait_def) = resolve_trait_path_definition(db, path, scope)
            {
                let expected = trait_def.self_param(db).kind(db);
                if !expected.does_match(self_ty.kind(db)) {
                    return Err(TraitRefLowerError::SelfKindMismatch {
                        expected: expected.clone(),
                        actual: self_ty,
                    });
                }
            }
            Err(TraitRefLowerError::PathResError(e))
        }
    }
}

fn lower_trait_ref_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _self_ty: TyId<'db>,
    _trait_ref: TraitRefId<'db>,
    _scope: ScopeId<'db>,
    _assumptions: PredicateListId<'db>,
    _owner_self: Option<TyId<'db>>,
) -> (
    Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        Err(TraitRefLowerError::Cycle),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

#[allow(clippy::too_many_arguments)]
fn lower_trait_ref_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _self_ty: TyId<'db>,
    _trait_ref: TraitRefId<'db>,
    _scope: ScopeId<'db>,
    _assumptions: PredicateListId<'db>,
    _owner_self: Option<TyId<'db>>,
) -> (
    Result<TraitInstId<'db>, TraitRefLowerError<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) enum TraitArgError<'db> {
    ArgNumMismatch {
        expected: usize,
        given: usize,
    },
    ArgKindMisMatch {
        // TODO: add index, improve diag display
        expected: Kind<'db>,
        given: TyId<'db>,
    },
    AssocArgKindMismatch {
        expected: Kind<'db>,
        given: TyId<'db>,
    },
    ArgTypeMismatch {
        expected: Option<TyId<'db>>,
        given: Option<TyId<'db>>,
    },
    /// An argument failed compile-time evaluation, which no other pass
    /// reports for a trait argument. `applied_default` marks a fault that only
    /// applying a valid default at this reference reveals.
    InvalidArg {
        arg: TyId<'db>,
        applied_default: bool,
    },
    Ignored,
}

impl<'db> From<TraitArgError<'db>> for PathResErrorKind<'db> {
    fn from(err: TraitArgError<'db>) -> Self {
        match err {
            TraitArgError::ArgNumMismatch { expected, given } => {
                PathResErrorKind::ArgNumMismatch { expected, given }
            }
            TraitArgError::ArgKindMisMatch { expected, given } => {
                PathResErrorKind::ArgKindMisMatch { expected, given }
            }
            TraitArgError::AssocArgKindMismatch { expected, given } => {
                PathResErrorKind::AssocArgKindMismatch { expected, given }
            }
            TraitArgError::ArgTypeMismatch { expected, given } => {
                PathResErrorKind::ArgTypeMismatch { expected, given }
            }
            TraitArgError::InvalidArg {
                arg,
                applied_default,
            } => PathResErrorKind::InvalidTraitArg {
                arg,
                applied_default,
            },
            TraitArgError::Ignored => PathResErrorKind::ParseError,
        }
    }
}

pub(crate) fn lower_trait_ref_impl_with_minter<'db>(
    db: &'db (dyn HirAnalysisDb + 'static),
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    t: Trait<'db>,
    lowering_cx: &LoweringContext<'db>,
    report_invalid_type_arg: impl FnOnce(usize),
) -> Result<TraitInstId<'db>, TraitArgError<'db>> {
    let parts = lower_trait_ref_parts(db, path, scope, assumptions, t, lowering_cx);
    // Modes, `_`, and kinds are diagnosed where they are written.
    if parts.has_non_arguments {
        return Err(TraitArgError::Ignored);
    }
    // This path still names the trait with its formal Self. Qualified uses
    // and selected trait methods record the defaults with their real subject.
    let args = lowering_cx.without_recording(|| {
        complete_trait_args_reporting(
            db,
            t,
            t.self_param(db),
            &parts.explicit,
            lowering_cx,
            report_invalid_type_arg,
        )
    })?;
    if let Some((expected, given)) = parts.assoc_kind_err {
        return Err(TraitArgError::AssocArgKindMismatch { expected, given });
    }
    Ok(TraitInstId::new(
        db,
        t,
        args,
        parts.bindings,
        ModeMarker::None,
    ))
}

/// A trait path can be unresolved even though its written arguments and
/// members already rule out a particular trait. This probe supplies no
/// implementation evidence. Only a settled path can do that.
fn pending_trait_candidate<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ImplTrait<'db>,
    def: Trait<'db>,
) -> Option<PathId<'db>> {
    let path = item.hir_trait_ref(db).to_opt()?.path(db).to_opt()?;
    let params = def.param_set(db);
    let count = super::trait_resolution::explicit_trait_path_arg_count(db, path);
    if !(params.required_explicit_param_count(db)..=params.explicit_param_count(db))
        .contains(&count)
    {
        return None;
    }

    // A missing declaration without a default or an extra name rules out
    // this trait. Signature conformance belongs to the resolved impl.
    fn compatible<'db>(
        declared: impl Iterator<Item = (Option<IdentId<'db>>, bool)>,
        supplied: impl Iterator<Item = Option<IdentId<'db>>>,
    ) -> bool {
        let mut remaining: rustc_hash::FxHashSet<_> = supplied.flatten().collect();
        for (name, has_default) in declared {
            if let Some(name) = name
                && !remaining.remove(&name)
                && !has_default
            {
                return false;
            }
        }
        remaining.is_empty()
    }
    if !compatible(
        def.methods(db)
            .map(|m| (m.name(db).to_opt(), m.body(db).is_some())),
        item.methods(db).map(|m| m.name(db).to_opt()),
    ) || !compatible(
        def.assoc_types(db)
            .map(|a| (a.name(db), a.default_hir(db).is_some())),
        item.assoc_types(db).map(|a| a.name(db)),
    ) || !compatible(
        def.assoc_consts(db)
            .map(|c| (c.name(db), c.has_default(db))),
        item.assoc_consts(db).map(|c| c.name(db)),
    ) {
        return None;
    }
    Some(path)
}

/// A closed member lookup can only gain a candidate if this impl could
/// supply a different visible application. Once Self is fixed by the
/// receiver, compare the remaining arguments, including defaults. A second
/// impl of the same application would be an overlap, not another choice.
pub(crate) fn pending_trait_can_compete_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ImplTrait<'db>,
    def: Trait<'db>,
    receiver: TyId<'db>,
    proven: Option<TraitInstId<'db>>,
    matched: &CompleteSubst<'db>,
) -> (
    bool,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    if let Some(known) = proven
        && known.def(db) == def
        && known.mode(db) == ModeMarker::None
        && known.self_ty(db) == receiver
        && known.has_fixed_inputs(db)
    {
        let (args, obs) = pending_trait_args_with_observations(db, item, def, Some(matched));
        if let Some(args) = args {
            return (args[1..] != known.args(db)[1..], obs);
        }
        return (pending_trait_candidate(db, item, def).is_some(), obs);
    }
    (
        pending_trait_candidate(db, item, def).is_some(),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

pub(crate) fn pending_trait_args_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ImplTrait<'db>,
    def: Trait<'db>,
    matched: Option<&CompleteSubst<'db>>,
) -> (
    Option<Vec<TyId<'db>>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    use crate::analysis::semantic::access::trust::EvalObservations;

    let Some(path) = pending_trait_candidate(db, item, def) else {
        return (None, EvalObservations::EMPTY);
    };
    let mut obs =
        super::trait_resolution::constraint::candidate_bounds_observations(db, item.into());
    let cx = LoweringContext::deferred();
    let assumptions =
        super::trait_resolution::constraint::collect_candidate_constraints(db, item.into())
            .instantiate_identity();
    let parts = lower_trait_ref_parts(db, path, item.scope(), assumptions, def, &cx);
    // Member selection has already matched Self. The solver instead
    // unifies the entire header in its own table.
    let mut explicit = parts.explicit;
    let (mut receiver, ty_obs) = item.ty_with_observations(db);
    obs = obs.union(db, ty_obs);
    if let Some(subst) = matched {
        let Ok(inst_explicit) = Binder::bind(item.into(), explicit).instantiate_subst(db, subst)
        else {
            return (None, obs.union(db, cx.observations()));
        };
        let Ok(inst_receiver) = Binder::bind(item.into(), receiver).instantiate_subst(db, subst)
        else {
            return (None, obs.union(db, cx.observations()));
        };
        explicit = inst_explicit;
        receiver = inst_receiver;
    }
    let res = match complete_trait_args(db, def, receiver, &explicit, &cx) {
        Ok(args) => Some(args),
        Err(TraitArgError::InvalidArg { arg, .. }) if arg.has_pending(db) => {
            // A default may be pending. The supplied prefix can still
            // disprove a match.
            let mut args = vec![receiver];
            args.extend(explicit);
            Some(args)
        }
        Err(_) => None,
    };
    (res, obs.union(db, cx.observations()))
}

/// The arguments written on a trait path, lowered, without completing them.
pub(crate) struct TraitRefParts<'db> {
    /// The arguments written after the subject.
    pub explicit: Vec<TyId<'db>>,
    /// The associated bindings.
    pub bindings: IndexMap<AssocBinding<'db>, TyId<'db>>,
    /// First non-shape associated-type binding whose lowered value kind does
    /// not match the trait's declared kind for that associated type.
    pub assoc_kind_err: Option<(Kind<'db>, TyId<'db>)>,
    /// Whether a mode, `_`, or kind was written. These are not
    /// arguments of a trait and are left out of `explicit`.
    pub has_non_arguments: bool,
}

/// The arguments written after the subject of the trait reference `path` and
/// its associated bindings, lowered; nothing is filled in from the defaults of
/// the trait.
pub(crate) fn lower_trait_ref_parts<'db>(
    db: &'db (dyn HirAnalysisDb + 'static),
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    t: Trait<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> TraitRefParts<'db> {
    let generic_args = path.generic_args(db);
    let lowered = lower_generic_arg_list(
        db,
        generic_args,
        Some(t.into()),
        scope,
        assumptions,
        lowering_cx,
    );
    let mut parts = TraitRefParts {
        explicit: Vec::new(),
        bindings: IndexMap::new(),
        assoc_kind_err: None,
        has_non_arguments: false,
    };
    for (arg, lowered) in generic_args.data(db).iter().zip(lowered) {
        match arg {
            GenericArg::Type(_) | GenericArg::Const(_) => parts.explicit.push(lowered),
            GenericArg::Mode(_) | GenericArg::Infer | GenericArg::Kind(_) => {
                parts.has_non_arguments = true;
                return parts;
            }
            GenericArg::AssocType(AssocTypeGenericArg { name, mode, ty }) => {
                if let (Some(name), Some(ty)) = (name.to_opt(), ty.to_opt()) {
                    let is_shape =
                        mode.is_some() || t.assoc_ty(db, name).is_some_and(|decl| decl.is_shape());
                    // An associated shape is bound to a shape, at a mode.
                    let ty = if is_shape {
                        lower_shape_value(db, ty, scope, assumptions, lowering_cx)
                    } else {
                        lower_hir_ty_with_minter(db, ty, scope, assumptions, lowering_cx)
                    };
                    if !is_shape
                        && parts.assoc_kind_err.is_none()
                        && let Some(expected) = assoc_ty_mismatch_expected_kind(db, t, name, ty)
                    {
                        parts.assoc_kind_err = Some((expected, ty));
                    }
                    let mode = mode.map(|mode| match mode {
                        TypeMode::Mut => ShapeMode::Mut,
                        _ => ShapeMode::Ref,
                    });
                    // A second binding is reported where it is written.
                    parts
                        .bindings
                        .entry(AssocBinding { name, mode })
                        .or_insert(ty);
                }
            }
        }
    }
    parts
}

/// Completes the arguments of `trait_` implemented by `self_ty` from the
/// `explicit` ones, filling omitted trailing parameters with their defaults.
pub(crate) fn complete_trait_args<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    self_ty: TyId<'db>,
    explicit: &[TyId<'db>],
    lowering_cx: &LoweringContext<'db>,
) -> Result<Vec<TyId<'db>>, TraitArgError<'db>> {
    complete_trait_args_reporting(db, trait_, self_ty, explicit, lowering_cx, |_| {})
}

fn complete_trait_args_reporting<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    self_ty: TyId<'db>,
    explicit: &[TyId<'db>],
    lowering_cx: &LoweringContext<'db>,
    report_invalid_type_arg: impl FnOnce(usize),
) -> Result<Vec<TyId<'db>>, TraitArgError<'db>> {
    let trait_params: &[TyId<'db>] = trait_.params(db);
    let application = || match lowering_cx.const_bodies() {
        ConstBodyLowering::Eager => DefaultApplication::Evaluate(lowering_cx),
        ConstBodyLowering::Deferred => DefaultApplication::StructuralMetadata(lowering_cx),
    };
    let complete = |self_ty, provided: &[TyId<'db>]| {
        trait_
            .param_set(db)
            .complete_args(db, &[self_ty], provided, application())
            .or_else(|mut error| match error.pending_args.take() {
                Some(args) => Ok(args.into_vec()),
                None => Err(error),
            })
    };
    let non_self_completed = complete(self_ty, explicit).map_err(|error| match error.cause {
        // A surplus argument is one too many whatever it is.
        InvalidCause::TooManyGenericArgs { expected, given } => {
            TraitArgError::ArgNumMismatch { expected, given }
        }
        // A type argument whose own lowering failed is reported where it is
        // written, with the reference's argument diagnostics.
        _ if explicit
            .get(error.index)
            .is_some_and(|arg| !arg.is_const_ty(db) && arg.has_invalid(db)) =>
        {
            report_invalid_type_arg(error.index);
            TraitArgError::Ignored
        }
        // A default that faults for the trait's own parameters faults at
        // its declaration, which reports it; otherwise only applying it
        // to this reference's arguments reveals the fault.
        cause
            if matches!(cause, InvalidCause::PendingDependency(..))
                || cause.const_eval_fault().is_some() =>
        {
            TraitArgError::InvalidArg {
                arg: TyId::invalid(db, cause),
                applied_default: error.from_default
                    && complete(trait_.self_param(db), &trait_params[1..=explicit.len()]).is_ok(),
            }
        }
        InvalidCause::KindMismatch {
            expected: Some(expected),
            given,
        } => TraitArgError::ArgKindMisMatch { expected, given },
        InvalidCause::ConstTyMismatch { expected, given } => TraitArgError::ArgTypeMismatch {
            expected: Some(expected),
            given: Some(given),
        },
        InvalidCause::ConstTyExpected { expected } => TraitArgError::ArgTypeMismatch {
            expected: Some(expected),
            given: None,
        },
        InvalidCause::NormalTypeExpected { given } => TraitArgError::ArgTypeMismatch {
            expected: None,
            given: Some(given),
        },
        _ => TraitArgError::Ignored,
    })?;

    if non_self_completed.len() != trait_params.len() - 1 {
        return Err(TraitArgError::ArgNumMismatch {
            expected: trait_params.len() - 1,
            given: non_self_completed.len(),
        });
    }

    let mut args = Vec::with_capacity(trait_params.len());
    args.push(self_ty);
    args.extend(non_self_completed);
    Ok(args)
}

/// An implementation's methods, by name. A `mut?` trait method may have one
/// body per mode: two methods of its name, the one that takes the `mut`
/// mode where the trait method takes `mut?` being its `mut` body.
#[derive(Debug, Clone, Default, PartialEq, Eq, SalsaValue)]
pub(crate) struct ImplementorMethods<'db> {
    /// Each name's method, or its `ref` body.
    pub methods: IndexMap<IdentId<'db>, Func<'db>>,
    /// The `mut` bodies of the methods with one body per mode.
    pub mut_bodies: IndexMap<IdentId<'db>, Func<'db>>,
    /// Methods of a name taken, and the ones of that name left over.
    pub conflicts: Vec<(Func<'db>, Func<'db>)>,
}

#[salsa::tracked]
pub(crate) fn collect_implementor_methods<'db>(
    db: &'db dyn HirAnalysisDb,
    implementor: ImplementorId<'db>,
) -> ImplementorMethods<'db> {
    let mut methods = ImplementorMethods::default();
    let impl_trait = match implementor.origin(db) {
        super::trait_def::ImplementorOrigin::Hir(impl_trait) => impl_trait,
        super::trait_def::ImplementorOrigin::VirtualContract(_)
        | super::trait_def::ImplementorOrigin::Assumption
        | super::trait_def::ImplementorOrigin::Callable
        | super::trait_def::ImplementorOrigin::Structural => return methods,
    };
    let trait_methods = implementor.trait_def(db).method_defs(db);
    let scope = impl_trait.scope();
    let graph = scope.scope_graph(db);
    for method in graph.child_items(scope).filter_map(|item| match item {
        ItemKind::Func(func) => Some(func),
        _ => None,
    }) {
        let Some(name) = method.name(db).to_opt() else {
            continue;
        };
        let Some(&first) = methods.methods.get(&name) else {
            methods.methods.insert(name, method);
            continue;
        };
        // A second method of a `mut?` trait method's name is its other body.
        let is_mut_body = |func| {
            trait_methods
                .get(&name)
                .is_some_and(|&trait_m| takes_mut_body(db, func, trait_m))
        };
        if methods.mut_bodies.contains_key(&name) || is_mut_body(first) == is_mut_body(method) {
            methods.conflicts.push((first, method));
        } else if is_mut_body(first) {
            methods.methods.insert(name, method);
            methods.mut_bodies.insert(name, first);
        } else {
            methods.mut_bodies.insert(name, method);
        }
    }

    methods
}

/// Whether `func`, a method of a `mut?` trait method `trait_m`'s name, is
/// its `mut` body: it takes `mut` where `trait_m` takes `mut?`, as a
/// parameter, a product parameter's part or a result component.
fn takes_mut_body<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>, trait_m: Func<'db>) -> bool {
    /// Whether `shape` is `mut` where the trait method's shape, `at_ref` and
    /// `at_mut` at its two modes, is `mut?`.
    fn mut_where_maybe_mut(shape: &Shape, at_ref: &Shape, at_mut: &Shape) -> bool {
        match (shape, at_ref, at_mut) {
            (Shape::Access(kind, _), Shape::Access(at_ref, _), Shape::Access(at_mut, _)) => {
                at_ref != at_mut && *kind == BorrowKind::Mut
            }
            (Shape::Tuple(elems), Shape::Tuple(at_ref), Shape::Tuple(at_mut)) => elems
                .iter()
                .zip(at_ref)
                .zip(at_mut)
                .any(|((elem, at_ref), at_mut)| mut_where_maybe_mut(elem, at_ref, at_mut)),
            (
                Shape::Sum { payload, .. },
                Shape::Sum {
                    payload: at_ref, ..
                },
                Shape::Sum {
                    payload: at_mut, ..
                },
            ) => mut_where_maybe_mut(payload, at_ref, at_mut),
            _ => false,
        }
    }
    trait_m.is_maybe_mut(db)
        && (trait_m
            .params(db)
            .zip(func.params(db))
            .any(|(trait_param, param)| {
                trait_param.is_maybe_mut(db) && param.mode_at(db, None) == FuncParamMode::Mut
                    || matches!(
                        (
                            param.product(db, None),
                            trait_param.product(db, Some(BorrowKind::Ref)),
                            trait_param.product(db, Some(BorrowKind::Mut)),
                        ),
                        (Some(shape), Some(at_ref), Some(at_mut))
                            if mut_where_maybe_mut(shape, at_ref, at_mut)
                    )
            })
            || matches!(
                (
                    func.return_shape(db, None),
                    trait_m.return_shape(db, Some(BorrowKind::Ref)),
                    trait_m.return_shape(db, Some(BorrowKind::Mut)),
                ),
                (Some(shape), Some(at_ref), Some(at_mut))
                    if mut_where_maybe_mut(shape, at_ref, at_mut)
            ))
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum TraitRefLowerError<'db> {
    PathResError(PathResError<'db>),
    InvalidDomain(PathRes<'db>),
    SelfKindMismatch {
        expected: Kind<'db>,
        actual: TyId<'db>,
    },
    Cycle,
    UnsafeLocalBoundBlanketImpl,
    /// Error is expected to be reported elsewhere.
    Ignored,
}

impl TraitRefLowerError<'_> {
    pub(crate) fn is_pending(&self) -> bool {
        matches!(self, Self::PathResError(err) if matches!(err.kind, crate::analysis::name_resolution::path_resolver::PathResErrorKind::PendingDependency(_)))
    }
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;
    use salsa::plumbing::AsId;

    use super::*;
    use crate::{
        analysis::ty::ty_def::InvalidCause, core::hir_def::Partial, test_db::HirAnalysisTestDb,
    };

    #[test]
    fn lower_trait_ref_cycle_initial_returns_cycle() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(Utf8PathBuf::from("cycle_initial.fe"), "");
        let (top_mod, _) = db.top_mod(file);
        let scope = ScopeId::from_item(top_mod.into());

        let result = lower_trait_ref_cycle_initial(
            &db,
            top_mod.as_id(),
            TyId::invalid(&db, InvalidCause::Other),
            TraitRefId::new(&db, Partial::Absent),
            scope,
            PredicateListId::empty_list(&db),
            None,
        );

        assert_eq!(
            result,
            (
                Err(TraitRefLowerError::Cycle),
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            )
        );
    }

    #[test]
    fn ill_kinded_assoc_binding_fails_trait_ref_lowering() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("assoc_binding_kind.fe"),
            r#"
trait Fft {
    type Out: * -> *
}
trait Plain {
    type Out
}
fn bad_str<T: Fft<Out = String>>() {}
fn bad_u8<T: Fft<Out = u8>>() {}
fn bad_const<const N: usize, T: Plain<Out = N>>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        for name in ["bad_str", "bad_u8", "bad_const"] {
            let func = crate::test_db::find_func(&db, top_mod, name);
            let owner = crate::core::hir_def::GenericParamOwner::Func(func);
            let params = crate::analysis::ty::ty_lower::collect_generic_params(&db, owner);
            let (param_idx, hir_param) = owner
                .params(&db)
                .enumerate()
                .find_map(|(idx, view)| match view.param {
                    crate::core::hir_def::GenericParam::Type(tp) => Some((idx, tp)),
                    _ => None,
                })
                .expect("type param");
            let self_ty = params.param_by_original_idx(&db, param_idx).unwrap();
            let trait_ref = hir_param
                .bounds
                .iter()
                .find_map(|b| match *b {
                    crate::core::hir_def::TypeBound::Trait(tr, _) => Some(tr),
                    _ => None,
                })
                .expect("trait bound");
            let err = lower_trait_ref(
                &db,
                self_ty,
                trait_ref,
                func.scope(),
                PredicateListId::empty_list(&db),
                None,
            )
            .expect_err("ill-kinded associated-type binding must fail trait-ref lowering");
            assert!(
                matches!(
                    err,
                    TraitRefLowerError::PathResError(PathResError {
                        kind: PathResErrorKind::AssocArgKindMismatch { .. },
                        ..
                    })
                ),
                "{name} expected AssocArgKindMismatch, got {err:?}"
            );
        }
    }

    #[test]
    fn self_kind_mismatch_preserved_alongside_assoc_arg_kind_mismatch() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("self_and_assoc_kind_mismatch.fe"),
            r#"
trait HktFft where Self: * -> * {
    type Out: * -> *
}
fn non_const_both<T: HktFft<Out = u8>>() {}
fn const_both<T: HktFft<Out = String>>() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        for name in ["non_const_both", "const_both"] {
            let func = crate::test_db::find_func(&db, top_mod, name);
            let owner = crate::core::hir_def::GenericParamOwner::Func(func);
            let params = crate::analysis::ty::ty_lower::collect_generic_params(&db, owner);
            let (param_idx, hir_param) = owner
                .params(&db)
                .enumerate()
                .find_map(|(idx, view)| match view.param {
                    crate::core::hir_def::GenericParam::Type(tp) => Some((idx, tp)),
                    _ => None,
                })
                .expect("type param");
            let self_ty = params.param_by_original_idx(&db, param_idx).unwrap();
            let trait_ref = hir_param
                .bounds
                .iter()
                .find_map(|b| match *b {
                    crate::core::hir_def::TypeBound::Trait(tr, _) => Some(tr),
                    _ => None,
                })
                .expect("trait bound");
            let err = lower_trait_ref(
                &db,
                self_ty,
                trait_ref,
                func.scope(),
                PredicateListId::empty_list(&db),
                None,
            )
            .expect_err("expected SelfKindMismatch");
            assert!(
                matches!(err, TraitRefLowerError::SelfKindMismatch { .. }),
                "{name} expected SelfKindMismatch, got {err:?}"
            );
        }
    }
}
