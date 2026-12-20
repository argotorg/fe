use crate::hir_def::{
    Enum, EnumVariant, FieldParent, GenericParamOwner, IdentId, ItemKind, Partial, Struct,
    TypeId as HirTyId, VariantKind, scope_graph::ScopeId,
};
use crate::span::DynLazySpan;
use common::ingot::Ingot;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;

use super::{
    binder::Binder,
    const_ty::ConstBodyLowering,
    corelib::resolve_core_trait,
    fold::TyFoldable,
    normalize::{normalize_ty, normalize_ty_preserving_validity},
    provider::{AddressSpace, is_state_pin, pinned_space},
    trait_def::ImplementorOrigin,
    trait_resolution::{
        GoalSatisfiability, PredicateListId, TraitSolveCx, candidates::pin_candidates,
        constraint::collect_constraints, is_goal_satisfiable,
    },
    ty_check::TypedBody,
    ty_def::{InvalidCause, PrimTy, TyBase, TyData, TyId},
    ty_lower::{
        CompleteSubst, GenericParamTypeSet, ParamDomainId, ParamSchemaId, lower_hir_ty_in_mode,
    },
    unify::UnificationTable,
    visitor::{TyVisitable, TyVisitor, walk_ty},
};
use crate::analysis::HirAnalysisDb;
use crate::semantic::{adt_grows, field_graph_growth};

/// Represents a ADT type definition.
#[salsa::tracked]
#[derive(Debug)]
pub struct AdtDef<'db> {
    #[returns(copy)]
    pub adt_ref: AdtRef<'db>,

    /// Type parameters of the ADT.
    pub param_set: GenericParamTypeSet<'db>,

    /// Fields of the ADT, if the ADT is an enum, this represents variants.
    /// Otherwise, `fields[0]` represents all fields of the struct.
    pub fields: Vec<AdtField<'db>>,
}

/// Where a type is pinned: to the state space its `core::marker::Pinned`
/// implementation names as `Space`. Implementing the trait is the pinning
/// declaration.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum Pin {
    /// No implementation pins the type, or any instance of it.
    Unpinned,
    Pinned(AddressSpace),
    /// Whether the type is pinned depends on its parameters: separate
    /// implementations, or a space forwarded from them, pin some instances.
    Undecided,
}

/// The pin of `ty`: the space of the `Pinned` implementation that trait
/// selection picks for it, bounds checked, as lowering resolves it. A type
/// no implementation is selected for is undecided while one could still
/// apply to an instance of it (its parameters, or bounds they leave open),
/// and unpinned otherwise.
#[salsa::tracked(
    returns(copy),
    cycle_initial = ty_pin_cycle_initial,
    cycle_fn = ty_pin_cycle_fn
)]
pub(crate) fn ty_pin<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Pin {
    let Some(adt) = ty.adt_def(db) else {
        return Pin::Unpinned;
    };
    // A type still being inferred stands for any instance of its ADT.
    let ty = if ty.has_var(db) {
        TyId::foldl(db, TyId::adt(db, adt), adt.params(db))
    } else {
        ty
    };
    let scope = adt.scope(db);
    let Some(pinned) = resolve_core_trait(db, scope, &["marker", "Pinned"]) else {
        return Pin::Unpinned;
    };
    if let Some(space) = pinned_space(db, scope, PredicateListId::empty_list(db), ty) {
        return Pin::Pinned(space);
    }
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(PredicateListId::empty_list(db));
    let may_apply = pin_candidates(db, adt.ingot(db), ty, pinned).any(|candidate| {
        let implementor = candidate.implementor();
        // A pin to another space is an error at the implementation.
        if let ImplementorOrigin::Hir(impl_trait) = implementor.origin(db)
            && !is_state_pin(db, impl_trait)
        {
            return false;
        }
        let mut table = UnificationTable::new(db);
        let instance = candidate.instantiate(&mut table);
        let ty = table.instantiate_with_fresh_vars(ty);
        table.unify(instance.self_ty(db), ty).is_ok()
            && instance.constraints(db).list(db).iter().all(|constraint| {
                !matches!(
                    is_goal_satisfiable(db, solve_cx, constraint.fold_with(db, &mut table)),
                    GoalSatisfiability::UnSat(_) | GoalSatisfiability::ContainsInvalid
                )
            })
    });
    if may_apply {
        Pin::Undecided
    } else {
        Pin::Unpinned
    }
}

fn ty_pin_cycle_initial<'db>(_: &'db dyn HirAnalysisDb, _: salsa::Id, _: TyId<'db>) -> Pin {
    Pin::Unpinned
}

fn ty_pin_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &Pin,
    value: Pin,
    _ty: TyId<'db>,
) -> Pin {
    if cycle.iteration() >= 8 && *last != Pin::Unpinned {
        *last
    } else {
        value
    }
}

/// The type that is or may be pinned that `ty` is or holds in a field, or
/// in a tuple or array element; see `TyId::pinned_part`.
#[salsa::tracked(returns(copy), cycle_initial = ty_pinned_part_cycle_initial)]
pub(crate) fn ty_pinned_part<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<TyId<'db>> {
    match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Adt(adt)) => {
            if ty.may_be_pinned(db) {
                return Some(ty);
            }
            // A type not applied to all its arguments has no values. A
            // growing type, rejected where it is defined, reaches a new type
            // through each pointer, so its fields are never searched.
            let args = ty.generic_args(db);
            if args.len() != adt.params(db).len() || adt_grows(db, *adt) {
                return None;
            }
            // A field of an associated type holds the type it names.
            adt.fields(db)
                .iter()
                .flat_map(|variant| variant.iter_types(db))
                .find_map(|field| {
                    normalize_ty(
                        db,
                        field.instantiate(db, args),
                        adt.scope(db),
                        PredicateListId::empty_list(db),
                    )
                    .pinned_part(db)
                })
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_) | PrimTy::Array)) => ty
            .generic_args(db)
            .iter()
            .find_map(|elem| elem.pinned_part(db)),
        // A memory pointer's target lies in memory, where a pinned type never
        // does; a state pointer is a handle to a place in state.
        TyData::TyBase(TyBase::Prim(PrimTy::Ptr(
            AddressSpace::Memory | AddressSpace::Calldata | AddressSpace::Code,
        ))) => ty.as_ptr(db)?.0.pinned_part(db),
        _ => None,
    }
}

fn ty_pinned_part_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: TyId<'db>,
) -> Option<TyId<'db>> {
    None
}

/// The `#[view]` type `ty` holds as a part: an argument of a tuple, an array
/// or a pointer, or of an ADT parameter its fields mention, at any depth; see
/// `TyId::view_part`.
pub(crate) fn ty_view_part<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<TyId<'db>> {
    let held = match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Adt(adt)) => adt_field_params(db, *adt).as_slice(),
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_) | PrimTy::Array | PrimTy::Ptr(_))) => &[],
        _ => return None,
    };
    ty.generic_args(db)
        .iter()
        .enumerate()
        .filter(|(idx, _)| held.get(*idx).copied().unwrap_or(true))
        .find_map(|(_, &arg)| arg.is_view(db).then_some(arg).or_else(|| arg.view_part(db)))
}

/// Whether some field of `adt` holds a value of each of its parameters: an
/// argument for one that none does only distinguishes the type. Type lowering
/// asks this of every ADT it names, impl headers included, so the fields'
/// const bodies stay unevaluated: evaluating one proves bounds through those
/// impls, and a const holds no value anyway.
#[salsa::tracked(cycle_initial = adt_field_params_cycle_initial)]
pub(crate) fn adt_field_params<'db>(db: &'db dyn HirAnalysisDb, adt: AdtDef<'db>) -> Vec<bool> {
    let params = adt.params(db);
    if params.is_empty() {
        return Vec::new();
    }
    let fields: Vec<_> = adt
        .fields(db)
        .iter()
        .flat_map(|variant| {
            (0..variant.num_types()).map(|i| variant.ty_in_mode(db, i, ConstBodyLowering::Deferred))
        })
        .map(|field| field.instantiate_identity())
        .collect();
    params
        .iter()
        .map(|&param| fields.iter().any(|&field| holds(db, field, param)))
        .collect()
}

/// Whether a value of `ty` holds a value of `param`: it is one, or holds one
/// through an argument of a tuple, an array or a pointer, or of an ADT
/// parameter that its fields hold. A projection may be any type, an
/// equality's among them, so it holds every parameter.
fn holds<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, param: TyId<'db>) -> bool {
    if ty == param {
        return true;
    }
    match ty.base_ty(db).data(db) {
        TyData::AssocTy(_) | TyData::QualifiedTy(_) => true,
        TyData::TyBase(TyBase::Adt(adt)) => {
            let held = adt_field_params(db, *adt);
            ty.generic_args(db)
                .iter()
                .enumerate()
                .any(|(idx, &arg)| held.get(idx).copied().unwrap_or(true) && holds(db, arg, param))
        }
        _ => ty.generic_args(db).iter().any(|&arg| holds(db, arg, param)),
    }
}

// Until the fields are known, every parameter may be held.
fn adt_field_params_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    adt: AdtDef<'db>,
) -> Vec<bool> {
    vec![true; adt.params(db).len()]
}

impl<'db> AdtDef<'db> {
    pub(crate) fn name(self, db: &'db dyn HirAnalysisDb) -> Option<IdentId<'db>> {
        self.adt_ref(db).name(db)
    }

    pub fn name_span(self, db: &'db dyn HirAnalysisDb) -> DynLazySpan<'db> {
        self.adt_ref(db).name_span(db)
    }

    pub(crate) fn params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        self.param_set(db).params(db)
    }

    pub(crate) fn is_struct(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.adt_ref(db), AdtRef::Struct(_))
    }

    /// Whether some field of some variant is an `unsafe` field, whose value
    /// carries an invariant of the type: the all-zero representation need
    /// not satisfy it, so zero is no value of the type.
    pub(crate) fn has_unsafe_field(self, db: &'db dyn HirAnalysisDb) -> bool {
        let parents: Vec<_> = match self.adt_ref(db) {
            AdtRef::Struct(struct_) => vec![FieldParent::Struct(struct_)],
            // Only a record variant names its fields, and so marks them.
            AdtRef::Enum(enum_) => (0..self.fields(db).len())
                .map(|idx| EnumVariant::new(enum_, idx))
                .filter(|variant| matches!(variant.kind(db), VariantKind::Record(_)))
                .map(FieldParent::Variant)
                .collect(),
        };
        parents
            .into_iter()
            .any(|parent| parent.fields(db).any(|field| field.is_unsafe(db)))
    }

    pub fn scope(self, db: &'db dyn HirAnalysisDb) -> ScopeId<'db> {
        self.adt_ref(db).scope()
    }

    pub(crate) fn variant_ty_span(
        self,
        db: &'db dyn HirAnalysisDb,
        field_idx: usize,
        ty_idx: usize,
    ) -> DynLazySpan<'db> {
        match self.adt_ref(db) {
            AdtRef::Enum(e) => {
                let span = e.variant_span(field_idx);
                match e
                    .variants(db)
                    .nth(field_idx)
                    .expect("variant not found")
                    .kind(db)
                {
                    VariantKind::Tuple(_) => span.tuple_type().elem_ty(ty_idx).into(),
                    VariantKind::Record(_) => span.fields().field(ty_idx).ty().into(),
                    VariantKind::Unit => unreachable!(),
                }
            }

            AdtRef::Struct(s) => s.span().fields().field(ty_idx).ty().into(),
        }
    }

    pub(crate) fn ingot(self, db: &'db dyn HirAnalysisDb) -> Ingot<'db> {
        match self.adt_ref(db) {
            AdtRef::Enum(e) => e.top_mod(db).ingot(db),
            AdtRef::Struct(s) => s.top_mod(db).ingot(db),
        }
    }

    pub(crate) fn as_generic_param_owner(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> GenericParamOwner<'db> {
        self.adt_ref(db).generic_owner()
    }
}

/// This struct represents a field of an ADT. If the ADT is an enum, this
/// represents a variant.
#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AdtField<'db> {
    /// Field types as HIR type refs. To allow recursive types, these are kept
    /// at the HIR level and lowered on demand.
    tys: Vec<Partial<HirTyId<'db>>>,

    /// Scope of the containing ADT item.
    scope: ScopeId<'db>,
}
impl<'db> AdtField<'db> {
    fn assumptions(&self, db: &'db dyn HirAnalysisDb) -> PredicateListId<'db> {
        match self.scope {
            ScopeId::Item(ItemKind::Struct(struct_)) => {
                collect_constraints(db, GenericParamOwner::Struct(struct_)).instantiate_identity()
            }
            ScopeId::Item(ItemKind::Enum(enum_)) => {
                collect_constraints(db, GenericParamOwner::Enum(enum_)).instantiate_identity()
            }
            _ => PredicateListId::empty_list(db),
        }
    }

    pub fn ty(&self, db: &'db dyn HirAnalysisDb, i: usize) -> Binder<'db, TyId<'db>> {
        self.ty_in_mode(db, i, ConstBodyLowering::Eager)
    }

    /// Deferred const bodies keep anonymous bodies and their captures for
    /// concrete-demand diagnostics.
    fn ty_in_mode(
        &self,
        db: &'db dyn HirAnalysisDb,
        i: usize,
        const_bodies: ConstBodyLowering,
    ) -> Binder<'db, TyId<'db>> {
        let ty = if let Some(hir_ty) = self.tys[i].to_opt() {
            lower_hir_ty_in_mode(db, hir_ty, self.scope, self.assumptions(db), const_bodies)
        } else {
            TyId::invalid(db, InvalidCause::ParseError)
        };

        match GenericParamOwner::from_item_opt(self.scope.item()) {
            Some(owner) => Binder::bind(owner, ty),
            None => Binder::closed(ty),
        }
    }

    /// Iterates all field types of this variant.
    pub fn iter_types<'a>(
        &'a self,
        db: &'db dyn HirAnalysisDb,
    ) -> impl Iterator<Item = Binder<'db, TyId<'db>>> + 'a {
        (0..self.num_types()).map(move |i| self.ty(db, i))
    }

    pub fn num_types(&self) -> usize {
        self.tys.len()
    }

    pub(crate) fn new(tys: Vec<Partial<HirTyId<'db>>>, scope: ScopeId<'db>) -> Self {
        Self { tys, scope }
    }
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, derive_more::From, salsa::Supertype, SalsaValue,
)]
pub enum AdtRef<'db> {
    Enum(Enum<'db>),
    Struct(Struct<'db>),
}

impl<'db> AdtRef<'db> {
    pub fn try_from_item(item: ItemKind<'db>) -> Option<Self> {
        match item {
            ItemKind::Enum(x) => Some(x.into()),
            ItemKind::Struct(x) => Some(x.into()),
            _ => None,
        }
    }

    pub fn scope(self) -> ScopeId<'db> {
        match self {
            Self::Enum(e) => e.scope(),
            Self::Struct(s) => s.scope(),
        }
    }

    pub fn as_item(self) -> ItemKind<'db> {
        match self {
            AdtRef::Enum(e) => e.into(),
            AdtRef::Struct(s) => s.into(),
        }
    }

    pub fn name(self, db: &'db dyn HirAnalysisDb) -> Option<IdentId<'db>> {
        match self {
            AdtRef::Enum(e) => e.name(db),
            AdtRef::Struct(s) => s.name(db),
        }
        .to_opt()
    }

    pub fn kind_name(self) -> &'static str {
        self.as_item().kind_name()
    }

    pub fn name_span(self, db: &'db dyn HirAnalysisDb) -> DynLazySpan<'db> {
        self.scope()
            .name_span(db)
            .unwrap_or_else(DynLazySpan::invalid)
    }

    pub fn is_must_use(self, db: &'db dyn HirAnalysisDb) -> bool {
        match self {
            AdtRef::Enum(enum_) => enum_.is_must_use(db),
            AdtRef::Struct(struct_) => struct_.is_must_use(db),
        }
    }

    pub fn is_view(self, db: &'db dyn HirAnalysisDb) -> bool {
        match self {
            AdtRef::Enum(enum_) => enum_.is_view(db),
            AdtRef::Struct(struct_) => struct_.is_view(db),
        }
    }

    /// Returns the semantic ADT definition for this reference.
    /// Thin wrapper over the tracked `lower_adt` query for ergonomic use at call sites.
    pub fn as_adt(self, db: &'db dyn HirAnalysisDb) -> AdtDef<'db> {
        crate::core::adt_lower::lower_adt(db, self)
    }

    pub(crate) fn generic_owner(self) -> GenericParamOwner<'db> {
        match self {
            AdtRef::Enum(e) => e.into(),
            AdtRef::Struct(s) => s.into(),
        }
    }
}

/// Struct for downstream diagnostics that refer to cycle members.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AdtCycleMember<'db> {
    pub adt: AdtDef<'db>,
    pub field_idx: usize,
    pub ty_idx: usize,
}

/// Instantiates an ADT field's type with `explicit_args`; omitted trailing
/// arguments keep their declaration formals.
pub fn instantiate_adt_field_shape<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
    variant_idx: usize,
    field_idx: usize,
    explicit_args: &[TyId<'db>],
) -> TyId<'db> {
    instantiate_adt_field_shape_in_mode(
        db,
        adt,
        variant_idx,
        field_idx,
        explicit_args,
        ConstBodyLowering::Eager,
    )
}

pub(crate) fn instantiate_adt_field_for_concrete_demand<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
    variant_idx: usize,
    field_idx: usize,
    canonical_args: &[TyId<'db>],
    source_args: &[TyId<'db>],
) -> ConcreteTypeView<'db> {
    ConcreteTypeView {
        canonical: instantiate_adt_field_shape_in_mode(
            db,
            adt,
            variant_idx,
            field_idx,
            canonical_args,
            ConstBodyLowering::Eager,
        ),
        source: instantiate_adt_field_source_for_concrete_demand(
            db,
            adt,
            variant_idx,
            field_idx,
            source_args,
        ),
    }
}

/// The canonical field type supplies layout identity; the source view keeps
/// anonymous const bodies and their captures available for concrete errors.
#[derive(Clone, Copy)]
pub(crate) struct ConcreteTypeView<'db> {
    pub canonical: TyId<'db>,
    pub source: TyId<'db>,
}

impl<'db> ConcreteTypeView<'db> {
    pub(crate) fn new(canonical: TyId<'db>, source: TyId<'db>) -> Self {
        Self { canonical, source }
    }

    pub(crate) fn identity(ty: TyId<'db>) -> Self {
        Self::new(ty, ty)
    }
}

pub(crate) fn instantiate_adt_field_source_for_concrete_demand<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
    variant_idx: usize,
    field_idx: usize,
    source_args: &[TyId<'db>],
) -> TyId<'db> {
    instantiate_adt_field_shape_in_mode(
        db,
        adt,
        variant_idx,
        field_idx,
        source_args,
        ConstBodyLowering::Deferred,
    )
}

fn instantiate_adt_field_shape_in_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
    variant_idx: usize,
    field_idx: usize,
    explicit_args: &[TyId<'db>],
    const_bodies: ConstBodyLowering,
) -> TyId<'db> {
    let domain = ParamDomainId::full(db, ParamSchemaId::full(db, adt.as_generic_param_owner(db)));
    adt.fields(db)
        .get(variant_idx)
        .filter(|variant| field_idx < variant.num_types() && explicit_args.len() <= domain.len(db))
        .map_or_else(
            || TyId::invalid(db, InvalidCause::Other),
            |variant| {
                // Omitted trailing arguments keep their declaration formals.
                let subst = CompleteSubst::with_prefix(db, domain, explicit_args);
                variant
                    .ty_in_mode(db, field_idx, const_bodies)
                    .instantiate_subst(db, &subst)
                    .expect("ADT field uses its declaration domain")
            },
        )
}

struct AdtCollector<'a, 'db> {
    db: &'db dyn HirAnalysisDb,
    include_abstract: bool,
    visited_tys: &'a mut FxHashSet<TyId<'db>>,
    seen: &'a mut FxHashSet<TyId<'db>>,
    work: Vec<(AdtDef<'db>, TyId<'db>)>,
}

impl<'db> TyVisitor<'db> for AdtCollector<'_, 'db> {
    fn db(&self) -> &'db dyn HirAnalysisDb {
        self.db
    }

    fn visit_ty(&mut self, ty: TyId<'db>) {
        if !self.visited_tys.insert(ty) {
            return;
        }
        // `walk_ty` visits curried partial `TyApp` nodes of multi-parameter
        // ADTs (e.g. `Result<E>` inside `Result<E, T>`); only record fully
        // applied concrete ADTs whose arguments match `adt.params`.
        if (self.include_abstract || !ty.has_param(self.db))
            && !ty.has_invalid(self.db)
            && let Some(adt) = ty.adt_def(self.db)
            && ty.generic_args(self.db).len() == adt.params(self.db).len()
            && self.seen.insert(ty)
        {
            self.work.push((adt, ty));
        }
        walk_ty(self, ty);
    }
}

/// Collects every struct or enum type referenced in `typed_body` with all its
/// arguments applied, and recursively the types of their instantiated fields.
/// A type with a generic parameter among its arguments is collected only when
/// `include_abstract`.
pub(crate) fn collect_concrete_adts<'db>(
    db: &'db dyn HirAnalysisDb,
    typed_body: &TypedBody<'db>,
    include_abstract: bool,
    seen: &mut FxHashSet<TyId<'db>>,
    found: &mut Vec<(AdtDef<'db>, TyId<'db>)>,
) -> bool {
    const MAX_CYCLIC_ADT_EXPANSIONS: usize = 64;
    const MAX_RECURSIVE_ADT_DEPTH: usize = 64;
    const MAX_PROJECTION_EXPANSION_DEPTH: usize = 64;
    const MAX_TOTAL_RECURSIVE_ADT_EXPANSIONS: usize = 4096;

    #[derive(Default)]
    struct CycleBudgetState<'db> {
        active_budgets: FxHashMap<AdtDef<'db>, FxHashMap<AdtDef<'db>, usize>>,
        cyclic_depth: usize,
        projection_depth: usize,
        total_recursive_expansions: usize,
    }

    impl<'db> CycleBudgetState<'db> {
        fn exit_adt(
            &mut self,
            scc_adt: Option<(AdtDef<'db>, AdtDef<'db>)>,
            via_cyclic_field: bool,
            via_projection: bool,
            prev_active: usize,
            restored_budget: Option<(AdtDef<'db>, FxHashMap<AdtDef<'db>, usize>)>,
        ) {
            if via_cyclic_field {
                self.cyclic_depth -= 1;
            }
            if via_projection {
                self.projection_depth -= 1;
            }
            if let Some((scc, adt)) = scc_adt {
                if prev_active == 0 {
                    if let Some(inner) = self.active_budgets.get_mut(&scc) {
                        inner.remove(&adt);
                        if inner.is_empty() {
                            self.active_budgets.remove(&scc);
                        }
                    }
                } else {
                    self.active_budgets
                        .entry(scc)
                        .or_default()
                        .insert(adt, prev_active);
                }
            }
            if let Some((s, prev)) = restored_budget {
                self.active_budgets.insert(s, prev);
            }
        }
    }

    let mut visited_tys = FxHashSet::default();
    let mut collector = AdtCollector {
        db,
        include_abstract,
        visited_tys: &mut visited_tys,
        seen,
        work: Vec::new(),
    };
    typed_body.visit_body_types(&mut collector);
    let initial = collector.work;
    if initial.is_empty() {
        return false;
    }

    let mut root_seen = FxHashSet::default();
    let root_adts: Vec<_> = initial
        .iter()
        .filter_map(|&(adt, _)| root_seen.insert(adt).then_some(adt))
        .collect();
    let mut growth = field_graph_growth(db, root_adts);

    enum Step<'db> {
        Enter {
            adt: AdtDef<'db>,
            ty: TyId<'db>,
            suspend_scc: Option<AdtDef<'db>>,
            via_cyclic_field: bool,
            via_projection: bool,
        },
        Leave {
            adt: AdtDef<'db>,
            scc_adt: Option<(AdtDef<'db>, AdtDef<'db>)>,
            via_cyclic_field: bool,
            via_projection: bool,
            prev_active: usize,
            restored_budget: Option<(AdtDef<'db>, FxHashMap<AdtDef<'db>, usize>)>,
        },
    }

    let mut truncated = false;
    let mut active_adts: FxHashMap<AdtDef<'db>, usize> = FxHashMap::default();
    let mut cycles = CycleBudgetState::default();
    let mut stack: Vec<Step<'db>> = initial
        .into_iter()
        .rev()
        .map(|(adt, ty)| Step::Enter {
            adt,
            ty,
            suspend_scc: None,
            via_cyclic_field: false,
            via_projection: false,
        })
        .collect();

    while let Some(step) = stack.pop() {
        let Step::Enter {
            adt,
            ty,
            suspend_scc,
            via_cyclic_field,
            via_projection,
        } = step
        else {
            if let Step::Leave {
                adt,
                scc_adt,
                via_cyclic_field,
                via_projection,
                prev_active,
                restored_budget,
            } = step
            {
                if let Some(count) = active_adts.get_mut(&adt) {
                    *count -= 1;
                    if *count == 0 {
                        active_adts.remove(&adt);
                    }
                }
                cycles.exit_adt(
                    scc_adt,
                    via_cyclic_field,
                    via_projection,
                    prev_active,
                    restored_budget,
                );
            }
            continue;
        };
        growth.ensure_classified(db, adt);
        // A growing type, rejected where it is defined, reaches a new type
        // through each field, so its fields are never searched.
        if growth.value_growing.contains(&adt) {
            found.push((adt, ty));
            continue;
        }
        let restored_budget =
            suspend_scc.and_then(|s| cycles.active_budgets.remove(&s).map(|prev| (s, prev)));
        let scc = growth.cyclic_scc.get(&adt).copied();
        let repeating_adt = active_adts.contains_key(&adt);
        let active = scc
            .and_then(|s| cycles.active_budgets.get(&s)?.get(&adt).copied())
            .unwrap_or(0);
        let recursive_cyclic = via_cyclic_field && repeating_adt;
        let recursive_projection = via_projection && repeating_adt;
        let is_recursive =
            (scc.is_some() && active > 0) || recursive_projection || recursive_cyclic;
        if (recursive_cyclic && cycles.cyclic_depth >= MAX_RECURSIVE_ADT_DEPTH)
            || (recursive_projection && cycles.projection_depth >= MAX_PROJECTION_EXPANSION_DEPTH)
            || (scc.is_some() && active >= MAX_CYCLIC_ADT_EXPANSIONS)
            || (is_recursive
                && cycles.total_recursive_expansions >= MAX_TOTAL_RECURSIVE_ADT_EXPANSIONS)
        {
            cycles.exit_adt(None, false, false, 0, restored_budget);
            truncated = true;
            continue;
        }
        found.push((adt, ty));
        if is_recursive {
            cycles.total_recursive_expansions += 1;
        }
        if recursive_cyclic {
            cycles.cyclic_depth += 1;
        }
        if recursive_projection {
            cycles.projection_depth += 1;
        }
        if let Some(scc) = scc {
            cycles
                .active_budgets
                .entry(scc)
                .or_default()
                .insert(adt, active + 1);
        }
        let args = ty.generic_args(db);
        let mut next_children = Vec::new();
        // Expand non-cyclic fields before cyclic non-growing fields, and
        // growing fields last, so finite nested instances and parameter
        // permutations are never cut off by a cyclic or growing sibling.
        for (cyclic_pass, growing_pass) in [(false, false), (true, false), (true, true)] {
            for (variant_idx, variant) in adt.fields(db).iter().enumerate() {
                for field_idx in 0..variant.num_types() {
                    let member = AdtCycleMember {
                        adt,
                        field_idx: variant_idx,
                        ty_idx: field_idx,
                    };
                    let is_growing_field = growth.growing_fields.contains(&member);
                    let is_cyclic_field =
                        growth.cyclic_fields.contains(&member) || is_growing_field;
                    if is_cyclic_field != cyclic_pass || is_growing_field != growing_pass {
                        continue;
                    }
                    let child_suspend = scc.filter(|_| !is_cyclic_field);
                    let mut collector = AdtCollector {
                        db,
                        include_abstract,
                        visited_tys: &mut visited_tys,
                        seen,
                        work: Vec::new(),
                    };
                    let raw_field_ty =
                        instantiate_adt_field_shape(db, adt, variant_idx, field_idx, args);
                    let field_ty = normalize_ty_preserving_validity(
                        db,
                        raw_field_ty,
                        adt.scope(db),
                        PredicateListId::empty_list(db),
                    );
                    let child_via_projection = field_ty != raw_field_ty;
                    field_ty.visit_with(&mut collector);
                    for (field_adt, field_ty) in collector.work {
                        if is_growing_field
                            && growth.field_growing.contains(&field_adt)
                            && (field_adt == adt || active_adts.contains_key(&field_adt))
                        {
                            found.push((field_adt, field_ty));
                            continue;
                        }
                        next_children.push((
                            field_adt,
                            field_ty,
                            child_suspend,
                            is_cyclic_field,
                            child_via_projection,
                        ));
                    }
                }
            }
        }
        if !next_children.is_empty() {
            *active_adts.entry(adt).or_insert(0) += 1;
            stack.push(Step::Leave {
                adt,
                scc_adt: scc.map(|s| (s, adt)),
                via_cyclic_field: recursive_cyclic,
                via_projection: recursive_projection,
                prev_active: active,
                restored_budget,
            });
            for (
                field_adt,
                field_ty,
                child_suspend,
                child_via_cyclic_field,
                child_via_projection,
            ) in next_children.into_iter().rev()
            {
                stack.push(Step::Enter {
                    adt: field_adt,
                    ty: field_ty,
                    suspend_scc: child_suspend,
                    via_cyclic_field: child_via_cyclic_field,
                    via_projection: child_via_projection,
                });
            }
        } else {
            cycles.exit_adt(
                scc.map(|s| (s, adt)),
                recursive_cyclic,
                recursive_projection,
                active,
                restored_budget,
            );
        }
    }
    truncated
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        analysis::ty::{ty_def::TyId, ty_lower::lower_type_alias},
        core::adt_lower::lower_adt,
        test_db::HirAnalysisTestDb,
    };

    fn find_adt<'db>(
        db: &'db HirAnalysisTestDb,
        module: crate::hir_def::TopLevelMod<'db>,
        name: &str,
    ) -> AdtDef<'db> {
        let s = module
            .all_structs(db)
            .iter()
            .copied()
            .find(|s| s.name(db).to_opt().is_some_and(|n| n.data(db) == name))
            .unwrap_or_else(|| panic!("{name} struct"));
        lower_adt(db, AdtRef::Struct(s))
    }

    fn find_alias_ty<'db>(
        db: &'db HirAnalysisTestDb,
        module: crate::hir_def::TopLevelMod<'db>,
        name: &str,
    ) -> TyId<'db> {
        let alias = module
            .all_type_aliases(db)
            .iter()
            .copied()
            .find(|a| a.name(db).to_opt().is_some_and(|n| n.data(db) == name))
            .unwrap_or_else(|| panic!("type alias {name}"));
        lower_type_alias(db, alias)
            .alias_to(db)
            .instantiate_identity()
    }

    #[test]
    fn collect_concrete_adts_deduplicates_shared_type_dag() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("shared_dag.fe".into(), "pub struct Pair<A, B> {}\n");
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let pair_adt = lower_adt(&db, AdtRef::Struct(module.all_structs(&db)[0]));
        let pair_base = TyId::adt(&db, pair_adt);
        let mut ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U8)));
        for _ in 0..30 {
            ty = TyId::app(&db, TyId::app(&db, pair_base, ty), ty);
        }
        let mut visited_tys = FxHashSet::default();
        let mut seen = FxHashSet::default();
        let mut collector = AdtCollector {
            db: &db,
            include_abstract: true,
            visited_tys: &mut visited_tys,
            seen: &mut seen,
            work: Vec::new(),
        };
        ty.visit_with(&mut collector);
        assert_eq!(collector.work.len(), 30);
        assert_eq!(visited_tys.len(), 62);
    }

    #[test]
    fn ty_pinned_part_handles_finite_recursive_cycles_and_projection_chains() {
        let mut db = HirAnalysisTestDb::default();
        let mut src = String::from(
            "use core::marker::{Pinned, Storage}\n\
             pub struct PinTy {}\n\
             impl Pinned for PinTy { type Space = Storage }\n\
             pub struct Wrap<T> { pub inner: T }\n\
             pub struct Ring<T, const N: usize> {\n\
                 pub next: *Ring<T, { (N + 1) % 2 }>,\n\
                 pub item: T,\n\
             }\n\
             pub struct Ring65<T, const N: usize> {\n\
                 pub next: *Ring65<T, { (N + 1) % 65 }>,\n\
                 pub item: T,\n\
             }\n\
             pub struct HasRing65AndPin { pub r: Ring65<u8, 0>, pub p: PinTy }\n\
             pub trait SameNext { type Out }\n\
             pub struct SameStep0 {}\n\
             impl SameNext for SameStep0 { type Out = PinTy }\n\
             pub struct SameWrap<T: SameNext> { pub inner: T::Out }\n\
             pub type Wrap0 = u8\n\
             pub type PinWrap0 = PinTy\n",
        );
        for i in 1..=70 {
            let prev = i - 1;
            src.push_str(&format!(
                "pub type Wrap{i} = Wrap<Wrap{prev}>\n\
                 pub type PinWrap{i} = Wrap<PinWrap{prev}>\n\
                 pub struct SameStep{i} {{}}\n\
                 impl SameNext for SameStep{i} {{ type Out = SameWrap<SameStep{prev}> }}\n"
            ));
        }
        src.push_str("pub struct Chain69<T> { pub item: T }\n");
        for i in (0..69).rev() {
            let next = i + 1;
            src.push_str(&format!(
                "pub struct Chain{i}<T> {{ pub next: Chain{next}<T> }}\n"
            ));
        }
        src.push_str(
            "pub type SameWrapProj70 = SameWrap<SameStep70>\n\
             pub type AcyclicChainUnpinned = Chain0<u8>\n\
             pub type AcyclicChainPinned = Chain0<PinTy>\n\
             pub type Ring65Alias = Ring65<u8, 0>\n\
             pub type PinRing65Alias = Ring65<PinTy, 0>\n\
             pub type HasRing65AndPinAlias = HasRing65AndPin\n",
        );
        let file = db.new_stand_alone("pinned_cycles.fe".into(), &src);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);

        assert!(!adt_grows(&db, find_adt(&db, module, "Chain0")));
        assert!(
            find_alias_ty(&db, module, "Wrap70")
                .pinned_part(&db)
                .is_none()
        );
        assert!(
            find_alias_ty(&db, module, "PinWrap70")
                .pinned_part(&db)
                .is_some()
        );
        assert!(
            find_alias_ty(&db, module, "SameWrapProj70")
                .pinned_part(&db)
                .is_some()
        );
        assert!(
            find_alias_ty(&db, module, "AcyclicChainUnpinned")
                .pinned_part(&db)
                .is_none()
        );
        assert!(
            find_alias_ty(&db, module, "AcyclicChainPinned")
                .pinned_part(&db)
                .is_some()
        );
        assert!(
            find_alias_ty(&db, module, "Ring65Alias")
                .pinned_part(&db)
                .is_none()
        );
        assert!(
            find_alias_ty(&db, module, "PinRing65Alias")
                .pinned_part(&db)
                .is_some()
        );
        assert!(
            find_alias_ty(&db, module, "HasRing65AndPinAlias")
                .pinned_part(&db)
                .is_some()
        );
    }

    #[test]
    fn adt_grows_and_ingot_cycles_detect_growing_cycles() {
        let mut db = HirAnalysisTestDb::default();
        let src = "\
#[pinned]
pub struct PinTy {}
pub struct Wrap<T> { pub inner: T }
pub struct Grow<T> { pub next: *Grow<Wrap<T>>, pub item: T }
pub struct MutGrowA<T> { pub b: *MutGrowB<T> }
pub struct MutGrowB<T> { pub a: *MutGrowA<Wrap<T>> }
pub struct InterlockZ<T> { pub a: *InterlockA<T>, pub w: *InterlockW<T>, pub item: T }
pub struct InterlockA<T> { pub b: *InterlockB<T> }
pub struct InterlockB<T> { pub a: *InterlockA<T>, pub z: *InterlockZ<T> }
pub struct InterlockW<T> { pub b: *InterlockB<T> }
pub struct GrowInterlockZ<T> { pub a: *GrowInterlockA<T>, pub w: *GrowInterlockW<T>, pub item: T }
pub struct GrowInterlockA<T> { pub b: *GrowInterlockB<T> }
pub struct GrowInterlockB<T> { pub a: *GrowInterlockA<T>, pub z: *GrowInterlockZ<Wrap<T>> }
pub struct GrowInterlockW<T> { pub b: *GrowInterlockB<T> }
pub type GrowPinAlias = Grow<PinTy>
pub type MutGrowAPinAlias = MutGrowA<PinTy>
";
        let file = db.new_stand_alone("growing_cycles.fe".into(), src);
        let (module, _) = db.top_mod(file);

        assert!(adt_grows(&db, find_adt(&db, module, "Grow")));
        assert!(adt_grows(&db, find_adt(&db, module, "MutGrowA")));
        assert!(adt_grows(&db, find_adt(&db, module, "MutGrowB")));
        assert!(
            find_alias_ty(&db, module, "GrowPinAlias")
                .pinned_part(&db)
                .is_none()
        );
        assert!(
            find_alias_ty(&db, module, "MutGrowAPinAlias")
                .pinned_part(&db)
                .is_none()
        );

        for name in ["InterlockZ", "InterlockA", "InterlockB", "InterlockW"] {
            assert!(!adt_grows(&db, find_adt(&db, module, name)));
        }
        for name in [
            "GrowInterlockZ",
            "GrowInterlockA",
            "GrowInterlockB",
            "GrowInterlockW",
        ] {
            assert!(adt_grows(&db, find_adt(&db, module, name)));
        }

        let cycles = crate::semantic::ingot_growing_cycles(&db, module.ingot(&db));
        assert!(cycles.adts.contains(&find_adt(&db, module, "Grow")));
        assert!(cycles.adts.contains(&find_adt(&db, module, "MutGrowA")));
        assert!(cycles.adts.contains(&find_adt(&db, module, "MutGrowB")));
        assert!(
            cycles
                .adts
                .contains(&find_adt(&db, module, "GrowInterlockZ"))
        );
        assert!(!cycles.adts.contains(&find_adt(&db, module, "InterlockZ")));
        assert!(
            cycles
                .growing_fields
                .iter()
                .any(|member| member.adt == find_adt(&db, module, "Grow") && member.field_idx == 0)
        );
    }

    #[test]
    fn ingot_growing_cycles_preserves_shared_type_dags() {
        let mut db = HirAnalysisTestDb::default();
        let mut src = String::from(
            "pub struct Wrap<T> { pub inner: T }\n\
             pub type Shared0 = u8\n",
        );
        for i in 1..=14 {
            let prev = i - 1;
            src.push_str(&format!(
                "pub type Shared{i} = (Shared{prev}, Shared{prev})\n"
            ));
        }
        src.push_str("pub struct SharedFields<T> {\n    pub item: T,\n");
        for i in 0..64 {
            src.push_str(&format!("    pub f{i}: Shared14,\n"));
        }
        src.push_str(
            "}\npub struct SharedRing<T> {\n    pub next: *SharedRing<T>,\n    pub item: T,\n",
        );
        for i in 0..64 {
            src.push_str(&format!("    pub f{i}: Shared14,\n"));
        }
        src.push_str("}\npub struct SharedGrow<T> {\n    pub next: *SharedGrow<Wrap<T>>,\n");
        for i in 0..32 {
            src.push_str(&format!("    pub f{i}: Shared14,\n"));
        }
        for i in 0..32 {
            src.push_str(&format!(
                "    pub g{i}: (Shared14, *SharedGrow<Wrap<T>>),\n"
            ));
        }
        src.push_str("}\n");

        let file = db.new_stand_alone("shared_type_dags.fe".into(), &src);
        let (module, _) = db.top_mod(file);

        let shared_fields = find_adt(&db, module, "SharedFields");
        let shared_ring = find_adt(&db, module, "SharedRing");
        let shared_grow = find_adt(&db, module, "SharedGrow");
        assert!(!adt_grows(&db, shared_fields));
        assert!(!adt_grows(&db, shared_ring));
        assert!(adt_grows(&db, shared_grow));

        let cycles = crate::semantic::ingot_growing_cycles(&db, module.ingot(&db));
        assert!(!cycles.adts.contains(&shared_fields));
        assert!(!cycles.adts.contains(&shared_ring));
        assert!(cycles.adts.contains(&shared_grow));
        assert!(cycles.cyclic_scc.contains_key(&shared_ring));
        let ring_cyclic_fields: Vec<_> = cycles
            .cyclic_fields
            .iter()
            .filter(|member| member.adt == shared_ring)
            .map(|member| member.ty_idx)
            .collect();
        assert_eq!(ring_cyclic_fields, vec![0]);

        let mut grow_fields: Vec<_> = cycles
            .growing_fields
            .iter()
            .filter(|member| member.adt == shared_grow)
            .map(|member| member.ty_idx)
            .collect();
        grow_fields.sort_unstable();
        let expected_grow_fields: Vec<_> = std::iter::once(0).chain(33..=64).collect();
        assert_eq!(grow_fields, expected_grow_fields);
    }

    #[test]
    fn adt_grows_handles_wide_generic_parameter_lists() {
        let mut db = HirAnalysisTestDb::default();
        let params = (0..64)
            .map(|i| format!("T{i}"))
            .collect::<Vec<_>>()
            .join(", ");
        let mut nested_pairs = (0..64).map(|i| format!("T{i}")).collect::<Vec<_>>();
        while nested_pairs.len() > 1 {
            nested_pairs = nested_pairs
                .as_chunks::<2>()
                .0
                .iter()
                .map(|[a, b]| format!("({a}, {b})"))
                .collect();
        }
        let nested_tuple = &nested_pairs[0];
        let grow_args = std::iter::once("Wrap<T0>".to_string())
            .chain((1..64).map(|i| format!("T{i}")))
            .collect::<Vec<_>>()
            .join(", ");
        let src = format!(
            "pub struct Wrap<T> {{ pub inner: T }}\n\
             pub struct WideTarget<{params}> {{ pub head: T0 }}\n\
             pub struct WideDirect<{params}> {{ pub next: *WideTarget<{params}> }}\n\
             pub struct WideWrapped<{params}> {{ pub wrapped: Wrap<{nested_tuple}> }}\n\
             pub struct WideGrow<{params}> {{ pub next: *WideGrow<{grow_args}> }}\n"
        );

        let file = db.new_stand_alone("wide_generic_params.fe".into(), &src);
        let (module, _) = db.top_mod(file);

        assert!(!adt_grows(&db, find_adt(&db, module, "WideTarget")));
        assert!(!adt_grows(&db, find_adt(&db, module, "WideDirect")));
        assert!(!adt_grows(&db, find_adt(&db, module, "WideWrapped")));
        assert!(adt_grows(&db, find_adt(&db, module, "WideGrow")));
    }
}
