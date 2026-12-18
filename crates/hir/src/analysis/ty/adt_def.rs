use crate::hir_def::{
    Enum, EnumVariant, FieldParent, GenericParamOwner, IdentId, ItemKind, Partial, Struct,
    TypeId as HirTyId, VariantKind, scope_graph::ScopeId,
};
use crate::span::DynLazySpan;
use common::ingot::Ingot;
use salsa::SalsaValue;

use super::{
    binder::Binder,
    const_ty::ConstBodyLowering,
    corelib::resolve_core_trait,
    fold::TyFoldable,
    normalize::normalize_ty,
    provider::{AddressSpace, is_state_pin, pinned_space},
    trait_def::ImplementorOrigin,
    trait_resolution::{
        GoalSatisfiability, PredicateListId, TraitSolveCx, candidates::pin_candidates,
        constraint::collect_constraints, is_goal_satisfiable,
    },
    ty_def::{InvalidCause, PrimTy, TyBase, TyData, TyId},
    ty_lower::{
        CompleteSubst, GenericParamTypeSet, ParamDomainId, ParamSchemaId, lower_hir_ty_in_mode,
    },
    unify::UnificationTable,
};
use crate::analysis::HirAnalysisDb;
use crate::semantic::{GrowingCycles, adt_growing_cycles};
use rustc_hash::{FxHashMap, FxHashSet};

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

#[derive(Default)]
struct CycleBudgetState<'db> {
    active_budgets: FxHashMap<AdtDef<'db>, FxHashMap<AdtDef<'db>, usize>>,
    active_adts: FxHashMap<AdtDef<'db>, usize>,
    cyclic_depth: usize,
    projection_depth: usize,
    total_recursive_expansions: usize,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum PinnedPartOutcome<'db> {
    Unpinned,
    Pinned(TyId<'db>),
    BudgetExhausted,
}

/// The type that is or may be pinned that `ty` is or holds in a field, or
/// in a tuple or array element; see `TyId::pinned_part`.
#[salsa::tracked(returns(copy), cycle_initial = ty_pinned_part_outcome_cycle_initial)]
pub(crate) fn ty_pinned_part_outcome<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> PinnedPartOutcome<'db> {
    let mut seen = FxHashSet::default();
    let mut cycles = CycleBudgetState::default();
    walk_pinned_part(db, ty, None, &mut seen, &mut cycles, false, false)
}

pub(crate) fn ty_pinned_part<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<TyId<'db>> {
    match ty_pinned_part_outcome(db, ty) {
        PinnedPartOutcome::Pinned(pinned) => Some(pinned),
        PinnedPartOutcome::Unpinned | PinnedPartOutcome::BudgetExhausted => None,
    }
}

fn walk_pinned_part<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    growing: Option<&GrowingCycles<'db>>,
    seen: &mut FxHashSet<TyId<'db>>,
    cycles: &mut CycleBudgetState<'db>,
    via_cyclic_field: bool,
    via_projection: bool,
) -> PinnedPartOutcome<'db> {
    const MAX_CYCLIC_ADT_EXPANSIONS: usize = 64;
    const MAX_RECURSIVE_ADT_DEPTH: usize = 64;
    const MAX_PROJECTION_EXPANSION_DEPTH: usize = 64;
    const MAX_TOTAL_RECURSIVE_ADT_EXPANSIONS: usize = 4096;

    if !seen.insert(ty) {
        return PinnedPartOutcome::Unpinned;
    }
    match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Adt(adt)) => {
            if ty.may_be_pinned(db) {
                return PinnedPartOutcome::Pinned(ty);
            }
            // A type not applied to all its arguments has no values. A
            // growing type, rejected where it is defined, reaches a new type
            // through each pointer, so its fields are never searched.
            let args = ty.generic_args(db);
            if args.len() != adt.params(db).len() {
                return PinnedPartOutcome::Unpinned;
            }
            let g = match growing {
                Some(g) if g.checked.contains(adt) => g,
                _ => adt_growing_cycles(db, *adt),
            };
            if g.adts.contains(adt) {
                return PinnedPartOutcome::Unpinned;
            }
            let scc = g.cyclic_scc.get(adt).copied();
            let repeating_adt = cycles.active_adts.contains_key(adt);
            let active = scc
                .and_then(|s| cycles.active_budgets.get(&s)?.get(adt).copied())
                .unwrap_or(0);
            let recursive_cyclic = via_cyclic_field && repeating_adt;
            let recursive_projection = via_projection && repeating_adt;
            let is_recursive =
                (scc.is_some() && active > 0) || recursive_projection || recursive_cyclic;
            if (recursive_cyclic && cycles.cyclic_depth >= MAX_RECURSIVE_ADT_DEPTH)
                || (recursive_projection
                    && cycles.projection_depth >= MAX_PROJECTION_EXPANSION_DEPTH)
                || (scc.is_some() && active >= MAX_CYCLIC_ADT_EXPANSIONS)
                || (is_recursive
                    && cycles.total_recursive_expansions >= MAX_TOTAL_RECURSIVE_ADT_EXPANSIONS)
            {
                seen.remove(&ty);
                return PinnedPartOutcome::BudgetExhausted;
            }
            if is_recursive {
                cycles.total_recursive_expansions += 1;
            }
            if recursive_cyclic {
                cycles.cyclic_depth += 1;
            }
            if recursive_projection {
                cycles.projection_depth += 1;
            }
            *cycles.active_adts.entry(*adt).or_insert(0) += 1;
            if let Some(scc) = scc {
                cycles
                    .active_budgets
                    .entry(scc)
                    .or_default()
                    .insert(*adt, active + 1);
            }
            // Expand non-cyclic fields before cyclic fields so finite nested
            // instances unwind without sharing recursive depth with cyclic edges.
            // A field of an associated type holds the type it names.
            let mut exhausted = false;
            let mut pinned = None;
            'walk: for cyclic_pass in [false, true] {
                for (variant_idx, variant) in adt.fields(db).iter().enumerate() {
                    for field_idx in 0..variant.num_types() {
                        let member = AdtCycleMember {
                            adt: *adt,
                            field_idx: variant_idx,
                            ty_idx: field_idx,
                        };
                        let is_cyclic_field = g.cyclic_fields.contains(&member);
                        if is_cyclic_field != cyclic_pass {
                            continue;
                        }
                        let suspend_scc = scc.filter(|_| !is_cyclic_field);
                        let suspended = suspend_scc.and_then(|s| cycles.active_budgets.remove(&s));
                        let raw_field_ty = variant.ty(db, field_idx).instantiate(db, args);
                        let field_ty = normalize_ty(
                            db,
                            raw_field_ty,
                            adt.scope(db),
                            PredicateListId::empty_list(db),
                        );
                        let field_via_projection = field_ty != raw_field_ty;
                        let found = walk_pinned_part(
                            db,
                            field_ty,
                            Some(g),
                            seen,
                            cycles,
                            is_cyclic_field,
                            field_via_projection,
                        );
                        if let (Some(s), Some(prev)) = (suspend_scc, suspended) {
                            cycles.active_budgets.insert(s, prev);
                        }
                        match found {
                            PinnedPartOutcome::Pinned(ty) => {
                                pinned = Some(ty);
                                break 'walk;
                            }
                            PinnedPartOutcome::BudgetExhausted => {
                                exhausted = true;
                            }
                            PinnedPartOutcome::Unpinned => {}
                        }
                    }
                }
            }
            let result = match pinned {
                Some(ty) => PinnedPartOutcome::Pinned(ty),
                None if exhausted => PinnedPartOutcome::BudgetExhausted,
                None => PinnedPartOutcome::Unpinned,
            };
            match cycles.active_adts.get_mut(adt) {
                Some(count) if *count > 1 => *count -= 1,
                _ => {
                    cycles.active_adts.remove(adt);
                }
            }
            if recursive_cyclic {
                cycles.cyclic_depth -= 1;
            }
            if recursive_projection {
                cycles.projection_depth -= 1;
            }
            if let Some(scc) = scc {
                if active == 0 {
                    if let Some(inner) = cycles.active_budgets.get_mut(&scc) {
                        inner.remove(adt);
                        if inner.is_empty() {
                            cycles.active_budgets.remove(&scc);
                        }
                    }
                } else {
                    cycles
                        .active_budgets
                        .entry(scc)
                        .or_default()
                        .insert(*adt, active);
                }
            }
            result
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_) | PrimTy::Array)) => {
            let mut exhausted = false;
            for elem in ty.generic_args(db) {
                match walk_pinned_part(
                    db,
                    *elem,
                    growing,
                    seen,
                    cycles,
                    via_cyclic_field,
                    via_projection,
                ) {
                    PinnedPartOutcome::Pinned(ty) => return PinnedPartOutcome::Pinned(ty),
                    PinnedPartOutcome::BudgetExhausted => exhausted = true,
                    PinnedPartOutcome::Unpinned => {}
                }
            }
            if exhausted {
                PinnedPartOutcome::BudgetExhausted
            } else {
                PinnedPartOutcome::Unpinned
            }
        }
        // A memory pointer's target lies in memory, where a pinned type never
        // does; a state pointer is a handle to a place in state.
        TyData::TyBase(TyBase::Prim(PrimTy::Ptr(
            AddressSpace::Memory | AddressSpace::Calldata | AddressSpace::Code,
        ))) => match ty.as_ptr(db) {
            Some((target, _)) => walk_pinned_part(
                db,
                target,
                growing,
                seen,
                cycles,
                via_cyclic_field,
                via_projection,
            ),
            None => PinnedPartOutcome::Unpinned,
        },
        _ => PinnedPartOutcome::Unpinned,
    }
}

fn ty_pinned_part_outcome_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: TyId<'db>,
) -> PinnedPartOutcome<'db> {
    PinnedPartOutcome::Unpinned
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        analysis::ty::{ty_def::TyId, ty_lower::lower_type_alias},
        core::adt_lower::lower_adt,
        test_db::HirAnalysisTestDb,
    };

    #[test]
    fn ty_pinned_part_preserves_independent_siblings_and_conservatively_pins_unbounded_recursion() {
        let mut db = HirAnalysisTestDb::default();
        let mut src = String::from(
            "use core::marker::{Pinned, Storage}\n\
             pub struct PinTy {}\n\
             impl Pinned for PinTy { type Space = Storage }\n",
        );
        for i in 0..70 {
            src.push_str(&format!("pub struct T{i} {{}}\n"));
        }
        src.push_str(
            "pub struct Ring<T, const N: usize> {\n\
                 pub next: *Ring<T, { (N + 1) % 2 }>,\n\
                 pub item: T,\n\
             }\n\
             pub struct Many {\n",
        );
        for i in 0..70 {
            src.push_str(&format!("    pub f{i}: Ring<T{i}, 0>,\n"));
        }
        src.push_str(
            "    pub last: Ring<PinTy, 0>,\n\
             }\n\
             pub struct ManyUnpinned {\n",
        );
        for i in 0..70 {
            src.push_str(&format!("    pub f{i}: Ring<T{i}, 0>,\n"));
        }
        src.push_str(
            "}\n\
             pub struct Wrap<T> { pub inner: T }\n\
             pub struct SimpleRing<T> { pub next: *SimpleRing<T>, pub item: T }\n\
             pub struct BadWrap<const N: usize> { pub next: Wrap<*BadWrap<{ N + 1 }>> }\n\
             pub struct Sneaky<T, const N: usize> { pub next: *Sneaky<*Sneaky<u8, { N + 1 }>, 0>, pub item: T }\n\
             pub struct PtrNode<const N: usize> { pub next: *PtrNode<{ N + 1 }> }\n\
             pub struct Perm<T0, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10> {\n\
                 pub rot: *Perm<T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T0>,\n\
                 pub swap: *Perm<T1, T0, T2, T3, T4, T5, T6, T7, T8, T9, T10>,\n\
             }\n\
             pub trait Next { type Item }\n\
             pub struct Counter<const N: usize> {}\n\
             pub struct ProjWrap<T: Next> { pub next: *T::Item }\n\
             impl<const N: usize> Next for Counter<N> {\n\
                 type Item = ProjWrap<Counter<{ N + 1 }>>\n\
             }\n\
             pub type ZeroPtr = PtrNode<0>\n\
             pub type NestedUnpinned = Ring<ManyUnpinned, 0>\n\
             pub type NestedPinned = Ring<Many, 0>\n\
             pub type ZeroBadWrap = BadWrap<0>\n\
             pub type ZeroSneaky = Sneaky<u8, 0>\n\
             pub type ZeroPerm = Perm<T0, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10>\n\
             pub type ZeroProjWrap = ProjWrap<Counter<0>>\n\
             pub type Wrap0 = u8\n\
             pub type PinWrap0 = PinTy\n\
             pub type SimpleRing0 = u8\n\
             pub type PinSimpleRing0 = PinTy\n\
             pub type ModRing0 = u8\n\
             pub type PinModRing0 = PinTy\n\
             pub trait ProjStep { type Out }\n\
             pub struct ProjStep1 {}\n\
             impl ProjStep for ProjStep1 { type Out = u8 }\n\
             pub struct PinProjStep1 {}\n\
             impl ProjStep for PinProjStep1 { type Out = PinTy }\n\
             pub struct ProjChain1 { pub inner: <ProjStep1 as ProjStep>::Out }\n\
             pub struct PinProjChain1 { pub inner: <PinProjStep1 as ProjStep>::Out }\n",
        );
        for i in 1..=70 {
            src.push_str(&format!("pub type Wrap{i} = Wrap<Wrap{}>\n", i - 1));
            src.push_str(&format!("pub type PinWrap{i} = Wrap<PinWrap{}>\n", i - 1));
            src.push_str(&format!(
                "pub type SimpleRing{i} = SimpleRing<SimpleRing{}>\n",
                i - 1
            ));
            src.push_str(&format!(
                "pub type PinSimpleRing{i} = SimpleRing<PinSimpleRing{}>\n",
                i - 1
            ));
            src.push_str(&format!(
                "pub type ModRing{i} = Ring<ModRing{}, 0>\n",
                i - 1
            ));
            src.push_str(&format!(
                "pub type PinModRing{i} = Ring<PinModRing{}, 0>\n",
                i - 1
            ));
            if i > 1 {
                let prev = i - 1;
                src.push_str(&format!(
                    "pub struct ProjStep{i} {{}}\n\
                     impl ProjStep for ProjStep{i} {{ type Out = ProjChain{prev} }}\n\
                     pub struct ProjChain{i} {{ pub inner: <ProjStep{i} as ProjStep>::Out }}\n\
                     pub struct PinProjStep{i} {{}}\n\
                     impl ProjStep for PinProjStep{i} {{ type Out = PinProjChain{prev} }}\n\
                     pub struct PinProjChain{i} {{ pub inner: <PinProjStep{i} as ProjStep>::Out }}\n"
                ));
            }
        }
        src.push_str(
            "pub struct Grid<const M: usize, const N: usize> {\n\
                 pub left: *Grid<{ M / 2 }, N>,\n\
                 pub right: *Grid<M, { N / 2 }>,\n\
             }\n\
             pub struct PinGrid<const M: usize, const N: usize> {\n\
                 pub left: *PinGrid<{ M / 2 }, N>,\n\
                 pub right: *PinGrid<M, { N / 2 }>,\n\
                 pub p: PinTy,\n\
             }\n\
             pub type Grid128 = Grid<128, 128>\n\
             pub type PinGrid128 = PinGrid<128, 128>\n\
             pub type ProjChainAlias = ProjChain70\n\
             pub type PinProjChainAlias = PinProjChain70\n",
        );
        for i in 0..70 {
            let next = (i + 1) % 70;
            src.push_str(&format!(
                "pub struct MutualRing{i} {{ pub next: *MutualRing{next} }}\n"
            ));
            if i == 69 {
                src.push_str(
                    "pub struct PinMutualRing69 { pub next: *PinMutualRing0, pub pin: PinTy }\n",
                );
            } else {
                src.push_str(&format!(
                    "pub struct PinMutualRing{i} {{ pub next: *PinMutualRing{next} }}\n"
                ));
            }
        }
        src.push_str(
            "pub struct Ring65<T, const N: usize> {\n\
                 pub next: *Ring65<T, { (N + 1) % 65 }>,\n\
                 pub item: T,\n\
             }\n\
             pub struct HasRing65AndPin {\n\
                 pub r: Ring65<u8, 0>,\n\
                 pub p: PinTy,\n\
             }\n\
             pub type MutualRingAlias = MutualRing0\n\
             pub type PinMutualRingAlias = PinMutualRing0\n\
             pub type Ring65Alias = Ring65<u8, 0>\n\
             pub type PinRing65Alias = Ring65<PinTy, 0>\n\
             pub type HasRing65AndPinAlias = HasRing65AndPin\n",
        );
        let file = db.new_stand_alone("pinned_siblings.fe".into(), &src);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let structs = module.all_structs(&db);
        let many = structs
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Many"))
            .expect("Many struct");
        let many_ty = TyId::adt(&db, lower_adt(&db, AdtRef::Struct(many)));
        assert!(
            many_ty.pinned_part(&db).is_some(),
            "Many should still find PinTy after 70 unpinned Ring siblings"
        );
        let alias_ty = |name: &str| {
            let alias = module
                .all_type_aliases(&db)
                .iter()
                .copied()
                .find(|a| a.name(&db).to_opt().is_some_and(|n| n.data(&db) == name))
                .unwrap_or_else(|| panic!("type alias {name}"));
            lower_type_alias(&db, alias).alias_to.instantiate_identity()
        };
        assert!(
            alias_ty("NestedUnpinned").pinned_part(&db).is_none(),
            "independent nested Ring cycles inside Ring<ManyUnpinned, 0> must not exhaust the outer budget"
        );
        assert!(
            alias_ty("NestedPinned").pinned_part(&db).is_some(),
            "Ring<Many, 0> should still report PinTy inside nested rings"
        );
        assert!(
            alias_ty("Wrap70").pinned_part(&db).is_none(),
            "70 nested non-cyclic finite Wrap layers must remain unpinned"
        );
        assert!(
            alias_ty("PinWrap70").pinned_part(&db).is_some(),
            "70 nested finite Wrap layers around PinTy must remain pinned"
        );
        assert!(
            alias_ty("SimpleRing70").pinned_part(&db).is_none(),
            "70 nested finite SimpleRing layers must remain unpinned"
        );
        assert!(
            alias_ty("PinSimpleRing70").pinned_part(&db).is_some(),
            "70 nested finite SimpleRing layers around PinTy must remain pinned"
        );
        assert!(
            alias_ty("ModRing70").pinned_part(&db).is_none(),
            "70 nested finite Ring layers must remain unpinned"
        );
        assert!(
            alias_ty("PinModRing70").pinned_part(&db).is_some(),
            "70 nested finite Ring layers around PinTy must remain pinned"
        );
        assert!(
            alias_ty("ProjChainAlias").pinned_part(&db).is_none(),
            "70 distinct non-recursive wrappers over associated-type projections must remain unpinned"
        );
        assert!(
            alias_ty("PinProjChainAlias").pinned_part(&db).is_some(),
            "70 distinct wrappers over associated-type projections ending in PinTy must remain pinned"
        );
        assert!(
            alias_ty("Grid128").pinned_part(&db).is_none(),
            "branching finite Grid<128, 128> (81 states, max depth 17) must remain unpinned"
        );
        assert!(
            alias_ty("PinGrid128").pinned_part(&db).is_some(),
            "Grid with PinTy must remain pinned"
        );
        assert!(
            alias_ty("MutualRingAlias").pinned_part(&db).is_none(),
            "finite 70-struct mutual pointer ring must remain unpinned"
        );
        assert!(
            alias_ty("PinMutualRingAlias").pinned_part(&db).is_some(),
            "70-struct mutual pointer ring containing PinTy must remain pinned"
        );
        assert!(
            alias_ty("Ring65Alias").pinned_part(&db).is_none(),
            "finite 65-element unpinned Ring65 cycle must not be classified as pinned"
        );
        assert!(
            alias_ty("PinRing65Alias").pinned_part(&db).is_some(),
            "65-element Ring65 cycle holding PinTy must remain pinned"
        );
        assert!(
            alias_ty("HasRing65AndPinAlias").pinned_part(&db).is_some(),
            "budget exhaustion on an earlier field must not mask a later pinned field"
        );
        for bounded in [
            "ZeroPtr",
            "ZeroBadWrap",
            "ZeroSneaky",
            "ZeroPerm",
            "ZeroProjWrap",
        ] {
            let ty = alias_ty(bounded);
            assert_eq!(
                ty_pinned_part_outcome(&db, ty),
                PinnedPartOutcome::BudgetExhausted,
                "{bounded}: computed recursion should report budget exhaustion"
            );
            assert!(
                ty.pinned_part(&db).is_none(),
                "{bounded}: budget exhaustion must not manufacture a pinned type"
            );
        }
    }
}
