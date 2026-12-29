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
    normalize::normalize_ty,
    provider::{AddressSpace, is_state_pin, pinned_space},
    trait_def::{ImplementorOrigin, impls_for_trait_def},
    trait_resolution::{GoalSatisfiability, PredicateListId, TraitSolveCx, is_goal_satisfiable},
    ty_def::{InvalidCause, PrimTy, TyBase, TyData, TyId},
    ty_lower::{CompleteSubst, GenericParamTypeSet, ParamDomainId, ParamSchemaId},
    unify::UnificationTable,
};
use crate::analysis::HirAnalysisDb;
use crate::semantic::adt_grows;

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
    let may_apply = impls_for_trait_def(db, adt.ingot_view(db), pinned)
        .iter()
        .any(|implementor| {
            // A pin to another space is an error at the implementation.
            if let ImplementorOrigin::Hir(impl_trait) = implementor.origin(db)
                && !is_state_pin(db, impl_trait)
            {
                return false;
            }
            let mut table = UnificationTable::new(db);
            let instance = table.instantiate_with_fresh_vars(*implementor);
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
        TyData::TyBase(TyBase::Adt(adt)) => adt_field_params(db, *adt, Hold::Possible).as_slice(),
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_) | PrimTy::Array | PrimTy::Ptr(_))) => &[],
        _ => return None,
    };
    ty.generic_args(db)
        .iter()
        .enumerate()
        .filter(|(idx, _)| held.get(*idx).copied().unwrap_or(true))
        .find_map(|(_, &arg)| arg.is_view(db).then_some(arg).or_else(|| arg.view_part(db)))
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
enum Hold {
    Possible,
    Definite,
}

/// Whether some field of `adt` holds a value of each of its parameters: an
/// argument for one that none does only distinguishes the type. Type lowering
/// asks this of every ADT it names, impl headers included, so the fields'
/// const bodies stay unevaluated: evaluating one proves bounds through those
/// impls, and a const holds no value anyway.
#[salsa::tracked(cycle_initial = adt_field_params_cycle_initial)]
fn adt_field_params<'db>(db: &'db dyn HirAnalysisDb, adt: AdtDef<'db>, mode: Hold) -> Vec<bool> {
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
        .map(|&param| fields.iter().any(|&field| holds(db, field, param, mode)))
        .collect()
}

/// Whether a value of `ty` holds a value of `param`: it is one, or holds one
/// through an argument of a tuple, an array or a pointer, or of an ADT
/// parameter that its fields hold. Dynamic fields can only establish possible
/// containment until substitution resolves their constructors.
fn holds<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, param: TyId<'db>, mode: Hold) -> bool {
    if ty == param {
        return true;
    }
    match ty.base_ty(db).data(db) {
        TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_) => mode == Hold::Possible,
        TyData::TyBase(TyBase::Adt(adt)) => {
            let held = adt_field_params(db, *adt, mode);
            ty.generic_args(db).iter().enumerate().any(|(idx, &arg)| {
                held.get(idx).copied().unwrap_or(mode == Hold::Possible)
                    && holds(db, arg, param, mode)
            })
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_) | PrimTy::Array | PrimTy::Ptr(_))) => ty
            .generic_args(db)
            .iter()
            .any(|&arg| holds(db, arg, param, mode)),
        _ => {
            mode == Hold::Possible
                && ty
                    .generic_args(db)
                    .iter()
                    .any(|&arg| holds(db, arg, param, mode))
        }
    }
}

// Until the fields are known, every parameter may be held.
fn adt_field_params_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    adt: AdtDef<'db>,
    mode: Hold,
) -> Vec<bool> {
    vec![mode == Hold::Possible; adt.params(db).len()]
}

/// Whether `ty` is or structurally holds a compile-time-only type (such as
/// `Type`), which cannot appear in runtime data structures, ABI/storage
/// layout, or runtime codegen.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum RuntimeShape {
    Representable,
    CompileTimeOnly,
    LimitExceeded,
}

impl RuntimeShape {
    pub(crate) fn type_value_error(self) -> Option<&'static str> {
        match self {
            Self::Representable => None,
            Self::CompileTimeOnly => Some("compile-time-only type cannot be a `Type` value"),
            Self::LimitExceeded => Some("runtime shape traversal limit exceeded"),
        }
    }
}

pub(crate) fn runtime_shape<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
) -> RuntimeShape {
    match structural_search(db, ty, assumptions, Leaf::CompileTime) {
        Search::Found => RuntimeShape::CompileTimeOnly,
        Search::Unknown => RuntimeShape::LimitExceeded,
        Search::Absent => RuntimeShape::Representable,
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub(super) enum Leaf {
    #[default]
    CompileTime,
    Root,
    Primitive(PrimTy),
}

impl Leaf {
    fn matches<'db>(self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
        match self {
            Self::CompileTime => {
                ty.is_core_compile_time_root(db)
                    || ty.is_core_meta_carrier(db)
                    || matches!(ty.base_ty(db).data(db), TyData::TyBase(TyBase::TypeVal(_)))
            }
            Self::Root => super::is_restricted_root_provider_ty(db, ty),
            Self::Primitive(expected) => matches!(ty.base_ty(db).data(db),
                TyData::TyBase(TyBase::Prim(prim)) if *prim == expected),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) enum Search {
    Found,
    Absent,
    Unknown,
}

#[salsa::tracked(returns(copy), cycle_initial = structural_cycle)]
pub(super) fn structural_search<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    assumptions: PredicateListId<'db>,
    leaf: Leaf,
) -> Search {
    let mut scan = StructuralScan {
        leaf,
        ..Default::default()
    };
    scan.scan_type(db, ty, assumptions)
}

const MAX_TOTAL_ADT_EXPANSIONS: usize = 16_384;
const MAX_ADT_REENTRIES: usize = 512;
const MAX_TOTAL_ADT_REENTRIES: usize = 4096;
const MAX_ACTIVE_ADT_INSTANTIATIONS: usize = 64;

// An ADT built entirely from parameters and fixed runtime
// constructors can only propagate leaves from its held arguments. Check
// the finite graph of field templates once, without expanding substitutions.
// Projections, computed types and applied parameters need the full scan.
fn has_only_structural_fields<'db>(
    db: &'db dyn HirAnalysisDb,
    root: AdtDef<'db>,
    leaf: Leaf,
    cache: &mut FxHashMap<TyId<'db>, bool>,
) -> bool {
    let root = TyId::adt(db, root);
    if let Some(&value) = cache.get(&root) {
        return value;
    }
    // Collect reverse dependencies before propagating nonstructural leaves.
    // A cycle is structural only when none of its exits reach such a leaf.
    let mut parents: FxHashMap<_, Vec<_>> = FxHashMap::default();
    let mut pending = vec![root];
    let mut seen = FxHashSet::default();
    let mut opaque = Vec::new();
    while let Some(ty) = pending.pop() {
        if !seen.insert(ty) {
            continue;
        }
        if let Some(&value) = cache.get(&ty) {
            if !value {
                opaque.push(ty);
            }
            continue;
        }
        if leaf.matches(db, ty) {
            opaque.push(ty);
            continue;
        }
        let (base, args) = ty.decompose_ty_app(db);
        let mut edge = |child| {
            parents.entry(child).or_default().push(ty);
            pending.push(child);
        };
        match base.data(db) {
            TyData::TyBase(TyBase::Adt(adt)) if args.is_empty() => {
                // Match adt_field_params: eager lowering can turn id(T) into T
                // and hide the computation that requires a full field scan.
                for fields in adt.fields(db) {
                    for i in 0..fields.num_types() {
                        let field = fields.ty_in_mode(db, i, ConstBodyLowering::Deferred);
                        edge(field.instantiate_identity());
                    }
                }
            }
            TyData::TyBase(TyBase::Adt(adt)) => {
                edge(base);
                let held = adt_field_params(db, *adt, Hold::Possible);
                for (idx, &arg) in args.iter().enumerate() {
                    if !matches!(leaf, Leaf::CompileTime) || held.get(idx).copied().unwrap_or(true)
                    {
                        edge(arg);
                    }
                }
            }
            TyData::TyBase(TyBase::Prim(_)) => args.iter().copied().for_each(edge),
            TyData::ConstTy(_) | TyData::Never => {}
            TyData::TyParam(_) if args.is_empty() => {}
            TyData::TyParam(_) | TyData::TyBase(TyBase::TraitFamily(_) | TyBase::Shape(_))
                if !matches!(leaf, Leaf::CompileTime) =>
            {
                args.iter().copied().for_each(edge)
            }
            _ => opaque.push(ty),
        }
    }
    while let Some(ty) = opaque.pop() {
        if seen.remove(&ty) {
            cache.insert(ty, false);
            if let Some(users) = parents.remove(&ty) {
                opaque.extend(users);
            }
        }
    }
    cache.extend(seen.into_iter().map(|ty| (ty, true)));
    cache[&root]
}

#[derive(Default)]
struct StructuralScan<'db> {
    blocked: FxHashSet<TyId<'db>>,
    leaf: Leaf,
    structural: FxHashMap<TyId<'db>, bool>,
    total_expansions: usize,
    total_reentries: usize,
    reentries: FxHashMap<AdtDef<'db>, usize>,
    active_counts: FxHashMap<AdtDef<'db>, usize>,
    seen: FxHashSet<TyId<'db>>,
}

impl<'db> StructuralScan<'db> {
    fn scan_type(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> Search {
        // A path may cross many distinct definitions before its first
        // reentry. Keep the continuation on the heap, including budget
        // restoration for siblings. Exact cycles add no new leaves.
        enum Work<'db> {
            Visit(TyId<'db>),
            Leave(AdtDef<'db>, Option<usize>),
            Finish(TyId<'db>, usize),
        }
        // An unfinished subtree may be reachable with more budget through
        // another parent. Memoize only completed searches across siblings.
        let mut active = FxHashSet::default();
        let mut truncated = Vec::new();
        let mut pending = vec![Work::Visit(ty)];
        while let Some(work) = pending.pop() {
            let ty = match work {
                Work::Visit(ty) => ty,
                Work::Finish(ty, start) => {
                    active.remove(&ty);
                    if truncated.len() == start {
                        self.seen.insert(ty);
                    } else {
                        truncated.truncate(start);
                        truncated.push(ty);
                    }
                    continue;
                }
                Work::Leave(adt, previous) => {
                    *self.active_counts.get_mut(&adt).unwrap() -= 1;
                    if let Some(previous) = previous {
                        self.reentries.insert(adt, previous);
                    }
                    continue;
                }
            };
            if self.seen.contains(&ty) || truncated.contains(&ty) || !active.insert(ty) {
                continue;
            }
            pending.push(Work::Finish(ty, truncated.len()));
            self.blocked.remove(&ty);
            if self.leaf.matches(db, ty) {
                return Search::Found;
            }
            if let Some((_, target)) = ty.as_capability(db) {
                pending.push(Work::Visit(target));
                continue;
            }
            let (base, args) = ty.decompose_ty_app(db);
            match base.data(db) {
                TyData::TyBase(TyBase::Shape(_) | TyBase::TraitFamily(_)) | TyData::TyParam(_)
                    if !matches!(self.leaf, Leaf::CompileTime) =>
                {
                    pending.extend(args.iter().rev().copied().map(Work::Visit));
                }
                TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_) | PrimTy::Array | PrimTy::Ptr(_))) => {
                    pending.extend(
                        args.iter()
                            .rev()
                            .copied()
                            .filter(|arg| !arg.is_const_ty(db))
                            .map(Work::Visit),
                    );
                }
                TyData::TyBase(TyBase::Closure(closure)) => {
                    pending.extend(closure.captures(db).iter().rev().copied().map(Work::Visit));
                }
                TyData::TyBase(TyBase::Adt(adt)) => {
                    let held = adt_field_params(db, *adt, Hold::Definite);
                    // Target restrictions govern naming a type, including
                    // phantom arguments. Runtime representation only follows
                    // arguments actually stored by the ADT.
                    let all_args = !matches!(self.leaf, Leaf::CompileTime);
                    let push_held = |pending: &mut Vec<Work<'db>>| {
                        pending.extend(args.iter().enumerate().rev().filter_map(|(idx, &arg)| {
                            ((all_args || held.get(idx).copied().unwrap_or(false))
                                && !arg.is_const_ty(db))
                            .then_some(Work::Visit(arg))
                        }));
                    };
                    let params = adt.params(db);
                    if args.len() > params.len() {
                        push_held(&mut pending);
                        continue;
                    }
                    let held = adt_field_params(db, *adt, Hold::Possible);
                    let held_projection = args.iter().enumerate().any(|(idx, &arg)| {
                        held.get(idx).copied().unwrap_or(true)
                            && !arg.is_const_ty(db)
                            && arg.has_projection(db)
                    });
                    // An applied parameter may become an ADT with projections
                    // in its fields. Such constructors need the full scan.
                    let computed_constructor = all_args
                        && args.iter().any(|arg| {
                            if arg.is_star_kind(db) {
                                return false;
                            }
                            let TyData::TyBase(TyBase::Adt(head)) = arg.base_ty(db).data(db) else {
                                return false;
                            };
                            !has_only_structural_fields(db, *head, self.leaf, &mut self.structural)
                        });
                    if !held_projection
                        && !computed_constructor
                        && has_only_structural_fields(db, *adt, self.leaf, &mut self.structural)
                    {
                        push_held(&mut pending);
                        continue;
                    }
                    // Even an acyclic graph can generate exponentially many instantiations.
                    if self.total_expansions >= MAX_TOTAL_ADT_EXPANSIONS {
                        self.blocked.insert(ty);
                        truncated.push(ty);
                        push_held(&mut pending);
                        continue;
                    }
                    // Nested ADTs get fresh local budgets but share the scan-wide limit.
                    let depth = self.active_counts.entry(*adt).or_default();
                    let prev_reentries = if *depth == 0 {
                        Some(self.reentries.insert(*adt, 0).unwrap_or(0))
                    } else {
                        if *depth >= MAX_ACTIVE_ADT_INSTANTIATIONS
                            || self.reentries.get(adt).copied().unwrap_or(0) >= MAX_ADT_REENTRIES
                            || self.total_reentries >= MAX_TOTAL_ADT_REENTRIES
                        {
                            self.blocked.insert(ty);
                            truncated.push(ty);
                            push_held(&mut pending);
                            continue;
                        }
                        *self.reentries.entry(*adt).or_default() += 1;
                        self.total_reentries += 1;
                        None
                    };
                    self.total_expansions += 1;
                    *depth += 1;
                    // Keep unapplied parameters symbolic while resolving known fields.
                    let partial;
                    let subst = if args.len() == params.len() {
                        args
                    } else {
                        partial = [args, &params[args.len()..]].concat();
                        &partial
                    };
                    pending.push(Work::Leave(*adt, prev_reentries));
                    let start = pending.len();
                    for field in adt.fields(db).iter().flat_map(|v| v.iter_types(db)) {
                        pending.push(Work::Visit(normalize_ty(
                            db,
                            field.instantiate(db, subst),
                            adt.scope(db),
                            assumptions,
                        )));
                    }
                    pending[start..].reverse();
                    push_held(&mut pending);
                }
                _ => {}
            }
        }
        if !self.blocked.is_empty() {
            Search::Unknown
        } else {
            Search::Absent
        }
    }
}

fn structural_cycle<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: TyId<'db>,
    _: PredicateListId<'db>,
    _: Leaf,
) -> Search {
    Search::Unknown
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

    pub(crate) fn ingot_view(self, db: &'db dyn HirAnalysisDb) -> crate::hir_def::IngotView<'db> {
        match self.adt_ref(db) {
            AdtRef::Enum(e) => e.top_mod(db).ingot_view(db),
            AdtRef::Struct(s) => s.top_mod(db).ingot_view(db),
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
    fn assumptions_with_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        PredicateListId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        use crate::analysis::semantic::access::trust::EvalObservations;
        use crate::analysis::ty::trait_resolution::constraint::collect_constraints_with_observations;

        match self.scope {
            ScopeId::Item(ItemKind::Struct(struct_)) => {
                let (preds, obs) =
                    collect_constraints_with_observations(db, GenericParamOwner::Struct(struct_));
                (preds.instantiate_identity(), obs)
            }
            ScopeId::Item(ItemKind::Enum(enum_)) => {
                let (preds, obs) =
                    collect_constraints_with_observations(db, GenericParamOwner::Enum(enum_));
                (preds.instantiate_identity(), obs)
            }
            _ => (PredicateListId::empty_list(db), EvalObservations::EMPTY),
        }
    }

    pub fn ty(&self, db: &'db dyn HirAnalysisDb, i: usize) -> Binder<'db, TyId<'db>> {
        self.ty_in_mode(db, i, ConstBodyLowering::Eager)
    }

    pub(crate) fn ty_with_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
        i: usize,
    ) -> (
        Binder<'db, TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        self.ty_in_mode_with_observations(db, i, ConstBodyLowering::Eager)
    }

    pub(crate) fn observations(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
        let mut obs = self.assumptions_with_observations(db).1;
        for i in 0..self.num_types() {
            obs = obs.union(db, self.ty_with_observations(db, i).1);
        }
        obs
    }

    /// Deferred const bodies keep anonymous bodies and their captures for
    /// concrete-demand diagnostics.
    fn ty_in_mode(
        &self,
        db: &'db dyn HirAnalysisDb,
        i: usize,
        const_bodies: ConstBodyLowering,
    ) -> Binder<'db, TyId<'db>> {
        self.ty_in_mode_with_observations(db, i, const_bodies).0
    }

    fn ty_in_mode_with_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
        i: usize,
        const_bodies: ConstBodyLowering,
    ) -> (
        Binder<'db, TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let (assumptions, mut obs) = self.assumptions_with_observations(db);
        let ty = if let Some(hir_ty) = self.tys[i].to_opt() {
            let (ty, ty_obs) = match const_bodies {
                ConstBodyLowering::Eager => {
                    crate::analysis::ty::ty_lower::lower_hir_ty_with_evidence(
                        db,
                        hir_ty,
                        self.scope,
                        assumptions,
                    )
                }
                ConstBodyLowering::Deferred => {
                    crate::analysis::ty::ty_lower::lower_hir_ty_deferred_with_evidence(
                        db,
                        hir_ty,
                        self.scope,
                        assumptions,
                    )
                }
            };
            obs = obs.union(db, ty_obs);
            ty
        } else {
            TyId::invalid(db, InvalidCause::ParseError)
        };

        let binder = match GenericParamOwner::from_item_opt(self.scope.item()) {
            Some(owner) => Binder::bind(owner, ty),
            None => Binder::closed(ty),
        };
        (binder, obs)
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
    instantiate_adt_field_shape_with_observations(db, adt, variant_idx, field_idx, explicit_args).0
}

pub(crate) fn instantiate_adt_field_shape_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
    variant_idx: usize,
    field_idx: usize,
    explicit_args: &[TyId<'db>],
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    instantiate_adt_field_shape_in_mode_with_observations(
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
    instantiate_adt_field_shape_in_mode_with_observations(
        db,
        adt,
        variant_idx,
        field_idx,
        explicit_args,
        const_bodies,
    )
    .0
}

fn instantiate_adt_field_shape_in_mode_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
    variant_idx: usize,
    field_idx: usize,
    explicit_args: &[TyId<'db>],
    const_bodies: ConstBodyLowering,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    use crate::analysis::semantic::access::trust::EvalObservations;

    let domain = ParamDomainId::full(db, ParamSchemaId::full(db, adt.as_generic_param_owner(db)));
    adt.fields(db)
        .get(variant_idx)
        .filter(|variant| field_idx < variant.num_types() && explicit_args.len() <= domain.len(db))
        .map_or_else(
            || {
                (
                    TyId::invalid(db, InvalidCause::Other),
                    EvalObservations::EMPTY,
                )
            },
            |variant| {
                // Omitted trailing arguments keep their declaration formals.
                let subst = CompleteSubst::with_prefix(db, domain, explicit_args);
                let (binder, obs) =
                    variant.ty_in_mode_with_observations(db, field_idx, const_bodies);
                let ty = binder
                    .instantiate_subst(db, &subst)
                    .expect("ADT field uses its declaration domain");
                (ty, obs)
            },
        )
}

#[cfg(test)]
mod compile_time_scan_tests {
    use super::*;
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn projected_fields_use_the_instantiated_item() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "projected_item.fe".into(),
            r#"trait Has { type Item }
struct Tag {}
impl Has for Tag { type Item = u8 }
impl Has for bool { type Item = Type }
struct S<T: Has, U> { value: T::Item }
struct Qualified<T: Has, U> { value: <T as Has>::Item }
"#,
        );
        let (module, _) = db.top_mod(file);
        let items = module.all_structs(&db);
        let [tag, short, qualified] =
            [0, 1, 2].map(|i| TyId::adt(&db, AdtRef::Struct(items[i]).as_adt(&db)));
        for head in [short, qualified] {
            let shape = |ty, unused| {
                let ty = TyId::app(&db, TyId::app(&db, head, ty), unused);
                runtime_shape(&db, ty, PredicateListId::empty_list(&db))
            };
            assert_eq!(
                shape(TyId::bool(&db), TyId::u8(&db)),
                RuntimeShape::CompileTimeOnly
            );
            assert_eq!(shape(tag, TyId::type_ty(&db)), RuntimeShape::Representable);
        }
    }

    #[test]
    fn computed_fields_only_hold_used_arguments() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "computed.fe".into(),
            r#"fn byte() -> Type { u8 }
fn id_ty(_ t: Type) -> Type { t }
type IdAlias<T> = id_ty(T)
struct ByteBox<T> { value: byte() }
struct Boxed<T> { value: id_ty(T) }
struct BoxedAlias<T> { value: IdAlias<T> }
"#,
        );
        let (module, _) = db.top_mod(file);
        let items = module.all_structs(&db);
        let shape = |index: usize| {
            let head = TyId::adt(&db, AdtRef::Struct(items[index]).as_adt(&db));
            let ty = TyId::app(&db, head, TyId::type_ty(&db));
            runtime_shape(&db, ty, PredicateListId::empty_list(&db))
        };
        assert_eq!(shape(1), RuntimeShape::CompileTimeOnly);
        assert_eq!(shape(2), RuntimeShape::CompileTimeOnly);
        assert_eq!(shape(0), RuntimeShape::Representable);
    }

    #[test]
    fn applied_constructor_determines_held_arguments() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "apply.fe".into(),
            r#"
struct Phantom<T> {}
struct Wrap<U> { value: U }
struct Apply<F: * -> *, T> { value: F<T> }
struct PhantomHolding<T> { value: Type }
struct Container { value: Apply<Phantom, Type> }
"#,
        );
        let (module, _) = db.top_mod(file);
        let items = module.all_structs(&db);
        let [phantom, wrap, apply, holding, container] =
            [0, 1, 2, 3, 4].map(|i| TyId::adt(&db, AdtRef::Struct(items[i]).as_adt(&db)));
        let shape = |ty| runtime_shape(&db, ty, PredicateListId::new(&db, vec![]));
        let applied = |f| TyId::app(&db, TyId::app(&db, apply, f), TyId::type_ty(&db));
        assert_eq!(shape(applied(phantom)), RuntimeShape::Representable);
        assert_eq!(shape(container), RuntimeShape::Representable);
        assert_eq!(shape(applied(wrap)), RuntimeShape::CompileTimeOnly);
        assert_eq!(
            shape(TyId::app(&db, holding, TyId::type_ty(&db))),
            RuntimeShape::CompileTimeOnly
        );
    }

    #[test]
    fn shared_constructed_type_dag() {
        use crate::analysis::ty::{
            trait_resolution::check_ty_wf,
            ty_check::constructed_type_is_valid,
            ty_error::{demanded_ground_const_cause, first_invalid_ty_cause},
        };
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("dag.fe".into(), "struct Node<A, B> { left: A, right: B }");
        let (module, _) = db.top_mod(file);
        let item = AdtRef::Struct(module.all_structs(&db)[0]);
        let node = TyId::adt(&db, item.as_adt(&db));
        let scope = item.scope();
        let assumptions = PredicateListId::new(&db, vec![]);
        let mut ty = TyId::u8(&db);
        for _ in 0..40 {
            ty = TyId::app(&db, TyId::app(&db, node, ty), ty);
        }
        assert_eq!(normalize_ty(&db, ty, scope, assumptions), ty);
        assert!(crate::analysis::ty::const_ty::ty_is_fully_ground(&db, ty));
        assert!(first_invalid_ty_cause(&db, ty).is_none());
        assert!(demanded_ground_const_cause(&db, ty).is_none());
        assert!(constructed_type_is_valid(
            &db,
            ty,
            scope,
            scope,
            assumptions
        ));
        assert!(check_ty_wf(&db, TraitSolveCx::new(&db, scope), ty).is_wf());
    }

    #[test]
    fn projected_siblings_reach_last_type_leaf() {
        let mut db = HirAnalysisTestDb::default();
        let mut source = String::from(
            r#"
trait Project { type Out }
struct S<T: Project> { value: <T as Project>::Out }
struct Root { x: u8 }
impl Project for Root { type Out = (
"#,
        );
        for i in 0..129 {
            source.push_str(&format!("S<Tag{i}>,"));
        }
        source.push_str(") }\n");
        for i in 0..129 {
            let out = if i == 128 { "Type" } else { "u8" };
            source.push_str(&format!(
                "struct Tag{i} {{ x: u8 }}\nimpl Project for Tag{i} {{ type Out = {out} }}\n"
            ));
        }
        let file = db.new_stand_alone("projected.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let structs = module.all_structs(&db);
        let [s, root] =
            [structs[0], structs[1]].map(|item| TyId::adt(&db, AdtRef::Struct(item).as_adt(&db)));
        assert!(TyId::app(&db, s, root).contains_compile_time_only(&db));
    }

    #[test]
    fn wide_tuple_reaches_final_type_field() {
        let mut db = HirAnalysisTestDb::default();
        let mut source = String::new();
        for i in 0..260 {
            source.push_str(&format!("struct A{i} {{ x: u8 }}\n"));
        }
        source.push_str("struct Last { x: Type }\n");
        let file = db.new_stand_alone("wide.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let elems: Vec<_> = module
            .all_structs(&db)
            .iter()
            .map(|&s| TyId::adt(&db, AdtRef::Struct(s).as_adt(&db)))
            .collect();
        assert_eq!(elems.len(), 261);
        assert!(!TyId::tuple_with_elems(&db, &elems[..260]).contains_compile_time_only(&db));
        assert!(TyId::tuple_with_elems(&db, &elems).contains_compile_time_only(&db));
    }

    #[test]
    fn finite_growing_projection_chain_reaches_type() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "finite_projection.fe".into(),
            r#"
trait Project { type Out }
struct S<T: Project> { value: <T as Project>::Out }
struct Wrap<T> { inner: T }
impl Project for u8 { type Out = S<Wrap<u8>> }
impl Project for Wrap<u8> { type Out = S<Wrap<Wrap<u8>>> }
impl Project for Wrap<Wrap<u8>> { type Out = S<Wrap<Wrap<Wrap<u8>>>> }
impl Project for Wrap<Wrap<Wrap<u8>>> { type Out = S<Wrap<Wrap<Wrap<Wrap<u8>>>>> }
impl Project for Wrap<Wrap<Wrap<Wrap<u8>>>> { type Out = S<Wrap<Wrap<Wrap<Wrap<Wrap<u8>>>>>> }
impl Project for Wrap<Wrap<Wrap<Wrap<Wrap<u8>>>>> { type Out = S<Wrap<Wrap<Wrap<Wrap<Wrap<Wrap<u8>>>>>>> }
impl Project for Wrap<Wrap<Wrap<Wrap<Wrap<Wrap<u8>>>>>> { type Out = Type }
"#,
        );
        let (module, _) = db.top_mod(file);
        let s = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
        assert!(TyId::app(&db, s, TyId::u8(&db)).contains_compile_time_only(&db));
    }

    #[test]
    fn nested_recursive_adts_terminate() {
        // Six nested ADTs can each keep 64 instantiations on the debug stack.
        std::thread::Builder::new()
            .stack_size(16 * 1024 * 1024)
            .spawn(|| {
                let mut db = HirAnalysisTestDb::default();
                let file = db.new_stand_alone(
                    "nested.fe".into(),
                    "struct A<T> { a: *[A<(T, bool)>; 0], b: *[B<T>; 0] }
                     struct B<T> { a: *[B<(T, bool)>; 0], b: *[C<T>; 0] }
                     struct C<T> { a: *[C<(T, bool)>; 0], b: *[D<T>; 0] }
                     struct D<T> { a: *[D<(T, bool)>; 0], b: *[E<T>; 0] }
                     struct E<T> { a: *[E<(T, bool)>; 0], b: *[F<T>; 0] }
                     struct F<T> { a: *[F<(T, bool)>; 0], b: u8 }",
                );
                let (module, _) = db.top_mod(file);
                let a = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
                assert!(!TyId::app(&db, a, TyId::u8(&db)).contains_compile_time_only(&db));
            })
            .unwrap()
            .join()
            .unwrap()
    }

    fn branching_adts(depth: usize, leaf: &str) -> String {
        let mut source = String::new();
        for i in 0..depth {
            let next = i + 1;
            source.push_str(&format!(
                "struct D{i}<T> {{ a: *[D{next}<(T, bool)>; 0], b: *[D{next}<(T, u8)>; 0] }}\n"
            ));
        }
        source.push_str(leaf);
        source
    }

    #[test]
    fn acyclic_branching_structural_adts_stay_representable_and_fast() {
        let source = branching_adts(25, "struct D25<T> {}");
        // With an empty leaf, T is phantom throughout. Also exercise a held T.
        for (source, expected) in [
            (source.clone(), RuntimeShape::Representable),
            (
                source.replacen("a:", "value: T, a:", 1),
                RuntimeShape::CompileTimeOnly,
            ),
        ] {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("structural.fe".into(), &source);
            let (module, _) = db.top_mod(file);
            let root = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
            let shape = |arg| {
                runtime_shape(
                    &db,
                    TyId::app(&db, root, arg),
                    PredicateListId::new(&db, vec![]),
                )
            };
            assert_eq!(shape(TyId::u8(&db)), RuntimeShape::Representable);
            assert_eq!(shape(TyId::type_ty(&db)), expected);
        }
    }

    #[test]
    fn acyclic_branching_projected_adts_hit_expansion_limit() {
        let mut db = HirAnalysisTestDb::default();
        let source = branching_adts(
            20,
            r#"
trait Project { type Out }
impl<A, B> Project for (A, B) { type Out = u8 }
struct D20<T: Project> { x: <T as Project>::Out }
"#,
        );
        let file = db.new_stand_alone("projected.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let root = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
        let ty = TyId::app(&db, root, TyId::u8(&db));
        assert_eq!(
            runtime_shape(&db, ty, PredicateListId::new(&db, vec![])),
            RuntimeShape::LimitExceeded
        );
    }

    #[test]
    fn projected_held_argument_in_structural_adt_is_compile_time_only() {
        use crate::analysis::ty::trait_def::TraitInstId;

        let mut db = HirAnalysisTestDb::default();
        let source = format!(
            "{}\n{}",
            branching_adts(25, "struct D25<T> {}"),
            r#"
trait Project { type Out }
impl Project for bool { type Out = Type }
struct Wrap<T> { value: T }
"#
        );
        let file = db.new_stand_alone("projected_arg.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let project = module.all_traits(&db)[0];
        let structs = module.all_structs(&db);
        let d0 = TyId::adt(&db, AdtRef::Struct(structs[0]).as_adt(&db));
        let wrap = TyId::adt(&db, AdtRef::Struct(*structs.last().unwrap()).as_adt(&db));
        let inst = TraitInstId::new_simple(&db, project, vec![TyId::bool(&db)]);
        let assoc_name = project.assoc_types(&db).next().unwrap().name(&db).unwrap();
        let assoc = TyId::assoc_ty(&db, inst.trait_ref(&db), assoc_name);
        let empty = PredicateListId::new(&db, vec![]);
        assert_eq!(
            runtime_shape(&db, TyId::app(&db, wrap, assoc), empty),
            RuntimeShape::CompileTimeOnly
        );
        assert_eq!(
            runtime_shape(&db, TyId::app(&db, d0, assoc), empty),
            RuntimeShape::Representable
        );
    }

    #[test]
    fn branching_recursive_fields_terminate() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "branch.fe".into(),
            "struct R<T> { a: *[R<(T, bool)>; 0], b: *[R<(T, u8)>; 0] }",
        );
        let (module, _) = db.top_mod(file);
        let r = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
        assert!(!TyId::app(&db, r, TyId::u8(&db)).contains_compile_time_only(&db));
    }

    #[test]
    fn branching_recursive_fields_with_rotating_arguments_terminate() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "rotating.fe".into(),
            r#"
struct Root { r: R<u16, u32, u64, u128> }
struct R<A, B, C, D> {
    a: *[R<B, C, D, (A, bool)>; 0],
    b: *[R<B, C, D, (A, u8)>; 0],
}
"#,
        );
        let (module, _) = db.top_mod(file);
        let root = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
        let mut scan = StructuralScan::default();
        assert!(matches!(
            scan.scan_type(&db, root, PredicateListId::new(&db, vec![])),
            Search::Absent
        ));
        assert!(scan.blocked.is_empty());
    }

    #[test]
    fn finds_compile_time_field_after_rotating_recursion() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "rotating.fe".into(),
            r#"
struct Root { r: R<u16, u32, u64, u128>, last: Last }
struct Last { x: Type }
struct R<A, B, C, D> {
    a: *[R<B, C, D, (A, bool)>; 0],
    b: *[R<B, C, D, (A, u8)>; 0],
}
"#,
        );
        let (module, _) = db.top_mod(file);
        let root = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
        assert!(root.contains_compile_time_only(&db));
    }

    #[test]
    fn branching_mutually_recursive_fields_terminate() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "mutual.fe".into(),
            r#"
struct A<T> { a: *[B<(T, bool)>; 0], b: *[B<(T, u8)>; 0] }
struct B<U> { next: *[A<U>; 0] }
"#,
        );
        let (module, _) = db.top_mod(file);
        let a = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
        assert!(!TyId::app(&db, a, TyId::u8(&db)).contains_compile_time_only(&db));
    }

    #[test]
    fn branching_recursion_preserves_other_adt_reentry() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "siblings.fe".into(),
            r#"
struct R<T> { a: *[R<(T, bool)>; 0], b: *[R<(T, u8)>; 0] }
trait Project { type Out }
impl Project for u8 { type Out = u8 }
impl Project for bool { type Out = Type }
struct S<T: Project> { value: <T as Project>::Out, next: *[S<bool>; 0] }
"#,
        );
        let (module, _) = db.top_mod(file);
        let structs = module.all_structs(&db);
        let [r, s] = [structs[0], structs[1]].map(|item| {
            let adt = TyId::adt(&db, AdtRef::Struct(item).as_adt(&db));
            TyId::app(&db, adt, TyId::u8(&db))
        });
        assert!(TyId::tuple_with_elems(&db, &[r, s]).contains_compile_time_only(&db));
    }

    #[test]
    fn branching_recursion_preserves_other_adt_reentry_inside_outer() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "outer.fe".into(),
            r#"
struct R<T> { a: *[R<(T, bool)>; 0], b: *[R<(T, u8)>; 0] }
trait Project { type Out }
impl Project for u8 { type Out = u8 }
impl Project for bool { type Out = Type }
struct S<T: Project> { value: <T as Project>::Out, next: *[S<bool>; 0] }
struct Outer { r: R<u8>, s: S<u8> }
"#,
        );
        let (module, _) = db.top_mod(file);
        let outer = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[2]).as_adt(&db));
        assert!(outer.contains_compile_time_only(&db));
    }

    #[test]
    fn same_adt_siblings_preserve_recursive_projection() {
        let mut db = HirAnalysisTestDb::default();
        let mut source = String::from(
            r#"
trait Project { type Out }
impl Project for u8 { type Out = u8 }
impl Project for bool { type Out = Type }
struct S<T: Project, U: Project> { value: <T as Project>::Out, next: *[S<U, U>; 0] }
"#,
        );
        for i in 0..130 {
            source.push_str(&format!(
                "struct Tag{i} {{ x: u8 }}\nimpl Project for Tag{i} {{ type Out = u8 }}\n"
            ));
        }
        let file = db.new_stand_alone("same_adt.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let structs = module.all_structs(&db);
        let s = TyId::adt(&db, AdtRef::Struct(structs[0]).as_adt(&db));
        let partial = TyId::app(&db, s, TyId::u8(&db));
        let mut elems: Vec<_> = structs[1..]
            .iter()
            .map(|&tag| {
                TyId::app(
                    &db,
                    partial,
                    TyId::adt(&db, AdtRef::Struct(tag).as_adt(&db)),
                )
            })
            .collect();
        assert!(!TyId::tuple_with_elems(&db, &elems).contains_compile_time_only(&db));
        elems.push(TyId::app(&db, partial, TyId::bool(&db)));
        assert!(TyId::tuple_with_elems(&db, &elems).contains_compile_time_only(&db));
    }
}
