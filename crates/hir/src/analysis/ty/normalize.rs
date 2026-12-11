//! Type normalization module
//!
//! This module provides functionality to normalize types by resolving associated types
//! to concrete types when possible. This happens before type unification to ensure
//! that types are in their most resolved form.

use crate::core::hir_def::{IdentId, ImplTrait, scope_graph::ScopeId};
use crate::core::semantic::param_env;
use common::indexmap::{IndexMap, IndexSet};
use rustc_hash::FxHashMap;
use salsa::SalsaValue;

use super::{
    canonical::Canonical,
    canonical::Canonicalized,
    closure::callable_out_ty,
    const_expr::ConstExpr,
    const_ty::{
        ConstTyData, ConstTyId, abstract_const_ty_from_assoc_const_use,
        const_ty_or_abstract_from_assoc_const_use,
    },
    fold::{TyFoldable, TyFolder},
    shape::Shape,
    trait_def::{
        AssocBinding, ImplWhereClauses, ImplementorId, ImplementorOrigin, TraitInstId, TraitRefId,
        impl_where_clauses, impls_for_trait_inst,
    },
    trait_lower::complete_impl_assoc_ty,
    trait_resolution::{PredicateListId, TraitSolveCx, answering_assumption},
    ty_def::{
        AssocTy, InvalidCause, ShapeCon, ShapeMode, TyBase, TyData, TyFlags, TyId, TyParam,
        collect_variables,
    },
    ty_error::first_invalid_ty_cause,
    unify::UnificationTable,
    visitor::{TyVisitor, collect_flags, walk_ty},
};
use crate::analysis::HirAnalysisDb;

/// Normalizes a type by resolving all associated types to concrete types when possible.
///
/// This function takes a type and attempts to resolve any associated types within it
/// using the provided assumptions and scope context. It handles:
/// - Simple associated types (e.g., `T::Output`)
/// - Nested associated types (e.g., `T::Encoder::Output`)
/// - Associated types with generic parameters
pub fn normalize_ty<'db, T>(
    db: &'db dyn HirAnalysisDb,
    ty: T,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> T
where
    T: TyFoldable<'db>,
{
    ty.fold_with(db, &mut TypeNormalizer::new(db, scope, assumptions, true))
}

/// Normalizes `ty`, keeping `ty` if normalization introduces `Invalid` into a valid type.
pub(crate) fn normalize_ty_preserving_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> TyId<'db> {
    let normalized = normalize_ty(db, ty, scope, assumptions);
    if !ty.has_invalid(db) && normalized.has_invalid(db) {
        ty
    } else {
        normalized
    }
}

/// Apply declared associated equalities without implementation selection.
/// Structural slot planning uses declaration coordinates before the slots it
/// is discovering exist, so implementation lookup would create a query cycle.
pub fn normalize_from_assumptions<'db, T>(
    db: &'db dyn HirAnalysisDb,
    value: T,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> T
where
    T: TyFoldable<'db>,
{
    value.fold_with(db, &mut TypeNormalizer::new(db, scope, assumptions, false))
}

/// Apply the associated equalities carried by a single trait predicate, as
/// [`normalize_from_assumptions`] does.
pub fn normalize_with_trait_evidence<'db, T>(
    db: &'db dyn HirAnalysisDb,
    value: T,
    scope: ScopeId<'db>,
    evidence: TraitInstId<'db>,
) -> T
where
    T: TyFoldable<'db>,
{
    normalize_from_assumptions(db, value, scope, PredicateListId::new(db, vec![evidence]))
}

/// How many projections may be resolved inside each other, and how deeply the
/// generic arguments of one instance may nest.
pub(crate) const PROJECTION_DEPTH_LIMIT: usize = 64;

/// How many type nodes, counted as a tree, the projections resolved for one
/// projection may have in total, each counted once and itself included, as
/// may the generic arguments of one instance.
pub(crate) const PROJECTION_WORK_LIMIT: usize = 65536;

/// Folds a value, normalizing each projection in it with
/// [`normalize_projection`].
struct TypeNormalizer<'db> {
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    /// Whether impls, and not only the assumptions, resolve projections.
    resolve_impls: bool,
    /// Whether a projection resolved through an impl whose definition
    /// diverges is marked so (see [`impl_assoc_ty_diverges`]).
    mark_divergent: bool,
    /// State for normalizing a single top-level projection inside
    /// [`normalize_projection`]. When `None`, each projection encountered
    /// calls [`normalize_projection`] as a Salsa query with a fresh budget.
    state: Option<ProjectionState<'db>>,
}

#[derive(Clone, Copy)]
struct CachedProjection<'db> {
    ty: TyId<'db>,
    depth_used: usize,
}

struct ProjectionState<'db> {
    /// How many projections may still be resolved inside each other.
    budget: usize,
    /// Total tree nodes of non-cached projections resolved for this query,
    /// which may not exceed [`PROJECTION_WORK_LIMIT`].
    work: usize,
    /// The projections whose assumptions are being matched, which stay as
    /// they are: an assumption that names the projection it is matched for,
    /// as `I::Item: Iterator<Item = u8>` does for `I::Item`, says nothing of
    /// what that projection is.
    fixed: Vec<TyId<'db>>,
    /// Smallest index in `fixed` hit in the current frame, or `usize::MAX`.
    min_fixed_hit: usize,
    /// Maximum nesting depth used inside the current frame.
    depth_used: usize,
    /// Memoized sub-projections whose evaluation hit no `fixed` projection.
    cache: FxHashMap<TyId<'db>, CachedProjection<'db>>,
}

impl<'db> TypeNormalizer<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        resolve_impls: bool,
    ) -> Self {
        Self {
            db,
            scope,
            assumptions,
            resolve_impls,
            mark_divergent: true,
            state: None,
        }
    }
}

/// What normalizing a projection gives.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
enum NormalizedProjection<'db> {
    /// The normalized type.
    Ty(TyId<'db>),
    /// A limit was reached, here or in a projection resolved for this one.
    Limit,
}

/// A projection to normalize, with what normalizing it depends on.
#[salsa::interned]
#[derive(Debug)]
struct ProjectionQuery<'db> {
    #[returns(copy)]
    ty: TyId<'db>,
    #[returns(copy)]
    scope: ScopeId<'db>,
    #[returns(copy)]
    assumptions: PredicateListId<'db>,
    #[returns(copy)]
    resolve_impls: bool,
    #[returns(copy)]
    mark_divergent: bool,
}

/// The normalized form of a projection.
///
/// A projection that an impl defines through itself, directly or through
/// other impls, repeats until it reaches the nesting limit. One whose impl
/// defines it through a larger one, such as `type Out = <W<(T, T)> as
/// Tr>::Out`, never repeats, and its types can double at each step, staying
/// small as interned values while growing exponentially as trees, which is
/// how resolution walks them; one that resolves into several such projections
/// multiplies them at each step. So the nesting and the total size of the
/// projections resolved for a projection are limited, and the first limit
/// reached stops its resolution. The limits depend only on the query, so a
/// projection normalizes the same way wherever and in whichever order it is
/// met.
#[salsa::tracked(returns(copy), cycle_initial = normalize_projection_cycle_initial)]
fn normalize_projection<'db>(
    db: &'db dyn HirAnalysisDb,
    query: ProjectionQuery<'db>,
) -> NormalizedProjection<'db> {
    let mut normalizer = TypeNormalizer {
        db,
        scope: query.scope(db),
        assumptions: query.assumptions(db),
        resolve_impls: query.resolve_impls(db),
        mark_divergent: query.mark_divergent(db),
        state: Some(ProjectionState {
            budget: PROJECTION_DEPTH_LIMIT,
            work: 0,
            fixed: Vec::new(),
            min_fixed_hit: usize::MAX,
            depth_used: 0,
            cache: FxHashMap::default(),
        }),
    };
    normalizer.fold_projection_inner(db, query.ty(db))
}

/// Resolving a projection can lower an impl's associated type, which can ask
/// for the projection again through trait solving; within that cycle it is
/// unresolved.
fn normalize_projection_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    query: ProjectionQuery<'db>,
) -> NormalizedProjection<'db> {
    NormalizedProjection::Ty(query.ty(db))
}

/// Whether the definition of `name` in `impl_` can't be normalized within the
/// limits in the impl's own context, as `type Out = <S as Tr>::Out` or `type
/// Out = <W<(T, T)> as Tr>::Out` can't, or resolves through such a
/// definition. That is an error at the definition; a projection resolved
/// through it is an invalid type that isn't reported again.
#[salsa::tracked(returns(copy), cycle_initial = impl_assoc_ty_diverges_cycle_initial)]
pub(crate) fn impl_assoc_ty_diverges<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_: ImplTrait<'db>,
    name: IdentId<'db>,
) -> bool {
    let Some(ty) = impl_
        .assoc_types(db)
        .find(|view| view.name(db) == Some(name))
        .and_then(|view| view.ty(db))
    else {
        return false;
    };
    let is_shape = impl_
        .trait_def(db)
        .and_then(|trait_| trait_.assoc_ty(db, name))
        .is_some_and(|decl| decl.is_shape())
        || impl_
            .types(db)
            .iter()
            .any(|def| def.name.to_opt() == Some(name) && def.is_shape);
    let ty = if is_shape {
        ty.at_shape_mode(db, ShapeMode::Ref)
    } else {
        ty
    };
    // Normalized without marking divergent definitions, so that whether one
    // diverges doesn't depend on whether another does.
    let mut normalizer = TypeNormalizer::new(db, impl_.scope(), param_env(db, impl_.into()), true);
    normalizer.mark_divergent = false;
    let normalized = ty.fold_with(db, &mut normalizer);
    first_invalid_ty_cause(db, normalized) == Some(InvalidCause::TypeNormalizationLimit)
}

fn impl_assoc_ty_diverges_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _impl_: ImplTrait<'db>,
    _name: IdentId<'db>,
) -> bool {
    false
}

/// The types `ty` is made of, one level down.
fn children<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Vec<TyId<'db>> {
    struct Children<'db> {
        db: &'db dyn HirAnalysisDb,
        children: Vec<TyId<'db>>,
    }
    impl<'db> TyVisitor<'db> for Children<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            self.children.push(ty);
        }
        // An application is one type with its constructor: `(A, B)` is made
        // of `A` and `B`, not of `(A,)` applied to `B`.
        fn visit_app(&mut self, abs: TyId<'db>, arg: TyId<'db>) {
            walk_ty(self, abs);
            self.children.push(arg);
        }
    }
    let mut children = Children {
        db,
        children: Vec::new(),
    };
    walk_ty(&mut children, ty);
    children.children
}

/// The number of nodes in `ty` counted as a tree, if it is at most `limit`.
pub(crate) fn tree_size_within<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    limit: usize,
) -> Option<usize> {
    fn size<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        limit: usize,
        memo: &mut FxHashMap<TyId<'db>, usize>,
    ) -> Option<usize> {
        if let Some(&known) = memo.get(&ty) {
            return Some(known);
        }
        let mut total = 1usize;
        for child in children(db, ty) {
            total = total.checked_add(size(db, child, limit, memo)?)?;
            if total > limit {
                return None;
            }
        }
        memo.insert(ty, total);
        Some(total)
    }
    if limit == 0 {
        return None;
    }
    size(db, ty, limit, &mut FxHashMap::default())
}

/// Whether `ty`, as a tree, nests at most `limit` levels of types.
pub(crate) fn tree_depth_within<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    limit: usize,
) -> bool {
    fn depth<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        limit: usize,
        memo: &mut FxHashMap<TyId<'db>, usize>,
    ) -> Option<usize> {
        if let Some(&known) = memo.get(&ty) {
            return (known <= limit).then_some(known);
        }
        let below = limit.checked_sub(1)?;
        let mut deepest = 0;
        for child in children(db, ty) {
            deepest = deepest.max(depth(db, child, below, memo)?);
        }
        memo.insert(ty, deepest + 1);
        Some(deepest + 1)
    }
    depth(db, ty, limit, &mut FxHashMap::default()).is_some()
}

impl<'db> TyFolder<'db> for TypeNormalizer<'db> {
    fn fold_ty_app(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        abs: TyId<'db>,
        arg: TyId<'db>,
    ) -> TyId<'db> {
        if self.resolve_impls {
            TyId::app(db, abs, arg)
        } else {
            TyId::app_structural(db, abs, arg)
        }
    }

    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        match ty.data(self.db) {
            TyData::TyParam(p @ TyParam { owner, .. }) if p.is_trait_self() => {
                if let Some(impl_) = owner.resolve_to::<ImplTrait>(self.db) {
                    // Use the item method to obtain the implementor's self type.
                    let lowered = impl_.ty(self.db);
                    return self.fold_ty(db, lowered);
                }
                ty
            }
            TyData::AssocTy(_)
                if let Some(state) = &mut self.state
                    && let Some(idx) = state.fixed.iter().position(|&f| f == ty) =>
            {
                state.min_fixed_hit = state.min_fixed_hit.min(idx);
                ty
            }
            TyData::AssocTy(_) => self.fold_projection(db, ty, || {
                TyId::invalid(db, InvalidCause::TypeNormalizationLimit)
            }),
            // The value or carrier type of a shape reduces once the shape is
            // known.
            TyData::TyApp(..)
                if let (base, &[shape]) = ty.decompose_ty_app(db)
                    && let TyData::TyBase(TyBase::Shape(
                        con @ (ShapeCon::Value | ShapeCon::Carrier),
                    )) = base.data(db) =>
            {
                // A value's type names its shape without a mode, which every
                // mode erases alike.
                let shape = match shape.data(db) {
                    TyData::AssocTy(assoc) if assoc.mode.is_none() && *con == ShapeCon::Value => {
                        shape.with_shape_mode(db, ShapeMode::Ref)
                    }
                    _ => shape,
                };
                match self.fold_ty(db, shape).as_shape_part(db) {
                    Shape::Opaque(term) => TyId::shape_part(db, *con, term),
                    shape if *con == ShapeCon::Value => self.fold_ty(db, shape.erased_ty(db)),
                    shape => self.fold_ty(db, shape.carrier_ty(db)),
                }
            }
            TyData::ConstTy(const_ty)
                if self.resolve_impls
                    && let ConstTyData::Abstract(expr, _) = const_ty.data(db)
                    && matches!(expr.data(db), ConstExpr::TraitConst(_)) =>
            {
                self.fold_projection(db, ty, || {
                    TyId::const_ty(
                        db,
                        ConstTyId::invalid(db, InvalidCause::TypeNormalizationLimit),
                    )
                })
            }
            _ => ty.super_fold_with(db, self),
        }
    }
}

impl<'db> TypeNormalizer<'db> {
    /// Normalizes one projection or trait constant via [`normalize_projection`]
    /// at top level, or via [`Self::fold_projection_inner`] inside an active
    /// projection query.
    fn fold_projection(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        limit: impl FnOnce() -> TyId<'db>,
    ) -> TyId<'db> {
        let outcome = if self.state.is_some() {
            self.fold_projection_inner(db, ty)
        } else {
            let query = ProjectionQuery::new(
                db,
                ty,
                self.scope,
                self.assumptions,
                self.resolve_impls,
                self.mark_divergent,
            );
            normalize_projection(db, query)
        };
        match outcome {
            NormalizedProjection::Ty(ty) => ty,
            NormalizedProjection::Limit => limit(),
        }
    }

    fn fold_projection_inner(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
    ) -> NormalizedProjection<'db> {
        {
            let state = self
                .state
                .as_mut()
                .expect("fold_projection_inner requires ProjectionState");
            if state.work > PROJECTION_WORK_LIMIT || state.budget == 0 {
                state.work = usize::MAX;
                return NormalizedProjection::Limit;
            }
            if let Some(&CachedProjection {
                ty: cached_ty,
                depth_used,
            }) = state.cache.get(&ty)
            {
                if depth_used > state.budget {
                    state.work = usize::MAX;
                    return NormalizedProjection::Limit;
                }
                state.depth_used = state.depth_used.max(depth_used);
                return NormalizedProjection::Ty(cached_ty);
            }
        }

        let Some(size) = tree_size_within(db, ty, PROJECTION_WORK_LIMIT) else {
            self.state.as_mut().unwrap().work = usize::MAX;
            return NormalizedProjection::Limit;
        };

        let (entry_depth, outer_min_fixed, outer_depth_used) = {
            let state = self.state.as_mut().unwrap();
            state.work = state.work.saturating_add(size);
            if state.work > PROJECTION_WORK_LIMIT {
                state.work = usize::MAX;
                return NormalizedProjection::Limit;
            }
            let entry_depth = state.fixed.len();
            let outer_min_fixed = std::mem::replace(&mut state.min_fixed_hit, usize::MAX);
            let outer_depth_used = std::mem::replace(&mut state.depth_used, 0);
            state.budget -= 1;
            (entry_depth, outer_min_fixed, outer_depth_used)
        };

        let normalized = match ty.data(db) {
            TyData::AssocTy(assoc) => {
                // An associated shape resolves to its impl's value at the mode it is
                // named at; until it has one, it stays.
                if assoc.mode.is_none() && assoc.is_shape(db) {
                    Some(ty.super_fold_with(db, self))
                } else {
                    match self.try_resolve_assoc_ty(ty, assoc) {
                        Ok(replacement) => {
                            let replacement = assoc
                                .mode
                                .map_or(replacement, |mode| replacement.at_shape_mode(db, mode));
                            // An impl that defines the projection as itself.
                            if replacement == ty {
                                None
                            } else {
                                Some(self.fold_ty(db, replacement))
                            }
                        }
                        Err(target) => {
                            let folded = TyId::assoc_ty(db, target, assoc.name);
                            Some(
                                assoc
                                    .mode
                                    .map_or(folded, |mode| folded.with_shape_mode(db, mode)),
                            )
                        }
                    }
                }
            }
            // A trait constant's use carries the bounds it was lowered under.
            // From an instantiated signature, those are the callee's bounds,
            // which need not prove the selected impl's own: `T::COUNT` with
            // `T = W<P>` selects `impl<P: Preset> Fields for W<P>` only where
            // `P: Preset` holds. Select it under the bounds in scope here, and
            // normalize the value it selects, which can name another constant.
            TyData::ConstTy(const_ty)
                if self.resolve_impls
                    && let ConstTyData::Abstract(expr, _) = const_ty.data(db)
                    && matches!(expr.data(db), ConstExpr::TraitConst(_)) =>
            {
                let folded = ty.super_fold_with(db, self);
                if self.state.as_ref().unwrap().work > PROJECTION_WORK_LIMIT {
                    None
                } else {
                    let resolved = if let TyData::ConstTy(const_ty) = folded.data(db)
                        && let ConstTyData::Abstract(expr, expected_ty) = const_ty.data(db)
                        && let ConstExpr::TraitConst(use_) = expr.data(db)
                        && !collect_flags(db, use_.inst()).contains(TyFlags::HAS_VAR)
                        && !expected_ty.has_var(db)
                    {
                        let use_ = use_.with_env(self.scope, self.assumptions);
                        let unresolved =
                            abstract_const_ty_from_assoc_const_use(db, use_, *expected_ty);
                        const_ty_or_abstract_from_assoc_const_use(db, use_, *expected_ty)
                            .filter(|&resolved| resolved != unresolved)
                    } else {
                        None
                    };
                    match resolved {
                        Some(resolved) => {
                            let resolved_ty = TyId::const_ty(db, resolved);
                            if resolved_ty == ty {
                                None
                            } else {
                                Some(self.fold_ty(db, resolved_ty))
                            }
                        }
                        None => Some(folded),
                    }
                }
            }
            _ => unreachable!("only projections and trait constants are normalized one at a time"),
        };

        let state = self.state.as_mut().unwrap();
        state.budget += 1;
        let sub_min_fixed = state.min_fixed_hit;
        let sub_depth_used = state.depth_used + 1;
        state.depth_used = outer_depth_used.max(sub_depth_used);
        state.min_fixed_hit = if sub_min_fixed < entry_depth {
            outer_min_fixed.min(sub_min_fixed)
        } else {
            outer_min_fixed
        };

        let Some(normalized) = normalized.filter(|&normalized| {
            state.work <= PROJECTION_WORK_LIMIT
                && tree_size_within(db, normalized, PROJECTION_WORK_LIMIT).is_some()
        }) else {
            state.work = usize::MAX;
            return NormalizedProjection::Limit;
        };

        if sub_min_fixed == usize::MAX {
            state.cache.insert(
                ty,
                CachedProjection {
                    ty: normalized,
                    depth_used: sub_depth_used,
                },
            );
        }
        NormalizedProjection::Ty(normalized)
    }

    fn try_resolve_assoc_ty(
        &mut self,
        ty: TyId<'db>,
        assoc: &AssocTy<'db>,
    ) -> Result<TyId<'db>, TraitRefId<'db>> {
        // Equality evidence is separate from the projection's identity. Match
        // its entire trait reference before using an assumption's binding.
        let target = assoc.trait_.fold_with(self.db, self);
        if self
            .state
            .as_ref()
            .is_some_and(|state| state.work > PROJECTION_WORK_LIMIT)
        {
            return Err(target);
        }
        let binding = AssocBinding {
            name: assoc.name,
            mode: assoc.mode,
        };
        // While its assumptions are matched the projection stays as it is,
        // so one equated with itself, directly or through others as in `A:
        // Tr<Out = B::Out>, B: Tr<Out = A::Out>`, is bound to itself and
        // doesn't resolve: such a cycle says only that its projections are
        // one type.
        self.state
            .as_mut()
            .expect("try_resolve_assoc_ty requires ProjectionState")
            .fixed
            .push(ty);
        let matching_bounds: IndexSet<TyId<'db>> = self
            .assumption_bounds(target, binding)
            .into_iter()
            .map(|bound| self.fold_ty(self.db, bound))
            .collect();
        self.state
            .as_mut()
            .expect("try_resolve_assoc_ty requires ProjectionState")
            .fixed
            .pop();
        if self
            .state
            .as_ref()
            .is_some_and(|state| state.work > PROJECTION_WORK_LIMIT)
        {
            return Err(target);
        }
        if matching_bounds.len() > 1 {
            return Err(target);
        }
        if let Some(&bound) = matching_bounds.first() {
            return if bound != ty { Ok(bound) } else { Err(target) };
        }

        if !self.resolve_impls {
            return Err(target);
        }

        if let Some(&shape) = target.args(self.db).get(1)
            && let Some(out) = callable_out_ty(
                self.db,
                target.self_ty(self.db),
                target.def(self.db),
                shape,
                assoc.name,
            )
        {
            return Ok(out);
        }

        self.try_resolve_assoc_ty_from_impls(target, assoc.name)
            .ok_or(target)
    }

    /// The bindings of `binding` that the assumptions on `target` give, as
    /// written.
    fn assumption_bounds(
        &mut self,
        target: TraitRefId<'db>,
        binding: AssocBinding<'db>,
    ) -> IndexSet<TyId<'db>> {
        let mut bounds = IndexSet::new();
        for &pred in self.assumptions.list(self.db) {
            if let Some(bound) = pred.bound_assoc_ty(self.db, binding)
                && self.trait_refs_match(target, pred.trait_ref(self.db))
            {
                bounds.insert(bound);
            }
        }
        bounds
    }

    /// A pure normalization query may observe established equality, but may
    /// not choose a binding by assigning an unresolved caller inference var.
    fn trait_refs_match(&mut self, target: TraitRefId<'db>, candidate: TraitRefId<'db>) -> bool {
        if target.def(self.db) != candidate.def(self.db) {
            return false;
        }
        let candidate = candidate.fold_with(self.db, self);
        if target == candidate {
            return true;
        }
        if !collect_variables(self.db, &target).is_empty()
            || !collect_variables(self.db, &candidate).is_empty()
        {
            return false;
        }
        UnificationTable::new(self.db)
            .unify::<TraitRefId<'db>>(target, candidate)
            .is_ok()
    }

    /// Resolves `assoc` through the impls whose header, every trait argument
    /// included, matches its trait reference, and whose where clauses are not
    /// known not to hold. Nothing is proved: the clauses are solved without
    /// resolving projections through impls, so an impl whose where clause
    /// names the projection it defines, as `impl Tr for S where <S as
    /// Tr>::Out: Show`, needs nothing special, and the trait reference itself
    /// is checked where the projection is written. A clause known not to hold
    /// keeps a projection that is written somewhere nothing checks from
    /// resolving as though it did.
    ///
    /// Where an assumption answers the trait reference, that check proves
    /// nothing of the impl found here, and an instantiation may hold by
    /// another: with `impl Tr for W<Nil>` and `impl<T: Mark> Tr for W<T>`,
    /// `fn f<T: Seq>(..) where W<T::Tail>: Tr` is called with `Nil` for
    /// `T::Tail`. An impl then gives the definition only if its where clauses
    /// hold.
    fn try_resolve_assoc_ty_from_impls(
        &mut self,
        target: TraitRefId<'db>,
        name: IdentId<'db>,
    ) -> Option<TyId<'db>> {
        let trait_inst = target.as_predicate(self.db);
        let canonical_inst = Canonical::new(self.db, trait_inst);

        let solve_cx = TraitSolveCx::new(self.db, self.scope).with_assumptions(self.assumptions);
        let (primary, secondary) = solve_cx.search_ingots_for_trait_inst(self.db, trait_inst);
        let mut candidates: IndexSet<ImplementorId<'db>> = [Some(primary), secondary]
            .into_iter()
            .flatten()
            .flat_map(|ingot| {
                impls_for_trait_inst(
                    self.db,
                    ingot,
                    canonical_inst,
                    Some((self.scope, self.assumptions)),
                )
            })
            .collect();
        // Whether an assumption answers the trait reference, found once asked.
        let mut assumed = None;
        candidates.retain(|&implementor| {
            match impl_where_clauses(self.db, solve_cx, implementor, canonical_inst) {
                ImplWhereClauses::Hold => true,
                ImplWhereClauses::Refuted => false,
                ImplWhereClauses::Undecided => !*assumed.get_or_insert_with(|| {
                    let solve_cx = solve_cx.without_impl_normalization();
                    answering_assumption(self.db, solve_cx, trait_inst).is_some()
                }),
            }
        });

        // The definitions the candidates give, each with the impl giving it.
        let mut definitions: IndexMap<TyId<'db>, ImplementorId<'db>> = IndexMap::default();
        // Canonicalize the target trait instance so we can unify against it in a
        // fresh table without mixing inference keys from other tables.
        let canonical_target = Canonicalized::new(self.db, trait_inst);
        // Whether a candidate matches only for some types of the target's
        // inference variables: which impl applies is not known until they
        // are.
        let mut binds = false;
        canonical_target.with_materialized(self.db, |cx| {
            let target_inst = cx.query();
            let original_target = cx.try_extract::<TraitInstId<'db>>(target_inst);
            for implementor in candidates {
                let Some(completed) = complete_impl_assoc_ty(self.db, implementor, name) else {
                    continue;
                };
                // Extracted into the caller's inference environment, so
                // scratch-local vars never leak into the cache.
                let candidate = cx.with_impl_assoc_ty(
                    completed,
                    target_inst.self_ty(self.db),
                    name,
                    |cx, inst, assoc_ty| {
                        let snapshot = cx.snapshot();
                        if cx.unify::<TraitInstId<'db>>(inst, target_inst).is_err() {
                            cx.rollback_to(snapshot);
                            if inst.def(self.db) != target_inst.def(self.db) {
                                return None;
                            }
                            let inst_args = inst.args(self.db);
                            let target_args = target_inst.args(self.db);
                            if inst_args.len() != target_args.len()
                                || !inst_args.get(1..).is_some_and(|args| {
                                    args.iter().any(|arg| arg.has_projection(self.db))
                                })
                            {
                                return None;
                            }
                            if let (Some(&inst_self), Some(&target_self)) =
                                (inst_args.first(), target_args.first())
                            {
                                cx.unify::<TyId<'db>>(inst_self, target_self).ok()?;
                            }
                            for (&inst_arg, &target_arg) in
                                inst_args[1..].iter().zip(&target_args[1..])
                            {
                                if !inst_arg.has_projection(self.db) {
                                    cx.unify::<TyId<'db>>(inst_arg, target_arg).ok()?;
                                }
                            }
                            for (&inst_arg, &target_arg) in
                                inst_args[1..].iter().zip(&target_args[1..])
                            {
                                if inst_arg.has_projection(self.db) {
                                    let resolved = cx.resolve::<TyId<'db>>(inst_arg);
                                    if cx.unify::<TyId<'db>>(resolved, target_arg).is_ok() {
                                        continue;
                                    }
                                    let normalized = cx.normalize_ty_preserving_validity(
                                        resolved,
                                        self.scope,
                                        self.assumptions,
                                    );
                                    if normalized == resolved
                                        || cx.unify::<TyId<'db>>(normalized, target_arg).is_err()
                                    {
                                        return None;
                                    }
                                }
                            }
                        }
                        if cx.try_extract::<TraitInstId<'db>>(target_inst) != original_target {
                            binds = true;
                            return None;
                        }
                        let assoc_ty = cx.resolve::<TyId<'db>>(assoc_ty);
                        cx.try_extract::<TyId<'db>>(assoc_ty)
                    },
                );
                if let Some(Some(definition)) = candidate {
                    definitions.entry(definition).or_insert(implementor);
                }
            }
        });

        let (&definition, implementor) = match definitions.len() {
            1 if !binds => definitions.first()?,
            _ => return None,
        };
        Some(match implementor.origin(self.db) {
            ImplementorOrigin::Hir(impl_)
                if self.mark_divergent && impl_assoc_ty_diverges(self.db, impl_, name) =>
            {
                TyId::invalid(self.db, InvalidCause::DivergentAssocTy)
            }
            _ => definition,
        })
    }
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;
    use common::indexmap::IndexMap;

    use super::{normalize_from_assumptions, normalize_ty};
    use crate::analysis::ty::{
        trait_def::TraitInstId,
        trait_resolution::PredicateListId,
        ty_def::{ShapeMode, TyId},
    };
    use crate::hir_def::{CallableDef, IdentId, ItemKind, ModeMarker};
    use crate::test_db::HirAnalysisTestDb;

    /// An associated shape normalizes to its impl's value at the mode it is
    /// named at, `ref` and `mut` independently, and a nested family keeps its
    /// structure.
    #[test]
    fn associated_shapes_normalize_per_mode() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("associated_shapes_normalize_per_mode.fe"),
            r#"
trait Driver {
    shape Step
}

struct Identity {}

impl Driver for Identity {
    shape Step = mut? u256
}

struct Enumerate<D> {}

impl<D: Driver> Driver for Enumerate<D> {
    shape Step = (own usize, D::Step)
}

fn probe(_ d: own Enumerate<Enumerate<Identity>>) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let items: Vec<_> = top_mod.children_non_nested(&db).collect();
        let driver = items
            .iter()
            .find_map(|item| match item {
                ItemKind::Trait(trait_) => Some(*trait_),
                _ => None,
            })
            .expect("missing Driver");
        let probe = items
            .iter()
            .find_map(|item| match item {
                ItemKind::Func(func) => Some(*func),
                _ => None,
            })
            .expect("missing probe");
        let driver_ty = probe.params(&db).next().expect("missing parameter").ty(&db);
        let inst = TraitInstId::new(
            &db,
            driver,
            vec![driver_ty],
            IndexMap::new(),
            ModeMarker::None,
        );
        let step = TyId::assoc_ty(&db, inst.trait_ref(&db), IdentId::new(&db, "Step"));
        let at = |mode| {
            normalize_ty(
                &db,
                step.with_shape_mode(&db, mode),
                probe.scope(),
                PredicateListId::empty_list(&db),
            )
            .pretty_print(&db)
            .to_string()
        };
        assert_eq!(at(ShapeMode::Ref), "(own usize, (own usize, ref u256))");
        assert_eq!(at(ShapeMode::Mut), "(own usize, (own usize, mut u256))");
    }

    /// A trait constant in an instantiated signature selects its impl under
    /// the bounds normalization is given, and only where it may select impls.
    #[test]
    fn trait_consts_select_under_given_bounds() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("trait_consts_select_under_given_bounds.fe"),
            r#"
trait Preset {}

trait Fields {
    const COUNT: usize
    fn values(self) -> [u8; Self::COUNT]
}

struct Generic<P> {}

impl<P: Preset> Fields for Generic<P> {
    const COUNT: usize = 2
    fn values(self) -> [u8; 2] { [0, 1] }
}

impl<P: Preset> Generic<P> {
    fn probe(self) {}
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let items: Vec<_> = top_mod.children_non_nested(&db).collect();
        let values = items
            .iter()
            .find_map(|item| match item {
                ItemKind::Trait(trait_) => trait_.methods(&db).next(),
                _ => None,
            })
            .expect("missing values");
        let impl_ = items
            .iter()
            .find_map(|item| match item {
                ItemKind::Impl(impl_) => Some(*impl_),
                _ => None,
            })
            .expect("missing impl");
        let probe = impl_.funcs(&db).next().expect("missing probe");
        let values_ty = CallableDef::Func(values)
            .ret_ty(&db)
            .instantiate(&db, &[impl_.ty(&db)]);
        let (scope, assumptions) = (probe.scope(), probe.assumptions(&db));
        let print = |ty: TyId<'_>| ty.pretty_print(&db).to_string();
        assert_eq!(print(values_ty), "[u8; Generic<P>::COUNT]");
        assert_eq!(
            print(normalize_ty(&db, values_ty, scope, assumptions)),
            "[u8; 2]"
        );
        assert_eq!(
            print(normalize_from_assumptions(
                &db,
                values_ty,
                scope,
                assumptions
            )),
            "[u8; Generic<P>::COUNT]"
        );
    }

    #[test]
    fn divergent_associated_shape_is_detected_at_impl() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("divergent_associated_shape_is_detected_at_impl.fe"),
            r#"
trait Driver {
    shape Step
}

struct Bad {}

impl Driver for Bad {
    shape Step = <Bad as Driver>::Step
}

struct Good {}

impl Driver for Good {
    shape Step = own u256
}

struct Enumerate<D> {}

impl<D: Driver> Driver for Enumerate<D> {
    shape Step = (own usize, D::Step)
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let mut driver = None;
        let mut bad_impl = None;
        let mut good_impl = None;
        let mut enum_impl = None;
        for item in top_mod.children_non_nested(&db) {
            match item {
                ItemKind::Trait(trait_) => driver = Some(trait_),
                ItemKind::ImplTrait(impl_) => {
                    let ty_name = impl_.ty(&db).pretty_print(&db).to_string();
                    match ty_name.as_str() {
                        "Bad" => bad_impl = Some(impl_),
                        "Good" => good_impl = Some(impl_),
                        _ => enum_impl = Some(impl_),
                    }
                }
                _ => {}
            }
        }
        let driver = driver.expect("missing Driver");
        let bad_impl = bad_impl.expect("missing Bad impl");
        let good_impl = good_impl.expect("missing Good impl");
        let enum_impl = enum_impl.expect("missing Enumerate impl");
        let step = IdentId::new(&db, "Step");

        assert!(super::impl_assoc_ty_diverges(&db, bad_impl, step));
        assert!(!super::impl_assoc_ty_diverges(&db, good_impl, step));
        assert!(!super::impl_assoc_ty_diverges(&db, enum_impl, step));

        let bad_diags = bad_impl
            .assoc_types(&db)
            .find(|view| view.name(&db) == Some(step))
            .expect("missing Step on Bad impl")
            .ty_diags(&db);
        assert!(
            bad_diags
                .iter()
                .any(|diag| format!("{diag:?}").contains("TypeNormalizationLimit")),
            "expected TypeNormalizationLimit diagnostic on Bad impl, got: {bad_diags:?}"
        );

        let bad_inst = TraitInstId::new(
            &db,
            driver,
            vec![bad_impl.ty(&db)],
            IndexMap::new(),
            ModeMarker::None,
        );
        let bad_step =
            TyId::assoc_ty(&db, bad_inst.trait_ref(&db), step).with_shape_mode(&db, ShapeMode::Ref);
        let normalized = normalize_ty(
            &db,
            bad_step,
            bad_impl.scope(),
            PredicateListId::empty_list(&db),
        );
        assert_eq!(
            super::first_invalid_ty_cause(&db, normalized),
            Some(super::InvalidCause::DivergentAssocTy)
        );
    }

    #[test]
    fn normalizing_assoc_ty_with_var_and_unrelated_assumption_resolves_impl() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("normalizing_assoc_ty_with_var_and_unrelated_assumption.fe"),
            r#"
trait Marker {}

trait Assoc {
    type Out
}

struct Concrete {}

impl Marker for Concrete {}

struct Wrap<T> {}

impl<T: Marker> Assoc for Wrap<T> {
    type Out = u8
}

fn probe() {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let marker = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| {
                t.name(&db)
                    .to_opt()
                    .is_some_and(|n| n.data(&db) == "Marker")
            })
            .expect("missing Marker");
        let assoc = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Assoc"))
            .expect("missing Assoc");
        let concrete_ty = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| {
                s.name(&db)
                    .to_opt()
                    .is_some_and(|n| n.data(&db) == "Concrete")
            })
            .map(|s| TyId::adt(&db, crate::analysis::ty::AdtRef::from(s).as_adt(&db)))
            .expect("missing Concrete");
        let wrap_ty = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Wrap"))
            .map(|s| TyId::adt(&db, crate::analysis::ty::AdtRef::from(s).as_adt(&db)))
            .expect("missing Wrap");
        let probe = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(f) => Some(f),
                _ => None,
            })
            .expect("missing probe");

        let mut table = super::UnificationTable::new(&db);
        let var = table.new_var(
            crate::analysis::ty::ty_def::TyVarSort::General,
            &crate::analysis::ty::ty_def::Kind::Star,
        );
        let wrap_var = TyId::app(&db, wrap_ty, var);
        let assoc_inst = TraitInstId::new(
            &db,
            assoc,
            vec![wrap_var],
            IndexMap::new(),
            ModeMarker::None,
        );
        let proj = TyId::assoc_ty(&db, assoc_inst.trait_ref(&db), IdentId::new(&db, "Out"));
        let marker_concrete = TraitInstId::new(
            &db,
            marker,
            vec![concrete_ty],
            IndexMap::new(),
            ModeMarker::None,
        );
        let assumptions = PredicateListId::new(&db, vec![marker_concrete]);
        let normalized = normalize_ty(&db, proj, probe.scope(), assumptions);
        assert_eq!(normalized.pretty_print(&db), "u8");
    }

    #[test]
    fn acyclic_equality_diamond_preserves_memoization() {
        let mut db = HirAnalysisTestDb::default();
        let levels = 25usize;
        let mut params = Vec::new();
        for i in 0..=levels {
            params.push(format!("A{i}"));
            params.push(format!("B{i}"));
        }
        let src = format!(
            r#"
trait Tr {{
    type Out
}}

struct Erase<X, Y> {{}}

impl<X, Y> Tr for Erase<X, Y> {{
    type Out = u8
}}

fn probe<{}>() {{}}
"#,
            params.join(", ")
        );

        let file = db.new_stand_alone(
            Utf8PathBuf::from("acyclic_equality_diamond_preserves_memoization.fe"),
            &src,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let tr = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            .expect("missing Tr");
        let erase_ty = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Erase"))
            .map(|s| TyId::adt(&db, crate::analysis::ty::AdtRef::from(s).as_adt(&db)))
            .expect("missing Erase");
        let probe = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(f) => Some(f),
                _ => None,
            })
            .expect("missing probe");
        let explicit = crate::analysis::ty::ty_lower::collect_generic_params(&db, probe.into())
            .explicit_params(&db);
        let out_ident = IdentId::new(&db, "Out");
        let out_binding = super::AssocBinding {
            name: out_ident,
            mode: None,
        };
        let proj_of = |ty| {
            let inst = TraitInstId::new(&db, tr, vec![ty], IndexMap::new(), ModeMarker::None);
            TyId::assoc_ty(&db, inst.trait_ref(&db), out_ident)
        };
        let mut preds = Vec::new();
        for i in 0..levels {
            let a_i = explicit[2 * i];
            let b_i = explicit[2 * i + 1];
            let a_next_out = proj_of(explicit[2 * (i + 1)]);
            let b_next_out = proj_of(explicit[2 * (i + 1) + 1]);
            let erase_next = TyId::app(&db, TyId::app(&db, erase_ty, a_next_out), b_next_out);
            let rhs = proj_of(erase_next);
            for param in [a_i, b_i] {
                preds.push(TraitInstId::new(
                    &db,
                    tr,
                    vec![param],
                    IndexMap::from_iter([(out_binding, rhs)]),
                    ModeMarker::None,
                ));
            }
        }
        for param in [explicit[2 * levels], explicit[2 * levels + 1]] {
            preds.push(TraitInstId::new(
                &db,
                tr,
                vec![param],
                IndexMap::from_iter([(out_binding, TyId::u8(&db))]),
                ModeMarker::None,
            ));
        }
        let assumptions = PredicateListId::new(&db, preds);
        let a0_out = proj_of(explicit[0]);
        let normalized = normalize_ty(&db, a0_out, probe.scope(), assumptions);
        assert_eq!(normalized.pretty_print(&db), "u8");
    }

    #[test]
    fn cyclic_equality_pair_inside_tuple_stays_distinct() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("cyclic_equality_pair_inside_tuple_stays_distinct.fe"),
            r#"
trait Tr {
    type Out
}

fn probe<A, B, C>() where
    A: Tr<Out = <B as Tr>::Out>,
    B: Tr<Out = <A as Tr>::Out>,
    C: Tr<Out = (<A as Tr>::Out, <B as Tr>::Out)>
{}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let tr = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            .expect("missing Tr");
        let probe = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(f) => Some(f),
                _ => None,
            })
            .expect("missing probe");
        let c_ty = crate::analysis::ty::ty_lower::collect_generic_params(&db, probe.into())
            .explicit_params(&db)[2];
        let c_inst = TraitInstId::new(&db, tr, vec![c_ty], IndexMap::new(), ModeMarker::None);
        let c_out = TyId::assoc_ty(&db, c_inst.trait_ref(&db), IdentId::new(&db, "Out"));
        let normalized = normalize_ty(&db, c_out, probe.scope(), probe.assumptions(&db));
        assert_eq!(normalized.pretty_print(&db), "(A::Out, B::Out)");
    }

    #[test]
    fn cyclic_equality_diamond_terminates_at_work_limit() {
        let mut db = HirAnalysisTestDb::default();
        let levels = 20usize;
        let mut params = Vec::new();
        for i in 0..=levels {
            params.push(format!("A{i}"));
            params.push(format!("B{i}"));
        }
        let src = format!(
            r#"
trait Tr {{
    type Out
}}

struct Erase<X, Y> {{}}

impl<X, Y> Tr for Erase<X, Y> {{
    type Out = u8
}}

fn probe<{}>() {{}}
"#,
            params.join(", ")
        );

        let file = db.new_stand_alone(
            Utf8PathBuf::from("cyclic_equality_diamond_terminates_at_work_limit.fe"),
            &src,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let tr = top_mod
            .all_traits(&db)
            .iter()
            .copied()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            .expect("missing Tr");
        let erase_ty = top_mod
            .all_structs(&db)
            .iter()
            .copied()
            .find(|s| s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Erase"))
            .map(|s| TyId::adt(&db, crate::analysis::ty::AdtRef::from(s).as_adt(&db)))
            .expect("missing Erase");
        let probe = top_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(f) => Some(f),
                _ => None,
            })
            .expect("missing probe");
        let explicit = crate::analysis::ty::ty_lower::collect_generic_params(&db, probe.into())
            .explicit_params(&db);
        let out_ident = IdentId::new(&db, "Out");
        let out_binding = super::AssocBinding {
            name: out_ident,
            mode: None,
        };
        let proj_of = |ty| {
            let inst = TraitInstId::new(&db, tr, vec![ty], IndexMap::new(), ModeMarker::None);
            TyId::assoc_ty(&db, inst.trait_ref(&db), out_ident)
        };
        let a0_out = proj_of(explicit[0]);
        let mut preds = Vec::new();
        for i in 0..levels {
            let a_i = explicit[2 * i];
            let b_i = explicit[2 * i + 1];
            let a_next_out = proj_of(explicit[2 * (i + 1)]);
            let b_next_out = proj_of(explicit[2 * (i + 1) + 1]);
            let erase_next = TyId::app(&db, TyId::app(&db, erase_ty, a_next_out), b_next_out);
            let rhs = proj_of(erase_next);
            for param in [a_i, b_i] {
                preds.push(TraitInstId::new(
                    &db,
                    tr,
                    vec![param],
                    IndexMap::from_iter([(out_binding, rhs)]),
                    ModeMarker::None,
                ));
            }
        }
        for param in [explicit[2 * levels], explicit[2 * levels + 1]] {
            preds.push(TraitInstId::new(
                &db,
                tr,
                vec![param],
                IndexMap::from_iter([(out_binding, a0_out)]),
                ModeMarker::None,
            ));
        }
        let assumptions = PredicateListId::new(&db, preds);
        let normalized = normalize_ty(&db, a0_out, probe.scope(), assumptions);
        assert_eq!(
            super::first_invalid_ty_cause(&db, normalized),
            Some(super::InvalidCause::TypeNormalizationLimit)
        );
    }

    #[test]
    fn concrete_projection_in_impl_trait_arg_normalizes() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("concrete_projection_in_impl_trait_arg_normalizes.fe"),
            r#"
trait Assoc {
    type A
}

trait Tr<X> {
    type Out
}

struct S {}
struct W {}

impl Assoc for S {
    type A = u8
}

impl Tr<<S as Assoc>::A> for W {
    type Out = bool
}

fn f(_ x: <W as Tr<u8>>::Out) -> bool {
    x
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }

    #[test]
    fn generic_projection_in_impl_trait_arg_normalizes() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("generic_projection_in_impl_trait_arg_normalizes.fe"),
            r#"
trait Assoc {
    type A
}

trait Tr<X> {
    type Out
}

trait Conv<X, Y> {
    type Out
}

struct S {}
struct MyStruct {}
struct Wrap<T> {
    inner: T,
}

impl Assoc for S {
    type A = u8
}

impl Assoc for MyStruct {
    type A = u8
}

impl<T: Assoc> Tr<T::A> for Wrap<T> {
    type Out = bool
}

impl<T: Assoc> Conv<T::A, T> for S {
    type Out = bool
}

fn g(_ x: <Wrap<S> as Tr<u8>>::Out) -> bool {
    x
}

fn h(_ x: <S as Conv<u8, MyStruct>>::Out) -> bool {
    x
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }

    #[test]
    fn projection_in_impl_trait_arg_detects_overlap() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("projection_in_impl_trait_arg_detects_overlap.fe"),
            r#"
trait Assoc {
    type A
}

trait Tr<X> {
    type Out
}

struct S {}
struct W {}

impl Assoc for S {
    type A = u8
}

impl Tr<<S as Assoc>::A> for W {
    type Out = bool
}

impl Tr<u8> for W {
    type Out = u8
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let mut tr_impls = Vec::new();
        for item in top_mod.children_non_nested(&db) {
            if let ItemKind::ImplTrait(impl_) = item
                && impl_
                    .trait_def(&db)
                    .is_some_and(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            {
                tr_impls.push(impl_);
            }
        }
        assert_eq!(tr_impls.len(), 2);
        assert!(
            tr_impls.iter().any(|impl_| matches!(
                impl_.lowered_implementor(&db),
                Err(crate::core::semantic::ImplTraitLowerError::Conflict { .. })
            )),
            "expected impl conflict between Tr<<S as Assoc>::A> and Tr<u8>"
        );
    }

    #[test]
    fn self_referential_projection_in_impl_trait_arg_does_not_cycle() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("self_referential_projection_in_impl_trait_arg_does_not_cycle.fe"),
            r#"
trait Tr<X> {
    type Out
}

struct W {}

impl Tr<<W as Tr<u8>>::Out> for W {
    type Out = u8
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        for item in top_mod.children_non_nested(&db) {
            if let ItemKind::ImplTrait(impl_) = item {
                let _ = impl_.lowered_implementor(&db);
            }
        }
    }
}
