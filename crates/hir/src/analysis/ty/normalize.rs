//! Type normalization module
//!
//! This module provides functionality to normalize types by resolving associated types
//! to concrete types when possible. This happens before type unification to ensure
//! that types are in their most resolved form.

use crate::core::hir_def::{IdentId, ImplTrait, scope_graph::ScopeId};
use crate::core::semantic::param_env;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;

use super::{
    const_expr::ConstExpr,
    const_ty::{
        ConstTyData, ConstTyId, abstract_const_ty_from_assoc_const_use,
        const_ty_or_abstract_from_assoc_const_use,
    },
    fold::{TyFoldable, TyFolder},
    shape::Shape,
    trait_def::TraitInstId,
    trait_resolution::{
        PredicateListId, ProjectionStep, ProofEvidence, TraitSolveCx, normalize_projection_step,
    },
    ty_def::{InvalidCause, ShapeCon, ShapeMode, TyBase, TyData, TyFlags, TyId, TyParam},
    ty_error::first_invalid_ty_cause,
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

pub(crate) fn normalize_reflection_input<'db, T: TyFoldable<'db>>(
    db: &'db dyn HirAnalysisDb,
    ty: T,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> crate::analysis::probe::Witnessed<'db, T> {
    let mut normalizer = TypeNormalizer::new(db, scope, assumptions, true);
    normalizer.proof = Some(ProofEvidence::default());
    let ty = ty.fold_with(db, &mut normalizer);
    crate::analysis::probe::Witnessed::new(
        ty,
        normalizer
            .proof
            .expect("reflection collects impl witnesses"),
    )
}

/// Normalizes `ty`, keeping `ty` if normalization introduces `Invalid` into a valid type.
pub(crate) fn normalize_ty_preserving_validity<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> TyId<'db> {
    let normalized = normalize_ty(db, ty, scope, assumptions);
    if !ty.has_invalid(db) && normalized.has_invalid(db) && !normalized.has_pending(db) {
        ty
    } else {
        normalized
    }
}

/// Whether `projection` is defined by itself under `assumptions`, as `Out` is
/// by `Out = (Out, u8)`: no type is one of its own parts. A shape named
/// without a mode is one if it is at either mode.
pub(crate) fn defined_by_itself<'db>(
    db: &'db dyn HirAnalysisDb,
    projection: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> bool {
    let modes: &[Option<ShapeMode>] = match projection.data(db) {
        TyData::AssocTy(assoc) if assoc.mode.is_none() && assoc.is_shape(db) => {
            &[Some(ShapeMode::Ref), Some(ShapeMode::Mut)]
        }
        _ => &[None],
    };
    modes.iter().any(|mode| {
        let projection = mode.map_or(projection, |mode| projection.with_shape_mode(db, mode));
        let query = ProjectionQuery::new(
            db,
            projection,
            scope.ingot_view(db).root_mod_at(db).scope(),
            assumptions,
            true,
            true,
        );
        matches!(
            normalize_projection(db, query),
            NormalizedProjection::SelfDefined(_)
        )
    })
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
    proof: Option<ProofEvidence<'db>>,
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    /// Whether impls, and not only the assumptions, resolve projections.
    resolve_impls: bool,
    /// Whether a projection resolved through an impl whose definition
    /// diverges is marked so (see [`impl_assoc_ty_diverges`]).
    mark_divergent: bool,
    folded: FxHashMap<TyId<'db>, TyId<'db>>,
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
    /// The projections being unfolded and whether each comes from an impl,
    /// which stay as they are so an equality cycle like `A: Tr<Out = B::Out>,
    /// B: Tr<Out = A::Out>` stays unresolved.
    fixed: Vec<(TyId<'db>, bool)>,
    /// Smallest index in `fixed` hit in the current frame, or `usize::MAX`.
    min_fixed_hit: usize,
    /// Whether the path reaching `min_fixed_hit` passed through an assumption.
    min_fixed_hit_via_assumption: bool,
    /// Maximum nesting depth used inside the current frame.
    depth_used: usize,
    /// Memoized sub-projections whose evaluation hit no `fixed` projection.
    cache: FxHashMap<TyId<'db>, CachedProjection<'db>>,
}

impl<'db> ProjectionState<'db> {
    fn record_fixed_hit(&mut self, idx: usize, via_assumption: bool) {
        if idx < self.min_fixed_hit {
            self.min_fixed_hit = idx;
            self.min_fixed_hit_via_assumption = via_assumption;
        } else if idx == self.min_fixed_hit {
            self.min_fixed_hit_via_assumption |= via_assumption;
        }
    }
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
            folded: FxHashMap::default(),
            proof: None,
            state: None,
        }
    }
}

/// What normalizing a projection gives.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
enum NormalizedProjection<'db> {
    /// The normalized type.
    Ty(TyId<'db>),
    /// An expanding cycle leaves the projection unresolved.
    SelfDefined(TyId<'db>),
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
#[salsa::tracked(
    returns(copy),
    cycle_initial = normalize_projection_cycle_initial,
    cycle_fn = normalize_projection_cycle_fn
)]
fn normalize_projection<'db>(
    db: &'db dyn HirAnalysisDb,
    query: ProjectionQuery<'db>,
) -> NormalizedProjection<'db> {
    normalize_projection_inner(db, query, &mut None)
}

fn normalize_projection_inner<'db>(
    db: &'db dyn HirAnalysisDb,
    query: ProjectionQuery<'db>,
    proof: &mut Option<ProofEvidence<'db>>,
) -> NormalizedProjection<'db> {
    let mut normalizer = TypeNormalizer {
        proof: proof.take(),
        db,
        scope: query.scope(db),
        assumptions: query.assumptions(db),
        resolve_impls: query.resolve_impls(db),
        mark_divergent: query.mark_divergent(db),
        folded: FxHashMap::default(),
        state: Some(ProjectionState {
            budget: PROJECTION_DEPTH_LIMIT,
            work: 0,
            fixed: Vec::new(),
            min_fixed_hit: usize::MAX,
            min_fixed_hit_via_assumption: false,
            depth_used: 0,
            cache: FxHashMap::default(),
        }),
    };
    let result = normalizer.fold_projection_inner(db, query.ty(db));
    *proof = normalizer.proof;
    result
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

fn normalize_projection_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &NormalizedProjection<'db>,
    value: NormalizedProjection<'db>,
    query: ProjectionQuery<'db>,
) -> NormalizedProjection<'db> {
    if matches!(last, NormalizedProjection::Ty(ty) if ty.has_pending(db)) {
        return *last;
    }
    if matches!(value, NormalizedProjection::Ty(ty) if ty.has_pending(db)) {
        return value;
    }
    let unresolved = NormalizedProjection::Ty(query.ty(db));
    if cycle.iteration() >= 8 && *last == unresolved {
        unresolved
    } else {
        value
    }
}

/// Whether the definition of `name` in `impl_` can't be normalized within the
/// limits in the impl's own context, as `type Out = <S as Tr>::Out` or `type
/// Out = <W<(T, T)> as Tr>::Out` can't, or resolves through such a
/// definition. That is an error at the definition; a projection resolved
/// through it is an invalid type that isn't reported again.
#[salsa::tracked(
    returns(copy),
    cycle_initial = impl_assoc_ty_diverges_cycle_initial,
    cycle_fn = impl_assoc_ty_diverges_cycle_fn
)]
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

fn impl_assoc_ty_diverges_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &bool,
    value: bool,
    _impl_: ImplTrait<'db>,
    _name: IdentId<'db>,
) -> bool {
    if cycle.iteration() >= 8 && !*last {
        false
    } else {
        value
    }
}

/// Whether `part` is `ty` or one of the types `ty` is made of.
fn mentions<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, part: TyId<'db>) -> bool {
    fn search<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        part: TyId<'db>,
        seen: &mut FxHashSet<TyId<'db>>,
    ) -> bool {
        ty == part
            || (seen.insert(ty)
                && children(db, ty)
                    .into_iter()
                    .any(|child| search(db, child, part, seen)))
    }
    search(db, ty, part, &mut FxHashSet::default())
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
        // of `A` and `B`, not of `(A,)` applied to `B`. A higher-kinded
        // constructor such as an associated type or parameter is itself one
        // of the parts.
        fn visit_app(&mut self, abs: TyId<'db>, arg: TyId<'db>) {
            if matches!(abs.data(self.db), TyData::TyApp(..) | TyData::TyBase(_)) {
                walk_ty(self, abs);
            } else {
                self.children.push(abs);
            }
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
        if let Some(state) = &self.state {
            // Failure is sticky. The enclosing projection discards its result.
            if state.work > PROJECTION_WORK_LIMIT {
                return ty;
            }
            if matches!(ty.data(db), TyData::AssocTy(_) | TyData::ConstTy(_)) {
                return self.fold_uncached(db, ty);
            }
        }
        if let Some(&result) = self.folded.get(&ty) {
            return result;
        }
        let result = self.fold_uncached(db, ty);
        if self
            .state
            .as_ref()
            .is_none_or(|s| s.work <= PROJECTION_WORK_LIMIT)
        {
            self.folded.insert(ty, result);
        }
        result
    }
}

impl<'db> TypeNormalizer<'db> {
    fn fold_uncached(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        if let Some(proof) = &mut self.proof
            && let TyData::ConstTy(term) = ty.data(db)
            && term.needs_evaluation(db)
            // Trait constants need the projection guard and the current environment below.
            && !matches!(term.data(db), ConstTyData::Abstract(expr, _) if matches!(expr.data(db), ConstExpr::TraitConst(_)))
        {
            let (value, evidence) = super::const_ty::evaluate_witnessed(db, *term).into_parts();
            proof.witnesses.extend(evidence.witnesses);
            if value != *term {
                return TyId::const_ty(db, value);
            }
        }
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
                    && let Some(idx) = state.fixed.iter().position(|&(f, _)| f == ty) =>
            {
                state.record_fixed_hit(idx, false);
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
                self.fold_projection(db, ty, || {
                    TyId::const_ty(
                        db,
                        ConstTyId::invalid(db, InvalidCause::TypeNormalizationLimit),
                    )
                })
            }
            TyData::ConstTy(const_ty) if matches!(const_ty.data(db), ConstTyData::TyParam(..)) => {
                let canon =
                    super::ty_check::canonical_size_equality_const(db, self.scope, *const_ty);
                TyId::const_ty(db, canon)
            }
            TyData::TypeEval(eval) => {
                use super::ty_def::{TypeEvalArg, TypeEvalData, TypeEvalId};
                let kind = eval.kind(db).clone();
                let data = match eval.data(db) {
                    TypeEvalData::Call {
                        callee,
                        generic_args,
                        args,
                    } => TypeEvalData::Call {
                        callee: *callee,
                        generic_args: generic_args
                            .iter()
                            .map(|&ty| self.fold_ty(db, ty))
                            .collect(),
                        args: args
                            .iter()
                            .map(|arg| match arg {
                                TypeEvalArg::Type(ty) => TypeEvalArg::Type(self.fold_ty(db, *ty)),
                                TypeEvalArg::Const(c) => {
                                    let folded = self.fold_ty(db, TyId::const_ty(db, *c));
                                    let c = match folded.data(db) {
                                        TyData::ConstTy(c) => *c,
                                        _ => ConstTyId::new(db, ConstTyData::Invalid(folded)),
                                    };
                                    TypeEvalArg::Const(c)
                                }
                            })
                            .collect(),
                    },
                    TypeEvalData::Expr { body, capture } => TypeEvalData::Expr {
                        body: *body,
                        capture: self.fold_const_capture(db, capture),
                    },
                };
                let folded_eval = TypeEvalId::new(db, data, kind, eval.profile(db));
                if self.resolve_impls
                    && let (Some(reduced), evidence) =
                        type_eval_with_proof(db, folded_eval, self.scope, self.assumptions)
                            .into_parts()
                {
                    if let Some(proof) = &mut self.proof {
                        proof.witnesses.extend(evidence.witnesses);
                    }
                    if let Some(state) = &mut self.state {
                        state.work += 1;
                        if state.work > PROJECTION_WORK_LIMIT || state.budget == 0 {
                            return TyId::invalid(db, InvalidCause::TypeNormalizationLimit);
                        }
                        state.budget -= 1;
                    }
                    // Isolate structural memoization across budget reductions so an
                    // outer sibling cannot bypass this frame's decremented budget.
                    let outer = self
                        .state
                        .is_some()
                        .then(|| std::mem::take(&mut self.folded));
                    let result = self.fold_ty(db, reduced);
                    if let Some(outer) = outer {
                        self.folded = outer;
                    }
                    if let Some(state) = &mut self.state {
                        state.budget += 1;
                    }
                    return result;
                }
                TyId::new(db, TyData::TypeEval(folded_eval))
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
            // Structural folds are reusable only within one projection frame.
            // Its fixed hits and maximum depth already include the first fold,
            // and its budget is unchanged between siblings.
            let outer = std::mem::take(&mut self.folded);
            let outcome = self.fold_projection_inner(db, ty);
            self.folded = outer;
            outcome
        } else {
            // Normalization depends only on the originating ingot, not the
            // enclosing item or block scope.
            let ingot_scope = self.scope.ingot_view(db).root_mod_at(db).scope();
            let query = ProjectionQuery::new(
                db,
                ty,
                ingot_scope,
                self.assumptions,
                self.resolve_impls,
                self.mark_divergent,
            );
            if self.proof.is_some() {
                normalize_projection_inner(db, query, &mut self.proof)
            } else {
                normalize_projection(db, query)
            }
        };
        match outcome {
            NormalizedProjection::Ty(ty) | NormalizedProjection::SelfDefined(ty) => ty,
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

        let (entry_depth, outer_min_fixed, outer_min_fixed_via_assumption, outer_depth_used) = {
            let state = self.state.as_mut().unwrap();
            state.work = state.work.saturating_add(size);
            if state.work > PROJECTION_WORK_LIMIT {
                state.work = usize::MAX;
                return NormalizedProjection::Limit;
            }
            let entry_depth = state.fixed.len();
            let outer_min_fixed = std::mem::replace(&mut state.min_fixed_hit, usize::MAX);
            let outer_min_fixed_via_assumption =
                std::mem::replace(&mut state.min_fixed_hit_via_assumption, false);
            let outer_depth_used = std::mem::replace(&mut state.depth_used, 0);
            state.budget -= 1;
            (
                entry_depth,
                outer_min_fixed,
                outer_min_fixed_via_assumption,
                outer_depth_used,
            )
        };

        let mut self_defined = false;
        let mut passed_assumption = false;
        let normalized = match ty.data(db) {
            TyData::AssocTy(assoc) => {
                // An associated shape resolves to its impl's value at the mode it is
                // named at; until it has one, it stays.
                if assoc.mode.is_none() && assoc.is_shape(db) {
                    Some(ty.super_fold_with(db, self))
                } else {
                    let target = assoc.trait_.fold_with(db, self);
                    if self
                        .state
                        .as_ref()
                        .is_some_and(|state| state.work > PROJECTION_WORK_LIMIT)
                    {
                        None
                    } else {
                        let folded_assoc = super::ty_def::AssocTy {
                            trait_: target,
                            name: assoc.name,
                            mode: assoc.mode,
                        };
                        let folded_ty = {
                            let base = TyId::assoc_ty(db, target, assoc.name);
                            assoc
                                .mode
                                .map_or(base, |mode| base.with_shape_mode(db, mode))
                        };
                        if let Some(idx) = self
                            .state
                            .as_ref()
                            .and_then(|state| state.fixed.iter().position(|&(f, _)| f == folded_ty))
                        {
                            let state = self.state.as_mut().unwrap();
                            state.budget += 1;
                            state.depth_used = outer_depth_used.max(state.depth_used + 1);
                            state.min_fixed_hit = outer_min_fixed;
                            state.min_fixed_hit_via_assumption = outer_min_fixed_via_assumption;
                            state.record_fixed_hit(idx, false);
                            return NormalizedProjection::Ty(folded_ty);
                        }
                        let solve_cx =
                            TraitSolveCx::new(db, self.scope).with_assumptions(self.assumptions);
                        match normalize_projection_step(
                            db,
                            solve_cx,
                            &folded_assoc,
                            self.scope,
                            self.resolve_impls,
                            self.proof.as_mut(),
                        ) {
                            ProjectionStep::Limit => None,
                            ProjectionStep::Unresolved => Some(folded_ty),
                            ProjectionStep::Resolved {
                                ty: replacement,
                                origin,
                            } => {
                                if let Some(impl_) = origin
                                    && self.mark_divergent
                                    && impl_assoc_ty_diverges(db, impl_, assoc.name)
                                {
                                    let state = self.state.as_mut().unwrap();
                                    state.budget += 1;
                                    state.depth_used = outer_depth_used.max(state.depth_used + 1);
                                    let sub_min_fixed = state.min_fixed_hit;
                                    let sub_via_assumption = state.min_fixed_hit_via_assumption;
                                    state.min_fixed_hit = outer_min_fixed;
                                    state.min_fixed_hit_via_assumption =
                                        outer_min_fixed_via_assumption;
                                    if sub_min_fixed < entry_depth {
                                        state.record_fixed_hit(sub_min_fixed, sub_via_assumption);
                                    }
                                    return NormalizedProjection::Ty(TyId::invalid(
                                        db,
                                        InvalidCause::DivergentAssocTy,
                                    ));
                                }

                                if origin.is_none() {
                                    passed_assumption = true;
                                }
                                let replacement = assoc.mode.map_or(replacement, |mode| {
                                    replacement.at_shape_mode(db, mode)
                                });
                                if replacement == ty || replacement == folded_ty {
                                    if origin.is_some() {
                                        // An impl that defines the projection as itself.
                                        None
                                    } else {
                                        // An assumption equating the projection with itself.
                                        Some(folded_ty)
                                    }
                                } else {
                                    // Hold both spellings fixed while unfolding the definition.
                                    // An equality cycle through assumptions is allowed, but a
                                    // cycle of impl aliases supplies no definition.
                                    let state = self.state.as_mut().unwrap();
                                    state.fixed.push((ty, origin.is_some()));
                                    if folded_ty != ty {
                                        state.fixed.push((folded_ty, origin.is_some()));
                                    }
                                    // Target folds predate the new fixed spellings.
                                    self.folded.clear();
                                    let value = self.fold_ty(db, replacement);
                                    self.folded.clear();
                                    let state = self.state.as_mut().unwrap();
                                    state.fixed.truncate(entry_depth);
                                    let hit = state.min_fixed_hit;
                                    let hit_via_assumption = state.min_fixed_hit_via_assumption;
                                    if hit < entry_depth {
                                        if !hit_via_assumption
                                            && value == state.fixed[hit].0
                                            && state.fixed[hit..]
                                                .iter()
                                                .all(|&(_, from_impl)| from_impl)
                                        {
                                            // An assumption closes the alias chain at its
                                            // own projection. Let the impls forward to it
                                            // regardless of where normalization started.
                                            // With only impls there is no definition.
                                            origin.is_none().then_some(folded_ty)
                                        } else {
                                            Some(value)
                                        }
                                    } else if value == ty || value == folded_ty {
                                        Some(folded_ty)
                                    } else if hit != usize::MAX
                                        && (mentions(db, value, ty)
                                            || (ty != folded_ty && mentions(db, value, folded_ty)))
                                    {
                                        self_defined = true;
                                        Some(folded_ty)
                                    } else {
                                        Some(value)
                                    }
                                }
                            }
                        }
                    }
                }
            }
            TyData::ConstTy(_) => {
                let folded = ty.super_fold_with(db, self);
                if self
                    .state
                    .as_ref()
                    .is_some_and(|state| state.work > PROJECTION_WORK_LIMIT)
                {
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
                        if let Some(proof) = &mut self.proof {
                            let (value, evidence) =
                                super::const_ty::evaluate_witnessed(db, unresolved).into_parts();
                            proof.witnesses.extend(evidence.witnesses);
                            Some(value)
                        } else {
                            const_ty_or_abstract_from_assoc_const_use(db, use_, *expected_ty)
                        }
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
        let sub_via_assumption = state.min_fixed_hit_via_assumption || passed_assumption;
        let sub_depth_used = state.depth_used + 1;
        state.depth_used = outer_depth_used.max(sub_depth_used);
        state.min_fixed_hit = outer_min_fixed;
        state.min_fixed_hit_via_assumption = outer_min_fixed_via_assumption;
        if sub_min_fixed < entry_depth {
            state.record_fixed_hit(sub_min_fixed, sub_via_assumption);
        }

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
        if self_defined {
            NormalizedProjection::SelfDefined(normalized)
        } else {
            NormalizedProjection::Ty(normalized)
        }
    }
}

/// Returns whether a type argument blocks evaluation of a neutral call.
///
/// Plain type inference variables (`?T`) are kept parametric in both argument lists
/// so calls like `tree(?T, 0)` can reduce to `Leaf<?T>` and infer `?T` from the
/// call argument, whereas unresolved const inference variables inside compound
/// type arguments (such as `Pos<?N>`) must defer until `?N` is known so const
/// assertions are not dropped prematurely.
fn blocks_type_eval<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    // The projection flag also covers nested TypeEval nodes.
    if ty.has_projection(db) {
        return true;
    }
    if !ty.has_var(db) {
        return false;
    }
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        visited: FxHashSet<TyId<'db>>,
        found: bool,
    }
    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.found || !ty.has_var(self.db) || !self.visited.insert(ty) {
                return;
            }
            walk_ty(self, ty);
        }

        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            if TyId::const_ty(self.db, *const_ty).has_var(self.db) {
                self.found = true;
            }
        }
    }
    let mut finder = Finder {
        db,
        visited: FxHashSet::default(),
        found: false,
    };
    finder.visit_ty(ty);
    finder.found
}

/// Evaluates a stuck `TyData::TypeEval` node under `EvalProfile::PureType`
/// once its control-flow inputs are concrete. Returns `None` if evaluation is
/// still blocked on generic parameters or inference variables.
pub(crate) fn eval_type_eval<'db>(
    db: &'db dyn HirAnalysisDb,
    eval: super::ty_def::TypeEvalId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Option<TyId<'db>> {
    *type_eval_with_proof(db, eval, scope, assumptions).value()
}

#[salsa::tracked(returns(clone), cycle_initial = eval_type_eval_cycle_initial)]
fn type_eval_with_proof<'db>(
    db: &'db dyn HirAnalysisDb,
    eval: super::ty_def::TypeEvalId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> crate::analysis::probe::Witnessed<'db, Option<TyId<'db>>> {
    let mut selected = Vec::new();
    let result = eval_type_eval_inner(db, eval, scope, assumptions, &mut selected);
    crate::analysis::probe::Witnessed::new(
        result,
        ProofEvidence {
            witnesses: selected.into_iter().collect(),
        },
    )
}

fn eval_type_eval_inner<'db>(
    db: &'db dyn HirAnalysisDb,
    eval: super::ty_def::TypeEvalId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    selected: &mut super::const_ty::ConstSelections<'db>,
) -> Option<TyId<'db>> {
    use super::const_ty::{
        ConstCaptureEnv, UnevaluatedConstPolicy, invalid_cause_from_eval_failure,
    };
    use super::ty_check::BodyOwner;
    use super::ty_def::{TypeEvalArg, TypeEvalData};
    use crate::analysis::semantic::{
        ConstComputationId, ConstDesc, ConstEntry, ConstRepr, CtfeConfig, EffectProviderSubst,
        EvalOutcome, GenericSubst, ImplEnv, SemConstValue, SemOrigin, SemanticInstanceKey,
        VerifiedConstValueId, describe_const_computation_with_selections, type_const,
    };
    use crate::analysis::ty::evidence::EvidenceList;
    use crate::hir_def::{CallableDef, Partial};

    let profile = eval.profile(db);
    match eval.data(db) {
        TypeEvalData::Call {
            callee,
            generic_args,
            args,
        } => {
            for &arg in generic_args {
                if arg.has_invalid(db) {
                    return Some(arg);
                }
                if blocks_type_eval(db, arg) {
                    return None;
                }
            }
            let CallableDef::Func(func) = *callee else {
                return None;
            };
            let mut inputs = Vec::with_capacity(args.len());
            for arg in args {
                match arg {
                    TypeEvalArg::Type(arg_ty) => {
                        if arg_ty.has_invalid(db) {
                            return Some(*arg_ty);
                        }
                        if blocks_type_eval(db, *arg_ty)
                            || (profile.is_inspecting() && arg_ty.has_var(db))
                        {
                            return None;
                        }
                        let sem_val = type_const(db, *arg_ty);
                        let verified =
                            VerifiedConstValueId::from_complete_execution(db, sem_val).ok()?;
                        inputs.push(ConstDesc::value(db, verified, func.scope()));
                    }
                    TypeEvalArg::Const(const_ty) => {
                        if TyId::const_ty(db, *const_ty).has_var(db) {
                            return None;
                        }
                        let (evaluated, proof) =
                            super::const_ty::evaluate_witnessed(db, *const_ty).into_parts();
                        selected.extend(proof.witnesses);
                        match evaluated.data(db) {
                            ConstTyData::Value(verified) => {
                                inputs.push(ConstDesc::value(db, *verified, func.scope()));
                            }
                            ConstTyData::Invalid(invalid_ty) => return Some(*invalid_ty),
                            _ => return None,
                        }
                    }
                }
            }
            let owner = BodyOwner::Func(func, None);
            let subst = GenericSubst::for_body_owner(db, owner, generic_args.clone());
            let key = SemanticInstanceKey::of(
                db,
                owner,
                subst,
                EffectProviderSubst::empty(db),
                ImplEnv::new(db, scope, assumptions, vec![]),
                EvidenceList::none(db),
            );
            let expected_ty = TyId::type_of_kind(db, eval.kind(db).clone());
            let request = ConstComputationId::new(
                db,
                ConstEntry::Resolved(key),
                inputs,
                expected_ty,
                scope,
                SemOrigin::Body(owner),
            );
            let config = CtfeConfig {
                profile,
                ..CtfeConfig::default()
            };
            // A compact call runs as a root, bypassing the machine's call instruction.
            selected.extend(key.call_proof(db, None).witnesses);
            match describe_const_computation_with_selections(db, request, config, selected) {
                EvalOutcome::Ready(desc) => match desc.repr() {
                    ConstRepr::Value(verified) => match verified.value().value(db) {
                        SemConstValue::Type(result_ty) => Some(*result_ty),
                        _ => None,
                    },
                    _ => None,
                },
                EvalOutcome::Blocked(_) => None,
                EvalOutcome::Failed(failure) => Some(TyId::invalid(
                    db,
                    invalid_cause_from_eval_failure(db, owner, failure),
                )),
            }
        }
        TypeEvalData::Expr { body, capture } => {
            let expected = TyId::type_of_kind(db, eval.kind(db).clone());
            // Defaults retain their expression until their prefix is substituted.
            // Use the same neutral as ordinary lowering when evaluation stalls.
            let neutral_call = || {
                let neutral =
                    super::ty_lower::build_stuck_type_eval(db, *body, expected, capture.clone());
                (neutral != TyId::new(db, TyData::TypeEval(eval))).then_some(neutral)
            };
            if let ConstCaptureEnv::Bound(subst) = capture
                && subst.values().iter().any(|&arg| blocks_type_eval(db, arg))
            {
                return neutral_call();
            }
            let const_ty = ConstTyId::unevaluated(
                db,
                Partial::Present(*body),
                Some(expected),
                Some(expected),
                capture.clone(),
                UnevaluatedConstPolicy::Evaluate,
            );
            let ((evaluated, _), proof) = super::const_ty::evaluate_with_selection(
                db,
                const_ty,
                Some(expected),
                Some((scope, assumptions)),
            )
            .into_parts();
            selected.extend(proof.witnesses);
            match evaluated.data(db) {
                ConstTyData::Value(verified) => match verified.value().value(db) {
                    SemConstValue::Type(result_ty) => Some(*result_ty),
                    _ => None,
                },
                ConstTyData::Invalid(invalid_ty) => Some(*invalid_ty),
                _ => neutral_call(),
            }
        }
    }
}

fn eval_type_eval_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: super::ty_def::TypeEvalId<'db>,
    _: ScopeId<'db>,
    _: PredicateListId<'db>,
) -> crate::analysis::probe::Witnessed<'db, Option<TyId<'db>>> {
    crate::analysis::probe::Witnessed::new(
        Some(TyId::invalid(db, InvalidCause::TypeLoweringCycle)),
        ProofEvidence::default(),
    )
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;
    use common::indexmap::IndexMap;

    use super::{blocks_type_eval, normalize_from_assumptions, normalize_ty};
    use crate::analysis::ty::{
        trait_def::TraitInstId,
        trait_resolution::PredicateListId,
        ty_def::{Kind, ShapeMode, TyId, TyVarSort},
        unify::UnificationTable,
    };
    use crate::hir_def::{CallableDef, IdentId, ItemKind, ModeMarker};
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn reflected_projection_chain_has_one_witness_per_impl() {
        use crate::analysis::ty::adt_def::AdtRef;
        use std::fmt::Write;

        const STEPS: usize = 30;
        let mut source = String::from("trait Project { type Output }\n");
        for i in 0..STEPS {
            let rhs = if i + 1 == STEPS {
                "u8".to_owned()
            } else {
                format!("<Node{} as Project>::Output", i + 1)
            };
            writeln!(source, "struct Node{i} {{}}").unwrap();
            writeln!(source, "impl Project for Node{i} {{ type Output = {rhs} }}").unwrap();
        }

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("chain.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let project = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Trait(t) => Some(t),
                _ => None,
            })
            .unwrap();
        let nodes = module.all_structs(&db);
        // Catch duplicate evidence on a short suffix before trying the full chain.
        for depth in [3, STEPS] {
            let node = TyId::adt(&db, AdtRef::Struct(nodes[STEPS - depth]).as_adt(&db));
            let inst = TraitInstId::new_simple(&db, project, vec![node]);
            let projection = TyId::assoc_ty(&db, inst.trait_ref(&db), IdentId::new(&db, "Output"));
            let (ty, proof) = super::normalize_reflection_input(
                &db,
                projection,
                module.scope(),
                PredicateListId::new(&db, vec![]),
            )
            .into_parts();
            assert_eq!(ty, TyId::u8(&db));
            assert_eq!(proof.witnesses.len(), depth);
        }
    }

    #[test]
    fn shared_dag_inside_projection() {
        use crate::analysis::ty::trait_def::AssocBinding;
        use crate::analysis::ty::{adt_def::AdtRef, ty_def::InvalidCause};
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "projection.fe".into(),
            "struct Node<A, B> { left: A, right: B }\ntrait Project { type Output\n type Other }",
        );
        let (module, _) = db.top_mod(file);
        let node = TyId::adt(&db, AdtRef::Struct(module.all_structs(&db)[0]).as_adt(&db));
        let project = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Trait(t) => Some(t),
                _ => None,
            })
            .unwrap();
        let leaf = TyId::u8(&db);
        let inst = TraitInstId::new_simple(&db, project, vec![leaf]);
        let output = IdentId::new(&db, "Output");
        let other = IdentId::new(&db, "Other");
        let projection = TyId::assoc_ty(&db, inst.trait_ref(&db), output);
        let dag =
            |depth, base| (0..depth).fold(base, |t, _| TyId::app(&db, TyId::app(&db, node, t), t));
        for base in [leaf, TyId::assoc_ty(&db, inst.trait_ref(&db), other)] {
            for depth in [8, 40] {
                let bound = TraitInstId::new(
                    &db,
                    project,
                    vec![leaf],
                    [
                        (AssocBinding::of(output), dag(depth, base)),
                        (AssocBinding::of(other), leaf),
                    ]
                    .into_iter()
                    .collect::<IndexMap<_, _>>(),
                    ModeMarker::None,
                );
                let assumptions = PredicateListId::new(&db, vec![bound]);
                let scope = module.scope();
                let start = std::time::Instant::now();
                let result = normalize_ty(&db, projection, scope, assumptions);
                let elapsed = start.elapsed();
                // Depth 8 also warms the test database before timing the large DAG.
                if depth == 40 {
                    assert!(elapsed < std::time::Duration::from_secs(1), "{elapsed:?}");
                }
                let expected = if depth == 8 {
                    dag(depth, leaf)
                } else {
                    TyId::invalid(&db, InvalidCause::TypeNormalizationLimit)
                };
                assert_eq!(result, expected);
            }
        }
    }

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
    fn impl_alias_cycle_through_assumption_remains_valid() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("impl_alias_cycle_through_assumption.fe"),
            r#"
trait Tr {
    type Out
}

struct W<T> {}

impl<T: Tr> Tr for W<T> {
    type Out = T::Out
}

fn f<T: Tr<Out = <W<T> as Tr>::Out>>(_ x: own <W<T> as Tr>::Out) -> T::Out { x }

fn nested<T: Tr<Out = <W<W<T>> as Tr>::Out>>(_ x: <W<W<T>> as Tr>::Out) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }

    #[test]
    fn mutual_impl_alias_cycle_is_rejected() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("mutual_impl_alias_cycle.fe"),
            r#"
trait Tr {
    type Out
}

struct A {}
struct B {}

impl Tr for A {
    type Out = <B as Tr>::Out
}

impl Tr for B {
    type Out = <A as Tr>::Out
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let diags = crate::test_db::format_diagnostics(&db, &db.run_on_top_mod(top_mod));
        assert_eq!(diags.matches("error[3-0058]").count(), 2, "{diags}");
    }

    #[test]
    fn blocks_type_eval_memoizes_shared_type_dag_with_type_var() {
        let db = HirAnalysisTestDb::default();
        let mut table = UnificationTable::new(&db);
        let var = table.new_var(TyVarSort::General, &Kind::Star);
        let mut acc = var;
        for _ in 0..40 {
            acc = TyId::tuple_with_elems(&db, &[acc, acc]);
        }
        let start = std::time::Instant::now();
        assert!(!blocks_type_eval(&db, acc));
        let elapsed = start.elapsed();
        assert!(elapsed < std::time::Duration::from_secs(1), "{elapsed:?}");
    }
}
