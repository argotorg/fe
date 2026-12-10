//! Type normalization module
//!
//! This module provides functionality to normalize types by resolving associated types
//! to concrete types when possible. This happens before type unification to ensure
//! that types are in their most resolved form.

use std::collections::hash_map::Entry;

use crate::core::hir_def::{ImplTrait, scope_graph::ScopeId};
use common::indexmap::IndexMap;
use rustc_hash::{FxHashMap, FxHashSet};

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
        AssocBinding, TraitInstId, TraitRefId, impls_for_trait_inst_with_possible_constraints,
    },
    trait_lower::complete_impl_assoc_ty,
    trait_resolution::{PredicateListId, TraitSolveCx},
    ty_def::{
        AssocTy, InvalidCause, ShapeCon, ShapeMode, TyBase, TyData, TyFlags, TyId, TyParam,
        collect_variables,
    },
    unify::UnificationTable,
    visitor::{TyVisitor, collect_flags, walk_ty},
};
use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{FindAssociatedTypeError, find_associated_type},
};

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
    let mut normalizer = TypeNormalizer::new(db, scope, assumptions);
    ty.fold_with(db, &mut normalizer)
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
        let mut normalizer = TypeNormalizer::new(db, scope, assumptions);
        normalizer.fold_ty(db, projection);
        normalizer.self_defined.contains(&projection)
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
    let mut normalizer = TypeNormalizer::new(db, scope, assumptions);
    normalizer.resolve_impls = false;
    value.fold_with(db, &mut normalizer)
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

/// How many projections may be in the middle of being resolved at once, and
/// how deeply the generic arguments of one instance may nest.
pub(crate) const PROJECTION_DEPTH_LIMIT: usize = 64;

/// How many type nodes, counted as a tree, the projections resolved by one
/// normalization may have in total, as may the generic arguments of one
/// instance.
pub(crate) const PROJECTION_WORK_LIMIT: usize = 65536;

pub struct TypeNormalizer<'db> {
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    resolve_impls: bool,
    // Projection cache: None = in progress (cycle guard), Some(ty) = normalized result
    cache: FxHashMap<TyId<'db>, Option<TyId<'db>>>,
    /// Projections currently being resolved, counted against
    /// [`PROJECTION_DEPTH_LIMIT`].
    projection_depth: usize,
    /// Size of the projections resolved so far, counted against
    /// [`PROJECTION_WORK_LIMIT`].
    projection_work: usize,
    /// The reductions in progress, outermost first.
    open: Vec<Open<'db>>,
    /// Reductions that ended while one further out, at this index of `open`,
    /// was in progress and had been met again: their results hold it
    /// unresolved, so they are not cached.
    provisional: Vec<(usize, TyId<'db>)>,
    /// Types left unreduced because their reduction mentions them.
    self_defined: FxHashSet<TyId<'db>>,
}

/// A reduction in progress.
#[derive(Clone, Copy)]
struct Open<'db> {
    ty: TyId<'db>,
    /// Whether the type was met again while it was being reduced.
    met_again: bool,
    /// The outermost reduction met again since this one began, by its index:
    /// this one's result depends on that one's.
    within: Option<usize>,
}

impl<'db> TypeNormalizer<'db> {
    pub fn new(
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> Self {
        Self {
            db,
            scope,
            assumptions,
            resolve_impls: true,
            cache: FxHashMap::default(),
            projection_depth: 0,
            projection_work: 0,
            open: Vec::new(),
            provisional: Vec::new(),
            self_defined: FxHashSet::default(),
        }
    }

    /// Starts reducing `ty`, or returns what it is known to reduce to. A type
    /// met again while it is being reduced stays as it is there.
    fn begin(&mut self, ty: TyId<'db>) -> Option<TyId<'db>> {
        match self.cache.get(&ty) {
            Some(Some(known)) => return Some(*known),
            Some(None) => {
                let outer = self
                    .open
                    .iter()
                    .position(|open| open.ty == ty)
                    .expect("a reduction in progress is open");
                self.open[outer].met_again = true;
                for open in &mut self.open[outer + 1..] {
                    open.within = Some(open.within.map_or(outer, |within| within.min(outer)));
                }
                return Some(ty);
            }
            None => {}
        }
        self.cache.insert(ty, None);
        self.open.push(Open {
            ty,
            met_again: false,
            within: None,
        });
        None
    }

    /// Ends the reduction `begin` started, which gave `reduced` if the type
    /// reduces at all.
    ///
    /// A type defined by itself, such as `Out` by `Out = (Out, u8)`, has no
    /// normal form: each reduction would wrap it again. It stays unreduced,
    /// as do the types its definition goes through, whichever is met first.
    fn end(&mut self, db: &'db dyn HirAnalysisDb, reduced: Option<TyId<'db>>) -> TyId<'db> {
        let index = self.open.len() - 1;
        let ty = self.open[index].ty;
        // An unreduced type still has its parts normalized, such as the self
        // type of a projection.
        let value = reduced.unwrap_or_else(|| ty.super_fold_with(db, self));
        let Open {
            met_again, within, ..
        } = self.open.pop().expect("a reduction is open");
        if let Some(outer) = within {
            // The result was found with a type still being reduced left as
            // it is, so it is not cached. If it holds one, it is part of that
            // type's definition.
            self.cache.remove(&ty);
            if self.open[outer..]
                .iter()
                .any(|open| mentions(db, value, open.ty))
            {
                for (of, _) in &mut self.provisional {
                    if *of == index {
                        *of = outer;
                    }
                }
                self.provisional.push((outer, ty));
            } else {
                self.provisional.retain(|(of, _)| *of != index);
            }
            return value;
        }
        let through: Vec<_> = self
            .provisional
            .extract_if(.., |(of, _)| *of == index)
            .map(|(_, through)| through)
            .collect();
        let value = if met_again && value != ty && mentions(db, value, ty) {
            for part in through.into_iter().chain([ty]) {
                self.self_defined.insert(part);
                self.cache.insert(part, Some(part));
            }
            // With the cycle's types settled, its parts are normalized as
            // those of any unreduced type are.
            ty.super_fold_with(db, self)
        } else {
            value
        };
        self.cache.insert(ty, Some(value));
        value
    }

    /// Starts resolving the projection `ty`, or returns an invalid type if
    /// that would exceed the normalization limits.
    ///
    /// The cycle guard stops a projection that comes back to itself, but not
    /// one whose impl defines it through a larger projection, such as
    /// `type Out = <W<(T, T)> as Tr>::Out`: that chain never repeats. Its
    /// types can also double at each step, staying small as interned values
    /// while growing exponentially as trees, which is how resolution walks
    /// them. So both the nesting and the total size are limited.
    fn enter_projection(&mut self, ty: TyId<'db>) -> Result<(), TyId<'db>> {
        let remaining = PROJECTION_WORK_LIMIT - self.projection_work;
        match tree_size_within(self.db, ty, remaining) {
            Some(size) if self.projection_depth < PROJECTION_DEPTH_LIMIT => {
                self.projection_work += size;
                self.projection_depth += 1;
                Ok(())
            }
            _ => Err(TyId::invalid(self.db, InvalidCause::TypeNormalizationLimit)),
        }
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
            TyData::AssocTy(assoc_ty) => {
                if let Some(known) = self.begin(ty) {
                    return known;
                }
                if let Err(limit) = self.enter_projection(ty) {
                    self.open.pop();
                    self.cache.insert(ty, Some(limit));
                    return limit;
                }
                // An associated shape resolves to its impl's value at the
                // mode it is named at; until it has one, it stays.
                let resolved = match assoc_ty.mode {
                    None if assoc_ty.is_shape(db) => None,
                    mode => self.try_resolve_assoc_ty(ty, assoc_ty).map(|replacement| {
                        let replacement =
                            mode.map_or(replacement, |mode| replacement.at_shape_mode(db, mode));
                        self.fold_ty(db, replacement)
                    }),
                };
                self.projection_depth -= 1;
                self.end(db, resolved)
            }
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
                if let Some(known) = self.begin(ty) {
                    return known;
                }
                let reduced = match self.fold_ty(db, shape).as_shape_part(db) {
                    Shape::Opaque(term) => TyId::shape_part(db, *con, term),
                    shape if *con == ShapeCon::Value => self.fold_ty(db, shape.erased_ty(db)),
                    shape => self.fold_ty(db, shape.carrier_ty(db)),
                };
                self.end(db, Some(reduced))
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
                match self.cache.entry(ty) {
                    Entry::Occupied(entry) => return entry.get().unwrap_or(ty),
                    Entry::Vacant(entry) => {
                        entry.insert(None);
                    }
                }
                // A constant that exceeds the limits stays a constant, as the
                // description it can be part of requires.
                if self.enter_projection(ty).is_err() {
                    let limit = TyId::const_ty(
                        db,
                        ConstTyId::invalid(db, InvalidCause::TypeNormalizationLimit),
                    );
                    self.cache.insert(ty, Some(limit));
                    return limit;
                }
                let folded = ty.super_fold_with(db, self);
                let resolved = if let TyData::ConstTy(const_ty) = folded.data(db)
                    && let ConstTyData::Abstract(expr, expected_ty) = const_ty.data(db)
                    && let ConstExpr::TraitConst(use_) = expr.data(db)
                    && !collect_flags(db, use_.inst()).contains(TyFlags::HAS_VAR)
                    && !expected_ty.has_var(db)
                {
                    let use_ = use_.with_env(self.scope, self.assumptions);
                    let unresolved = abstract_const_ty_from_assoc_const_use(db, use_, *expected_ty);
                    const_ty_or_abstract_from_assoc_const_use(db, use_, *expected_ty)
                        .filter(|&resolved| resolved != unresolved)
                } else {
                    None
                };
                let normalized = resolved.map_or(folded, |resolved| {
                    self.fold_ty(db, TyId::const_ty(db, resolved))
                });
                self.projection_depth -= 1;
                self.cache.insert(ty, Some(normalized));
                normalized
            }
            _ => ty.super_fold_with(db, self),
        }
    }
}

impl<'db> TypeNormalizer<'db> {
    fn try_resolve_assoc_ty(&mut self, ty: TyId<'db>, assoc: &AssocTy<'db>) -> Option<TyId<'db>> {
        // Equality evidence is separate from the projection's identity. Match
        // its entire trait reference before using an assumption's binding.
        let target = assoc.trait_.fold_with(self.db, self);
        let mut matching_bounds: IndexMap<TyId<'db>, ()> = IndexMap::new();
        for &pred in self.assumptions.list(self.db) {
            let binding = AssocBinding {
                name: assoc.name,
                mode: assoc.mode,
            };
            let Some(bound) = pred.bound_assoc_ty(self.db, binding) else {
                continue;
            };
            if self.trait_refs_match(target, pred.trait_ref(self.db)) {
                matching_bounds.insert(self.fold_ty(self.db, bound), ());
            }
        }
        if matching_bounds.len() > 1 {
            return None;
        }
        if let Some((&bound, _)) = matching_bounds.first() {
            return (bound != ty).then_some(bound);
        }

        if !self.resolve_impls {
            return None;
        }

        if let Some(&shape) = assoc.trait_.args(self.db).get(1)
            && let Some(out) = callable_out_ty(
                self.db,
                self.fold_ty(self.db, assoc.trait_.self_ty(self.db)),
                assoc.trait_.def(self.db),
                self.fold_ty(self.db, shape),
                assoc.name,
            )
        {
            return Some(out);
        }

        // 3) Fall back to the general associated type search used by path resolution,
        //    but restrict results to the same trait as `assoc` and deduplicate by
        //    the resulting type. If all viable candidates agree on a single type,
        //    normalize to that type.
        //
        // First attempt an impl-based lookup across relevant ingots (Self's + trait's),
        // mirroring trait-method resolution. This allows normalization to succeed even
        // when the calling scope is in a different ingot (e.g., core code instantiated
        // with std types).
        if let Some(resolved) = self.try_resolve_assoc_ty_from_impls(assoc) {
            return Some(resolved);
        }

        //    Search by the trait's self type: `SelfTy::assoc.name`.
        // Normalize the trait's self type before candidate search.
        let self_ty = self.fold_ty(self.db, assoc.trait_.self_ty(self.db));
        let mut raw_cands = match find_associated_type(
            self.db,
            self.scope,
            Canonicalized::new(self.db, self_ty),
            assoc.name,
            self.assumptions,
        ) {
            Ok(raw_cands) => raw_cands,
            Err(FindAssociatedTypeError::InfiniteBoundRecursion) => return None,
        };

        raw_cands.retain(|(inst, _)| self.trait_refs_match(target, inst.trait_ref(self.db)));

        // Deduplicate by normalized result type (to handle cases where multiple
        // impls yield the same associated type, e.g., Output = Self for all impls).
        let mut dedup: IndexMap<TyId<'db>, ()> = IndexMap::new();
        for (_, t) in raw_cands.into_iter() {
            // Continue folding so nested associated types are also normalized
            let norm_t = self.fold_ty(self.db, t);
            dedup.entry(norm_t).or_insert(());
        }

        match dedup.len() {
            0 => None,
            1 => {
                let (unique, _) = dedup.first().unwrap();
                // Only replace if we're actually making progress
                if *unique != ty { Some(*unique) } else { None }
            }
            _ => None,
        }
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

    fn try_resolve_assoc_ty_from_impls(&mut self, assoc: &AssocTy<'db>) -> Option<TyId<'db>> {
        let trait_inst = assoc.trait_.fold_with(self.db, self).as_predicate(self.db);
        let canonical_inst = Canonical::new(self.db, trait_inst);

        let mut dedup: IndexMap<TyId<'db>, ()> = IndexMap::new();

        let solve_cx = TraitSolveCx::new(self.db, self.scope).with_assumptions(self.assumptions);
        let (primary, secondary) = solve_cx.search_ingots_for_trait_inst(self.db, trait_inst);
        let search_ingots = [Some(primary), secondary];

        // Canonicalize the target trait instance so we can unify against it in a
        // fresh table without mixing inference keys from other tables.
        let canonical_target = Canonicalized::new(self.db, trait_inst);
        canonical_target.with_materialized(self.db, |cx| {
            let target_inst = cx.query();
            let original_target = cx.try_extract::<TraitInstId<'db>>(target_inst);
            for ingot in search_ingots.into_iter().flatten() {
                for implementor in impls_for_trait_inst_with_possible_constraints(
                    self.db,
                    ingot,
                    canonical_inst,
                    self.assumptions,
                ) {
                    let Some(implementor) =
                        complete_impl_assoc_ty(self.db, implementor, assoc.name)
                    else {
                        continue;
                    };
                    let candidate = cx.with_impl_assoc_ty(
                        implementor,
                        target_inst.self_ty(self.db),
                        assoc.name,
                        |cx, inst, assoc_ty| {
                            cx.unify::<TraitInstId<'db>>(inst, target_inst).ok()?;
                            if cx.try_extract::<TraitInstId<'db>>(target_inst) != original_target {
                                return None;
                            }
                            let assoc_ty = cx.resolve::<TyId<'db>>(assoc_ty);
                            cx.try_extract::<TyId<'db>>(assoc_ty)
                        },
                    );

                    // Extract into the caller's inference environment before
                    // continuing normalization, so scratch-local vars never
                    // leak into the cache.
                    if let Some(Some(folded)) = candidate {
                        let norm = self.fold_ty(self.db, folded);
                        dedup.entry(norm).or_insert(());
                    }
                }
            }
        });

        match dedup.len() {
            0 => None,
            1 => Some(*dedup.first().unwrap().0),
            _ => None,
        }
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
}
