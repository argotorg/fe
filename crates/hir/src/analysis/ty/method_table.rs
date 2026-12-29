use crate::core::hir_def::{IdentId, Impl, scope_graph::ScopeId};
use rustc_hash::FxHashMap;
use salsa::SalsaValue;

use super::{
    binder::Binder,
    canonical::{Canonical, Canonicalized, Solution},
    fold::{TyFoldable, TyFolder},
    trait_resolution::PredicateListId,
    ty_def::{TyBase, TyId},
    unify::{UnificationError, UnificationTable},
    visitor::{TyVisitable, TyVisitor},
};
use crate::analysis::{HirAnalysisDb, ty::ty_def::TyData};
use crate::hir_def::CallableDef;

/// An inherent-method candidate returned by [`probe_method`], carrying the
/// binding the probe proved alongside the definition.
///
/// `bound` is the candidate as matched against the receiver, canonicalized
/// over the probe's receiver query: consumers extract it into their own
/// inference context instead of re-deriving the binder args from the
/// receiver. This keeps the matching rule (which params, which probe key,
/// which normalizations) in exactly one place — the probe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct ProbedMethod<'db> {
    pub def: CallableDef<'db>,
    bound: Solution<'db, BoundInherentMethod<'db>>,
    pub(crate) query: MethodProbe<'db>,
}

impl<'db> ProbedMethod<'db> {
    pub(crate) fn extract(self, table: &mut UnificationTable<'db>) -> BoundInherentMethod<'db> {
        Canonicalized::new(table.db, self.query).extract_solution(table, self.bound)
    }
}

/// Canonicalize the receiver and its environment together: predicates may
/// contain inference variables not present in the receiver itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct MethodProbe<'db> {
    pub receiver: TyId<'db>,
    pub assumptions: PredicateListId<'db>,
}

impl<'db> TyVisitable<'db> for MethodProbe<'db> {
    fn visit_with<V: TyVisitor<'db> + ?Sized>(&self, visitor: &mut V) {
        self.receiver.visit_with(visitor);
        self.assumptions.visit_with(visitor);
    }
}

impl<'db> TyFoldable<'db> for MethodProbe<'db> {
    fn super_fold_with<F: TyFolder<'db>>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self {
        Self {
            receiver: self.receiver.fold_with(db, folder),
            assumptions: self.assumptions.fold_with(db, folder),
        }
    }
}

/// The bound form of an inherent-method candidate.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct BoundInherentMethod<'db> {
    /// The candidate's function type with all binder args applied (solved
    /// where the receiver determined them, fresh variables otherwise).
    pub func_ty: TyId<'db>,
    /// The matched receiver, including bindings proved by the probe. Using
    /// the receiver's form avoids reintroducing the candidate's projections.
    pub key_ty: TyId<'db>,
    /// Bindings may also solve variables that appear only in caller predicates.
    pub assumptions: PredicateListId<'db>,
}

impl<'db> TyVisitable<'db> for BoundInherentMethod<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.func_ty.visit_with(visitor);
        self.key_ty.visit_with(visitor);
        self.assumptions.visit_with(visitor);
    }
}

impl<'db> TyFoldable<'db> for BoundInherentMethod<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            func_ty: self.func_ty.fold_with(db, folder),
            key_ty: self.key_ty.fold_with(db, folder),
            assumptions: self.assumptions.fold_with(db, folder),
        }
    }
}

#[salsa::tracked(cycle_initial=collect_methods_cycle_initial)]
pub(crate) fn collect_methods<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
) -> MethodTable<'db> {
    let mut collector = MethodCollector::new(db, view);

    for (_, external) in view.resolved_external_ingots_at(db).iter() {
        collector.collect_impls(external.all_impls_at(db));
    }
    collector.collect_impls(view.all_impls_at(db));
    collector.finalize()
}

fn collect_methods_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _view: crate::hir_def::IngotView<'db>,
) -> MethodTable<'db> {
    MethodTable::new()
}

pub(crate) fn probe_method<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    query: MethodProbe<'db>,
    scope: ScopeId<'db>,
    name: IdentId<'db>,
) -> Vec<ProbedMethod<'db>> {
    probe_method_with_pending(db, view, query, scope, name).0
}

pub(crate) fn probe_method_with_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    query: MethodProbe<'db>,
    scope: ScopeId<'db>,
    name: IdentId<'db>,
) -> (
    Vec<ProbedMethod<'db>>,
    &'db [CallableDef<'db>],
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let result = probe_canonical_method(db, view, Canonical::new(db, query), scope, name);
    let methods = result
        .methods
        .iter()
        .map(|&(def, bound)| ProbedMethod { def, bound, query })
        .collect();
    (methods, &result.pending_candidates, result.observations)
}

#[derive(Clone, Debug, Default, PartialEq, Eq, SalsaValue)]
struct ProbeResult<'db> {
    methods: Vec<(CallableDef<'db>, Solution<'db, BoundInherentMethod<'db>>)>,
    pending_candidates: Vec<CallableDef<'db>>,
    observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
}

#[salsa::tracked]
fn probe_canonical_method<'db>(
    db: &'db dyn HirAnalysisDb,
    view: crate::hir_def::IngotView<'db>,
    query: Canonical<MethodProbe<'db>>,
    scope: ScopeId<'db>,
    name: IdentId<'db>,
) -> ProbeResult<'db> {
    let table = collect_methods(db, view);
    table.probe(db, query, scope, name)
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub struct MethodTable<'db> {
    pub(crate) pending_impls: Vec<(
        Impl<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    )>,
    buckets: FxHashMap<TyBase<'db>, MethodBucket<'db>>,
}

impl<'db> MethodTable<'db> {
    fn probe(
        &self,
        db: &'db dyn HirAnalysisDb,
        query: Canonical<MethodProbe<'db>>,
        scope: ScopeId<'db>,
        name: IdentId<'db>,
    ) -> ProbeResult<'db> {
        let mut table = UnificationTable::new(db);
        // The table is fresh, so the extracted receiver vars share keys with
        // the canonical query vars — the precondition for canonicalizing
        // solutions against `query` below.
        let extracted = query.extract_identity(&mut table);
        let Some(base) = Self::extract_ty_base(extracted.receiver, db) else {
            return ProbeResult::default();
        };

        if let Some(bucket) = self.buckets.get(base) {
            bucket.probe(query, &mut table, extracted, scope, name)
        } else {
            ProbeResult::default()
        }
    }

    fn new() -> Self {
        Self {
            pending_impls: Vec::new(),
            buckets: FxHashMap::default(),
        }
    }

    fn finalize(self) -> Self {
        self
    }

    fn insert(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        func: CallableDef<'db>,
        impl_obs: crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let Some(base) = Self::extract_ty_base(ty, db) else {
            return;
        };

        let name = func
            .name(db)
            .expect("callables inserted in table have a name");
        let bucket = self.buckets.entry(*base).or_insert_with(MethodBucket::new);
        let methods = bucket
            .methods
            .entry(Binder::bind(func.generic_owner(), ty))
            .or_default();
        methods.insert(name, (func, impl_obs));
    }

    fn extract_ty_base(ty: TyId<'db>, db: &'db dyn HirAnalysisDb) -> Option<&'db TyBase<'db>> {
        let base = ty.base_ty(db);
        match base.data(db) {
            TyData::TyBase(base) => Some(base),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
struct MethodBucket<'db> {
    methods: FxHashMap<
        Binder<'db, TyId<'db>>,
        FxHashMap<
            IdentId<'db>,
            (
                CallableDef<'db>,
                crate::analysis::semantic::access::trust::EvalObservations<'db>,
            ),
        >,
    >,
}

impl<'db> MethodBucket<'db> {
    fn new() -> Self {
        Self {
            methods: FxHashMap::default(),
        }
    }

    fn probe(
        &self,
        canonical_query: Canonical<MethodProbe<'db>>,
        table: &mut UnificationTable<'db>,
        query: MethodProbe<'db>,
        scope: ScopeId<'db>,
        name: IdentId<'db>,
    ) -> ProbeResult<'db> {
        let db = table.db;
        let mut result = ProbeResult::default();
        let ty = table.instantiate_to_term(query.receiver);
        for (&cand_key, funcs) in self.methods.iter() {
            let Some(&(func, impl_obs)) = funcs.get(&name) else {
                continue;
            };
            result.observations = result.observations.union(db, impl_obs);
            let snapshot = table.snapshot();

            // Apply fresh vars along the candidate's full binder spine, then
            // express the probe key in terms of those same vars (key params
            // index into the callable's arg list), so a successful match
            // yields the bound candidate, not just its identity.
            let func_ty = table.instantiate_to_term(TyId::func(db, func));
            let key_ty = cand_key.instantiate(db, func_ty.generic_args(db));
            let key_ty = table.instantiate_to_term(key_ty);

            let status = match_probe_key(
                table,
                key_ty,
                ty,
                scope,
                query.assumptions,
                &mut result.observations,
            );
            match status {
                Err(UnificationError::PendingDependency) => {
                    result.pending_candidates.push(func);
                }
                Ok(()) => {
                    let bound = canonical_query.canonicalize_solution(
                        db,
                        table,
                        // The matched receiver records the same proven bindings
                        // without reintroducing projections at the extraction site.
                        BoundInherentMethod {
                            func_ty,
                            key_ty: ty,
                            assumptions: query.assumptions,
                        },
                    );
                    result.methods.push((func, bound));
                }
                Err(_) => {}
            }
            table.rollback_to(snapshot);
        }
        result.observations = result.observations.union(db, table.take_observations());

        result
    }
}

/// Bind ordinary arguments before normalizing projection equalities. Argument
/// order must not affect matching `Pair<T::Item, T>` against `Pair<u256, bool>`.
/// Every deferred equality must succeed; unresolved projections are not holes.
fn match_probe_key<'db>(
    table: &mut UnificationTable<'db>,
    key: TyId<'db>,
    receiver: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    observations: &mut crate::analysis::semantic::access::trust::EvalObservations<'db>,
) -> Result<(), UnificationError> {
    let mut status = Ok(());
    let db = table.db;
    let mut pending = vec![(key, receiver)];
    loop {
        let mut deferred = Vec::new();
        while let Some((lhs, rhs)) = pending.pop() {
            let lhs = lhs.fold_with(db, table);
            let rhs = rhs.fold_with(db, table);
            if lhs == rhs {
                continue;
            }
            if let (TyData::TyApp(lb, la), TyData::TyApp(rb, ra)) = (lhs.data(db), rhs.data(db)) {
                pending.extend([(*la, *ra), (*lb, *rb)]);
            } else if lhs.has_projection(db) || rhs.has_projection(db) {
                deferred.push((lhs, rhs));
            } else if let Err(error) = table.unify(lhs, rhs) {
                match error {
                    UnificationError::PendingDependency => status = Err(error),
                    _ => return Err(error),
                }
            }
        }
        if deferred.is_empty() {
            return status;
        }

        let mut progressed = false;
        for (lhs, rhs) in deferred {
            let assumptions = assumptions.fold_with(db, table);
            let (normalized_lhs, obs_lhs) =
                crate::analysis::ty::normalize::normalize_ty_with_observations(
                    db,
                    lhs.fold_with(db, table),
                    scope,
                    assumptions,
                );
            let (normalized_rhs, obs_rhs) =
                crate::analysis::ty::normalize::normalize_ty_with_observations(
                    db,
                    rhs.fold_with(db, table),
                    scope,
                    assumptions,
                );
            *observations = observations.union(db, obs_lhs).union(db, obs_rhs);
            match table.probe_partial_match(normalized_lhs, normalized_rhs) {
                Ok(()) => progressed = true,
                Err(UnificationError::PendingDependency) => {
                    status = Err(UnificationError::PendingDependency);
                }
                Err(_) => {
                    progressed |= (normalized_lhs, normalized_rhs) != (lhs, rhs);
                    pending.push((normalized_lhs, normalized_rhs));
                }
            }
        }
        if pending.is_empty() {
            return status;
        }
        if !progressed {
            return Err(UnificationError::TypeMismatch);
        }
    }
}

struct MethodCollector<'db> {
    db: &'db dyn HirAnalysisDb,
    method_table: MethodTable<'db>,
}

impl<'db> MethodCollector<'db> {
    fn new(db: &'db dyn HirAnalysisDb, _view: crate::hir_def::IngotView<'db>) -> Self {
        Self {
            db,
            method_table: MethodTable::new(),
        }
    }

    fn collect_impls(&mut self, impls: &[Impl<'db>]) {
        for &impl_ in impls {
            let (admissible_ty, impl_obs) =
                impl_.admissible_inherent_impl_ty_with_observations(self.db);
            let Some(ty) = admissible_ty else {
                let (raw_ty, raw_obs) = impl_.ty_with_observations(self.db);
                if raw_ty.has_pending(self.db) {
                    self.method_table
                        .pending_impls
                        .push((impl_, impl_obs.union(self.db, raw_obs)));
                }
                continue;
            };

            for func in impl_.funcs(self.db) {
                let Some(func) = func.as_callable(self.db) else {
                    continue;
                };

                self.insert(ty, func, impl_obs)
            }
        }
    }

    fn finalize(self) -> MethodTable<'db> {
        self.method_table.finalize()
    }

    fn insert(
        &mut self,
        ty: TyId<'db>,
        func: CallableDef<'db>,
        impl_obs: crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ) {
        let ty = if let Some(receiver) = func.receiver_ty(self.db) {
            let receiver_ty = receiver.instantiate_identity();
            receiver_ty
                .as_capability(self.db)
                .map_or(receiver_ty, |(_, inner)| inner)
        } else {
            ty
        };

        if self
            .method_table
            .probe(
                self.db,
                Canonical::new(
                    self.db,
                    MethodProbe {
                        receiver: ty,
                        assumptions: PredicateListId::empty_list(self.db),
                    },
                ),
                func.scope(),
                func.name(self.db).expect("callable has name"),
            )
            .methods
            .is_empty()
        {
            self.method_table.insert(self.db, ty, func, impl_obs)
        }
    }
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;

    use super::*;
    use crate::{
        analysis::ty::{
            trait_resolution::constraint::collect_constraints,
            ty_def::{Kind, TyVarSort},
            ty_lower::collect_generic_params,
        },
        test_db::{HirAnalysisTestDb, find_func},
    };

    #[test]
    fn projection_probe_preserves_receiver_and_assumption_bindings() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("projection_probe.fe"),
            r#"
trait Output { type Item }
struct Pair<A, B> {}
impl<T: Output> Pair<T::Item, T> {
    fn selected<V>(self, _ value: V) {}
}
fn context<T: Output<Item = U>, U>(value: Pair<u256, T>) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let func = find_func(&db, top_mod, "context");
        let param = collect_generic_params(&db, func.into()).params(&db)[0];
        let mut table = UnificationTable::new(&db);
        table.new_var(TyVarSort::General, &Kind::Star);
        let item = table.new_var(TyVarSort::General, &Kind::Star);
        let assumptions = collect_constraints(&db, func.into()).instantiate(&db, &[param, item]);
        let receiver = func.arg_tys(&db)[0].instantiate_identity();
        let receiver = receiver
            .as_capability(&db)
            .map_or(receiver, |(_, inner)| inner);
        let candidates = probe_method(
            &db,
            top_mod.ingot_view(&db),
            MethodProbe {
                receiver,
                assumptions,
            },
            func.scope(),
            IdentId::new(&db, "selected"),
        );
        assert_eq!(candidates.len(), 1);
        let bound = candidates[0].extract(&mut table);
        assert_eq!(bound.key_ty, receiver);
        assert_eq!(bound.func_ty.generic_args(&db)[0], param);
        let fresh = bound.func_ty.generic_args(&db)[1];
        assert!(fresh.is_ty_var(&db));
        assert_ne!(fresh, item);
        for (&original, &solved) in assumptions
            .list(&db)
            .iter()
            .zip(bound.assumptions.list(&db))
        {
            table.unify(original, solved).unwrap();
        }
        assert_eq!(item.fold_with(&db, &mut table), TyId::u256(&db));
        assert!(fresh.fold_with(&db, &mut table).is_ty_var(&db));
    }
}
