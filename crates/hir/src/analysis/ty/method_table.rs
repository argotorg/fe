use crate::core::hir_def::{HirIngot, IdentId, scope_graph::ScopeId};
use common::ingot::Ingot;
use rustc_hash::FxHashMap;
use salsa::SalsaValue;

use super::{
    binder::Binder,
    canonical::{Canonical, Canonicalized, Solution},
    fold::{TyFoldable, TyFolder},
    normalize::normalize_ty,
    trait_resolution::{
        PredicateListId,
        candidates::{
            InherentCandidate, InherentImplIndex, MemberName, admit_inherent, self_key_of_base,
        },
    },
    ty_def::{TyBase, TyId},
    unify::UnificationTable,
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
    bound: Solution<BoundInherentMethod<'db>>,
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

/// Index the written names and syntax-only heads before lowering any target. An
/// explicit receiver leaves the head open, but never the method name.
#[salsa::tracked(returns(ref))]
fn inherent_method_index<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
) -> InherentImplIndex<'db> {
    let mut index = InherentImplIndex::default();
    let mut order = 0usize;
    for &impl_ in ingot.all_impls(db) {
        let key = impl_.raw_self_key(db);
        for func in impl_.funcs(db) {
            if let Some(name) = func.name(db).to_opt() {
                index.insert_unique(name, key, order, impl_);
                order += 1;
            }
        }
    }
    index
}

/// Selection and the charge share the receiver's search scope and order.
pub(crate) fn inherent_method_candidates<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    receiver: TyId<'db>,
    name: IdentId<'db>,
) -> Vec<InherentCandidate<'db>> {
    let Some(base) = MethodTable::extract_ty_base(receiver, db) else {
        return vec![];
    };
    let lookup = self_key_of_base(db, base);
    ingot
        .resolved_external_ingots(db)
        .iter()
        .map(|(_, external)| *external)
        .chain([ingot])
        .flat_map(|package| inherent_method_index(db, package).candidates(name, lookup))
        .filter_map(|impl_| admit_inherent(db, impl_, receiver, MemberName::Method(name)))
        .collect()
}

#[salsa::tracked(cycle_initial=collect_methods_cycle_initial)]
fn collect_methods<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    receiver: Canonical<TyId<'db>>,
    name: IdentId<'db>,
) -> MethodTable<'db> {
    let mut collector = MethodCollector::new(db, ingot);
    for candidate in inherent_method_candidates(db, ingot, receiver.value(), name) {
        let impl_ = candidate.impl_;
        let Some(ty) = impl_.admissible_inherent_impl_ty(db) else {
            continue;
        };
        for func in impl_.funcs(db) {
            if func.name(db).to_opt() == Some(name)
                && let Some(func) = func.as_callable(db)
            {
                collector.insert(ty, func);
            }
        }
    }
    collector.finalize()
}

fn collect_methods_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _ingot: Ingot<'db>,
    _receiver: Canonical<TyId<'db>>,
    _name: IdentId<'db>,
) -> MethodTable<'db> {
    MethodTable::new()
}

pub(crate) fn probe_method<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    query: MethodProbe<'db>,
    scope: ScopeId<'db>,
    name: IdentId<'db>,
) -> Vec<ProbedMethod<'db>> {
    probe_canonical_method(db, ingot, Canonical::new(db, query), scope, name)
        .iter()
        .map(|&(def, bound)| ProbedMethod { def, bound, query })
        .collect()
}

#[salsa::tracked]
fn probe_canonical_method<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    query: Canonical<MethodProbe<'db>>,
    scope: ScopeId<'db>,
    name: IdentId<'db>,
) -> Vec<(CallableDef<'db>, Solution<BoundInherentMethod<'db>>)> {
    let table = collect_methods(db, ingot, Canonical::new(db, query.value().receiver), name);
    table.probe(db, query, scope, name)
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub struct MethodTable<'db> {
    buckets: FxHashMap<TyBase<'db>, MethodBucket<'db>>,
}

impl<'db> MethodTable<'db> {
    fn probe(
        &self,
        db: &'db dyn HirAnalysisDb,
        query: Canonical<MethodProbe<'db>>,
        scope: ScopeId<'db>,
        name: IdentId<'db>,
    ) -> Vec<(CallableDef<'db>, Solution<BoundInherentMethod<'db>>)> {
        let mut table = UnificationTable::new(db);
        // The table is fresh, so the extracted receiver vars share keys with
        // the canonical query vars — the precondition for canonicalizing
        // solutions against `query` below.
        let extracted = query.extract_identity(&mut table);
        let Some(base) = Self::extract_ty_base(extracted.receiver, db) else {
            return vec![];
        };

        if let Some(bucket) = self.buckets.get(base) {
            bucket.probe(query, &mut table, extracted, scope, name)
        } else {
            vec![]
        }
    }

    fn new() -> Self {
        Self {
            buckets: FxHashMap::default(),
        }
    }

    fn finalize(self) -> Self {
        self
    }

    fn insert(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>, func: CallableDef<'db>) {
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
        methods.insert(name, func);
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
    methods: FxHashMap<Binder<'db, TyId<'db>>, FxHashMap<IdentId<'db>, CallableDef<'db>>>,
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
    ) -> Vec<(CallableDef<'db>, Solution<BoundInherentMethod<'db>>)> {
        let db = table.db;
        let mut methods = vec![];
        let ty = saturate_ty_for_method_probe(table, query.receiver);
        for (&cand_key, funcs) in self.methods.iter() {
            let Some(&func) = funcs.get(&name) else {
                continue;
            };
            let snapshot = table.snapshot();

            let ty = table.instantiate_to_term(ty);
            // Apply fresh vars along the candidate's full binder spine, then
            // express the probe key in terms of those same vars (key params
            // index into the callable's arg list), so a successful match
            // yields the bound candidate, not just its identity.
            let mut func_ty = TyId::func(db, func);
            while let Some(prop) = func_ty.applicable_ty(db) {
                let arg = table.new_var_for(prop);
                func_ty = TyId::app(db, func_ty, arg);
            }
            let key_ty = cand_key.instantiate(db, func_ty.generic_args(db));
            let key_ty = table.instantiate_to_term(key_ty);

            if match_probe_key(table, key_ty, ty, scope, query.assumptions) {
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
                methods.push((func, bound));
            }
            table.rollback_to(snapshot);
        }

        methods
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
) -> bool {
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
            } else if table.unify(lhs, rhs).is_err() {
                return false;
            }
        }
        if deferred.is_empty() {
            return true;
        }

        let mut progressed = false;
        for (lhs, rhs) in deferred {
            let assumptions = assumptions.fold_with(db, table);
            let normalized_lhs = normalize_ty(db, lhs.fold_with(db, table), scope, assumptions);
            let normalized_rhs = normalize_ty(db, rhs.fold_with(db, table), scope, assumptions);
            if table.unify(normalized_lhs, normalized_rhs).is_ok() {
                progressed = true;
            } else {
                progressed |= (normalized_lhs, normalized_rhs) != (lhs, rhs);
                pending.push((normalized_lhs, normalized_rhs));
            }
        }
        if !progressed {
            return false;
        }
    }
}

fn saturate_ty_for_method_probe<'db>(
    table: &mut UnificationTable<'db>,
    mut ty: TyId<'db>,
) -> TyId<'db> {
    let db = table.db;
    while !ty.is_star_kind(db) {
        let Some(prop) = ty.applicable_ty(db) else {
            break;
        };

        // Fresh vars, not invalid placeholders: the padding args can be
        // unified into the candidate's binder args during the probe, and the
        // bound candidate is part of the probe's result — a baked invalid
        // type poisons downstream bound checks (goals containing invalids
        // are skipped).
        let arg = table.new_var_for(prop);

        ty = TyId::app(db, ty, arg);
    }
    ty
}

struct MethodCollector<'db> {
    db: &'db dyn HirAnalysisDb,
    method_table: MethodTable<'db>,
}

impl<'db> MethodCollector<'db> {
    fn new(db: &'db dyn HirAnalysisDb, _ingot: Ingot<'db>) -> Self {
        Self {
            db,
            method_table: MethodTable::new(),
        }
    }

    fn finalize(self) -> MethodTable<'db> {
        self.method_table.finalize()
    }

    fn insert(&mut self, ty: TyId<'db>, func: CallableDef<'db>) {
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
            .is_empty()
        {
            self.method_table.insert(self.db, ty, func)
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
            top_mod.ingot(&db),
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

    #[test]
    fn inherent_method_index_buckets_by_receiver_head() {
        let mut db = HirAnalysisTestDb::default();
        let mut src = String::new();
        for i in 0..64 {
            src.push_str(&format!(
                "pub struct S{i} {{}}\nimpl S{i} {{ pub fn new() -> S{i} {{ S{i} {{}} }} }}\n"
            ));
        }
        let file = db.new_stand_alone(Utf8PathBuf::from("bucketed_methods.fe"), &src);
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let ingot = top_mod.ingot(&db);
        let index = inherent_method_index(&db, ingot);
        let method_name = IdentId::new(&db, "new");
        let s0 = top_mod.all_structs(&db)[0];
        let s0_adt = crate::core::adt_lower::lower_adt(
            &db,
            crate::analysis::ty::adt_def::AdtRef::Struct(s0),
        );
        let s0_ty = TyId::adt(&db, s0_adt);
        let lookup = self_key_of_base(&db, &TyBase::Adt(s0_adt));
        assert_eq!(index.candidates(method_name, lookup).len(), 1);
        let candidates = probe_method(
            &db,
            ingot,
            MethodProbe {
                receiver: s0_ty,
                assumptions: PredicateListId::empty_list(&db),
            },
            top_mod.scope(),
            method_name,
        );
        assert_eq!(candidates.len(), 1);
    }
}
