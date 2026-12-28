use rustc_hash::FxHashMap;
use salsa::SalsaValue;

use super::{
    const_ty::{ConstTyData, ConstTyId},
    fold::{TyFoldable, TyFolder},
    ty_def::{Kind, KindNode, KindVar, TyData, TyFlags, TyId, TyVar},
    unify::{InferenceKey, UnificationStore, UnificationTableBase},
    visitor::{TyVisitable, TyVisitor, collect_flags, walk_ty},
};
use crate::analysis::{HirAnalysisDb, ty::ty_def::collect_variables};
use common::indexmap::IndexSet;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct Canonical<T> {
    value: T,
}

impl<'db, T> Canonical<T>
where
    T: TyFoldable<'db>,
{
    pub fn new(db: &'db dyn HirAnalysisDb, value: T) -> Self {
        let mut c = Canonicalizer::default();
        let value = value.fold_with(db, &mut c);
        Canonical { value }
    }

    /// Materializes the canonical value into the provided table's inference
    /// universe.
    ///
    /// # Parameters
    /// - `table`: The unification table that receives fresh vars corresponding
    ///   to the canonical vars in `self`.
    ///
    /// # Returns
    /// A copy of the canonical value where each canonical var has been
    /// re-materialized as a fresh var in `table`.
    pub fn extract_identity<S>(self, table: &mut UnificationTableBase<'db, S>) -> T
    where
        S: UnificationStore<'db>,
    {
        // Re-materialize canonical vars through the current table instead of
        // assuming canonical keys are contiguous and start from zero.
        let db = table.db;
        let mut extractor = SolutionExtractor::new(table, FxHashMap::default());
        self.value.fold_with(db, &mut extractor)
    }

    /// Materialize a probe whose answers may be canonicalized after other
    /// queries have used this table. The input map belongs to this extraction.
    pub fn extract_for_probe<S>(
        self,
        table: &mut UnificationTableBase<'db, S>,
    ) -> Canonicalized<'db, T>
    where
        S: UnificationStore<'db>,
        T: Copy,
    {
        let db = table.db;
        let mut extractor = SolutionExtractor::new(table, FxHashMap::default());
        let original = self.value.fold_with(db, &mut extractor);
        Canonicalized {
            original,
            canonical: self,
            subst: extractor.subst,
        }
    }

    pub fn flags(self, db: &'db dyn HirAnalysisDb) -> TyFlags
    where
        T: TyVisitable<'db>,
    {
        collect_flags(db, self.value)
    }

    pub(crate) fn value(self) -> T
    where
        T: Copy,
    {
        self.value
    }

    /// Canonicalize a new solution that corresponds to the canonical query.
    /// This function creates a new solution for a canonical query by folding
    /// the provided solution with the unification table. It then constructs
    /// a substitution map from probed type variables to canonical type
    /// variables, and uses this map to canonicalize the solution.
    ///
    /// # Parameters
    /// - `db`: The database reference.
    /// - `table`: The unification table must be from the same environment as
    ///   the solution.
    /// - `solution`: The solution to be canonicalized.
    ///
    /// # Returns
    /// A `Solution<'db, U>` where `U` is the type of the provided solution,
    /// canonicalized to the context of the canonical query.
    /// This shorthand assumes the probe started with an empty table.
    /// For a preseeded table use extract_for_probe and canonicalize_local_solution.
    pub fn canonicalize_solution<S, U>(
        &self,
        db: &'db dyn HirAnalysisDb,
        table: &mut UnificationTableBase<'db, S>,
        solution: U,
    ) -> Solution<'db, U>
    where
        T: Copy,
        S: UnificationStore<'db>,
        U: TyFoldable<'db> + Clone + SalsaValue,
    {
        self.canonicalize_with_inputs(db, table, solution, &FxHashMap::default())
    }

    fn canonicalize_with_inputs<S, U>(
        &self,
        db: &'db dyn HirAnalysisDb,
        table: &mut UnificationTableBase<'db, S>,
        solution: U,
        inputs: &FxHashMap<TyId<'db>, TyId<'db>>,
    ) -> Solution<'db, U>
    where
        T: Copy,
        S: UnificationStore<'db>,
        U: TyFoldable<'db> + Clone + SalsaValue,
    {
        let solution = solution.fold_with(db, table);

        // Make the substitution so that it maps back from probed type variable to
        // canonical type variables.
        // `Probed type variable -> Canonical type variable`.
        let query_vars = collect_variables(db, &self.value);
        // Fresh canonical vars for solution-only variables must be numbered
        // past every query var: keying them from the count of *unsolved*
        // query vars would collide with (and be conflated into) a live query
        // var whenever another query var was solved during probing.
        let next_key = query_vars.len() as u32;
        let mut kinds = CanonicalKinds::default();
        let mut refinements = Vec::new();
        let subst = if query_vars.is_empty() {
            FxHashMap::default()
        } else {
            struct QueryVarTys<'db> {
                db: &'db dyn HirAnalysisDb,
                tys: IndexSet<TyId<'db>>,
            }
            impl<'db> TyVisitor<'db> for QueryVarTys<'db> {
                fn db(&self) -> &'db dyn HirAnalysisDb {
                    self.db
                }
                fn visit_ty(&mut self, ty: TyId<'db>) {
                    if !ty.has_var(self.db) {
                        return;
                    }
                    match ty.data(self.db) {
                        TyData::TyVar(_) => {
                            self.tys.insert(ty);
                        }
                        TyData::ConstTy(cty)
                            if matches!(cty.data(self.db), ConstTyData::TyVar(..)) =>
                        {
                            self.tys.insert(ty);
                            walk_ty(self, ty);
                        }
                        _ => walk_ty(self, ty),
                    }
                }
            }
            let mut collector = QueryVarTys {
                db,
                tys: IndexSet::default(),
            };
            self.value.visit_with(&mut collector);
            let inputs: Vec<_> = collector
                .tys
                .into_iter()
                .map(|ty| {
                    let input = inputs.get(&ty).copied().unwrap_or(ty);
                    pair_kind_vars(input.kind(db), ty.kind(db), &mut kinds.names);
                    (ty, input)
                })
                .collect();
            // Reserve all query names before naming any fresh arrow components.
            // Record equations independently of which types survive in the answer.
            let mut query_kinds: Vec<_> = kinds
                .names
                .iter()
                .map(|(&input, canonical)| {
                    let Kind::Var(v) = canonical else {
                        unreachable!()
                    };
                    (*v, Kind::Var(input))
                })
                .collect();
            kinds.next = query_kinds.iter().map(|(v, _)| v.0 + 1).max().unwrap_or(0);
            query_kinds.sort_by_key(|(v, _)| *v);
            // Use the first query name in each class, regardless of which
            // variable the probe chose as representative.
            let unifier = table.kind_unifier();
            for (v, input) in query_kinds.iter().rev() {
                if let Kind::Var(root) = unifier.resolve_head(input) {
                    kinds.names.insert(*root, Kind::Var(*v));
                }
            }
            let (vars, roots): (Vec<_>, Vec<_>) = query_kinds.into_iter().unzip();
            let resolved = unifier.map_resolved_roots(&roots, |leaf| kinds.canonical_leaf(leaf));
            for (v, resolved) in vars.into_iter().zip(resolved) {
                if resolved != Kind::Var(v) {
                    refinements.push((v, resolved));
                }
            }
            // A ground answer needs the equations but no type substitutions.
            // Avoid probing (and interning) every input's resolved suffix.
            let needs_subst = !collect_variables(db, &solution).is_empty();
            inputs
                .into_iter()
                .filter(|_| needs_subst)
                .filter_map(|(ty, input)| {
                    let probed = input.fold_with(db, table);
                    let is_var = match probed.data(db) {
                        TyData::TyVar(_) => true,
                        TyData::ConstTy(cty) => matches!(cty.data(db), ConstTyData::TyVar(..)),
                        _ => false,
                    };
                    // Preserve the query key even when probing narrows its kind.
                    let canonical = match ty.data(db) {
                        TyData::TyVar(var)
                            if probed.kind(db).contains_kind_var()
                                || probed.kind(db) != &var.kind =>
                        {
                            TyId::ty_var(
                                db,
                                var.sort,
                                canonical_kind(probed.kind(db), &mut kinds),
                                var.key,
                            )
                        }
                        _ => ty,
                    };
                    is_var.then_some((probed, canonical))
                })
                .collect()
        };
        let mut canonicalizer = Canonicalizer {
            subst,
            next_key,
            kinds,
        };

        Solution {
            refinements: (!refinements.is_empty()).then(|| KindRefinements::new(db, refinements)),
            value: solution.fold_with(db, &mut canonicalizer),
        }
    }
}

/// This type contains [`Canonical`] type and auxiliary information to map back
/// [`Solution`] that corresponds to [`Canonical`] query.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Canonicalized<'db, T> {
    original: T,
    canonical: Canonical<T>,
    // A substitution from canonical type variables to original type variables.
    subst: FxHashMap<TyId<'db>, TyId<'db>>,
}

impl<'db, T> Canonicalized<'db, T>
where
    T: TyFoldable<'db> + Copy,
{
    pub fn new(db: &'db dyn HirAnalysisDb, value: T) -> Self {
        let mut canonicalizer = Canonicalizer::default();
        let canonical = value.fold_with(db, &mut canonicalizer);
        let map = canonicalizer
            .subst
            .into_iter()
            .map(|(orig_var, canonical_var)| (canonical_var, orig_var))
            .collect();
        Canonicalized {
            original: value,
            canonical: Canonical { value: canonical },
            subst: map,
        }
    }

    pub fn original(&self) -> T {
        self.original
    }

    pub fn canonical(&self) -> Canonical<T> {
        self.canonical
    }

    pub fn canonicalize_solution<S, U>(
        &self,
        db: &'db dyn HirAnalysisDb,
        table: &mut UnificationTableBase<'db, S>,
        solution: U,
    ) -> Solution<'db, U>
    where
        S: UnificationStore<'db>,
        U: TyFoldable<'db> + Clone + SalsaValue,
    {
        self.canonical.canonicalize_solution(db, table, solution)
    }

    /// Canonicalize an answer from the same table that owns this extraction.
    pub fn canonicalize_local_solution<S, U>(
        &self,
        db: &'db dyn HirAnalysisDb,
        table: &mut UnificationTableBase<'db, S>,
        solution: U,
    ) -> Solution<'db, U>
    where
        S: UnificationStore<'db>,
        U: TyFoldable<'db> + Clone + SalsaValue,
    {
        self.canonical
            .canonicalize_with_inputs(db, table, solution, &self.subst)
    }

    pub(crate) fn subst(&self) -> &FxHashMap<TyId<'db>, TyId<'db>> {
        &self.subst
    }

    /// Read the already resolved answer without applying its equations.
    /// Used for alternatives and projections that do not own the caller's
    /// inference state. Preserve the caller's keys on narrowed variables.
    pub(crate) fn preview_solution<U, S>(
        &self,
        table: &mut UnificationTableBase<'db, S>,
        solution: Solution<'db, U>,
    ) -> U
    where
        U: TyFoldable<'db> + SalsaValue,
        S: UnificationStore<'db>,
    {
        let db = table.db;
        let mut extractor = SolutionExtractor::new(table, self.subst.clone());
        extractor.preview = true;
        solution.value.fold_with(db, &mut extractor)
    }

    /// Materialize a pending candidate and its equations together, so fresh
    /// components have the same names in the signature and in the constraints.
    pub(crate) fn defer_solution<U, S>(
        &self,
        table: &mut UnificationTableBase<'db, S>,
        solution: Solution<'db, U>,
    ) -> (U, Option<KindRefinements<'db>>)
    where
        U: TyFoldable<'db> + SalsaValue,
        S: UnificationStore<'db>,
    {
        let db = table.db;
        let mut extractor = SolutionExtractor::new(table, self.subst.clone());
        extractor.preview = true;
        let equations = solution.refinements.map(|r| {
            let equations: Vec<_> = r
                .equations(db)
                .iter()
                .map(|(var, kind)| {
                    let Kind::Var(input) = extractor.extract_kind(&Kind::Var(*var)) else {
                        unreachable!("query variables are renamed by canonicalization")
                    };
                    (input, extractor.extract_kind(kind))
                })
                .collect();
            KindRefinements::new(db, equations)
        });
        (solution.value.fold_with(db, &mut extractor), equations)
    }

    /// Extracts the solution from the canonicalized query.
    ///
    /// This method takes a unification table and a solution, and returns the
    /// solution in the context of the original query environment.
    ///
    /// # Parameters
    /// - `table`: The unification table in the original query environement.
    /// - `solution`: The solution to extract.
    ///
    /// # Returns
    /// The extracted solution in the context of the original query environment.
    pub fn extract_solution<U, S>(
        &self,
        table: &mut UnificationTableBase<'db, S>,
        solution: Solution<'db, U>,
    ) -> U
    where
        U: TyFoldable<'db> + SalsaValue,
        S: UnificationStore<'db>,
    {
        let map = self.subst.clone();
        let db = table.db;
        let mut extractor = SolutionExtractor::new(table, map);
        if let Some(refinements) = solution.refinements {
            let snapshot = extractor.table.snapshot();
            for (var, kind) in refinements.equations(db) {
                let lhs = extractor.extract_kind(&Kind::Var(*var));
                let rhs = extractor.extract_kind(kind);
                if extractor.table.unify_kind(&lhs, &rhs).is_err() {
                    extractor.incompatible = true;
                    break;
                }
            }
            if extractor.incompatible {
                extractor.table.rollback_to(snapshot);
            } else {
                extractor.table.commit(snapshot);
            }
        }
        solution.value.fold_with(db, &mut extractor)
    }
}

#[salsa::interned]
#[derive(Debug, PartialOrd, Ord)]
pub(crate) struct KindRefinements<'db> {
    #[returns(ref)]
    equations: Vec<(KindVar, Kind<'db>)>,
}

impl<'db> KindRefinements<'db> {
    pub(crate) fn apply<S: UnificationStore<'db>>(
        self,
        table: &mut UnificationTableBase<'db, S>,
    ) -> bool {
        let snapshot = table.snapshot();
        for (var, kind) in self.equations(table.db) {
            if table.unify_kind(&Kind::Var(*var), kind).is_err() {
                table.rollback_to(snapshot);
                return false;
            }
        }
        table.commit(snapshot);
        true
    }
}

/// Represents a solution to a [`Canonical`] query.
///
/// This type guarantees:
/// 1. Any type variable in the solution that is unifiable with a type variable
///    from the [`Canonical`] query will be canonicalized to that variable.
/// 2. All other type variables are canonicalized in a consistent manner with
///    the [`Canonical`] type.
///
/// To extract the internal value into the environment where the query was
/// created, use [`Canonicalized::extract_solution`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub struct Solution<'db, T>
where
    T: SalsaValue,
{
    pub(crate) refinements: Option<KindRefinements<'db>>,
    pub(crate) value: T,
}

/// Kind variable indices are local to one inference table. Traverse the
/// whole arrow and preserve repeated occurrences under the same mapping.
fn pair_kind_vars<'db>(from: &Kind<'db>, to: &Kind<'db>, map: &mut FxHashMap<KindVar, Kind<'db>>) {
    let mut seen = rustc_hash::FxHashSet::default();
    let mut stack = vec![(from, to)];
    while let Some((from, to)) = stack.pop() {
        if let (Some(a), Some(b)) = (from.arrow_id(), to.arrow_id())
            && !seen.insert((a, b))
        {
            continue;
        }
        match (from, to) {
            (Kind::Var(v), kind) => {
                map.insert(*v, kind.clone());
            }
            (Kind::Abs(a), Kind::Abs(b)) => {
                stack.push((&a.1, &b.1));
                stack.push((&a.0, &b.0));
            }
            (Kind::ConstAbs(a), Kind::ConstAbs(b)) => stack.push((&a.1, &b.1)),
            _ => {}
        }
    }
}

#[derive(Default)]
struct CanonicalKinds<'db> {
    names: FxHashMap<KindVar, Kind<'db>>,
    // Several probe aliases may share one query name.
    next: u32,
}

fn canonical_kind<'db>(kind: &Kind<'db>, kinds: &mut CanonicalKinds<'db>) -> Kind<'db> {
    kind.map_nodes(|k| k, &mut |leaf| kinds.canonical_leaf(leaf))
}

impl<'db> CanonicalKinds<'db> {
    fn canonical_leaf(&mut self, leaf: &Kind<'db>) -> Kind<'db> {
        let Kind::Var(v) = *leaf else {
            return leaf.clone();
        };
        self.names
            .entry(v)
            .or_insert_with(|| {
                let name = KindVar(self.next);
                self.next += 1;
                Kind::Var(name)
            })
            .clone()
    }
}

/// A struct that helps in converting types to their canonical form.
/// It maintains a mapping from original type variables to canonical variables.
#[derive(Default)]
struct Canonicalizer<'db> {
    // A substitution from original type variables to canonical variables.
    subst: FxHashMap<TyId<'db>, TyId<'db>>,
    // The key for the next canonical var this folder mints.
    next_key: u32,
    kinds: CanonicalKinds<'db>,
}

impl<'db> Canonicalizer<'db> {
    fn canonical_var(&mut self, var: &TyVar<'db>) -> TyVar<'db> {
        let key = self.next_key;
        self.next_key += 1;
        TyVar {
            sort: var.sort,
            kind: canonical_kind(&var.kind, &mut self.kinds),
            key: InferenceKey(key, Default::default()),
        }
    }
}

impl<'db> TyFolder<'db> for Canonicalizer<'db> {
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        if let Some(&canonical) = self.subst.get(&ty) {
            return canonical;
        }
        if !ty.has_var(db) {
            return ty;
        }

        match ty.data(db) {
            TyData::TyVar(var) => {
                let canonical_var = self.canonical_var(var);
                let canonical_ty = TyId::new(db, TyData::TyVar(canonical_var));

                self.subst.insert(ty, canonical_ty);
                canonical_ty
            }

            TyData::ConstTy(const_ty) => {
                if let ConstTyData::TyVar(var, const_ty_ty) = const_ty.data(db) {
                    let canonical_var = self.canonical_var(var);
                    let const_ty =
                        ConstTyId::new(db, ConstTyData::TyVar(canonical_var, *const_ty_ty));
                    let canonical_ty = TyId::const_ty(db, const_ty);

                    self.subst.insert(ty, canonical_ty);
                    canonical_ty
                } else {
                    ty.super_fold_with(db, self)
                }
            }

            _ => ty.super_fold_with(db, self),
        }
    }
}

pub(super) struct SolutionExtractor<'a, 'db, S>
where
    S: UnificationStore<'db>,
{
    table: &'a mut UnificationTableBase<'db, S>,
    incompatible: bool,
    preview: bool,
    query_keys: FxHashMap<InferenceKey<'db>, TyId<'db>>,
    kinds: FxHashMap<KindVar, Kind<'db>>,
    // Equation and signature roots share suffixes within one solution.
    renamed: FxHashMap<KindNode, Kind<'db>>,
    /// A subst from canonical type variables to the variables in the current
    /// env.
    subst: FxHashMap<TyId<'db>, TyId<'db>>,
}

impl<'a, 'db, S> SolutionExtractor<'a, 'db, S>
where
    S: UnificationStore<'db>,
{
    pub(super) fn new(
        table: &'a mut UnificationTableBase<'db, S>,
        subst: FxHashMap<TyId<'db>, TyId<'db>>,
    ) -> Self {
        let mut query_keys = FxHashMap::default();
        let mut kinds = FxHashMap::default();
        for (canonical, original) in &subst {
            if let TyData::TyVar(var) = canonical.data(table.db) {
                query_keys.insert(var.key, *original);
            }
            pair_kind_vars(
                canonical.kind(table.db),
                original.kind(table.db),
                &mut kinds,
            );
        }
        SolutionExtractor {
            incompatible: false,
            preview: false,
            query_keys,
            table,
            subst,
            kinds,
            renamed: FxHashMap::default(),
        }
    }

    fn extract_kind(&mut self, kind: &Kind<'db>) -> Kind<'db> {
        kind.map_nodes_memo(&mut self.renamed, |k| k, &mut |leaf| match leaf {
            Kind::Var(v) => self
                .kinds
                .entry(*v)
                .or_insert_with(|| self.table.fresh_kind_var())
                .clone(),
            other => other.clone(),
        })
    }
}

impl<'db, S> TyFolder<'db> for SolutionExtractor<'_, 'db, S>
where
    S: UnificationStore<'db>,
{
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        if self.incompatible {
            return TyId::invalid(db, super::ty_def::InvalidCause::Other);
        }
        if let Some(&ty) = self.subst.get(&ty) {
            return ty;
        }
        if !ty.has_var(db) {
            return ty;
        }

        match ty.data(db) {
            TyData::TyVar(var) => {
                let kind = self.extract_kind(&var.kind);
                let new_ty = if let Some(&original) = self.query_keys.get(&var.key) {
                    if self.preview
                        && let TyData::TyVar(input) = original.data(db)
                    {
                        return TyId::ty_var(db, var.sort, kind, input.key);
                    }
                    if self.table.unify_kind(original.kind(db), &kind).is_err() {
                        return TyId::invalid(db, super::ty_def::InvalidCause::Other);
                    }
                    original.fold_with(db, self.table)
                } else {
                    self.table.new_var(var.sort, &kind)
                };
                self.subst.insert(ty, new_ty);
                new_ty
            }

            TyData::ConstTy(const_ty) => {
                if let ConstTyData::TyVar(var, const_ty_ty) = const_ty.data(db) {
                    let kind = self.extract_kind(&var.kind);
                    let new_key = self.table.new_key(&kind, var.sort);
                    let new_ty = TyId::const_ty_var(db, *const_ty_ty, var.sort, new_key);
                    self.subst.insert(ty, new_ty);
                    new_ty
                } else {
                    ty.super_fold_with(db, self)
                }
            }

            _ => ty.super_fold_with(db, self),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{Canonical, Canonicalized};
    use crate::analysis::ty::{
        ty_def::{Kind, PrimTy, TyBase, TyData, TyId, TyVarSort},
        unify::UnificationTable,
    };
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn deep_structural_kind_chain_refinements() {
        let db = HirAnalysisTestDb::default();
        let mut caller = UnificationTable::new(&db);
        // Keep deferred equations distinct from the interned canonical equations.
        let _ = caller.fresh_kind_var();
        const N: usize = 128;
        let mut tuple = TyId::tuple(&db, N);
        for _ in 0..N {
            let k = caller.fresh_kind_var();
            let ty = caller.new_var(TyVarSort::General, &k);
            tuple = TyId::app_structural(&db, tuple, ty);
        }
        let query = Canonicalized::new(&db, tuple);
        let mut probe = UnificationTable::new(&db);
        let local = query.canonical().extract_for_probe(&mut probe);
        let args = local.original().generic_args(&db);
        for pair in args.windows(2) {
            probe
                .unify_kind(
                    pair[0].kind(&db),
                    &Kind::abs(pair[1].kind(&db).clone(), Kind::Star),
                )
                .unwrap();
        }
        probe
            .unify_kind(args[N - 1].kind(&db), &Kind::Star)
            .unwrap();
        let answer = local.canonicalize_local_solution(&db, &mut probe, TyId::bool(&db));
        let equations = answer.refinements.unwrap().equations(&db);
        assert_eq!(equations.len(), N);
        fn arrow_count<'a, 'db: 'a>(roots: impl Iterator<Item = &'a Kind<'db>>) -> usize {
            let mut seen = rustc_hash::FxHashSet::default();
            for mut node in roots {
                while let Kind::Abs(p) = node {
                    if !seen.insert(node.arrow_id().unwrap()) {
                        break;
                    }
                    node = &p.0;
                }
            }
            seen.len()
        }
        assert_eq!(arrow_count(equations.iter().map(|(_, k)| k)), N - 1);
        let (_, deferred) = query.defer_solution(&mut caller, answer);
        let deferred_count = arrow_count(deferred.unwrap().equations(&db).iter().map(|(_, k)| k));
        query.extract_solution(&mut caller, answer);
        let unifier = caller.kind_unifier();
        let replay_count = arrow_count(
            tuple
                .generic_args(&db)
                .iter()
                .map(|ty| unifier.resolve_head(ty.kind(&db))),
        );
        assert_eq!((deferred_count, replay_count), (N - 1, N - 1));
    }

    #[test]
    fn failed_arrow_match_leaves_query_kind_unbound() {
        let db = HirAnalysisTestDb::default();
        let mut table = UnificationTable::new(&db);
        let k = table.fresh_kind_var();
        let pattern = Kind::abs(k.clone(), Kind::Star);
        let actual = Kind::abs(Kind::Star, Kind::Constraint);
        assert!(table.unify_kind(&pattern, &actual).is_err());
        assert_eq!(table.resolved_kind(&k), k);
    }

    #[test]
    fn canonical_kinds_share_only_within_the_extracted_query() {
        let db = HirAnalysisTestDb::default();
        let mut source = UnificationTable::new(&db);
        let shared = source.fresh_kind_var();
        let a = source.new_var(TyVarSort::General, &shared);
        let b = source.new_var(TyVarSort::General, &shared);
        let query = Canonical::new(&db, vec![a, b]);
        let mut target = UnificationTable::new(&db);
        let unrelated = target.fresh_kind_var();
        let extracted = query.clone().extract_identity(&mut target);
        let (x, y) = (extracted[0], extracted[1]);
        assert_ne!(x.kind(&db), &unrelated);
        assert_eq!(x.kind(&db), y.kind(&db));
        target.unify(x, TyId::bool(&db)).unwrap();
        assert!(target.unify(y, TyId::array(&db, TyId::bool(&db))).is_err());
        let other = query.extract_identity(&mut target)[0];
        assert_ne!(x.kind(&db), other.kind(&db));
    }

    #[test]
    fn preseeded_probe_keeps_unrelated_kind_out_of_query() {
        let db = HirAnalysisTestDb::default();
        let mut original = UnificationTable::new(&db);
        let k = original.fresh_kind_var();
        let x = original.new_var(TyVarSort::General, &k);
        let query = Canonicalized::new(&db, x);
        let mut probe = UnificationTable::new(&db);
        let unrelated = probe.fresh_kind_var();
        let other = probe.new_var(TyVarSort::General, &unrelated);
        let extracted = query.canonical().extract_for_probe(&mut probe);
        let input = extracted.original();
        let second = query.canonical().extract_for_probe(&mut probe);
        assert_ne!(input, second.original());
        let answer = extracted.canonicalize_local_solution(&db, &mut probe, vec![input, other]);
        let values = query.extract_solution(&mut original, answer);
        assert_eq!(values[0], x);
        original.unify(x, TyId::bool(&db)).unwrap();
        original
            .unify(values[1], TyId::array(&db, TyId::bool(&db)))
            .unwrap();
    }

    #[test]
    fn canonical_kind_ignores_probe_aliases() {
        let db = HirAnalysisTestDb::default();
        let mut caller = UnificationTable::new(&db);
        let a = caller.fresh_kind_var();
        let b = caller.fresh_kind_var();
        let x = caller.new_var(TyVarSort::General, &a);
        let y = caller.new_var(TyVarSort::General, &b);
        let pair = TyId::app_structural(&db, TyId::app_structural(&db, TyId::tuple(&db, 2), x), y);
        let query = Canonicalized::new(&db, pair);
        let answer = |alias| {
            let mut probe = UnificationTable::new(&db);
            let local = query.canonical().extract_for_probe(&mut probe);
            let args = local.original().generic_args(&db);
            if alias {
                let fresh = probe.fresh_kind_var();
                probe.unify_kind(args[0].kind(&db), &fresh).unwrap();
            }
            let c = probe.fresh_kind_var();
            probe
                .unify_kind(args[1].kind(&db), &Kind::abs(c, Kind::Star))
                .unwrap();
            local
                .canonicalize_local_solution(&db, &mut probe, args[1])
                .refinements
        };
        assert_eq!(answer(false), answer(true));
    }

    #[test]
    fn inferred_kind_equality_survives_every_answer_subset() {
        let db = HirAnalysisTestDb::default();
        for reverse in [false, true] {
            for mask in 0..8 {
                let mut caller = UnificationTable::new(&db);
                let a = caller.fresh_kind_var();
                let b = caller.fresh_kind_var();
                let x = caller.new_var(TyVarSort::General, &a);
                let y = caller.new_var(TyVarSort::General, &b);
                let (x, y) = if reverse { (y, x) } else { (x, y) };
                let pair =
                    TyId::app_structural(&db, TyId::app_structural(&db, TyId::tuple(&db, 2), x), y);
                let query = Canonicalized::new(&db, pair);
                let mut probe = UnificationTable::new(&db);
                probe.fresh_kind_var();
                let local = query.canonical().extract_for_probe(&mut probe);
                let args = local.original().generic_args(&db);
                let left = args[usize::from(reverse)].kind(&db);
                let right = args[usize::from(!reverse)].kind(&db);
                probe.unify_kind(left, right).unwrap();
                let fresh = probe.new_var(TyVarSort::General, left);
                let answer: Vec<_> = [args[0], args[1], fresh]
                    .into_iter()
                    .enumerate()
                    .filter_map(|(i, t)| (mask & (1 << i) != 0).then_some(t))
                    .collect();
                let sol = local.canonicalize_local_solution(&db, &mut probe, answer);
                let values = query.extract_solution(&mut caller, sol);
                caller.unify_kind(&a, &Kind::Star).unwrap();
                assert_eq!(caller.resolved_kind(&b), Kind::Star);
                for ty in values {
                    assert_eq!(caller.resolved_kind(ty.kind(&db)), Kind::Star);
                }
            }
        }
    }

    #[test]
    fn preview_preserves_query_keys_without_committing_alternatives() {
        let db = HirAnalysisTestDb::default();
        let mut caller = UnificationTable::new(&db);
        caller.fresh_kind_var();
        let k = caller.fresh_kind_var();
        let x = caller.new_var(TyVarSort::General, &k);
        let query = Canonicalized::new(&db, x);
        for kind in [Kind::Star, Kind::abs(Kind::Star, Kind::Star)] {
            let mut probe = UnificationTable::new(&db);
            let input = query.canonical().extract_identity(&mut probe);
            probe.unify_kind(input.kind(&db), &kind).unwrap();
            let answer = query.canonicalize_solution(&db, &mut probe, input);
            let preview = query.preview_solution(&mut caller, answer);
            assert_eq!(preview.kind(&db), &kind);
            assert_eq!(caller.resolved_kind(&k), k);
            let detached = query.preview_solution(&mut UnificationTable::new(&db), answer);
            assert_eq!(detached, preview);
            let (pending, equations) = query.defer_solution(&mut caller, answer);
            assert_eq!(pending, preview);
            let equations = equations.unwrap();
            let snapshot = caller.snapshot();
            assert!(equations.apply(&mut caller));
            assert_eq!(caller.resolved_kind(&k), kind);
            caller.rollback_to(snapshot);
            assert_eq!(caller.resolved_kind(&k), k);
            let snapshot = caller.snapshot();
            caller.unify_kind(&k, &Kind::Shape).unwrap();
            assert!(!equations.apply(&mut caller));
            assert_eq!(caller.resolved_kind(&k), Kind::Shape);
            caller.rollback_to(snapshot);
        }
    }

    #[test]
    fn partial_answer_retains_arrow_component() {
        let db = HirAnalysisTestDb::default();
        let mut caller = UnificationTable::new(&db);
        let k = caller.fresh_kind_var();
        let query = Canonicalized::new(&db, caller.new_var(TyVarSort::General, &k));
        let mut probe = UnificationTable::new(&db);
        let input = query.canonical().extract_identity(&mut probe);
        let component = probe.fresh_kind_var();
        probe
            .unify_kind(input.kind(&db), &Kind::abs(component.clone(), Kind::Star))
            .unwrap();
        let fresh = probe.new_var(TyVarSort::General, &component);
        let answer = query.canonicalize_solution(&db, &mut probe, fresh);
        let output = query.extract_solution(&mut caller, answer);
        caller.unify_kind(output.kind(&db), &Kind::Shape).unwrap();
        assert_eq!(caller.resolved_kind(&k), Kind::abs(Kind::Shape, Kind::Star));
    }

    #[test]
    fn solution_only_variable_retains_the_query_kind_alias() {
        let db = HirAnalysisTestDb::default();
        let mut original = UnificationTable::new(&db);
        let k = original.fresh_kind_var();
        let x = original.new_var(TyVarSort::General, &k);
        let query = Canonicalized::new(&db, x);
        let mut probe = UnificationTable::new(&db);
        let input = query.canonical().extract_identity(&mut probe);
        let alias = probe.fresh_kind_var();
        probe.unify_kind(input.kind(&db), &alias).unwrap();
        let other = probe.new_var(TyVarSort::General, &alias);
        let answer = query.canonicalize_solution(&db, &mut probe, other);
        let extracted = query.extract_solution(&mut original, answer);
        original.unify(x, TyId::bool(&db)).unwrap();
        assert!(
            original
                .unify(extracted, TyId::array(&db, TyId::bool(&db)))
                .is_err()
        );
    }

    #[test]
    fn solution_only_kinds_do_not_alias_a_refined_query_kind() {
        let db = HirAnalysisTestDb::default();
        let mut original = UnificationTable::new(&db);
        let k = original.fresh_kind_var();
        let query = Canonicalized::new(&db, original.new_var(TyVarSort::General, &k));
        let mut probe = UnificationTable::new(&db);
        let arg = query.canonical().extract_identity(&mut probe);
        let narrowed = probe.fresh_kind_var();
        let independent = probe.fresh_kind_var();
        probe.unify_kind(arg.kind(&db), &narrowed).unwrap();
        let fresh = probe.new_var(TyVarSort::General, &independent);
        let answer = query.canonicalize_solution(&db, &mut probe, vec![arg, fresh]);
        let values = query.extract_solution(&mut original, answer);
        original.unify(values[0], TyId::bool(&db)).unwrap();
        original
            .unify(values[1], TyId::array(&db, TyId::bool(&db)))
            .unwrap();
    }

    #[test]
    fn solution_preserves_kind_of_unsolved_sibling() {
        let db = HirAnalysisTestDb::default();
        let mut original = UnificationTable::new(&db);
        let k = original.fresh_kind_var();
        let a = original.new_var(TyVarSort::General, &k);
        let b = original.new_var(TyVarSort::General, &k);
        let pair = TyId::app_structural(&db, TyId::app_structural(&db, TyId::tuple(&db, 2), a), b);
        let query = Canonicalized::new(&db, pair);
        let mut probe = UnificationTable::new(&db);
        let pair = query.canonical().extract_identity(&mut probe);
        let args = pair.generic_args(&db);
        probe.unify(args[0], TyId::bool(&db)).unwrap();
        let answer = query.canonicalize_solution(&db, &mut probe, args[1]);
        let sibling = query.extract_solution(&mut original, answer);
        assert_eq!(*sibling.kind(&db), Kind::Star);
        original.unify(sibling, TyId::bool(&db)).unwrap();
        assert!(original.unify(b, TyId::u256(&db)).is_err());
        assert!(
            original
                .unify(sibling, TyId::array(&db, TyId::bool(&db)))
                .is_err()
        );
    }

    #[test]
    fn canonical_extract_identity_handles_preseeded_tables() {
        let db = HirAnalysisTestDb::default();
        let mut table = UnificationTable::new(&db);
        let elem = table.new_var(TyVarSort::General, &Kind::Star);
        let len = TyId::const_ty_var(
            &db,
            TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize))),
            TyVarSort::General,
            table.new_key(&Kind::Const, TyVarSort::General),
        );
        let array = TyId::app_structural(&db, TyId::array(&db, elem), len);
        let closed = TyId::array_with_len(&db, TyId::u256(&db), 8);
        let original = TyId::tuple_with_elems(&db, &[closed, array, array]);
        let canonical = Canonical::new(&db, original);

        let mut scratch = UnificationTable::new(&db);
        let _ = scratch.new_var(TyVarSort::General, &Kind::Star);

        let extracted = canonical.extract_identity(&mut scratch);
        let elems = extracted.generic_args(&db);
        assert_eq!(scratch.len(), 3);
        assert_eq!(elems[0], closed);
        assert_eq!(elems[1], elems[2]);
        assert_ne!(elems[1], array);
        assert!(elems[1].has_var(&db));
    }

    /// When a query variable is solved during probing, fresh solution-only
    /// variables must not reuse a live query variable's canonical key —
    /// otherwise extraction conflates the fresh variable with the query
    /// variable.
    #[test]
    fn canonicalize_solution_fresh_vars_do_not_collide_with_query_vars() {
        let db = HirAnalysisTestDb::default();
        let mut table = UnificationTable::new(&db);
        let v0 = table.new_var(TyVarSort::General, &Kind::Star);
        let v1 = table.new_var(TyVarSort::General, &Kind::Star);
        let query = TyId::tuple_with_elems(&db, &[v0, v1]);
        let canonicalized = Canonicalized::new(&db, query);

        // Probe environment, seeded the way method selection seeds it.
        let mut probe = UnificationTable::new(&db);
        let extracted = canonicalized.canonical().extract_identity(&mut probe);
        let (_, probe_elems) = extracted.decompose_ty_app(&db);
        let (p0, p1) = (probe_elems[0], probe_elems[1]);

        // Solve the first query var; the second stays live.
        probe.unify(p0, TyId::bool(&db)).unwrap();
        // The solution mentions the live query var and a fresh probe var.
        let fresh = probe.new_var(TyVarSort::General, &Kind::Star);
        let solution_value = TyId::tuple_with_elems(&db, &[p1, fresh]);
        let solution = canonicalized.canonicalize_solution(&db, &mut probe, solution_value);

        let out = canonicalized.extract_solution(&mut table, solution);
        let (_, out_elems) = out.decompose_ty_app(&db);
        assert_eq!(out_elems[0], v1, "live query var must map back to itself");
        assert!(out_elems[1].is_ty_var(&db));
        assert_ne!(
            out_elems[1], v1,
            "fresh solution var must not be conflated with a query var"
        );
    }
}
