//! This module contains the unification table for type inference and trait
//! satisfiability checking.

use std::marker::PhantomData;

use either::Either;
use ena::unify::{InPlace, UnifyKey, UnifyValue};
use num_bigint::BigInt;
use rustc_hash::{FxHashMap, FxHashSet};

use super::{
    const_expr::{ConstExpr, ConstExprId},
    fold::{TyFoldable, TyFolder},
    trait_def::{ImplementorId, TraitInstId, TraitRefId},
    ty_def::{
        ApplicableTyProp, ClosureTy, Kind, MAX_INLINE_STRING_BYTES, StringFallback, TyBase, TyData,
        TyFlags, TyId, TyVar, TyVarSort, inference_keys,
    },
};
use crate::analysis::{
    HirAnalysisDb,
    ty::const_ty::{ConstCaptureEnv, ConstTyData, ConstTyId, normalize_const_tys_for_comparison},
};
use crate::core::semantic::EffectRequirementKey;

pub(crate) type UnificationTable<'db> = UnificationTableBase<'db, InPlace<InferenceKey<'db>>>;

/// This table should only be used in the trait resolution where the performance
/// of `clone` is the critical. This table provides the very cheap clone
/// operation at the cost of update operations.
///
/// [`UnificationTable`] is probably the one that you need to use for other
/// components.
pub(crate) type PersistentUnificationTable<'db> =
    UnificationTableBase<'db, ena::unify::Persistent<InferenceKey<'db>>>;

pub struct Snapshot<U: ena::unify::UnificationStore> {
    raw: ena::unify::Snapshot<U>,
    kind: (usize, usize),
}
pub type UnificationResult = Result<(), UnificationError>;

/// Walk the two application trees in argument order. Resolve each pair
/// when reached, so earlier bindings are available. A new binding changes
/// the resolved pair. The coverage check also needs each occurrence of
/// an uninstantiated parameter, even if its containing pair repeats.
pub(super) struct TypePairs<'db> {
    todo: smallvec1::SmallVec<[(TyId<'db>, TyId<'db>); 8]>,
    seen: FxHashSet<(TyId<'db>, TyId<'db>)>,
}

impl<'db> TypePairs<'db> {
    pub(super) fn new(lhs: TyId<'db>, rhs: TyId<'db>) -> Self {
        Self {
            todo: smallvec1::smallvec![(lhs, rhs)],
            seen: FxHashSet::default(),
        }
    }

    pub(super) fn next(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        revisit: TyFlags,
        mut resolve: impl FnMut(TyId<'db>) -> TyId<'db>,
    ) -> Option<(TyId<'db>, TyId<'db>)> {
        while let Some((lhs, rhs)) = self.todo.pop() {
            let (lhs, rhs) = (resolve(lhs), resolve(rhs));
            if lhs != rhs
                && let (TyData::TyApp(lf, lx), TyData::TyApp(rf, rx)) = (lhs.data(db), rhs.data(db))
            {
                if (!revisit.is_empty() && (lhs.flags(db) | rhs.flags(db)).intersects(revisit))
                    || self.seen.insert((lhs, rhs))
                {
                    self.todo.push((*lx, *rx));
                    self.todo.push((*lf, *rf));
                }
            } else {
                return Some((lhs, rhs));
            }
        }
        None
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnificationError {
    PendingDependency,
    OccursCheckFailed,
    TypeMismatch,
}

pub trait UnificationStore<'db>:
    Default
    + ena::unify::UnificationStoreBase<Key = InferenceKey<'db>, Value = InferenceValue<'db>>
    + ena::unify::UnificationStore
    + ena::unify::UnificationStoreMut
{
}

impl<'db, U> UnificationStore<'db> for U where
    U: Default
        + ena::unify::UnificationStoreBase<Key = InferenceKey<'db>, Value = InferenceValue<'db>>
        + ena::unify::UnificationStoreBase
        + ena::unify::UnificationStore
        + ena::unify::UnificationStoreMut
{
}

#[derive(Clone)]
pub struct UnificationTableBase<'db, U>
where
    U: ena::unify::UnificationStoreBase,
{
    pub db: &'db dyn HirAnalysisDb,
    table: ena::unify::UnificationTable<U>,
    kind_unifier: super::ty_def::KindUnifier<'db>,
}

impl<'db, U> UnificationTableBase<'db, U>
where
    U: UnificationStore<'db>,
{
    pub fn new(db: &'db dyn HirAnalysisDb) -> Self {
        Self {
            db,
            table: ena::unify::UnificationTable::new(),
            kind_unifier: super::ty_def::KindUnifier::default(),
        }
    }

    /// Returns the number of the created keys.
    pub fn len(&self) -> usize {
        self.table.len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn rollback_to(&mut self, snapshot: Snapshot<U>) {
        self.table.rollback_to(snapshot.raw);
        self.kind_unifier.rollback_to(snapshot.kind);
    }

    pub fn snapshot(&mut self) -> Snapshot<U> {
        Snapshot {
            raw: self.table.snapshot(),
            kind: self.kind_unifier.snapshot(),
        }
    }

    pub fn commit(&mut self, snapshot: Snapshot<U>) {
        self.table.commit(snapshot.raw);
    }

    pub fn unify<T>(&mut self, lhs: T, rhs: T) -> UnificationResult
    where
        T: Unifiable<'db>,
    {
        let snapshot = self.snapshot();
        match lhs.unify(self, rhs) {
            Ok(()) => {
                self.commit(snapshot);
                Ok(())
            }
            Err(err) => {
                self.rollback_to(snapshot);
                Err(err)
            }
        }
    }

    #[cfg(test)]
    pub(super) fn resolved_kind(&self, kind: &Kind<'db>) -> Kind<'db> {
        self.kind_unifier.resolve(kind)
    }

    pub(super) fn kind_unifier(&mut self) -> &mut super::ty_def::KindUnifier<'db> {
        &mut self.kind_unifier
    }

    pub(super) fn fresh_kind_var(&mut self) -> Kind<'db> {
        self.kind_unifier.fresh_var()
    }

    pub(super) fn unify_kind(&mut self, lhs: &Kind<'db>, rhs: &Kind<'db>) -> UnificationResult {
        self.kind_unifier.unify(lhs, rhs).map_err(|err| match err {
            super::ty_def::KindUnifyError::Pending(_) => UnificationError::PendingDependency,
            super::ty_def::KindUnifyError::Invalid(_) | super::ty_def::KindUnifyError::Mismatch => {
                UnificationError::TypeMismatch
            }
            super::ty_def::KindUnifyError::Cycle => UnificationError::OccursCheckFailed,
        })
    }

    /// Compare types in a speculative table. A pending component
    /// cannot decide the match, but its siblings can still rule it out.
    /// Retain bindings across components until the caller rolls back.
    pub(crate) fn probe_partial_match(
        &mut self,
        lhs: TyId<'db>,
        rhs: TyId<'db>,
    ) -> UnificationResult {
        let db = self.db;
        let mut pairs = TypePairs::new(lhs, rhs);
        let mut result = Ok(());
        while let Some((lhs, rhs)) = pairs.next(db, TyFlags::empty(), |ty| ty.fold_with(db, self)) {
            if lhs.has_pending(db) || rhs.has_pending(db) {
                if !super::trait_resolution::header_ty_may_unify(db, lhs, rhs) {
                    return Err(UnificationError::TypeMismatch);
                }
                result = Err(UnificationError::PendingDependency);
            } else if lhs != rhs
                && let Err(error) = self.unify(lhs, rhs)
            {
                if error != UnificationError::PendingDependency {
                    return Err(error);
                }
                result = Err(error);
            }
        }
        result
    }
    /// Returns `Ok()` if the two types were unified, otherwise returns an
    /// error. This method doesn't roll back the unification table. Please
    /// refer to `unify`[Self::unify] if you need to roll back the table
    /// automatically when unification fails.
    fn unify_ty(&mut self, ty1: TyId<'db>, ty2: TyId<'db>) -> UnificationResult {
        // Keep kind equations in the table. Expanding both operands here
        // copies shared subgraphs into each successive variable binding.
        let db = self.db;
        let mut resolver = TyVarResolver {
            table: self,
            applications: FxHashMap::default(),
            var_stack: vec![],
            resolve_kinds: false,
        };
        let ty1 = ty1.fold_with(db, &mut resolver);
        let ty2 = ty2.fold_with(db, &mut resolver);

        if ty1.has_pending(self.db) || ty2.has_pending(self.db) {
            return Err(UnificationError::PendingDependency);
        }
        self.unify_kind(ty1.kind(self.db), ty2.kind(self.db))?;

        match (ty1.data(self.db), ty2.data(self.db)) {
            (TyData::TyVar(_), TyData::TyVar(_)) => self.unify_var_var(ty1, ty2),

            (TyData::TyVar(var), _) => self.unify_var_value(var, ty2),

            (_, TyData::TyVar(var)) => self.unify_var_value(var, ty1),

            (TyData::TyApp(ty1_1, ty1_2), TyData::TyApp(ty2_1, ty2_2)) => {
                self.unify_ty(*ty1_1, *ty2_1)?;
                self.unify_ty(*ty1_2, *ty2_2)
            }

            // Closure types unify structurally: the same definition with
            // unifiable component types and row is the same closure. One side
            // may still carry inference variables from the body checking it,
            // or in its row's keys, where a method probe instantiates the
            // row's providers.
            (
                TyData::TyBase(TyBase::Closure(closure1)),
                TyData::TyBase(TyBase::Closure(closure2)),
            ) => {
                let db = self.db;
                let open1 = closure1.call_kind(db).captures_open();
                let open2 = closure2.call_kind(db).captures_open();
                let mixed = open1 != open2;
                let captures1 = closure1.captures(db).len();
                let captures2 = closure2.captures(db).len();
                // Only a provisional environment may be a strict prefix.
                let compatible = |left, right| match (open1, open2) {
                    (true, false) => left <= right,
                    (false, true) => right <= left,
                    _ => left == right,
                };
                if !compatible(captures1, captures2)
                    || closure1.parent_args(db).len() != closure2.parent_args(db).len()
                {
                    return Err(UnificationError::TypeMismatch);
                }
                // Capture settlement can append fields to the open environment.
                let capture_limit = captures1.min(captures2);
                let components = |closure: ClosureTy<'db>| {
                    closure
                        .parent_args(db)
                        .iter()
                        .chain(closure.captures(db).iter().take(capture_limit))
                        .copied()
                        .chain(closure.call_kind(db).pending_types().filter(|_| !mixed))
                        .chain(
                            closure
                                .params(db)
                                .iter()
                                .flat_map(|param| param.leaves(db))
                                .map(|(_, ty)| ty),
                        )
                        .chain([closure.ret_ty(db)])
                        .collect::<Vec<_>>()
                };
                let (params1, params2) = (closure1.params(db), closure2.params(db));
                let (lhs, rhs) = (components(*closure1), components(*closure2));
                let (lhs_row, rhs_row) = (closure1.effects(db), closure2.effects(db));
                if closure1.def(db) != closure2.def(db)
                    || params1.len() != params2.len()
                    || !params1
                        .iter()
                        .zip(params2)
                        .all(|(param1, param2)| param1.same_modes(db, param2))
                    || lhs.len() != rhs.len()
                    || !compatible(lhs_row.len(), rhs_row.len())
                {
                    return Err(UnificationError::TypeMismatch);
                }
                for (lhs, rhs) in lhs.into_iter().zip(rhs) {
                    self.unify_ty(lhs, rhs)?;
                }
                lhs_row
                    .iter()
                    .zip(rhs_row)
                    .try_for_each(|(lhs, rhs)| match (&lhs.key, &rhs.key) {
                        (EffectRequirementKey::Type(lhs), EffectRequirementKey::Type(rhs)) => {
                            self.unify_ty(*lhs, *rhs)
                        }
                        (EffectRequirementKey::Trait(lhs), EffectRequirementKey::Trait(rhs)) => {
                            lhs.unify(self, *rhs)
                        }
                        (EffectRequirementKey::Row(lhs), EffectRequirementKey::Row(rhs))
                            if lhs.row == rhs.row =>
                        {
                            lhs.inst.unify(self, rhs.inst)
                        }
                        (EffectRequirementKey::Other, EffectRequirementKey::Other) => Ok(()),
                        _ => Err(UnificationError::TypeMismatch),
                    })
            }

            (TyData::TyParam(_), TyData::TyParam(_)) | (TyData::TyBase(_), TyData::TyBase(_)) => {
                if ty1 == ty2 {
                    Ok(())
                } else {
                    Err(UnificationError::TypeMismatch)
                }
            }

            (TyData::Invalid(_), _)
            | (_, TyData::Invalid(_))
            | (TyData::Never, _)
            | (_, TyData::Never) => Ok(()),

            (TyData::ConstTy(const_ty1), TyData::ConstTy(const_ty2)) => {
                if const_ty1 == const_ty2 {
                    return Ok(());
                }
                let const_ty1 = match normalize_const_tys_for_comparison(
                    self.db,
                    TyId::const_ty(self.db, *const_ty1),
                )
                .data(self.db)
                {
                    TyData::ConstTy(const_ty) => *const_ty,
                    TyData::Invalid(
                        crate::analysis::ty::ty_def::InvalidCause::PendingDependency(..),
                    ) => return Err(UnificationError::PendingDependency),
                    _ => *const_ty1,
                };
                let const_ty2 = match normalize_const_tys_for_comparison(
                    self.db,
                    TyId::const_ty(self.db, *const_ty2),
                )
                .data(self.db)
                {
                    TyData::ConstTy(const_ty) => *const_ty,
                    TyData::Invalid(
                        crate::analysis::ty::ty_def::InvalidCause::PendingDependency(..),
                    ) => return Err(UnificationError::PendingDependency),
                    _ => *const_ty2,
                };
                self.unify_ty(const_ty1.ty(self.db), const_ty2.ty(self.db))?;

                match (const_ty1.data(self.db), const_ty2.data(self.db)) {
                    (ConstTyData::TyVar(..), ConstTyData::TyVar(..)) => {
                        self.unify_var_var(ty1, ty2)
                    }

                    (ConstTyData::TyVar(var, _), _) => self.unify_var_value(var, ty2),

                    (_, ConstTyData::TyVar(var, _)) => self.unify_var_value(var, ty1),

                    _ if const_ty1 == const_ty2 => Ok(()),

                    (ConstTyData::Abstract(expr1, _), ConstTyData::Abstract(expr2, _)) => {
                        self.unify_const_expr(*expr1, *expr2)
                    }

                    // One deferred body is the same constant under equal
                    // captures; an identity capture stands for its formals.
                    (
                        ConstTyData::UnEvaluated {
                            body: body1,
                            capture: capture1,
                            ..
                        },
                        ConstTyData::UnEvaluated {
                            body: body2,
                            capture: capture2,
                            ..
                        },
                    ) if body1 == body2 => {
                        match (capture1.complete(self.db), capture2.complete(self.db)) {
                            (Some(subst1), Some(subst2)) if subst1.domain() == subst2.domain() => {
                                subst1.values().iter().zip(subst2.values()).try_for_each(
                                    |(&value1, &value2)| self.unify_ty(value1, value2),
                                )
                            }
                            _ => Err(UnificationError::TypeMismatch),
                        }
                    }

                    _ => Err(UnificationError::TypeMismatch),
                }
            }
            (TyData::AssocTy(a1), TyData::AssocTy(a2)) => {
                if a1 == a2 {
                    Ok(())
                } else if a1.name == a2.name && a1.mode == a2.mode {
                    self.unify(a1.trait_, a2.trait_)
                } else {
                    Err(UnificationError::TypeMismatch)
                }
            }
            (TyData::AssocTy(_), _) | (_, TyData::AssocTy(_)) => {
                // Associated types should be resolved before unification
                Err(UnificationError::TypeMismatch)
            }
            (TyData::TypeEval(e1), TyData::TypeEval(e2)) => {
                use super::ty_def::{TypeEvalArg, TypeEvalData};
                if e1 == e2 {
                    return Ok(());
                }
                match (e1.data(self.db), e2.data(self.db)) {
                    (
                        TypeEvalData::Call {
                            callee: c1,
                            generic_args: g1,
                            args: a1,
                        },
                        TypeEvalData::Call {
                            callee: c2,
                            generic_args: g2,
                            args: a2,
                        },
                    ) if c1 == c2 && g1.len() == g2.len() && a1.len() == a2.len() => {
                        for (&t1, &t2) in g1.iter().zip(g2.iter()) {
                            self.unify_ty(t1, t2)?;
                        }
                        for (arg1, arg2) in a1.iter().zip(a2.iter()) {
                            match (arg1, arg2) {
                                (TypeEvalArg::Type(t1), TypeEvalArg::Type(t2)) => {
                                    self.unify_ty(*t1, *t2)?;
                                }
                                (TypeEvalArg::Const(k1), TypeEvalArg::Const(k2)) => {
                                    self.unify_ty(
                                        TyId::const_ty(self.db, *k1),
                                        TyId::const_ty(self.db, *k2),
                                    )?;
                                }
                                _ => return Err(UnificationError::TypeMismatch),
                            }
                        }
                        Ok(())
                    }
                    (
                        TypeEvalData::Expr {
                            body: b1,
                            capture: cap1,
                        },
                        TypeEvalData::Expr {
                            body: b2,
                            capture: cap2,
                        },
                    ) => {
                        let mut bindings = Bindings {
                            captures: (cap1, cap2),
                            locals: Vec::new(),
                            constraints: Vec::new(),
                        };
                        if !expr_bodies_structurally_equal(
                            self.db,
                            *b1,
                            *b2,
                            TyId::type_of_kind(self.db, e1.kind(self.db).clone()),
                            &mut bindings,
                        ) {
                            return Err(UnificationError::TypeMismatch);
                        }
                        bindings
                            .constraints
                            .into_iter()
                            .try_for_each(|(x, y)| self.unify_ty(x, y))
                    }
                    _ => Err(UnificationError::TypeMismatch),
                }
            }
            (TyData::TypeEval(_), _) | (_, TyData::TypeEval(_)) => {
                Err(UnificationError::TypeMismatch)
            }

            _ => Err(UnificationError::TypeMismatch),
        }
    }

    fn unify_const_expr(
        &mut self,
        expr1: ConstExprId<'db>,
        expr2: ConstExprId<'db>,
    ) -> UnificationResult {
        use ConstExpr::*;

        if expr1 == expr2 {
            return Ok(());
        }

        match (expr1.data(self.db), expr2.data(self.db)) {
            (TraitConst(assoc1), TraitConst(assoc2)) => {
                if assoc1.name() != assoc2.name() {
                    return Err(UnificationError::TypeMismatch);
                }
                self.unify(assoc1.inst(), assoc2.inst())
            }
            (InherentConst(use1), InherentConst(use2)) => {
                if use1.impl_() != use2.impl_() || use1.name() != use2.name() {
                    return Err(UnificationError::TypeMismatch);
                }
                self.unify_ty(use1.receiver_ty(), use2.receiver_ty())
            }
            (
                ArithBinOp {
                    op: op1,
                    lhs: lhs1,
                    rhs: rhs1,
                },
                ArithBinOp {
                    op: op2,
                    lhs: lhs2,
                    rhs: rhs2,
                },
            ) => {
                if op1 != op2 {
                    return Err(UnificationError::TypeMismatch);
                }
                self.unify_ty(*lhs1, *lhs2)?;
                self.unify_ty(*rhs1, *rhs2)
            }
            (
                UnOp {
                    op: op1,
                    expr: inner1,
                },
                UnOp {
                    op: op2,
                    expr: inner2,
                },
            ) => {
                if op1 != op2 {
                    return Err(UnificationError::TypeMismatch);
                }
                self.unify_ty(*inner1, *inner2)
            }
            (
                Compare {
                    op: op1,
                    lhs: lhs1,
                    rhs: rhs1,
                },
                Compare {
                    op: op2,
                    lhs: lhs2,
                    rhs: rhs2,
                },
            ) => {
                if op1 != op2 {
                    return Err(UnificationError::TypeMismatch);
                }
                self.unify_ty(*lhs1, *lhs2)?;
                self.unify_ty(*rhs1, *rhs2)
            }
            (
                Select {
                    cond: c1,
                    then: t1,
                    otherwise: o1,
                },
                Select {
                    cond: c2,
                    then: t2,
                    otherwise: o2,
                },
            ) => {
                self.unify_ty(*c1, *c2)?;
                self.unify_ty(*t1, *t2)?;
                self.unify_ty(*o1, *o2)
            }
            (ArrayRepeat { value: v1, len: n1 }, ArrayRepeat { value: v2, len: n2 }) => {
                self.unify_ty(*n1, *n2)?;
                self.unify_ty(*v1, *v2)
            }
            (
                ArrayIndex {
                    array: a1,
                    index: i1,
                },
                ArrayIndex {
                    array: a2,
                    index: i2,
                },
            ) => {
                self.unify_ty(*a1, *a2)?;
                self.unify_ty(*i1, *i2)
            }
            (
                Field {
                    value: v1,
                    index: i1,
                },
                Field {
                    value: v2,
                    index: i2,
                },
            ) if i1 == i2 => self.unify_ty(*v1, *v2),
            (Cast { expr: e1, to: t1 }, Cast { expr: e2, to: t2 }) => {
                self.unify_ty(*t1, *t2)?;
                self.unify_ty(*e1, *e2)
            }
            (Invocation(i1), Invocation(i2)) => {
                let k1 = i1.key;
                let k2 = i2.key;
                let ga1 = k1.subst(self.db).generic_args(self.db);
                let ga2 = k2.subst(self.db).generic_args(self.db);
                if k1.owner(self.db) != k2.owner(self.db)
                    || k1.effect_providers(self.db) != k2.effect_providers(self.db)
                    || k1.impl_env(self.db) != k2.impl_env(self.db)
                    || ga1.len() != ga2.len()
                    || i1.args.len() != i2.args.len()
                {
                    return Err(UnificationError::TypeMismatch);
                }

                for (&g1, &g2) in ga1.iter().zip(ga2.iter()) {
                    self.unify_ty(g1, g2)?;
                }
                for (&arg1, &arg2) in i1.args.iter().zip(&i2.args) {
                    self.unify_ty(arg1, arg2)?;
                }
                Ok(())
            }
            _ => Err(UnificationError::TypeMismatch),
        }
    }

    pub fn new_var(&mut self, sort: TyVarSort, kind: &Kind<'db>) -> TyId<'db> {
        let key = self.new_key(kind, sort);
        TyId::ty_var(self.db, sort, kind.clone(), key)
    }

    pub fn new_var_from_param(&mut self, ty: TyId<'db>) -> TyId<'db> {
        match ty.data(self.db) {
            TyData::TyParam(param) => {
                let sort = TyVarSort::General;
                let key = self.new_key(&param.kind, sort);
                TyId::ty_var(self.db, sort, param.kind.clone(), key)
            }

            TyData::ConstTy(const_ty) => {
                if let ConstTyData::TyParam(_, ty) = const_ty.data(self.db) {
                    let key = self.new_key(&Kind::Const, TyVarSort::General);
                    TyId::const_ty_var(self.db, *ty, TyVarSort::General, key)
                } else {
                    panic!()
                }
            }
            _ => panic!(),
        }
    }

    pub(super) fn new_var_for(&mut self, ty_prop: ApplicableTyProp<'db>) -> TyId<'db> {
        let kind = ty_prop.kind;
        let sort = TyVarSort::General;
        let key = self.new_key(&kind, sort);

        match ty_prop.const_ty {
            Some(const_ty) => TyId::const_ty_var(self.db, const_ty, sort, key),
            None => TyId::ty_var(self.db, TyVarSort::General, kind, key),
        }
    }

    /// Replaces every non-effect generic parameter in `value` with a fresh
    /// inference variable, reusing one variable per distinct parameter.
    pub fn instantiate_with_fresh_vars<T>(&mut self, value: T) -> T
    where
        T: TyFoldable<'db>,
    {
        let db = self.db;
        value.fold_with(
            db,
            &mut FreshVarFolder {
                table: self,
                freshened: FxHashMap::default(),
                kind_params: FxHashMap::default(),
            },
        )
    }

    /// Like `instantiate_to_term`, but stops applying `ty` once it has `kind`.
    /// A type that is already as applied as `kind` asks for is left as it is.
    pub fn instantiate_to_kind(&mut self, mut ty: TyId<'db>, kind: &Kind) -> TyId<'db> {
        if ty.has_invalid(self.db) {
            return ty;
        }

        // Recovery kinds accept written arguments but supply no arity for
        // inference. Only a known arrow justifies adding a fresh argument.
        while !ty.is_star_kind(self.db)
            && ty.kind(self.db) != kind
            && let Some(prop) = ty.applicable_ty(self.db)
        {
            let arg = self.new_var_for(prop);
            ty = TyId::app(self.db, ty, arg);
        }

        ty
    }

    pub fn instantiate_to_term(&mut self, ty: TyId<'db>) -> TyId<'db> {
        self.instantiate_to_kind(ty, &Kind::Star)
    }

    /// Records that a value of type `!` coerced to `var`. That doesn't fix it,
    /// since `!` coerces to any type: it becomes `!` only if nothing else does.
    pub fn mark_diverging(&mut self, var: &TyVar<'db>) -> UnificationResult {
        self.table.unify_var_value(
            var.key,
            InferenceValue::Unbound(var.kind.clone(), TyVarSort::Diverging),
        )
    }

    pub fn new_key(&mut self, kind: &Kind<'db>, sort: TyVarSort) -> InferenceKey<'db> {
        self.table
            .new_key(InferenceValue::Unbound(kind.clone(), sort))
    }

    fn probe_impl(&mut self, key: InferenceKey<'db>) -> Either<TyId<'db>, TyVar<'db>> {
        let root_key = self.table.find(key);
        match self.table.probe_value(key) {
            InferenceValue::Bound(ty) => Either::Left(ty),
            InferenceValue::Unbound(kind, sort) => Either::Right(TyVar {
                key: root_key,
                kind,
                sort,
            }),
        }
    }

    /// Try to unify two type variables.
    ///
    /// When the two variables are in the same sort, we can just unify them.
    ///
    /// When the two variables are *NOT* in the same sort, a type variable
    /// that has a broader sort are narrowed down to the narrower one.
    ///
    /// NOTE: This method assumes that we have only two sorts: General and Int.
    fn unify_var_var(&mut self, ty_var1: TyId<'db>, ty_var2: TyId<'db>) -> UnificationResult {
        let (var1, var2) = match (ty_var1.data(self.db), ty_var2.data(self.db)) {
            (TyData::TyVar(var1), TyData::TyVar(var2)) => (var1, var2),
            (TyData::ConstTy(const_ty1), TyData::ConstTy(const_ty2)) => {
                match (const_ty1.data(self.db), const_ty2.data(self.db)) {
                    (ConstTyData::TyVar(var1, _), ConstTyData::TyVar(var2, _)) => (var1, var2),
                    _ => panic!(),
                }
            }
            _ => panic!(),
        };

        match (var1.sort, var2.sort) {
            (sort1, sort2) if sort1 == sort2 => self.table.unify_var_var(var1.key, var2.key),

            (TyVarSort::General | TyVarSort::Diverging, _)
            | (_, TyVarSort::General | TyVarSort::Diverging) => {
                self.table.unify_var_var(var1.key, var2.key)
            }

            (TyVarSort::String { .. }, TyVarSort::String { .. })
            | (TyVarSort::StringLen { .. }, TyVarSort::StringLen { .. }) => {
                self.table.unify_var_var(var1.key, var2.key)
            }

            (_, _) => Err(UnificationError::TypeMismatch),
        }
    }

    /// Try to unify a type variable to a type.
    /// We perform the following checks:
    /// 1. Occurrence check: The same type variable must not occur in the type.
    /// 2. Universe check: The sort of the type variable must match the sort of
    ///    the type.
    fn unify_var_value(&mut self, var: &TyVar<'db>, value: TyId<'db>) -> UnificationResult {
        if inference_keys(self.db, &value).contains(&var.key) {
            return Err(UnificationError::OccursCheckFailed);
        }

        if value.has_invalid(self.db) {
            return self
                .table
                .unify_var_value(var.key, InferenceValue::Bound(value));
        }

        let root_key = self.table.find(var.key);
        let root_value = self.table.probe_value(root_key);
        let root_var = match root_value {
            InferenceValue::Unbound(kind, sort) => TyVar {
                key: root_key,
                sort,
                kind,
            },

            InferenceValue::Bound(ty) => {
                if ty == value {
                    return Ok(());
                }
                return Err(UnificationError::TypeMismatch);
            }
        };

        match root_var.sort {
            TyVarSort::General | TyVarSort::Diverging => self
                .table
                .unify_var_value(root_var.key, InferenceValue::Bound(value)),

            TyVarSort::Integral => {
                if value.is_integral(self.db) {
                    self.table
                        .unify_var_value(root_var.key, InferenceValue::Bound(value))
                } else if value.is_never(self.db) {
                    Ok(())
                } else {
                    Err(UnificationError::TypeMismatch)
                }
            }

            TyVarSort::String { min_len, .. } => {
                let (base, args) = value.decompose_ty_app(self.db);

                if base.is_never(self.db) {
                    return Ok(());
                }

                if value.is_core_dyn_string(self.db) {
                    return self
                        .table
                        .unify_var_value(root_var.key, InferenceValue::Bound(value));
                }

                if !base.is_string(self.db) || args.len() != 1 {
                    return Err(UnificationError::TypeMismatch);
                }

                let TyData::ConstTy(const_ty) = args[0].data(self.db) else {
                    return Ok(());
                };

                // No `String<N>` holds more bytes than an inline string.
                if min_len > MAX_INLINE_STRING_BYTES {
                    return Err(UnificationError::TypeMismatch);
                }

                // An inferred length, such as `N` of a generic `String<N>`
                // parameter: it must hold the literal and defaults to its length.
                if let ConstTyData::TyVar(len_var, _) = const_ty.data(self.db)
                    && self.narrow_string_len(len_var.key, min_len)
                {
                    return self
                        .table
                        .unify_var_value(root_var.key, InferenceValue::Bound(value));
                }

                if self.literal_fits_len(*const_ty, min_len) {
                    self.table
                        .unify_var_value(root_var.key, InferenceValue::Bound(value))
                } else {
                    Err(UnificationError::TypeMismatch)
                }
            }

            TyVarSort::StringLen { min_len } => {
                if let TyData::ConstTy(const_ty) = value.data(self.db)
                    && !self.literal_fits_len(*const_ty, min_len)
                {
                    return Err(UnificationError::TypeMismatch);
                }
                self.table
                    .unify_var_value(root_var.key, InferenceValue::Bound(value))
            }
        }
    }

    /// Whether a string literal of `min_len` bytes fits the length `len`. Any
    /// length holds an empty literal; otherwise the length must be an integer
    /// of at least `min_len`, as a symbolic one, such as a generic `M` or
    /// `{M + 1}`, may be instantiated shorter.
    fn literal_fits_len(&self, len: ConstTyId<'db>, min_len: usize) -> bool {
        if min_len == 0 {
            return true;
        }
        // Compare the length as const unification does: evaluated if it can be.
        let len = match normalize_const_tys_for_comparison(self.db, TyId::const_ty(self.db, len))
            .data(self.db)
        {
            TyData::ConstTy(len) => *len,
            _ => len,
        };
        len.integer_value(self.db)
            .is_some_and(|n| n >= BigInt::from(min_len))
    }

    /// Require the unbound const variable `key` to be a string length of at
    /// least `min_len`. Returns false if it is not such a variable.
    fn narrow_string_len(&mut self, key: InferenceKey<'db>, min_len: usize) -> bool {
        let InferenceValue::Unbound(kind, sort) = self.table.probe_value(key) else {
            return false;
        };
        let min_len = match sort {
            TyVarSort::General | TyVarSort::Diverging => min_len,
            TyVarSort::StringLen { min_len: current } => current.max(min_len),
            TyVarSort::Integral | TyVarSort::String { .. } => return false,
        };
        self.table
            .unify_var_value(
                key,
                InferenceValue::Unbound(kind, TyVarSort::StringLen { min_len }),
            )
            .is_ok()
    }

    /// The sort of `key` if it is still unbound.
    pub(crate) fn unbound_sort(&mut self, key: InferenceKey<'db>) -> Option<TyVarSort> {
        match self.table.probe_value(key) {
            InferenceValue::Unbound(_, sort) => Some(sort),
            InferenceValue::Bound(_) => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, salsa::SalsaValue)]
pub struct InferenceKey<'db>(pub(super) u32, pub(super) PhantomData<&'db ()>);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum InferenceValue<'db> {
    Bound(TyId<'db>),
    Unbound(Kind<'db>, TyVarSort),
}

impl<'db> UnifyKey for InferenceKey<'db> {
    type Value = InferenceValue<'db>;

    fn index(&self) -> u32 {
        self.0
    }

    fn from_index(idx: u32) -> Self {
        Self(idx, Default::default())
    }

    fn tag() -> &'static str {
        "InferenceKey"
    }
}

impl UnifyValue for InferenceValue<'_> {
    type Error = UnificationError;

    fn unify_values(v1: &Self, v2: &Self) -> Result<Self, Self::Error> {
        match (v1, v2) {
            (InferenceValue::Unbound(k1, sort1), InferenceValue::Unbound(k2, sort2)) => {
                debug_assert!(
                    k1.does_match(k2) || k1.contains_kind_var() || k2.contains_kind_var()
                );
                // Two string literals merge to one that holds both: the longer
                // length, and a `DynString` fallback if either has it. A literal
                // can be a `DynString` by default with a short length (one that
                // begins with a zero byte), so the order of the sorts alone
                // does not give this.
                if let (
                    TyVarSort::String {
                        min_len: len1,
                        fallback: fallback1,
                    },
                    TyVarSort::String {
                        min_len: len2,
                        fallback: fallback2,
                    },
                ) = (sort1, sort2)
                {
                    let fallback = if *fallback1 == StringFallback::Dynamic
                        || *fallback2 == StringFallback::Dynamic
                    {
                        StringFallback::Dynamic
                    } else {
                        StringFallback::Fixed
                    };
                    let sort = TyVarSort::String {
                        min_len: *len1.max(len2),
                        fallback,
                    };
                    return Ok(InferenceValue::Unbound(k1.clone(), sort));
                }
                if sort1 < sort2 {
                    Ok(InferenceValue::Unbound(k2.clone(), *sort2))
                } else {
                    Ok(InferenceValue::Unbound(k1.clone(), *sort1))
                }
            }

            (InferenceValue::Unbound(_, _), InferenceValue::Bound(ty))
            | (InferenceValue::Bound(ty), InferenceValue::Unbound(_, _)) => {
                Ok(InferenceValue::Bound(*ty))
            }

            (InferenceValue::Bound(ty1), InferenceValue::Bound(ty2)) => {
                if ty1 == ty2 {
                    Ok(InferenceValue::Bound(*ty1))
                } else {
                    Err(UnificationError::TypeMismatch)
                }
            }
        }
    }
}

pub trait Unifiable<'db> {
    fn unify<U: UnificationStore<'db>>(
        self,
        table: &mut UnificationTableBase<'db, U>,
        other: Self,
    ) -> UnificationResult;
}

impl<'db> Unifiable<'db> for TyId<'db> {
    fn unify<U: UnificationStore<'db>>(
        self,
        table: &mut UnificationTableBase<'db, U>,
        other: Self,
    ) -> UnificationResult {
        table.unify_ty(self, other)
    }
}

impl<'db> Unifiable<'db> for TraitRefId<'db> {
    fn unify<U: UnificationStore<'db>>(
        self,
        table: &mut UnificationTableBase<'db, U>,
        other: Self,
    ) -> UnificationResult {
        let db = table.db;
        if self.def(db) != other.def(db) || self.args(db).len() != other.args(db).len() {
            return Err(UnificationError::TypeMismatch);
        }
        for (&left, &right) in self.args(db).iter().zip(other.args(db)) {
            table.unify_ty(left, right)?;
        }
        Ok(())
    }
}

impl<'db> Unifiable<'db> for TraitInstId<'db> {
    fn unify<U: UnificationStore<'db>>(
        self,
        table: &mut UnificationTableBase<'db, U>,
        other: Self,
    ) -> UnificationResult {
        let db = table.db;
        if self.def(db) != other.def(db) || self.args(db).len() != other.args(db).len() {
            return Err(UnificationError::TypeMismatch);
        }

        for (&self_arg, &other_arg) in self.args(db).iter().zip(other.args(db)) {
            table.unify_ty(self_arg, other_arg)?;
        }

        // Unify associated type bindings
        // We need to handle the case where one trait instance has more specific
        // associated type bindings than the other. A more specific constraint
        // (with bindings) should be able to satisfy a less specific constraint
        // (without bindings).

        // Each of other's bindings must be one of self's, which may bind an
        // associated shape at every mode where other names one. A binding
        // other lacks makes it less specific.
        for (&binding, &other_assoc_ty) in other.assoc_type_bindings(db) {
            let self_assoc_ty = self
                .bound_assoc_ty(db, binding)
                .ok_or(UnificationError::TypeMismatch)?;
            table.unify_ty(self_assoc_ty, other_assoc_ty)?;
        }

        Ok(())
    }
}

impl<'db> Unifiable<'db> for ImplementorId<'db> {
    fn unify<U: UnificationStore<'db>>(
        self,
        table: &mut UnificationTableBase<'db, U>,
        other: Self,
    ) -> UnificationResult {
        let db = table.db;
        table.unify(self.trait_(db), other.trait_(db))
    }
}

impl<'db, U> TyFolder<'db> for UnificationTableBase<'db, U>
where
    U: UnificationStore<'db>,
{
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        let mut resolver = TyVarResolver {
            table: self,
            applications: FxHashMap::default(),
            var_stack: vec![],
            resolve_kinds: true,
        };

        ty.fold_with(db, &mut resolver)
    }
}

struct TyVarResolver<'a, 'db, U>
where
    U: UnificationStore<'db>,
{
    table: &'a mut UnificationTableBase<'db, U>,
    // One read of the table. A binding or rollback starts a new fold.
    applications: FxHashMap<TyId<'db>, TyId<'db>>,
    var_stack: Vec<InferenceKey<'db>>,
    resolve_kinds: bool,
}

impl<'db, U> TyFolder<'db> for TyVarResolver<'_, 'db, U>
where
    U: UnificationStore<'db>,
{
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        if !ty.has_var(db) {
            return ty;
        }

        let (shallow_resolved, key) = match ty.data(db) {
            TyData::TyApp(..) => {
                if let Some(&resolved) = self.applications.get(&ty) {
                    return resolved;
                }
                let resolved = ty.super_fold_with(db, self);
                self.applications.insert(ty, resolved);
                return resolved;
            }
            TyData::TyVar(var) if !self.var_stack.contains(&var.key) => {
                if var.key.0 as usize >= self.table.len() {
                    panic!(
                        "inference key out of bounds in TyVarResolver: key={:?}, table_len={}, ty={}",
                        var.key,
                        self.table.len(),
                        ty.pretty_print(db)
                    );
                }
                match self.table.probe_impl(var.key) {
                    Either::Left(ty) => (ty, var.key),
                    Either::Right(var) => {
                        return TyId::ty_var(
                            db,
                            var.sort,
                            if self.resolve_kinds {
                                self.table.kind_unifier.resolve(&var.kind)
                            } else {
                                var.kind
                            },
                            var.key,
                        );
                    }
                }
            }

            TyData::ConstTy(cty) => match cty.data(db) {
                ConstTyData::TyVar(var, ty) if !self.var_stack.contains(&var.key) => {
                    if var.key.0 as usize >= self.table.len() {
                        panic!(
                            "inference key out of bounds in const TyVarResolver: key={:?}, table_len={}, const_ty={}",
                            var.key,
                            self.table.len(),
                            ty.pretty_print(db)
                        );
                    }
                    match self.table.probe_impl(var.key) {
                        Either::Left(ty) => (ty, var.key),
                        Either::Right(var) => {
                            return TyId::const_ty_var(db, *ty, var.sort, var.key);
                        }
                    }
                }
                _ => {
                    return ty.super_fold_with(db, self);
                }
            },
            TyData::AssocTy(_) => {
                // Associated types should be resolved before unification
                // by the normalization process
                return ty.super_fold_with(db, self);
            }
            _ => {
                return ty.super_fold_with(db, self);
            }
        };

        self.var_stack.push(key);
        let resolved = shallow_resolved.fold_with(self.table.db, self);
        self.var_stack.pop();
        resolved
    }
}

struct FreshVarFolder<'a, 'db, U>
where
    U: UnificationStore<'db>,
{
    table: &'a mut UnificationTableBase<'db, U>,
    // Share folded subtrees as well as variables. Different owners may
    // reuse a parameter index, so the whole type is the key.
    freshened: FxHashMap<TyId<'db>, TyId<'db>>,
    // Fresh kind variables for any `Kind::Param` encountered in folded params.
    kind_params: FxHashMap<super::ty_def::KindParam<'db>, Kind<'db>>,
}

impl<'db, U> FreshVarFolder<'_, 'db, U>
where
    U: UnificationStore<'db>,
{
    fn freshen_kind(&mut self, kind: &Kind<'db>) -> Kind<'db> {
        kind.map_nodes(|k| k, &mut |kind| match kind {
            Kind::Param(kp) => self
                .kind_params
                .entry(**kp)
                .or_insert_with(|| self.table.kind_unifier.fresh_var())
                .clone(),
            other => other.clone(),
        })
    }
}

impl<'db, U> TyFolder<'db> for FreshVarFolder<'_, 'db, U>
where
    U: UnificationStore<'db>,
{
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
        if !ty.has_param(db) {
            return ty;
        }

        if let Some(&fresh) = self.freshened.get(&ty) {
            return fresh;
        }
        let is_param = match ty.data(db) {
            TyData::TyParam(_) => true,
            TyData::ConstTy(const_ty) => matches!(const_ty.data(db), ConstTyData::TyParam(..)),
            _ => false,
        };
        let fresh = if !is_param {
            ty.super_fold_with(db, self)
        } else if let TyData::TyParam(param) = ty.data(db) {
            let freshened_kind = self.freshen_kind(&param.kind);
            if freshened_kind != param.kind {
                self.table.new_var(TyVarSort::General, &freshened_kind)
            } else {
                self.table.new_var_from_param(ty)
            }
        } else {
            self.table.new_var_from_param(ty)
        };
        self.freshened.insert(ty, fresh);
        fresh
    }

    // An identity capture names the parameters its body reads, so it binds
    // to the variables their explicit occurrences are instantiated with.
    fn fold_const_capture(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        capture: &ConstCaptureEnv<'db>,
    ) -> ConstCaptureEnv<'db> {
        if let ConstCaptureEnv::Identity(_) = capture
            && let Some(identity) = capture.complete(db)
        {
            return ConstCaptureEnv::from_subst(
                db,
                identity.map_values(|formal| self.fold_ty(db, formal)),
            );
        }
        capture.fold_ranges(db, self)
    }
}

struct Bindings<'a, 'db> {
    captures: (&'a ConstCaptureEnv<'db>, &'a ConstCaptureEnv<'db>),
    locals: Vec<(
        super::ty_check::LocalBinding<'db>,
        super::ty_check::LocalBinding<'db>,
    )>,
    constraints: Vec<(TyId<'db>, TyId<'db>)>,
}

/// Compare independently lowered constants in the same method binder.
/// Its parameters are already shared, so every type constraint collected
/// during structural comparison must hold without further substitutions.
pub(crate) fn same_const_body<'db>(
    db: &'db dyn HirAnalysisDb,
    left: crate::hir_def::Body<'db>,
    right: crate::hir_def::Body<'db>,
    expected: TyId<'db>,
) -> bool {
    let mut bindings = Bindings {
        captures: (&ConstCaptureEnv::Empty, &ConstCaptureEnv::Empty),
        locals: Vec::new(),
        constraints: Vec::new(),
    };
    expr_bodies_structurally_equal(db, left, right, expected, &mut bindings)
        && bindings
            .constraints
            .into_iter()
            .all(|(a, b)| !a.has_invalid(db) && a == b)
}

/// Compares two inline type-expression bodies by resolved structure so two
/// textually/semantically identical inline conditionals (e.g. `if B { u256 } else { u64 }`)
/// in different source positions unify as the same neutral type.
fn expr_bodies_structurally_equal<'db>(
    db: &'db dyn HirAnalysisDb,
    b1: crate::hir_def::Body<'db>,
    b2: crate::hir_def::Body<'db>,
    expected: TyId<'db>,
    bindings: &mut Bindings<'_, 'db>,
) -> bool {
    use crate::analysis::ty::ty_check::{BodyOwner, infer_body};
    use crate::hir_def::{Expr, ExprId, Partial, Stmt};

    let (_, typed1) = infer_body(db, BodyOwner::AnonConstBody { body: b1, expected });
    let (_, typed2) = infer_body(db, BodyOwner::AnonConstBody { body: b2, expected });

    // Compare references in the caller's environment, including nested generic arguments.
    let typed1 = bindings.captures.0.specialize(db, typed1.clone());
    let typed2 = bindings.captures.1.specialize(db, typed2.clone());
    use super::ty_check::{LocalBinding, TypeConstructArg, TypeConstructLowering, TypedBody};
    use crate::analysis::name_resolution::{PathRes, resolve_path};

    fn fields_eq<K: Ord, V>(
        left: impl Iterator<Item = Option<(K, V)>>,
        right: impl Iterator<Item = Option<(K, V)>>,
        mut equal: impl FnMut(V, V) -> bool,
    ) -> bool {
        fn indexed<K: Ord, V>(
            fields: impl Iterator<Item = Option<(K, V)>>,
        ) -> Option<std::collections::BTreeMap<K, V>> {
            let mut map = std::collections::BTreeMap::new();
            for field in fields {
                let (key, value) = field?;
                if map.insert(key, value).is_some() {
                    return None;
                }
            }
            Some(map)
        }
        let (Some(left), Some(mut right)) = (indexed(left), indexed(right)) else {
            return false;
        };
        left.len() == right.len()
            && left
                .into_iter()
                .all(|(key, x)| right.remove(&key).is_some_and(|y| equal(x, y)))
    }

    // PatIds only identify nodes within their own body.
    fn pat_eq<'db>(
        db: &'db dyn HirAnalysisDb,
        b1: crate::hir_def::Body<'db>,
        b2: crate::hir_def::Body<'db>,
        (typed1, typed2): (&TypedBody<'db>, &TypedBody<'db>),
        bindings: &mut Bindings<'_, 'db>,
        p1: crate::hir_def::PatId,
        p2: crate::hir_def::PatId,
    ) -> bool {
        use crate::hir_def::{Partial::Present, Pat};
        let same_constructor = |x, y| {
            typed1.pat_ty(db, p1) == typed2.pat_ty(db, p2)
                && match (
                    resolve_path(db, x, b1.scope(), typed1.assumptions(), true),
                    resolve_path(db, y, b2.scope(), typed2.assumptions(), true),
                ) {
                    (Ok(PathRes::EnumVariant(a)), Ok(PathRes::EnumVariant(b))) => {
                        a.variant == b.variant
                    }
                    (
                        Ok(PathRes::Ty(a) | PathRes::TyAlias(_, a, _)),
                        Ok(PathRes::Ty(b) | PathRes::TyAlias(_, b, _)),
                    ) => a == b,
                    _ => false,
                }
        };
        let mut child_eq = |x, y| pat_eq(db, b1, b2, (typed1, typed2), bindings, x, y);
        match (b1.pats(db).get(p1), b2.pats(db).get(p2)) {
            (Some(Present(Pat::WildCard)), Some(Present(Pat::WildCard)))
            | (Some(Present(Pat::Rest)), Some(Present(Pat::Rest))) => true,
            (Some(Present(Pat::Lit(Present(x)))), Some(Present(Pat::Lit(Present(y))))) => x == y,
            (Some(Present(Pat::Path(Present(x), m))), Some(Present(Pat::Path(Present(y), n))))
                if m == n =>
            {
                match (typed1.pat_binding(p1), typed2.pat_binding(p2)) {
                    (
                        Some(l @ LocalBinding::Local { is_mut: a, .. }),
                        Some(r @ LocalBinding::Local { is_mut: b, .. }),
                    ) => {
                        if a != b
                            || x.as_ident(db).is_none()
                            || y.as_ident(db).is_none()
                            || typed1.pat_binding_mode(p1) != typed2.pat_binding_mode(p2)
                        {
                            return false;
                        }
                        bindings.locals.push((l, r));
                        true
                    }
                    (None, None) => match (
                        resolve_path(db, *x, b1.scope(), typed1.assumptions(), true),
                        resolve_path(db, *y, b2.scope(), typed2.assumptions(), true),
                    ) {
                        (Ok(PathRes::EnumVariant(a)), Ok(PathRes::EnumVariant(b))) => {
                            a.variant == b.variant && typed1.pat_ty(db, p1) == typed2.pat_ty(db, p2)
                        }
                        (
                            Ok(
                                a @ (PathRes::Const(..)
                                | PathRes::TraitConst(..)
                                | PathRes::InherentConst(..)),
                            ),
                            Ok(b),
                        ) => a == b,
                        _ => false,
                    },
                    _ => false,
                }
            }
            (Some(Present(Pat::Tuple(xs))), Some(Present(Pat::Tuple(ys)))) => {
                xs.len() == ys.len() && xs.iter().zip(ys).all(|(&x, &y)| child_eq(x, y))
            }
            (
                Some(Present(Pat::PathTuple(Present(x), xs))),
                Some(Present(Pat::PathTuple(Present(y), ys))),
            ) => {
                same_constructor(*x, *y)
                    && xs.len() == ys.len()
                    && xs.iter().zip(ys).all(|(&x, &y)| child_eq(x, y))
            }
            (
                Some(Present(Pat::Record(Present(x), xs))),
                Some(Present(Pat::Record(Present(y), ys))),
            ) => {
                // Reserve the unnamed key for the rest pattern alone.
                let key =
                    |body, pat: crate::hir_def::PatId, label| match (pat.data(db, body), label) {
                        (Present(Pat::Rest), None) => Some((None, pat)),
                        (Present(Pat::Rest), _) => None,
                        (_, Some(name)) => Some((Some(name), pat)),
                        _ => None,
                    };
                same_constructor(*x, *y)
                    && fields_eq(
                        xs.iter().map(|f| key(b1, f.pat, f.label(db, b1))),
                        ys.iter().map(|f| key(b2, f.pat, f.label(db, b2))),
                        child_eq,
                    )
            }
            (Some(Present(Pat::Or(x, y))), Some(Present(Pat::Or(u, v)))) => {
                child_eq(*x, *u) && child_eq(*y, *v)
            }
            _ => false,
        }
    }

    fn cond_eq<'db>(
        db: &'db dyn HirAnalysisDb,
        b1: crate::hir_def::Body<'db>,
        b2: crate::hir_def::Body<'db>,
        typed: (&TypedBody<'db>, &TypedBody<'db>),
        bindings: &mut Bindings<'_, 'db>,
        c1: crate::hir_def::CondId,
        c2: crate::hir_def::CondId,
    ) -> bool {
        use crate::hir_def::{Cond, LogicalBinOp, Partial::Present};
        match (b1.conds(db).get(c1), b2.conds(db).get(c2)) {
            (Some(Present(Cond::Expr(x))), Some(Present(Cond::Expr(y)))) => {
                expr_eq(db, b1, b2, typed, bindings, *x, *y)
            }
            (Some(Present(Cond::Let(p1, x))), Some(Present(Cond::Let(p2, y)))) => {
                expr_eq(db, b1, b2, typed, bindings, *x, *y)
                    && pat_eq(db, b1, b2, typed, bindings, *p1, *p2)
            }
            (Some(Present(Cond::Bin(l1, r1, op1))), Some(Present(Cond::Bin(l2, r2, op2)))) => {
                // Only && can extend the binding scope. The parser rejects let under ||.
                let start = bindings.locals.len();
                let valid_scope = |bindings: &Bindings<'_, 'db>| {
                    *op1 == LogicalBinOp::And || bindings.locals.len() == start
                };
                op1 == op2
                    && cond_eq(db, b1, b2, typed, bindings, *l1, *l2)
                    && valid_scope(bindings)
                    && cond_eq(db, b1, b2, typed, bindings, *r1, *r2)
                    && valid_scope(bindings)
            }
            _ => false,
        }
    }

    fn binding_eq<'db>(
        bindings: &Bindings<'_, 'db>,
        l: LocalBinding<'db>,
        r: LocalBinding<'db>,
    ) -> bool {
        // The innermost mapping involving either binding must pair both.
        for &(left, right) in bindings.locals.iter().rev() {
            if l == left || r == right {
                return l == left && r == right;
            }
        }
        false
    }

    fn effect_args_eq<'db>(
        bindings: &Bindings<'_, 'db>,
        left: Option<&[super::ty_check::ResolvedEffectArg<'db>]>,
        right: Option<&[super::ty_check::ResolvedEffectArg<'db>]>,
    ) -> bool {
        use super::ty_check::EffectArg;

        let (Some(left), Some(right)) = (left, right) else {
            return left.is_none() && right.is_none();
        };
        left.len() == right.len()
            && left.iter().zip(right).all(|(l, r)| {
                l.target == r.target
                    && l.key == r.key
                    && l.required_mut == r.required_mut
                    && l.key_kind == r.key_kind
                    && l.instantiated_key_ty == r.instantiated_key_ty
                    && l.provider_target_ty == r.provider_target_ty
                    && l.provider == r.provider
                    && match (l.arg, r.arg) {
                        (EffectArg::Binding(a), EffectArg::Binding(b)) => {
                            binding_eq(bindings, a, b)
                        }
                        // With captures are body-local and have no established mapping.
                        _ => false,
                    }
            })
    }

    fn local_len<'db>(typed: &TypedBody<'db>, expr: ExprId) -> Option<LocalBinding<'db>> {
        match typed.type_construct_lowering(expr)? {
            TypeConstructLowering::Array {
                len: TypeConstructArg::Local(binding),
            } => Some(*binding),
            _ => None,
        }
    }

    fn expr_eq<'db>(
        db: &'db dyn HirAnalysisDb,
        b1: crate::hir_def::Body<'db>,
        b2: crate::hir_def::Body<'db>,
        (typed1, typed2): (&TypedBody<'db>, &TypedBody<'db>),
        bindings: &mut Bindings<'_, 'db>,
        e1: ExprId,
        e2: ExprId,
    ) -> bool {
        let Some(d1) = b1.exprs(db).get(e1).and_then(|e| e.clone().to_opt()) else {
            return false;
        };
        let Some(d2) = b2.exprs(db).get(e2).and_then(|e| e.clone().to_opt()) else {
            return false;
        };
        use crate::hir_def::{ArithBinOp, BinOp, UnOp};

        let callable_eq = |bindings: &Bindings<'_, 'db>| {
            let (Some(c1), Some(c2)) = (typed1.callable_expr(e1), typed2.callable_expr(e2)) else {
                return false;
            };
            c1.trait_inst() == c2.trait_inst()
                && c1.callable_def() == c2.callable_def()
                && c1.generic_args() == c2.generic_args()
                && c1.effect_providers() == c2.effect_providers()
                && effect_args_eq(
                    bindings,
                    typed1.call_effect_args(e1),
                    typed2.call_effect_args(e2),
                )
        };
        let operator_eq = |bindings: &Bindings<'_, 'db>, intrinsic: bool| {
            let resolved = |ty: TyId<'db>| !ty.has_invalid(db) && !ty.has_var(db);
            if !resolved(typed1.expr_ty(db, e1)) || !resolved(typed2.expr_ty(db, e2)) {
                return false;
            }
            match (
                typed1.builtin_op(e1),
                typed2.builtin_op(e2),
                typed1.callable_expr(e1),
                typed2.callable_expr(e2),
            ) {
                (Some(a), Some(b), None, None) => a == b,
                (None, None, Some(c), Some(_)) => {
                    callable_eq(bindings)
                        && c.generic_args().iter().copied().all(resolved)
                        && c.trait_inst()
                            .is_some_and(|inst| inst.args(db).iter().copied().all(resolved))
                }
                (None, None, None, None) => intrinsic,
                _ => false,
            }
        };
        let operands_eq = |bindings: &mut Bindings<'_, 'db>, l1, r1, l2, r2| {
            expr_eq(db, b1, b2, (typed1, typed2), bindings, l1, l2)
                && expr_eq(db, b1, b2, (typed1, typed2), bindings, r1, r2)
        };
        match (d1, d2) {
            (Expr::Lit(l1), Expr::Lit(l2)) => l1 == l2,
            (Expr::Path(_), Expr::Path(_)) => {
                use crate::analysis::ty::ty_check::{ValuePathRef, canonical_size_equality_const};
                match (typed1.expr_binding(e1), typed2.expr_binding(e2)) {
                    (Some(l), Some(r)) => return binding_eq(bindings, l, r),
                    (None, None) => {}
                    _ => return false,
                }
                match (typed1.expr_const_ref(e1), typed2.expr_const_ref(e2)) {
                    (Some(x), Some(y)) => return x == y,
                    (None, None) => {}
                    _ => return false,
                }
                match (
                    typed1.type_construct_lowering(e1),
                    typed2.type_construct_lowering(e2),
                ) {
                    (
                        Some(TypeConstructLowering::Apply {
                            base: l,
                            args: xs,
                            formed_types: l_forms,
                            formed_alias_apps: l_apps,
                        }),
                        Some(TypeConstructLowering::Apply {
                            base: r,
                            args: ys,
                            formed_types: r_forms,
                            formed_alias_apps: r_apps,
                        }),
                    ) => {
                        use super::ty_check::TypeConstructor;
                        if xs.len() != ys.len()
                            || l_forms.len() != r_forms.len()
                            || l_apps.len() != r_apps.len()
                            || !l_apps
                                .iter()
                                .zip(r_apps)
                                .all(|(a, b)| a.alias == b.alias && a.args.len() == b.args.len())
                        {
                            return false;
                        }
                        // TypedBody specialization already folded the base and static arguments.
                        match (l, r) {
                            (TypeConstructor::Base(a), TypeConstructor::Base(b)) => {
                                bindings.constraints.push((*a, *b));
                            }
                            (TypeConstructor::Alias(a), TypeConstructor::Alias(b)) if a == b => {
                                // The handle is shared, but its template still names outer parameters.
                                use super::generic_defaults::{GenericDefault, generic_default};
                                let mut templates = a.formed_types(db).to_vec();
                                templates.extend(
                                    a.formed_alias_apps(db)
                                        .iter()
                                        .flat_map(|app| app.args.iter().copied()),
                                );
                                templates.push(a.alias_to(db).instantiate_identity());
                                for index in xs.len()..a.param_set.explicit_param_count(db) {
                                    if let Ok(Some(GenericDefault::Type {
                                        ty,
                                        formed_types,
                                        formed_alias_apps,
                                    })) = generic_default(db, a.alias.into(), index)
                                    {
                                        templates.push(ty.instantiate_identity());
                                        templates
                                            .extend(formed_types.clone().instantiate_identity());
                                        templates.extend(
                                            formed_alias_apps
                                                .clone()
                                                .instantiate_identity()
                                                .into_iter()
                                                .flat_map(|app| app.args),
                                        );
                                    }
                                }
                                for template in templates {
                                    bindings.constraints.push((
                                        bindings.captures.0.specialize(db, template),
                                        bindings.captures.1.specialize(db, template),
                                    ));
                                }
                            }
                            _ => return false,
                        }
                        for (&a, &b) in l_forms.iter().zip(r_forms) {
                            bindings.constraints.push((a, b));
                        }
                        for (a, b) in l_apps.iter().zip(r_apps) {
                            for (&x, &y) in a.args.iter().zip(&b.args) {
                                bindings.constraints.push((x, y));
                            }
                        }
                        return xs.iter().zip(ys).all(|(x, y)| match (x, y) {
                            (TypeConstructArg::Local(a), TypeConstructArg::Local(b)) => {
                                binding_eq(bindings, *a, *b)
                            }
                            (TypeConstructArg::Static(a), TypeConstructArg::Static(b)) => {
                                bindings.constraints.push((*a, *b));
                                true
                            }
                            _ => false,
                        });
                    }
                    (None, None) => {}
                    _ => return false,
                }
                match (typed1.value_path_ref(e1), typed2.value_path_ref(e2)) {
                    (Some(ValuePathRef::TypeConst(t1)), Some(ValuePathRef::TypeConst(t2))) => {
                        let norm = |b: crate::hir_def::Body<'db>, t: TyId<'db>| match t.data(db) {
                            TyData::ConstTy(c) => {
                                TyId::const_ty(db, canonical_size_equality_const(db, b.scope(), *c))
                            }
                            _ => t,
                        };
                        // TypedBody folding deliberately leaves TypeConst paths formal.
                        bindings.constraints.push((
                            bindings.captures.0.specialize(db, norm(b1, t1)),
                            bindings.captures.1.specialize(db, norm(b2, t2)),
                        ));
                        true
                    }
                    (Some(ValuePathRef::TypeValue(t1)), Some(ValuePathRef::TypeValue(t2))) => {
                        bindings.constraints.push((t1, t2));
                        true
                    }
                    (r1 @ Some(_), r2) => r1 == r2,
                    _ => false,
                }
            }
            (Expr::Field(x1, Partial::Present(f1)), Expr::Field(x2, Partial::Present(f2))) => {
                f1 == f2 && expr_eq(db, b1, b2, (typed1, typed2), bindings, x1, x2)
            }
            (Expr::Bin(l1, r1, op1), Expr::Bin(l2, r2, op2)) => {
                // Logical operations, ranges and direct place indexing do not
                // record a builtin or a trait call.
                let intrinsic = match op1 {
                    BinOp::Logical(_) | BinOp::Arith(ArithBinOp::Range) => true,
                    BinOp::Index => {
                        (typed1.is_place_entry(e1) && typed2.is_place_entry(e2))
                            || (typed1.expr_ty(db, l1).is_array(db)
                                && typed2.expr_ty(db, l2).is_array(db))
                    }
                    _ => false,
                };
                op1 == op2
                    && operator_eq(bindings, intrinsic)
                    && operands_eq(bindings, l1, r1, l2, r2)
            }
            (Expr::Un(x1, op1), Expr::Un(x2, op2)) => {
                op1 == op2
                    && operator_eq(
                        bindings,
                        matches!(op1, UnOp::Plus | UnOp::Mut | UnOp::Ref | UnOp::Deref),
                    )
                    && expr_eq(db, b1, b2, (typed1, typed2), bindings, x1, x2)
            }
            (Expr::If(c1, t1, el1), Expr::If(c2, t2, el2)) => {
                let start = bindings.locals.len();
                let equal = cond_eq(db, b1, b2, (typed1, typed2), bindings, c1, c2)
                    && expr_eq(db, b1, b2, (typed1, typed2), bindings, t1, t2);
                bindings.locals.truncate(start);
                equal
                    && match (el1, el2) {
                        (Some(a), Some(b)) => expr_eq(db, b1, b2, (typed1, typed2), bindings, a, b),
                        (None, None) => true,
                        _ => false,
                    }
            }
            (Expr::Cast(x1, _), Expr::Cast(x2, _)) => {
                let target = typed1.expr_ty(db, e1);
                !target.has_invalid(db)
                    && target == typed2.expr_ty(db, e2)
                    && expr_eq(db, b1, b2, (typed1, typed2), bindings, x1, x2)
            }
            (Expr::Block(s1, k1), Expr::Block(s2, k2)) => {
                if k1 != k2 || s1.len() != s2.len() {
                    return false;
                }
                let start = bindings.locals.len();
                let equal = s1.iter().zip(s2.iter()).all(|(&st1, &st2)| {
                    match (
                        b1.stmts(db).get(st1).and_then(|s| s.clone().to_opt()),
                        b2.stmts(db).get(st2).and_then(|s| s.clone().to_opt()),
                    ) {
                        (
                            Some(Stmt::Let(p1, t1, Some(x1), None)),
                            Some(Stmt::Let(p2, t2, Some(x2), None)),
                        ) => {
                            let ty = typed1.pat_ty(db, p1);
                            t1.is_some() == t2.is_some()
                                && !ty.has_invalid(db)
                                && ty == typed2.pat_ty(db, p2)
                                && expr_eq(db, b1, b2, (typed1, typed2), bindings, x1, x2)
                                && pat_eq(db, b1, b2, (typed1, typed2), bindings, p1, p2)
                        }
                        (Some(Stmt::While(c1, x1)), Some(Stmt::While(c2, x2))) => {
                            let start = bindings.locals.len();
                            let equal = cond_eq(db, b1, b2, (typed1, typed2), bindings, c1, c2)
                                && expr_eq(db, b1, b2, (typed1, typed2), bindings, x1, x2);
                            bindings.locals.truncate(start);
                            equal
                        }
                        (Some(Stmt::Break), Some(Stmt::Break))
                        | (Some(Stmt::Continue), Some(Stmt::Continue)) => true,
                        (Some(Stmt::Loop(x1)), Some(Stmt::Loop(x2)))
                        | (Some(Stmt::Expr(x1)), Some(Stmt::Expr(x2))) => {
                            expr_eq(db, b1, b2, (typed1, typed2), bindings, x1, x2)
                        }
                        _ => false,
                    }
                });
                bindings.locals.truncate(start);
                equal
            }
            // TypedBody does not retain each binding's resolved key. Even identical
            // written keys can select different providers across scopes.
            (Expr::With(..), Expr::With(..)) => false,
            (Expr::Assign(l1, r1), Expr::Assign(l2, r2)) => operands_eq(bindings, l1, r1, l2, r2),
            (Expr::AugAssign(l1, r1, op1), Expr::AugAssign(l2, r2, op2)) => {
                op1 == op2
                    && typed1.assigns_operator_result(e1) == typed2.assigns_operator_result(e2)
                    && operator_eq(bindings, false)
                    && operands_eq(bindings, l1, r1, l2, r2)
            }
            (Expr::Array(t1), Expr::Array(t2)) | (Expr::Tuple(t1), Expr::Tuple(t2)) => {
                t1.len() == t2.len()
                    && t1
                        .iter()
                        .zip(t2.iter())
                        .all(|(&x1, &x2)| expr_eq(db, b1, b2, (typed1, typed2), bindings, x1, x2))
            }
            (
                Expr::RecordInit(Partial::Present(_), xs),
                Expr::RecordInit(Partial::Present(_), ys),
            ) => {
                let ty = typed1.expr_ty(db, e1);
                !ty.has_invalid(db)
                    && ty == typed2.expr_ty(db, e2)
                    && typed1.record_init_lowering(e1).is_some()
                    && typed1.record_init_lowering(e1) == typed2.record_init_lowering(e2)
                    && xs.len() == ys.len()
                    && if xs.iter().all(|f| {
                        matches!(
                            b1.exprs(db).get(f.expr),
                            Some(Partial::Present(Expr::Lit(_)))
                        )
                    }) {
                        // Matching literals cannot observe a change in evaluation order.
                        fields_eq(
                            xs.iter().map(|f| Some((f.label_eagerly(db, b1)?, f.expr))),
                            ys.iter().map(|f| Some((f.label_eagerly(db, b2)?, f.expr))),
                            |x, y| expr_eq(db, b1, b2, (typed1, typed2), bindings, x, y),
                        )
                    } else {
                        xs.iter().zip(ys.iter()).all(|(x, y)| {
                            x.label_eagerly(db, b1)
                                .is_some_and(|label| Some(label) == y.label_eagerly(db, b2))
                                && expr_eq(db, b1, b2, (typed1, typed2), bindings, x.expr, y.expr)
                        })
                    }
            }
            (Expr::ArrayRep(v1, l1), Expr::ArrayRep(v2, l2)) => {
                expr_eq(db, b1, b2, (typed1, typed2), bindings, v1, v2)
                    && match (local_len(typed1, e1), local_len(typed2, e2)) {
                        (Some(l), Some(r)) => binding_eq(bindings, l, r),
                        (None, None) => l1.to_opt().zip(l2.to_opt()).is_some_and(|(a, b)| {
                            expr_bodies_structurally_equal(db, a, b, TyId::usize(db), bindings)
                        }),
                        _ => false,
                    }
            }
            (Expr::Call(_, a1), Expr::Call(_, a2))
            | (Expr::MethodCall(_, _, _, a1), Expr::MethodCall(_, _, _, a2)) => {
                callable_eq(bindings)
                    && a1.len() == a2.len()
                    && match (typed1.call_receiver(db, e1), typed2.call_receiver(db, e2)) {
                        (Some(x), Some(y)) => expr_eq(db, b1, b2, (typed1, typed2), bindings, x, y),
                        (None, None) => true,
                        _ => false,
                    }
                    && a1.iter().zip(a2.iter()).all(|(x1, x2)| {
                        expr_eq(db, b1, b2, (typed1, typed2), bindings, x1.expr, x2.expr)
                    })
            }
            (
                Expr::Match(sc1, Partial::Present(arms1)),
                Expr::Match(sc2, Partial::Present(arms2)),
            ) => {
                expr_eq(db, b1, b2, (typed1, typed2), bindings, sc1, sc2)
                    && arms1.len() == arms2.len()
                    && arms1.iter().zip(arms2.iter()).all(|(a1, a2)| {
                        let start = bindings.locals.len();
                        let equal = pat_eq(db, b1, b2, (typed1, typed2), bindings, a1.pat, a2.pat)
                            && expr_eq(db, b1, b2, (typed1, typed2), bindings, a1.body, a2.body);
                        bindings.locals.truncate(start);
                        equal
                    })
            }
            _ => false,
        }
    }

    expr_eq(
        db,
        b1,
        b2,
        (&typed1, &typed2),
        bindings,
        b1.expr(db),
        b2.expr(db),
    )
}

#[cfg(test)]
mod tests {
    use camino::Utf8PathBuf;

    use super::*;
    use crate::{
        analysis::ty::{
            trait_resolution::PredicateListId,
            ty_def::{ClosureCallKind, ClosureDef, PrimTy, TyBase},
        },
        hir_def::{CallableDef, Expr, Partial},
        test_db::{HirAnalysisTestDb, find_func},
    };

    #[test]
    fn unify_open_and_finalized_closure_captures() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("closure_captures.fe"),
            "fn f() { let _ = |x: u256| x }",
        );
        let (module, _) = db.top_mod(file);
        let body = find_func(&db, module, "f").body(&db).unwrap();
        let expr = body
            .exprs(&db)
            .iter()
            .find_map(|(expr, data)| {
                matches!(data, Partial::Present(Expr::Closure { .. })).then_some(expr)
            })
            .unwrap();
        let def = ClosureDef {
            body,
            expr,
            mode: None,
        };
        let closure = |captures, call_kind| {
            TyId::closure(
                &db,
                ClosureTy::new(
                    &db,
                    def,
                    Vec::new(),
                    captures,
                    call_kind,
                    Vec::new(),
                    TyId::unit(&db),
                    Vec::new(),
                ),
            )
        };
        let word = TyId::u256(&db);
        let boolean = TyId::bool(&db);
        let finalized = closure(vec![word, boolean], ClosureCallKind::Reusable);
        for finalized_first in [false, true] {
            let mut table = UnificationTable::new(&db);
            let gate = table.new_var(TyVarSort::General, &Kind::Star);
            let provisional = |captures| {
                closure(
                    captures,
                    ClosureCallKind::Inferred {
                        captures_open: Some(gate),
                        assumptions: PredicateListId::empty_list(&db),
                        reads: Vec::new(),
                        pending_disposal: Vec::new(),
                        requires_owned: false,
                    },
                )
            };
            let capture = table.new_var(TyVarSort::General, &Kind::Star);
            let mut unify = |open| {
                if finalized_first {
                    table.unify(finalized, open)
                } else {
                    table.unify(open, finalized)
                }
            };

            assert_eq!(unify(provisional(vec![capture])), Ok(()));
            assert_eq!(
                unify(provisional(vec![boolean])),
                Err(UnificationError::TypeMismatch)
            );
            assert_eq!(
                unify(provisional(vec![word, boolean, word])),
                Err(UnificationError::TypeMismatch)
            );
            assert_eq!(capture.fold_with(&db, &mut table), word);
            assert_eq!(gate.fold_with(&db, &mut table), gate);
        }
    }

    #[test]
    fn resolve_nested_variables_after_binding_and_rollback() {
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
        let mixed = TyId::tuple_with_elems(&db, &[closed, array, elem]);
        assert!(mixed.has_var(&db));
        assert_eq!(mixed.fold_with(&db, &mut table), mixed);

        let snapshot = table.snapshot();
        let resolved_array = TyId::array_with_len(&db, TyId::bool(&db), 3);
        table.unify(array, resolved_array).unwrap();
        let expected = TyId::tuple_with_elems(&db, &[closed, resolved_array, TyId::bool(&db)]);
        assert_eq!(mixed.fold_with(&db, &mut table), expected);
        assert_eq!(expected.fold_with(&db, &mut table), expected);

        table.rollback_to(snapshot);
        assert_eq!(mixed.fold_with(&db, &mut table), mixed);
        let resolved_array = TyId::array_with_len(&db, TyId::u256(&db), 5);
        table.unify(array, resolved_array).unwrap();
        assert_eq!(
            mixed.fold_with(&db, &mut table),
            TyId::tuple_with_elems(&db, &[closed, resolved_array, TyId::u256(&db)])
        );
    }

    #[test]
    fn freshen_nested_parameters_once_per_instantiation() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("freshen_nested.fe"),
            "fn f<T, const N: usize>() {}",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let params = CallableDef::Func(find_func(&db, module, "f")).params(&db);
        let array = TyId::app_structural(&db, TyId::array(&db, params[0]), params[1]);
        let closed = TyId::array_with_len(&db, TyId::u256(&db), 8);
        let mixed = TyId::tuple_with_elems(&db, &[closed, array, array]);
        let mut table = UnificationTable::new(&db);
        let first = table.instantiate_with_fresh_vars(mixed);
        let second = table.instantiate_with_fresh_vars(mixed);
        assert_eq!(table.len(), 4);
        assert_ne!(first, second);
        for instantiated in [first, second] {
            let elems = instantiated.generic_args(&db);
            assert_eq!(elems[0], closed);
            assert_eq!(elems[1], elems[2]);
            assert!(elems[1].has_var(&db));
            assert!(!instantiated.has_param(&db));
        }
        let resolved_array = TyId::array_with_len(&db, TyId::bool(&db), 3);
        let expected = TyId::tuple_with_elems(&db, &[closed, resolved_array, resolved_array]);
        table.unify(first, expected).unwrap();
        assert_eq!(first.fold_with(&db, &mut table), expected);
        assert_eq!(second.fold_with(&db, &mut table), second);
    }

    #[test]
    fn keep_const_and_type_universes_apart() {
        let db = HirAnalysisTestDb::default();
        let mut table = UnificationTable::new(&db);

        let usize_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));
        let four = TyId::const_ty(&db, ConstTyId::integer(&db, usize_ty, 4usize.into()));
        let const_var = TyId::const_ty_var(
            &db,
            usize_ty,
            TyVarSort::General,
            table.new_key(&Kind::Const, TyVarSort::General),
        );
        let ty_var = table.new_var(TyVarSort::General, &Kind::Star);

        // Normal type variables and constants never unify.
        assert!(table.unify(ty_var, four).is_err());
        assert!(table.unify(four, ty_var).is_err());
        assert!(table.unify(ty_var, const_var).is_err());
        assert!(table.unify(const_var, ty_var).is_err());
        assert!(table.unify(const_var, TyId::u256(&db)).is_err());
        assert!(table.unify(const_var, TyId::never(&db)).is_err());

        // Const variables still unify with constants of matching type.
        assert!(table.unify(const_var, four).is_ok());

        // HKT type-constructor variables (* -> *) never unify with const-slot
        // constructors (const usize -> *) such as String or [T; _].
        let hkt1 = table.new_var(TyVarSort::General, &Kind::abs(Kind::Star, Kind::Star));
        let arg = table.new_var(TyVarSort::General, &Kind::Star);
        let applied = TyId::app_structural(&db, hkt1, arg);
        let string4 = TyId::string_with_len(&db, 4);
        assert!(table.unify(applied, string4).is_err());

        let array4 = TyId::array_with_len(&db, TyId::u256(&db), 4);
        assert!(table.unify(applied, array4).is_err());
    }
}
