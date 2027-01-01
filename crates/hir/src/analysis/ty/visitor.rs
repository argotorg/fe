use common::indexmap::IndexSet;

use super::{
    adt_def::AdtDef,
    const_expr::ConstExpr,
    const_ty::{ConstCaptureEnv, ConstTyData, ConstTyId},
    trait_def::{ImplementorId, TraitInstId, TraitRefId},
    trait_resolution::{
        EitherNormalizeAnswer, NormalizeAnswer, NormalizeQuery, PredicateListId, ProjectionStep,
        SolverGoal, TraitGoalSolution, TraitSolverQuery,
    },
    ty_check::{
        ClosureInfo, EffectArg, EffectArgTarget, ExprProp, LocalBinding, ResolvedEffectArg,
    },
    ty_def::{
        AssocTy, ClosureTy, InvalidCause, PrimTy, TyBase, TyData, TyFlags, TyId, TyParam, TyVar,
    },
};
use crate::analysis::place::{Place, PlaceBase, PlaceProjection};
use crate::analysis::{
    HirAnalysisDb,
    semantic::{SemConstId, SemConstValue, SemanticInstanceKey, sem_const_ty},
};
use crate::hir_def::CallableDef;

pub trait TyVisitable<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized;
}

pub trait TyVisitor<'db> {
    fn db(&self) -> &'db dyn HirAnalysisDb;

    fn visit_ty(&mut self, ty: TyId<'db>) {
        walk_ty(self, ty)
    }

    #[allow(unused_variables)]
    fn visit_var(&mut self, var: &TyVar<'db>) {}

    #[allow(unused_variables)]
    fn visit_param(&mut self, ty_param: &TyParam<'db>) {}

    #[allow(unused_variables)]
    fn visit_assoc_ty(&mut self, assoc_ty: &AssocTy<'db>) {
        walk_assoc_ty(self, assoc_ty);
    }

    #[allow(unused_variables)]
    fn visit_const_param(&mut self, ty_param: &TyParam<'db>, const_ty_ty: TyId<'db>) {}

    fn visit_app(&mut self, abs: TyId<'db>, arg: TyId<'db>) {
        self.visit_ty(abs);
        self.visit_ty(arg);
    }

    #[allow(unused_variables)]
    fn visit_ty_base(&mut self, ty_base: &TyBase<'db>) {
        walk_ty_base(self, ty_base);
    }

    #[allow(unused_variables)]
    fn visit_invalid(&mut self, cause: &InvalidCause<'db>) {}

    #[allow(unused_variables)]
    fn visit_prim(&mut self, prim: &PrimTy) {}

    #[allow(unused_variables)]
    fn visit_adt(&mut self, adt: AdtDef<'db>) {}

    #[allow(unused_variables)]
    fn visit_contract(&mut self, contract: crate::hir_def::Contract<'db>) {}

    #[allow(unused_variables)]
    fn visit_func(&mut self, func: CallableDef<'db>) {}

    fn visit_closure(&mut self, closure: ClosureTy<'db>) {
        walk_closure_ty(self, closure);
    }

    #[allow(unused_variables)]
    fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
        walk_const_ty(self, const_ty)
    }
}

pub fn walk_ty<'db, V>(visitor: &mut V, ty: TyId<'db>)
where
    V: TyVisitor<'db> + ?Sized,
{
    match ty.data(visitor.db()) {
        TyData::TyVar(var) => visitor.visit_var(var),
        TyData::TyParam(param) => visitor.visit_param(param),
        TyData::AssocTy(assoc_ty) => visitor.visit_assoc_ty(assoc_ty),
        TyData::QualifiedTy(trait_inst) => {
            visitor.visit_ty(trait_inst.self_ty(visitor.db()));
            trait_inst.visit_with(visitor);
        }
        TyData::TyApp(abs, arg) => visitor.visit_app(*abs, *arg),
        TyData::TyBase(ty_con) => visitor.visit_ty_base(ty_con),
        TyData::ConstTy(const_ty) => visitor.visit_const_ty(const_ty),
        TyData::TypeEval(eval) => match eval.data(visitor.db()) {
            crate::analysis::ty::ty_def::TypeEvalData::Call {
                generic_args, args, ..
            } => {
                for &ty in generic_args {
                    visitor.visit_ty(ty);
                }
                for arg in args {
                    match arg {
                        crate::analysis::ty::ty_def::TypeEvalArg::Type(ty) => visitor.visit_ty(*ty),
                        crate::analysis::ty::ty_def::TypeEvalArg::Const(c) => {
                            visitor.visit_const_ty(c)
                        }
                    }
                }
            }
            crate::analysis::ty::ty_def::TypeEvalData::Expr { capture, .. } => {
                capture.visit_with(visitor);
            }
        },
        TyData::Never => {}
        TyData::Invalid(cause) => visitor.visit_invalid(cause),
    }
}

pub fn walk_ty_base<'db, V>(visitor: &mut V, ty_con: &TyBase<'db>)
where
    V: TyVisitor<'db> + ?Sized,
{
    match ty_con {
        TyBase::Prim(prim) => visitor.visit_prim(prim),
        TyBase::Adt(adt) => visitor.visit_adt(*adt),
        TyBase::Contract(c) => visitor.visit_contract(*c),
        TyBase::Func(func) => visitor.visit_func(*func),
        TyBase::Closure(closure) => visitor.visit_closure(*closure),
        TyBase::Shape(_) | TyBase::TraitFamily(_) | TyBase::TypeVal(_) => {}
    }
}

pub fn walk_closure_ty<'db, V>(visitor: &mut V, closure: ClosureTy<'db>)
where
    V: TyVisitor<'db> + ?Sized,
{
    closure.parent_args(visitor.db()).visit_with(visitor);
    closure.captures(visitor.db()).visit_with(visitor);
    for ty in closure.call_kind(visitor.db()).pending_types() {
        visitor.visit_ty(ty);
    }
    closure.params(visitor.db()).visit_with(visitor);
    closure.ret_ty(visitor.db()).visit_with(visitor);
    closure.effects(visitor.db()).visit_with(visitor);
}

pub fn walk_const_ty<'db, V>(visitor: &mut V, const_ty: &ConstTyId<'db>)
where
    V: TyVisitor<'db> + ?Sized,
{
    let db = visitor.db();
    visitor.visit_ty(const_ty.ty(db));
    match &const_ty.data(db) {
        ConstTyData::TyVar(var, _) => visitor.visit_var(var),
        ConstTyData::TyParam(param, ty) => visitor.visit_const_param(param, *ty),
        ConstTyData::Value(value) => walk_sem_const(visitor, value.value()),
        ConstTyData::Description(value) => walk_sem_const(visitor, *value),
        ConstTyData::Computation {
            description,
            source,
        } => {
            description.visit_with(visitor);
            source.visit_with(visitor);
        }
        ConstTyData::Invalid(..) => {}
        ConstTyData::Abstract(expr, _) => match expr.data(db) {
            ConstExpr::Invocation(invocation) => {
                invocation.key.visit_with(visitor);
                invocation.args.visit_with(visitor);
            }
            ConstExpr::ArithBinOp { lhs, rhs, .. } => {
                lhs.visit_with(visitor);
                rhs.visit_with(visitor);
            }
            ConstExpr::UnOp { expr, .. } => {
                expr.visit_with(visitor);
            }
            ConstExpr::Cast { expr, to } => {
                expr.visit_with(visitor);
                to.visit_with(visitor);
            }
            ConstExpr::Compare { lhs, rhs, .. } => {
                lhs.visit_with(visitor);
                rhs.visit_with(visitor);
            }
            ConstExpr::Select {
                cond,
                then,
                otherwise,
            } => {
                cond.visit_with(visitor);
                then.visit_with(visitor);
                otherwise.visit_with(visitor);
            }
            ConstExpr::ArrayRepeat { value, len } => {
                value.visit_with(visitor);
                len.visit_with(visitor);
            }
            ConstExpr::ArrayIndex { array, index } => {
                array.visit_with(visitor);
                index.visit_with(visitor);
            }
            ConstExpr::Field { value, .. } => value.visit_with(visitor),
            ConstExpr::TraitConst(assoc) => {
                assoc.visit_with(visitor);
            }
            ConstExpr::InherentConst(use_) => {
                use_.visit_with(visitor);
            }
        },
        ConstTyData::UnEvaluated { capture, .. } => capture.visit_with(visitor),
    }
}

impl<'db> TyVisitable<'db> for ConstCaptureEnv<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        if let Self::Bound(subst) = self {
            subst.values().visit_with(visitor);
        }
    }
}

fn walk_sem_const<'db, V>(visitor: &mut V, value: SemConstId<'db>)
where
    V: TyVisitor<'db> + ?Sized,
{
    let db = visitor.db();
    match value.value(db) {
        SemConstValue::Description(term) => visitor.visit_ty(TyId::const_ty(db, *term)),
        SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => {
            for child in elems.iter().copied() {
                visitor.visit_ty(sem_const_ty(db, child));
                walk_sem_const(visitor, child);
            }
        }
        SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => {
            for child in fields.iter().copied() {
                visitor.visit_ty(sem_const_ty(db, child));
                walk_sem_const(visitor, child);
            }
        }
        SemConstValue::Type(ty) => visitor.visit_ty(ty.represented),
        SemConstValue::Meta { ty, .. } => visitor.visit_ty(*ty),
        SemConstValue::Unit | SemConstValue::Scalar { .. } => {}
    }
}

pub fn walk_assoc_ty<'db, V>(visitor: &mut V, assoc_ty: &AssocTy<'db>)
where
    V: TyVisitor<'db> + ?Sized,
{
    assoc_ty.trait_.visit_with(visitor);
}

impl<'db> TyVisitable<'db> for TyId<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        visitor.visit_ty(*self)
    }
}

impl<'db, T> TyVisitable<'db> for Vec<T>
where
    T: TyVisitable<'db>,
{
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.iter().for_each(|ty| ty.visit_with(visitor))
    }
}

impl<'db, T> TyVisitable<'db> for &[T]
where
    T: TyVisitable<'db>,
{
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.iter().for_each(|ty| ty.visit_with(visitor))
    }
}

impl<'db, T> TyVisitable<'db> for IndexSet<T>
where
    T: TyVisitable<'db>,
{
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.iter().for_each(|ty| ty.visit_with(visitor))
    }
}

impl<'db> TyVisitable<'db> for SemanticInstanceKey<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        let db = visitor.db();
        if let super::ty_check::BodyOwner::AnonConstBody { expected, .. } = self.owner(db) {
            expected.visit_with(visitor);
        }
        self.subst(db).generic_args(db).visit_with(visitor);
        self.effect_providers(db).providers(db).visit_with(visitor);
        let env = self.impl_env(db);
        env.assumptions(db).visit_with(visitor);
        env.witnesses(db).visit_with(visitor);
        self.evidence(db).visit_with(visitor);
    }
}

impl<'db> TyVisitable<'db> for TraitRefId<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.args(visitor.db()).visit_with(visitor);
    }
}

impl<'db> TyVisitable<'db> for TraitInstId<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        let db = visitor.db();
        self.args(db).visit_with(visitor);
        for (_, ty) in self.assoc_type_bindings(db) {
            ty.visit_with(visitor);
        }
    }
}

impl<'db> TyVisitable<'db> for ImplementorId<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        let db = visitor.db();
        self.params(db).visit_with(visitor);
    }
}

impl<'db> TyVisitable<'db> for PredicateListId<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.list(visitor.db()).visit_with(visitor)
    }
}

impl<'db> TyVisitable<'db> for TraitSolverQuery<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.goal.visit_with(visitor);
        self.assumptions.visit_with(visitor);
    }
}

impl<'db> TyVisitable<'db> for NormalizeQuery<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.trait_ref.visit_with(visitor);
        self.assumptions.visit_with(visitor);
    }
}

impl<'db> TyVisitable<'db> for SolverGoal<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        match self {
            Self::Trait(query) => query.visit_with(visitor),
            Self::NormalizesTo(query) => query.visit_with(visitor),
            Self::NormalizeEither(left, right) => {
                left.visit_with(visitor);
                right.visit_with(visitor);
            }
        }
    }
}

impl<'db> TyVisitable<'db> for EitherNormalizeAnswer<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.answer.visit_with(visitor);
    }
}

impl<'db> TyVisitable<'db> for NormalizeAnswer<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        if let Self::Resolved { ty, .. } = self {
            ty.visit_with(visitor);
        }
    }
}

impl<'db> TyVisitable<'db> for ProjectionStep<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        if let Self::Resolved { ty, .. } = self {
            ty.visit_with(visitor);
        }
    }
}

impl<'db> TyVisitable<'db> for TraitGoalSolution<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.inst.visit_with(visitor);
        self.implementor.visit_with(visitor);
    }
}

impl<'db> TyVisitable<'db> for ExprProp<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.ty.visit_with(visitor);
        if let Some(shape) = &self.shape {
            shape.visit_with(visitor);
        }
    }
}

impl<'db> TyVisitable<'db> for ClosureInfo<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.params.visit_with(visitor);
        for capture in &self.captures {
            capture.binding.visit_with(visitor);
            capture.ty.visit_with(visitor);
        }
    }
}

impl<'db> TyVisitable<'db> for LocalBinding<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        match self {
            LocalBinding::Param { ty, .. } | LocalBinding::ParamPart { ty, .. } => {
                ty.visit_with(visitor)
            }
            LocalBinding::Local { .. } | LocalBinding::EffectParam { .. } => {}
        }
    }
}

impl<'db> TyVisitable<'db> for PlaceBase<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        match self {
            PlaceBase::Binding(binding) => binding.visit_with(visitor),
        }
    }
}

impl<'db> TyVisitable<'db> for Place<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        self.base.visit_with(visitor);
        for projection in &self.projections {
            projection.visit_with(visitor);
        }
    }
}

impl<'db> TyVisitable<'db> for PlaceProjection<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        match self {
            PlaceProjection::Deref { result_ty }
            | PlaceProjection::Field { result_ty, .. }
            | PlaceProjection::Index { result_ty, .. }
            | PlaceProjection::Entry { result_ty, .. } => result_ty.visit_with(visitor),
        }
    }
}

impl<'db> TyVisitable<'db> for EffectArg<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        match self {
            EffectArg::With(_) => {}
            EffectArg::Binding(binding) => binding.visit_with(visitor),
        }
    }
}

impl<'db> TyVisitable<'db> for ResolvedEffectArg<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: TyVisitor<'db> + ?Sized,
    {
        if let EffectArgTarget::Component { provider, .. } = &self.target {
            provider.visit_with(visitor);
        }
        self.arg.visit_with(visitor);
        if let Some(ty) = self.instantiated_key_ty {
            ty.visit_with(visitor);
        }
        if let Some(ty) = self.provider_target_ty {
            ty.visit_with(visitor);
        }
    }
}

/// Whether `v` mentions an effect provider's type parameter, which a call
/// binds only once its providers are resolved.
pub(crate) fn mentions_effect_provider<'db, V: TyVisitable<'db>>(
    db: &'db dyn HirAnalysisDb,
    v: V,
) -> bool {
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        found: bool,
    }
    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_param(&mut self, ty_param: &TyParam<'db>) {
            self.found |= ty_param.is_effect_provider();
        }
    }

    let mut finder = Finder { db, found: false };
    v.visit_with(&mut finder);
    finder.found
}

pub fn collect_flags<'db, V: TyVisitable<'db>>(db: &'db dyn HirAnalysisDb, v: V) -> TyFlags {
    struct Collector<'db> {
        db: &'db dyn HirAnalysisDb,
        flags: TyFlags,
    }
    impl<'db> TyVisitor<'db> for Collector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId) {
            let ty_flags = ty.flags(self.db);
            self.flags = self.flags.union(ty_flags);
        }
    }

    let mut collector = Collector {
        db,
        flags: TyFlags::empty(),
    };
    v.visit_with(&mut collector);

    collector.flags
}

pub(crate) fn has_lowering_cycle<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    has_invalid_cause_matching(db, ty, |cause| {
        matches!(cause, InvalidCause::TypeLoweringCycle)
    })
}

pub(crate) fn has_only_pending_errors<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    ty.has_pending(db)
        && !has_invalid_cause_matching(db, ty, |cause| {
            !matches!(cause, InvalidCause::PendingDependency(..))
        })
}

fn has_invalid_cause_matching<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    matches: fn(&InvalidCause<'db>) -> bool,
) -> bool {
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        seen: rustc_hash::FxHashSet<TyId<'db>>,
        found: bool,
        matches: fn(&InvalidCause<'db>) -> bool,
    }
    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if !self.found && ty.has_invalid(self.db) && self.seen.insert(ty) {
                walk_ty(self, ty);
            }
        }
        fn visit_invalid(&mut self, cause: &InvalidCause<'db>) {
            self.found |= (self.matches)(cause);
        }
    }
    let mut finder = Finder {
        db,
        seen: Default::default(),
        found: false,
        matches,
    };
    finder.visit_ty(ty);
    finder.found
}

/// A normalized projection can carry a more specific reason than the
/// surrounding application. Only descend into branches flagged as pending.
pub(crate) fn pending_reason<'db>(
    db: &'db dyn HirAnalysisDb,
    value: impl TyVisitable<'db>,
) -> Option<super::trait_resolution::PendingReason> {
    use super::trait_resolution::PendingReason;
    struct Collector<'db> {
        db: &'db dyn HirAnalysisDb,
        reason: Option<PendingReason>,
        seen: rustc_hash::FxHashSet<TyId<'db>>,
    }
    impl<'db> TyVisitor<'db> for Collector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if ty.has_pending(self.db)
                && self.reason != Some(PendingReason::Derive)
                && self.seen.insert(ty)
            {
                if let TyData::TyBase(TyBase::Adt(_)) = ty.data(self.db)
                    && let Some(super::ty_def::KindUnifyError::Pending(reason)) =
                        ty.kind(self.db).domain_error()
                {
                    reason.record(&mut self.reason);
                }
                walk_ty(self, ty);
            }
        }
        fn visit_invalid(&mut self, cause: &InvalidCause<'db>) {
            if let InvalidCause::PendingDependency(reason, _) = cause {
                reason.record(&mut self.reason);
            }
        }
    }
    let mut collector = Collector {
        db,
        reason: None,
        seen: Default::default(),
    };
    value.visit_with(&mut collector);
    collector.reason
}
