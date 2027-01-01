use std::hash::Hash;

use crate::hir_def::scope_graph::ScopeId;
use common::indexmap::{IndexMap, IndexSet};

use super::{
    trait_def::{ImplementorId, TraitInstId, TraitRefId},
    trait_resolution::{
        EitherNormalizeAnswer, NormalizeAnswer, NormalizeQuery, PredicateListId, ProjectionStep,
        SolverGoal, TraitGoalSolution, TraitSolverQuery,
    },
    ty_check::{
        ClosureCapture, ClosureInfo, EffectArg, EffectArgTarget, ExprProp, LocalBinding,
        ResolvedEffectArg,
    },
    ty_def::{ClosureCallKind, ClosureTy, PendingCaptureRead, TyBase as TyBaseData, TyData, TyId},
    visitor::TyVisitable,
};
use crate::analysis::{
    HirAnalysisDb,
    place::{Place, PlaceBase, PlaceProjection},
    semantic::{
        EffectProviderSubst, GenericSubst, ImplEnv, SemConstId, SemConstValue, SemanticInstanceKey,
        sem_const_from_ty,
    },
    ty::const_expr::{ConstExpr, ConstExprId, ConstInvocation},
    ty::const_ty::{ConstCaptureEnv, ConstTyData, ConstTyId, const_ty_from_sem_const},
};

pub trait TyFoldable<'db>
where
    Self: Sized + TyVisitable<'db>,
{
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>;

    fn fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        self.super_fold_with(db, folder)
    }
}

pub trait TyFolder<'db> {
    fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db>;

    fn fold_scope(&mut self, scope: ScopeId<'db>) -> ScopeId<'db> {
        scope
    }

    fn fold_const_context_key(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        key: SemanticInstanceKey<'db>,
    ) -> SemanticInstanceKey<'db>
    where
        Self: Sized,
    {
        key.fold_with(db, self)
    }

    fn fold_const_capture(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        capture: &ConstCaptureEnv<'db>,
    ) -> ConstCaptureEnv<'db>
    where
        Self: Sized,
    {
        capture.fold_ranges(db, self)
    }

    /// The assumptions a const use or instance is solved under. They only
    /// decide how evaluation finds the constant, not what it depends on.
    fn fold_const_env(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
    ) -> PredicateListId<'db>
    where
        Self: Sized,
    {
        assumptions.fold_with(db, self)
    }

    fn fold_ty_app(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        abs: TyId<'db>,
        arg: TyId<'db>,
    ) -> TyId<'db> {
        TyId::app_structural(db, abs, arg)
    }
}

impl<'db> TyFoldable<'db> for TyId<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        use TyData::*;

        match self.data(db) {
            TyApp(abs, arg) => {
                let abs = folder.fold_ty(db, *abs);
                let arg = folder.fold_ty(db, *arg);

                folder.fold_ty_app(db, abs, arg)
            }

            ConstTy(cty) => {
                use ConstTyData::*;
                let cty_data = match cty.data(db) {
                    TyVar(var, ty) => {
                        let ty = folder.fold_ty(db, *ty);
                        TyVar(var.clone(), ty)
                    }
                    TyParam(param, ty) => {
                        let ty = folder.fold_ty(db, *ty);
                        TyParam(param.clone(), ty)
                    }
                    Value(value) => {
                        const_ty_from_sem_const(db, fold_sem_const(db, folder, value.value()))
                            .data(db)
                            .clone()
                    }
                    Description(value) => {
                        const_ty_from_sem_const(db, fold_sem_const(db, folder, *value))
                            .data(db)
                            .clone()
                    }
                    Computation {
                        description,
                        source,
                    } => Computation {
                        description: Box::new(description.as_ref().clone().fold_with(db, folder)),
                        source: folder.fold_const_context_key(db, *source),
                    },
                    Invalid(ty) => Invalid(folder.fold_ty(db, *ty)),
                    Abstract(expr, ty) => {
                        let ty = folder.fold_ty(db, *ty);
                        let expr = fold_const_expr_id(db, folder, *expr);
                        Abstract(expr, ty)
                    }
                    UnEvaluated {
                        body,
                        ty,
                        template_ty,
                        const_def,
                        capture,
                        policy,
                    } => {
                        let ty = ty.map(|t| folder.fold_ty(db, t));
                        let capture = folder.fold_const_capture(db, capture);
                        UnEvaluated {
                            body: *body,
                            ty,
                            template_ty: *template_ty,
                            const_def: *const_def,
                            capture,
                            policy: *policy,
                        }
                    }
                };

                let const_ty = ConstTyId::new(db, cty_data);
                TyId::const_ty(db, const_ty)
            }

            AssocTy(assoc) => {
                let folded_trait = assoc.trait_.fold_with(db, folder);
                let folded = TyId::assoc_ty(db, folded_trait, assoc.name);
                match assoc.mode {
                    Some(mode) => folded.with_shape_mode(db, mode),
                    None => folded,
                }
            }

            QualifiedTy(trait_inst) => {
                let folded_trait = trait_inst.fold_with(db, folder);
                TyId::qualified_ty(db, folded_trait)
            }

            TyBase(TyBaseData::Closure(closure)) => {
                let mut fold_tys = |tys: &Vec<TyId<'db>>| -> Vec<TyId<'db>> {
                    tys.iter().map(|&ty| folder.fold_ty(db, ty)).collect()
                };
                let parent_args = fold_tys(closure.parent_args(db));
                let captures = fold_tys(closure.captures(db));
                let call_kind = match closure.call_kind(db) {
                    ClosureCallKind::Inferred {
                        captures_open,
                        assumptions,
                        reads,
                        pending_disposal,
                        requires_owned,
                    } => ClosureCallKind::Inferred {
                        captures_open: captures_open.map(|ty| folder.fold_ty(db, ty)),
                        assumptions: *assumptions,
                        reads: reads
                            .iter()
                            .map(|read| PendingCaptureRead {
                                site: read.site,
                                ty: folder.fold_ty(db, read.ty),
                                shape: read.shape.map(|shape| folder.fold_ty(db, shape)),
                                copy: read.copy,
                            })
                            .collect(),
                        pending_disposal: pending_disposal.clone(),
                        requires_owned: *requires_owned,
                    },
                    kind => kind.clone(),
                };
                let params = closure.params(db).clone().fold_with(db, folder);
                let ret_ty = folder.fold_ty(db, closure.ret_ty(db));
                let effects = closure.effects(db).clone().fold_with(db, folder);
                TyId::closure(
                    db,
                    ClosureTy::new(
                        db,
                        closure.def(db),
                        parent_args,
                        captures,
                        call_kind,
                        params,
                        ret_ty,
                        effects,
                    ),
                )
            }

            TyData::TypeEval(eval) => {
                use crate::analysis::ty::ty_def::{TypeEvalArg, TypeEvalData, TypeEvalId};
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
                            .map(|&ty| folder.fold_ty(db, ty))
                            .collect(),
                        args: args
                            .iter()
                            .map(|arg| match arg {
                                TypeEvalArg::Type(ty) => TypeEvalArg::Type(folder.fold_ty(db, *ty)),
                                TypeEvalArg::Const(c) => {
                                    let folded = folder.fold_ty(db, TyId::const_ty(db, *c));
                                    match folded.data(db) {
                                        TyData::ConstTy(c) => TypeEvalArg::Const(*c),
                                        _ => TypeEvalArg::Const(ConstTyId::new(
                                            db,
                                            ConstTyData::Invalid(folded),
                                        )),
                                    }
                                }
                            })
                            .collect(),
                    },
                    TypeEvalData::Expr { body, capture } => TypeEvalData::Expr {
                        body: *body,
                        capture: folder.fold_const_capture(db, capture),
                    },
                };
                TyId::new(
                    db,
                    TyData::TypeEval(TypeEvalId::new(db, data, kind, eval.profile(db))),
                )
            }
            TyVar(_) | TyParam(_) | TyBase(_) | Never | Invalid(_) => self,
        }
    }

    fn fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        folder.fold_ty(db, self)
    }
}

fn fold_sem_const<'db, F>(
    db: &'db dyn HirAnalysisDb,
    folder: &mut F,
    value: SemConstId<'db>,
) -> SemConstId<'db>
where
    F: TyFolder<'db>,
{
    if let &SemConstValue::Description(term) = value.value(db) {
        let folded = folder.fold_ty(db, TyId::const_ty(db, term));
        let TyData::ConstTy(term) = folded.data(db) else {
            unreachable!("folding a dependent description lost its constant representation")
        };
        return sem_const_from_ty(db, folded)
            .unwrap_or_else(|| SemConstId::new(db, SemConstValue::Description(*term)));
    }
    let value = match value.value(db) {
        SemConstValue::Unit => SemConstValue::Unit,
        SemConstValue::Type(ty) => SemConstValue::Type(ty.map(|inner| folder.fold_ty(db, inner))),
        SemConstValue::Meta { ty, value } => SemConstValue::Meta {
            ty: folder.fold_ty(db, *ty),
            value: value.clone(),
        },
        SemConstValue::Scalar { ty, value } => SemConstValue::Scalar {
            ty: folder.fold_ty(db, *ty),
            value: value.clone(),
        },
        SemConstValue::Description(..) => unreachable!(),
        SemConstValue::Tuple { ty, elems } => SemConstValue::Tuple {
            ty: folder.fold_ty(db, *ty),
            elems: elems
                .iter()
                .copied()
                .map(|elem| fold_sem_const(db, folder, elem))
                .collect(),
        },
        SemConstValue::Struct { ty, fields } => SemConstValue::Struct {
            ty: folder.fold_ty(db, *ty),
            fields: fields
                .iter()
                .copied()
                .map(|field| fold_sem_const(db, folder, field))
                .collect(),
        },
        SemConstValue::Array { ty, elems } => SemConstValue::Array {
            ty: folder.fold_ty(db, *ty),
            elems: elems
                .iter()
                .copied()
                .map(|elem| fold_sem_const(db, folder, elem))
                .collect(),
        },
        SemConstValue::Enum {
            ty,
            variant,
            fields,
        } => SemConstValue::Enum {
            ty: folder.fold_ty(db, *ty),
            variant: *variant,
            fields: fields
                .iter()
                .copied()
                .map(|field| fold_sem_const(db, folder, field))
                .collect(),
        },
    };
    SemConstId::new(db, value)
}

impl<'db> TyFoldable<'db> for SemanticInstanceKey<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        let owner = match self.owner(db) {
            super::ty_check::BodyOwner::AnonConstBody { body, expected } => {
                super::ty_check::BodyOwner::AnonConstBody {
                    body,
                    expected: expected.fold_with(db, folder),
                }
            }
            owner => owner,
        };
        let env = self.impl_env(db);
        Self::of(
            db,
            owner,
            GenericSubst::new(
                db,
                self.subst(db)
                    .mapping(db)
                    .as_ref()
                    .map(|mapping| mapping.map_values(|value| value.fold_with(db, folder))),
            ),
            EffectProviderSubst::new(
                db,
                self.effect_providers(db)
                    .providers(db)
                    .clone()
                    .fold_with(db, folder),
                self.effect_providers(db).param_spaces(db).clone(),
            ),
            ImplEnv::new(
                db,
                folder.fold_scope(env.normalization_scope(db)),
                folder.fold_const_env(db, env.assumptions(db)),
                env.witnesses(db).clone().fold_with(db, folder),
            ),
            self.evidence(db).fold_with(db, folder),
        )
    }
}

fn fold_const_expr_id<'db, F>(
    db: &'db dyn HirAnalysisDb,
    folder: &mut F,
    expr: ConstExprId<'db>,
) -> ConstExprId<'db>
where
    F: TyFolder<'db>,
{
    match expr.data(db) {
        ConstExpr::Invocation(invocation) => ConstExprId::new(
            db,
            ConstExpr::Invocation(ConstInvocation {
                key: invocation.key.fold_with(db, folder),
                args: invocation.args.clone().fold_with(db, folder),
            }),
        ),
        ConstExpr::ArithBinOp { op, lhs, rhs } => {
            let lhs = folder.fold_ty(db, *lhs);
            let rhs = folder.fold_ty(db, *rhs);
            ConstExprId::new(db, ConstExpr::ArithBinOp { op: *op, lhs, rhs })
        }
        ConstExpr::UnOp { op, expr } => {
            let expr = folder.fold_ty(db, *expr);
            ConstExprId::new(db, ConstExpr::UnOp { op: *op, expr })
        }
        ConstExpr::Cast { expr, to } => {
            let expr = folder.fold_ty(db, *expr);
            let to = folder.fold_ty(db, *to);
            ConstExprId::new(db, ConstExpr::Cast { expr, to })
        }
        ConstExpr::Compare { op, lhs, rhs } => ConstExprId::new(
            db,
            ConstExpr::Compare {
                op: *op,
                lhs: folder.fold_ty(db, *lhs),
                rhs: folder.fold_ty(db, *rhs),
            },
        ),
        ConstExpr::Select {
            cond,
            then,
            otherwise,
        } => ConstExprId::new(
            db,
            ConstExpr::Select {
                cond: folder.fold_ty(db, *cond),
                then: folder.fold_ty(db, *then),
                otherwise: folder.fold_ty(db, *otherwise),
            },
        ),
        ConstExpr::ArrayRepeat { value, len } => ConstExprId::new(
            db,
            ConstExpr::ArrayRepeat {
                value: folder.fold_ty(db, *value),
                len: folder.fold_ty(db, *len),
            },
        ),
        ConstExpr::ArrayIndex { array, index } => ConstExprId::new(
            db,
            ConstExpr::ArrayIndex {
                array: folder.fold_ty(db, *array),
                index: folder.fold_ty(db, *index),
            },
        ),
        ConstExpr::Field { value, index } => ConstExprId::new(
            db,
            ConstExpr::Field {
                value: folder.fold_ty(db, *value),
                index: *index,
            },
        ),
        ConstExpr::TraitConst(assoc) => {
            let assoc = assoc.fold_with(db, folder);
            ConstExprId::new(db, ConstExpr::TraitConst(assoc))
        }
        ConstExpr::InherentConst(use_) => {
            let use_ = use_.fold_with(db, folder);
            ConstExprId::new(db, ConstExpr::InherentConst(use_))
        }
    }
}

impl<'db, T> TyFoldable<'db> for Vec<T>
where
    T: TyFoldable<'db>,
{
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        self.into_iter()
            .map(|inner| inner.fold_with(db, folder))
            .collect()
    }
}

impl<'db, T> TyFoldable<'db> for IndexSet<T>
where
    T: TyFoldable<'db> + Hash + Eq,
{
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        self.into_iter()
            .map(|ty| ty.fold_with(db, folder))
            .collect()
    }
}

impl<'db> TyFoldable<'db> for TraitRefId<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        TraitRefId::new(
            db,
            self.def(db),
            self.args(db)
                .iter()
                .map(|ty| ty.fold_with(db, folder))
                .collect::<Vec<_>>(),
        )
    }
}

impl<'db> TyFoldable<'db> for TraitInstId<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        let def = self.def(db);
        let args = self
            .args(db)
            .iter()
            .map(|ty| ty.fold_with(db, folder))
            .collect::<Vec<_>>();

        let assoc_type_bindings: IndexMap<_, _> = self
            .assoc_type_bindings(db)
            .iter()
            .map(|(name, ty)| (*name, ty.fold_with(db, folder)))
            .collect();

        TraitInstId::new(db, def, args, assoc_type_bindings, self.mode(db))
    }
}

impl<'db> TyFoldable<'db> for ImplementorId<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        let trait_inst = self.trait_(db).fold_with(db, folder);
        let params = self
            .params(db)
            .iter()
            .map(|ty| ty.fold_with(db, folder))
            .collect::<Vec<_>>();
        let origin = self.origin(db);

        let types = self
            .types(db)
            .iter()
            .map(|(ident, ty)| (*ident, ty.fold_with(db, folder)))
            .collect::<IndexMap<_, _>>();

        ImplementorId::new(db, trait_inst, params, types, origin)
    }
}

impl<'db> TyFoldable<'db> for PredicateListId<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        let predicates = self
            .list(db)
            .iter()
            .map(|pred| pred.fold_with(db, folder))
            .collect::<Vec<_>>();

        Self::new(db, predicates)
    }
}

impl<'db> TyFoldable<'db> for TraitSolverQuery<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            goal: self.goal.fold_with(db, folder),
            assumptions: self.assumptions.fold_with(db, folder),
            require_impl: self.require_impl,
        }
    }
}

impl<'db> TyFoldable<'db> for NormalizeQuery<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            trait_ref: self.trait_ref.fold_with(db, folder),
            name: self.name,
            mode: self.mode,
            scope: self.scope,
            assumptions: self.assumptions.fold_with(db, folder),
            resolve_impls: self.resolve_impls,
        }
    }
}

impl<'db> TyFoldable<'db> for SolverGoal<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            Self::Trait(query) => Self::Trait(query.fold_with(db, folder)),
            Self::NormalizesTo(query) => Self::NormalizesTo(query.fold_with(db, folder)),
            Self::NormalizeEither(left, right) => {
                Self::NormalizeEither(left.fold_with(db, folder), right.fold_with(db, folder))
            }
        }
    }
}

impl<'db> TyFoldable<'db> for EitherNormalizeAnswer<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            side: self.side,
            answer: self.answer.fold_with(db, folder),
        }
    }
}

impl<'db> TyFoldable<'db> for NormalizeAnswer<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            Self::Resolved { ty, source } => Self::Resolved {
                ty: ty.fold_with(db, folder),
                source,
            },
            Self::BindsQueryVar => Self::BindsQueryVar,
        }
    }
}

impl<'db> TyFoldable<'db> for ProjectionStep<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            Self::Resolved { ty, origin } => Self::Resolved {
                ty: ty.fold_with(db, folder),
                origin,
            },
            Self::Unresolved => Self::Unresolved,
            Self::Limit => Self::Limit,
        }
    }
}

impl<'db> TyFoldable<'db> for TraitGoalSolution<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            inst: self.inst.fold_with(db, folder),
            implementor: self.implementor.fold_with(db, folder),
        }
    }
}

impl<'db> TyFoldable<'db> for LocalBinding<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            LocalBinding::Local { .. } | LocalBinding::EffectParam { .. } => self,
            LocalBinding::Param {
                site,
                idx,
                mode,
                ty,
                is_mut,
            } => LocalBinding::Param {
                site,
                idx,
                mode,
                ty: ty.fold_with(db, folder),
                is_mut,
            },
            LocalBinding::ParamPart {
                site,
                idx,
                part,
                access,
                ty,
            } => LocalBinding::ParamPart {
                site,
                idx,
                part,
                access,
                ty: ty.fold_with(db, folder),
            },
        }
    }
}

impl<'db> TyFoldable<'db> for ClosureInfo<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        Self {
            params: self.params.fold_with(db, folder),
            captures: self
                .captures
                .into_iter()
                .map(|capture| ClosureCapture {
                    binding: capture.binding.fold_with(db, folder),
                    ty: capture.ty.fold_with(db, folder),
                })
                .collect(),
        }
    }
}

impl<'db> TyFoldable<'db> for ExprProp<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        let ty = self.ty.fold_with(db, folder);
        let binding = self.binding.map(|binding| binding.fold_with(db, folder));
        let shape = self.shape.map(|shape| shape.fold_with(db, folder));
        Self {
            ty,
            binding,
            shape,
            ..self
        }
    }
}

impl<'db> TyFoldable<'db> for Place<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        let base = self.base.fold_with(db, folder);
        let projections = self
            .projections
            .into_iter()
            .map(|projection| projection.fold_with(db, folder))
            .collect();
        Self { base, projections }
    }
}

impl<'db> TyFoldable<'db> for PlaceProjection<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            PlaceProjection::Deref { result_ty } => PlaceProjection::Deref {
                result_ty: result_ty.fold_with(db, folder),
            },
            PlaceProjection::Field { index, result_ty } => PlaceProjection::Field {
                index,
                result_ty: result_ty.fold_with(db, folder),
            },
            PlaceProjection::Index {
                index_expr,
                result_ty,
            } => PlaceProjection::Index {
                index_expr,
                result_ty: result_ty.fold_with(db, folder),
            },
            PlaceProjection::Entry {
                key_expr,
                result_ty,
            } => PlaceProjection::Entry {
                key_expr,
                result_ty: result_ty.fold_with(db, folder),
            },
        }
    }
}

impl<'db> TyFoldable<'db> for PlaceBase<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            PlaceBase::Binding(binding) => PlaceBase::Binding(binding.fold_with(db, folder)),
        }
    }
}

impl<'db> TyFoldable<'db> for EffectArg<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        match self {
            EffectArg::With(_) => self,
            EffectArg::Binding(binding) => EffectArg::Binding(binding.fold_with(db, folder)),
        }
    }
}

impl<'db> TyFoldable<'db> for ResolvedEffectArg<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: TyFolder<'db>,
    {
        let target = match self.target {
            EffectArgTarget::Component { path, provider } => EffectArgTarget::Component {
                path,
                provider: provider.fold_with(db, folder),
            },
            target @ (EffectArgTarget::Declared(_) | EffectArgTarget::Forwarded { .. }) => target,
        };
        Self {
            target,
            arg: self.arg.fold_with(db, folder),
            instantiated_key_ty: self.instantiated_key_ty.map(|ty| ty.fold_with(db, folder)),
            provider_target_ty: self.provider_target_ty.map(|ty| ty.fold_with(db, folder)),
            ..self
        }
    }
}
