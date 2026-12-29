use crate::core::hir_def::{
    Body, CallableDef, Expr, GenericArg, GenericArgListId, GenericParam, GenericParamOwner,
    GenericParamView, IdentId, ItemKind, KindBound as HirKindBound, Partial, PathId, Stmt,
    TypeAlias as HirTypeAlias, TypeBound, TypeId as HirTyId, TypeKind as HirTyKind, TypeMode,
    scope_graph::ScopeId,
};
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;
use smallvec::smallvec;

use super::{
    assoc_const::{AssocConstUse, InherentConstUse},
    const_ty::{
        ConstBodyLowering, ConstCaptureEnv, ConstTyData, ConstTyId, LoweringContext,
        UnevaluatedConstPolicy, const_ty_from_sem_const,
    },
    family_fault::{
        FamilyFault, family_faults, first_invalid_const_param, first_non_plain_const_param,
    },
    generic_defaults::{DefaultApplication, tuple_as_shape},
    normalize::normalize_ty,
    provider::AddressSpace,
    shape::lower_shape_list,
    trait_def::{AssocBinding, TraitInstId},
    trait_lower::{TraitRefParts, lower_trait_ref_parts},
    trait_resolution::{
        PredicateListId,
        constraint::{
            collect_candidate_constraints, collect_constraints, collect_func_decl_constraints,
        },
    },
    ty_def::{
        ArgumentFailureOrigin, FamilyCon, InvalidCause, Kind, KindSubst, ShapeMode, TyBase, TyData,
        TyFlags, TyId, TyParam,
    },
    visitor::TyVisitor,
};
use crate::analysis::name_resolution::{
    NameDomain, NameResKind, PathRes, TypePosition, path_resolver::PathResolutionResult,
    resolve_ident_to_bucket, resolve_path, resolve_path_with_minter, resolve_type_path_definition,
    resolve_type_position_path_with_minter, resolve_valid_trait_path,
    traits_in_scope::declared_super_traits,
};
use crate::analysis::{
    HirAnalysisDb,
    semantic::{VariantIndex, enum_const},
    ty::binder::Binder,
};

/// Lowers the given HirTy to `TyId`.
pub fn lower_hir_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> TyId<'db> {
    lower_hir_ty_with_evidence(db, ty, scope, assumptions).0
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = lower_hir_ty_with_evidence_cycle_initial,
    cycle_fn = lower_hir_ty_with_evidence_cycle_fn
)]
pub(crate) fn lower_hir_ty_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let lowering_cx = LoweringContext::new();
    let ty = lower_hir_ty_impl(db, ty, scope, assumptions, &lowering_cx);
    (ty, lowering_cx.observations())
}

#[salsa::tracked(
    returns(ref),
    cycle_initial = lower_const_body_type_cycle_initial,
    cycle_fn = lower_const_body_type_cycle_fn
)]
pub(super) fn lower_const_body_type<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    Vec<TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let lowering_cx = LoweringContext::new().recording_const_dependencies();
    let ty = lower_hir_ty_impl(db, ty, scope, assumptions, &lowering_cx);
    (
        ty,
        lowering_cx.take_const_dependencies(),
        lowering_cx.observations(),
    )
}

fn lower_const_body_type_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _ty: HirTyId<'db>,
    _scope: ScopeId<'db>,
    _assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    Vec<TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        TyId::invalid(db, InvalidCause::TypeLoweringCycle),
        Vec::new(),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn lower_const_body_type_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        TyId<'db>,
        Vec<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        TyId<'db>,
        Vec<TyId<'db>>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _ty: HirTyId<'db>,
    _scope: ScopeId<'db>,
    _assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    Vec<TyId<'db>>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.2 = last.2.union(db, value.2);
    value
}

fn lower_hir_ty_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> TyId<'db> {
    let lower_child =
        |child_ty, _slot| lower_opt_hir_ty_impl(db, child_ty, scope, assumptions, lowering_cx);

    let lowered = match ty.data(db) {
        HirTyKind::Ptr(pointee) => TyId::ptr_to(db, lower_child(*pointee, 0)),

        HirTyKind::Mode(TypeMode::Own, inner) => lower_child(*inner, 0),
        HirTyKind::Mode(TypeMode::Mut | TypeMode::MaybeMut | TypeMode::Ref, _) => {
            TyId::invalid(db, InvalidCause::ModeNotType)
        }

        HirTyKind::Path(path) => lower_path_impl(
            db,
            scope,
            *path,
            assumptions,
            TypePosition::Type,
            lowering_cx,
        ),

        HirTyKind::TraitFamily(reference) => {
            lower_trait_family(db, *reference, scope, assumptions, lowering_cx)
        }

        HirTyKind::Tuple(tuple_id) => {
            let elems = tuple_id.data(db);
            let len = elems.len();
            let tuple = TyId::tuple(db, len);
            elems.iter().enumerate().fold(tuple, |acc, (idx, &elem)| {
                let elem_ty = lower_child(elem, idx);
                if elem_ty.is_const_ty(db) {
                    return TyId::invalid(db, InvalidCause::NormalTypeExpected { given: elem_ty });
                }
                if !elem_ty.is_star_kind(db) {
                    return TyId::invalid(db, InvalidCause::NotFullyApplied);
                }

                TyId::app(db, acc, elem_ty)
            })
        }

        HirTyKind::Array(hir_elem_ty, len) => {
            let elem_ty = lower_child(*hir_elem_ty, 0);
            let len_ty = lower_opt_const_body(db, *len, scope, assumptions, lowering_cx);
            let array = TyId::array(db, elem_ty);
            lowering_cx.record_const_dependencies(|out| {
                let expected = array.applicable_ty(db).and_then(|param| param.const_ty);
                out.push(TyId::const_ty(
                    db,
                    expected.map_or(len_ty, |ty| len_ty.with_ty(db, ty)),
                ));
            });
            let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
            let ty = TyId::app_with_observations(db, array, TyId::const_ty(db, len_ty), &mut obs);
            lowering_cx.record_observations(db, obs);
            ty
        }

        HirTyKind::Expr(body, generic_args) => {
            let (base, mut obs) =
                lower_type_expr_body_with_evidence(db, *body, lowering_cx.const_bodies());
            let result = if generic_args.data(db).is_empty() {
                base
            } else {
                let args = lower_generic_arg_list(
                    db,
                    *generic_args,
                    None,
                    scope,
                    assumptions,
                    lowering_cx,
                );
                // An applied neutral needs its constructor kind before foldl.
                // Keep unapplied structural scans independent of call resolution.
                let base = if lowering_cx.const_bodies() == ConstBodyLowering::Deferred
                    && let TyData::TypeEval(eval) = base.data(db)
                    && let Some(body) = body.to_opt()
                    && let Some(kind) = infer_type_expr_expected_ty(db, body).is_type_val(db)
                {
                    TyId::type_eval_with_profile(db, eval.data(db).clone(), kind, eval.profile(db))
                } else {
                    base
                };
                TyId::foldl_with_observations(db, base, &args, &mut obs)
            };
            lowering_cx.record_observations(db, obs);
            result
        }

        HirTyKind::Never => TyId::never(db),
    };
    // A `#[view]` type exists only behind accesses, never inside a value.
    match lowered.view_part(db) {
        Some(view) if !lowered.has_invalid(db) => {
            TyId::invalid(db, InvalidCause::ViewPart { view })
        }
        _ => lowered,
    }
}

pub(crate) struct LoweredTypePaths<'db> {
    pub(crate) ty: TyId<'db>,
    pub(crate) resolutions: Vec<(PathId<'db>, PathRes<'db>)>,
    pub(crate) formed_types: Vec<TyId<'db>>,
    pub(crate) observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
}

impl<'db> LoweredTypePaths<'db> {
    pub(crate) fn into_template_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyId<'db>> {
        let mut formed = self.formed_types;
        let flags = TyFlags::HAS_PARAM | TyFlags::HAS_FAMILY | TyFlags::HAS_PROJECTION;
        let prefixes: FxHashSet<_> = self
            .resolutions
            .iter()
            .filter_map(|(path, _)| path.parent(db))
            .collect();
        for (path, res) in self.resolutions {
            res.add_formed_types(db, path, flags, || prefixes.contains(&path), &mut formed);
        }
        let mut seen = FxHashSet::default();
        formed.retain(|&ty| ty != self.ty && ty.flags(db).intersects(flags) && seen.insert(ty));
        formed
    }
}

/// Lowers `ty`, written at `position`, as [`lower_hir_ty`] or
/// [`lower_hir_ty_deferred`] does, as `const_bodies` says, or as a type
/// argument is lowered (`lower_type_arg`), and returns every path segment the
/// lowering resolved, with its resolution: the segments of the paths written
/// in `ty`, including generic arguments and qualified types, at every prefix.
/// Aliases and associated types are lowered by their own queries, so the paths
/// written in their declarations are not included.
pub(crate) fn lower_hir_ty_with_resolutions<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    position: TypePosition,
    const_bodies: ConstBodyLowering,
) -> LoweredTypePaths<'db> {
    let lowering_cx = LoweringContext::for_const_bodies(const_bodies).recording_resolutions();
    let lowered = match position {
        TypePosition::Type => lower_hir_ty_impl(db, ty, scope, assumptions, &lowering_cx),
        TypePosition::GenericArg => {
            lower_type_arg(db, Partial::Present(ty), scope, assumptions, &lowering_cx)
        }
    };
    let formed_types = lowering_cx.take_formed_types();
    let observations = lowering_cx.observations();
    LoweredTypePaths {
        ty: lowered,
        resolutions: lowering_cx.into_resolutions(),
        formed_types,
        observations,
    }
}

/// Lowers `ty` with the caller's lowering context, which sets how const
/// bodies lower and can record the paths the lowering resolves.
pub(crate) fn lower_hir_ty_with_minter<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> TyId<'db> {
    lower_hir_ty_impl(db, ty, scope, assumptions, lowering_cx)
}

/// Lowers an item-signature type without validating or evaluating anonymous
/// const bodies. The resulting const nodes retain their HIR bodies and are
/// checked when a concrete candidate is normalized or the item is diagnosed.
pub(crate) fn lower_hir_ty_deferred<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> TyId<'db> {
    lower_hir_ty_deferred_with_evidence(db, ty, scope, assumptions).0
}

pub(crate) fn lower_hir_ty_deferred_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let lowering_cx = LoweringContext::deferred();
    let ty = lower_hir_ty_impl(db, ty, scope, assumptions, &lowering_cx);
    (ty, lowering_cx.observations())
}

pub(crate) fn lower_hir_ty_in_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    const_bodies: ConstBodyLowering,
) -> TyId<'db> {
    match const_bodies {
        ConstBodyLowering::Eager => lower_hir_ty(db, ty, scope, assumptions),
        ConstBodyLowering::Deferred => lower_hir_ty_deferred(db, ty, scope, assumptions),
    }
}

pub fn lower_opt_hir_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: Partial<HirTyId<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> TyId<'db> {
    let Some(hir_ty) = ty.to_opt() else {
        return TyId::invalid(db, InvalidCause::ParseError);
    };
    let lowering_cx = LoweringContext::new();
    lower_hir_ty_impl(db, hir_ty, scope, assumptions, &lowering_cx)
}

fn lower_opt_hir_ty_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: Partial<HirTyId<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> TyId<'db> {
    ty.to_opt().map_or_else(
        || TyId::invalid(db, InvalidCause::ParseError),
        |hir_ty| lower_hir_ty_impl(db, hir_ty, scope, assumptions, lowering_cx),
    )
}

fn const_body_simple_path<'db>(db: &'db dyn HirAnalysisDb, body: Body<'db>) -> Option<PathId<'db>> {
    fn expr_simple_path<'db>(
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expr: &Expr<'db>,
    ) -> Option<PathId<'db>> {
        match expr {
            Expr::Path(path) => path.to_opt(),
            Expr::Block(stmts, _) => {
                let [stmt] = stmts.as_slice() else {
                    return None;
                };
                let Partial::Present(Stmt::Expr(expr)) = stmt.data(db, body) else {
                    return None;
                };
                let Partial::Present(expr) = expr.data(db, body) else {
                    return None;
                };
                expr_simple_path(db, body, expr)
            }
            _ => None,
        }
    }

    let expr = body.expr(db).data(db, body).clone().to_opt()?;
    expr_simple_path(db, body, &expr)
}

/// Extends `assumptions` with the enclosing trait's implicit `Self: Trait`
/// predicate, mirroring the body-checking environment. Signature-position
/// paths and const bodies like `Slot<Self::N>` and `Slot<{ Self::N }>` must
/// resolve the trait's constants using the same implicit bound.
fn with_enclosing_trait_self_predicate<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> PredicateListId<'db> {
    let mut item = Some(scope.item());
    while let Some(current) = item {
        match current {
            crate::hir_def::ItemKind::Trait(trait_) => {
                let pred = crate::core::semantic::trait_self_predicate(db, trait_);
                if assumptions.list(db).contains(&pred) {
                    return assumptions;
                }
                let mut merged = assumptions.list(db).clone();
                merged.push(pred);
                return PredicateListId::new(db, merged);
            }
            // `Self` inside impls resolves to the implementor type directly.
            crate::hir_def::ItemKind::Impl(_) | crate::hir_def::ItemKind::ImplTrait(_) => {
                return assumptions;
            }
            _ => {}
        }
        item = current.scope().parent_item(db);
    }
    assumptions
}

pub(crate) fn lower_opt_const_body<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Partial<Body<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> ConstTyId<'db> {
    let Some(body) = body.to_opt() else {
        return ConstTyId::invalid(db, InvalidCause::ParseError);
    };
    if lowering_cx.const_bodies() == ConstBodyLowering::Deferred {
        if let Some(path) = const_body_simple_path(db, body)
            && path.parent(db).is_none()
            && matches!(
                resolve_ident_to_bucket(db, path, scope)
                    .pick(NameDomain::TYPE)
                    .as_ref()
                    .map(|name_res| name_res.kind),
                Ok(NameResKind::Scope(ScopeId::GenericParam(..)))
            )
            && let Ok(PathRes::Ty(ty)) =
                resolve_path_with_minter(db, path, scope, assumptions, true, lowering_cx)
            && let TyData::ConstTy(const_ty) = ty.data(db)
        {
            return *const_ty;
        }
        return ConstTyId::unevaluated(
            db,
            Partial::Present(body),
            None,
            None,
            ConstCaptureEnv::identity_for_body(db, body),
            UnevaluatedConstPolicy::DeferValidation,
        );
    }
    lower_const_body_path(db, body, scope, assumptions, lowering_cx)
        .unwrap_or_else(|| ConstTyId::from_body(db, body, None, None))
}

pub(crate) fn lower_type_expr_body_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Partial<Body<'db>>,
    mode: ConstBodyLowering,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let Some(body) = body.to_opt() else {
        return (
            TyId::invalid(db, InvalidCause::ParseError),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        );
    };
    lower_type_expr_body_with_capture_with_evidence(
        db,
        Partial::Present(body),
        ConstCaptureEnv::identity_for_body(db, body),
        mode,
    )
}

#[salsa::tracked(
    returns(copy),
    cycle_initial = lower_type_expr_body_with_capture_cycle_initial,
    cycle_fn = lower_type_expr_body_with_capture_cycle_fn
)]
pub(crate) fn lower_type_expr_body_with_capture_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Partial<Body<'db>>,
    capture: ConstCaptureEnv<'db>,
    mode: ConstBodyLowering,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let Some(body) = body.to_opt() else {
        return (TyId::invalid(db, InvalidCause::ParseError), obs);
    };
    if mode == ConstBodyLowering::Deferred {
        // Structural scans treat a neutral expression as holding every parameter.
        // Avoid resolving its callee during discovery, which can reenter lowering.
        // Defaults also support higher-kinded results after substitution.
        let kind = if matches!(&capture, ConstCaptureEnv::Identity(domain) if domain.is_default()) {
            infer_type_expr_expected_ty(db, body)
                .is_type_val(db)
                .unwrap_or(Kind::Star)
        } else {
            Kind::Star
        };
        return (
            TyId::type_eval(
                db,
                super::ty_def::TypeEvalData::Expr { body, capture },
                kind,
            ),
            obs,
        );
    }
    let expected = infer_type_expr_expected_ty(db, body);
    let const_ty = ConstTyId::unevaluated(
        db,
        Partial::Present(body),
        Some(expected),
        Some(expected),
        capture.clone(),
        super::const_ty::UnevaluatedConstPolicy::Evaluate,
    );
    let (evaluated, _, eval_obs) = super::const_ty::evaluate_const_ty_in_context_with_observations(
        db,
        const_ty,
        Some(expected),
        None,
    );
    obs = obs.union(db, eval_obs);
    let ty = match evaluated.data(db) {
        ConstTyData::Value(value) => match value.value().value(db) {
            crate::analysis::semantic::SemConstValue::Type(ty) => ty.represented,
            _ => TyId::invalid(
                db,
                InvalidCause::ConstTyMismatch {
                    expected,
                    given: evaluated.ty(db),
                },
            ),
        },
        // Unlike a braced const argument, a type expression has no separate
        // position check to report inference failures suppressed by lowering.
        ConstTyData::Invalid(ty) if matches!(ty.invalid_cause(db), Some(InvalidCause::Other)) => {
            use super::ty_check::{BodyOwner, diags_allow_evaluation, infer_body};
            let (diags, inferred) = infer_body(db, BodyOwner::AnonConstBody { body, expected });
            obs = obs.union(db, inferred.observations());
            if diags_allow_evaluation(db, diags) {
                *ty
            } else {
                TyId::invalid(
                    db,
                    InvalidCause::ConstEvalUnsupported {
                        body,
                        expr: body.expr(db),
                    },
                )
            }
        }
        ConstTyData::Invalid(ty) => *ty,
        _ => build_stuck_type_eval(db, body, expected, capture),
    };
    (ty, obs)
}

fn lower_type_expr_body_with_capture_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: Partial<Body<'db>>,
    _: ConstCaptureEnv<'db>,
    _: ConstBodyLowering,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    (
        TyId::invalid(db, InvalidCause::TypeLoweringCycle),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn lower_type_expr_body_with_capture_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _: Partial<Body<'db>>,
    _: ConstCaptureEnv<'db>,
    _: ConstBodyLowering,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

pub(super) fn infer_type_expr_expected_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
) -> TyId<'db> {
    probe_type_expr_result(db, body, body.expr(db)).unwrap_or_else(|| TyId::type_ty(db))
}

fn probe_type_expr_result<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr: crate::hir_def::ExprId,
) -> Option<TyId<'db>> {
    // Follow result positions only. The body checker unifies all branches.
    let probe = |expr| probe_type_expr_result(db, body, expr);
    let (callee, args) = match expr.data(db, body) {
        Partial::Present(Expr::Block(stmts, _)) => {
            let Partial::Present(Stmt::Expr(tail)) = stmts.last()?.data(db, body) else {
                return None;
            };
            return probe(*tail);
        }
        Partial::Present(Expr::If(_, then, Some(other))) => {
            return probe(*then).or_else(|| probe(*other));
        }
        Partial::Present(Expr::Match(_, Partial::Present(arms))) => {
            return arms.iter().find_map(|arm| probe(arm.body));
        }
        Partial::Present(Expr::Path(Partial::Present(path))) => {
            let res = resolve_path(
                db,
                *path,
                body.scope(),
                super::const_ty::assumptions_for_body(db, body),
                false,
            )
            .ok()?;
            let (PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) = res else {
                return None;
            };
            return Some(TyId::type_of_kind(db, ty.kind(db).clone()));
        }
        Partial::Present(Expr::Call(callee, args)) => (callee, args),
        _ => return None,
    };
    let Partial::Present(Expr::Path(Partial::Present(callee_path))) = callee.data(db, body) else {
        return None;
    };
    let res = resolve_path(
        db,
        *callee_path,
        body.scope(),
        super::const_ty::assumptions_for_body(db, body),
        true,
    )
    .ok()?;
    if matches!(
        res,
        PathRes::Const(..) | PathRes::TraitConst(..) | PathRes::InherentConst(..)
    ) {
        use super::ty_check::{BodyOwner, infer_body};
        // A value call obtains its output from the selected Fn implementation.
        let owner = BodyOwner::AnonConstBody {
            body,
            expected: TyId::type_ty(db),
        };
        let (_, typed) = infer_body(db, owner);
        let ret = typed.callable_expr(expr)?.ret_ty(db);
        let ret = normalize_ty(
            db,
            ret,
            body.scope(),
            super::const_ty::assumptions_for_body(db, body),
        );
        return ret.is_type_val(db).map(|_| ret);
    }
    if let Some(ScopeId::Item(ItemKind::Func(func))) = res.as_scope(db)
        && let Some(hir_ret_ty) = func.ret_type_ref(db)
    {
        let ret_ty = lower_hir_ty(
            db,
            hir_ret_ty,
            func.scope(),
            PredicateListId::empty_list(db),
        );
        if ret_ty.is_type_val(db).is_some() {
            return Some(ret_ty);
        }
        let owner = GenericParamOwner::Func(func);
        let params = collect_generic_params(db, owner);
        let offset = params.offset_to_explicit_params_position(db);
        let cx = LoweringContext::new();
        let written = lower_generic_arg_list(
            db,
            callee_path.generic_args(db),
            Some(owner),
            body.scope(),
            super::const_ty::assumptions_for_body(db, body),
            &cx,
        );
        use super::{canonical::Canonicalized, unify::UnificationTable};
        use crate::analysis::name_resolution::method_selection::MethodCandidate;

        // Only inherit the receiver bindings. Complete the method's own
        // arguments from the written path and its defaults below.
        let resolved: &[TyId<'db>] = match res {
            PathRes::Func(ty) => ty.generic_args(db),
            PathRes::TraitMethod(inst, _) => inst.args(db),
            PathRes::Method(_, MethodCandidate::InherentMethod(cand)) => cand
                .extract(&mut UnificationTable::new(db))
                .func_ty
                .generic_args(db),
            PathRes::Method(
                receiver,
                MethodCandidate::TraitMethod(cand) | MethodCandidate::NeedsConfirmation(cand),
            ) => Canonicalized::new(db, receiver)
                .preview_solution(&mut UnificationTable::new(db), cand.inst)
                .args(db),
            _ => &[],
        };
        let parent = resolved
            .get(..offset)
            .unwrap_or_else(|| &params.params(db)[..offset]);
        // complete_args uses the parent for defaults but returns only
        // explicit arguments. The return binder needs the full schema.
        if let Ok(explicit) = params.complete_args(
            db,
            parent,
            &written,
            DefaultApplication::StructuralMetadata(&cx),
        ) && let Ok(subst) = CompleteSubst::for_owner(db, owner, [parent, &explicit].concat())
            && let Ok(ret_ty) = Binder::bind(owner, ret_ty).instantiate_subst(db, &subst)
            && ret_ty.is_type_val(db).is_some()
        {
            return Some(ret_ty);
        }
        // A missing result parameter can be inferred from a value argument
        // of that same parameter type. The body checker still checks all
        // arguments against each other and the resulting expectation.
        if matches!(ret_ty.data(db), TyData::TyParam(_))
            && let Some(index) = params
                .params(db)
                .iter()
                .skip(offset)
                .position(|&p| p == ret_ty)
            && matches!(
                callee_path.generic_args(db).data(db).get(index),
                None | Some(GenericArg::Infer)
            )
        {
            return args.iter().enumerate().find_map(|(index, arg)| {
                let formal = func.arg_ty(db, index)?.instantiate_identity();
                (formal == ret_ty).then(|| probe(arg.expr)).flatten()
            });
        }
    }
    None
}

pub(super) fn build_stuck_type_eval<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
    capture: ConstCaptureEnv<'db>,
) -> TyId<'db> {
    use super::ty_check::{BodyOwner, ValuePathRef, infer_body};
    use super::ty_def::{TypeEvalArg, TypeEvalData};
    use crate::hir_def::{Expr, LitKind};

    let expected_kind = expected.is_type_val(db).unwrap_or(Kind::Star);
    let profile = super::const_check::requested_eval_profile_for_body(db, body);
    let owner = BodyOwner::AnonConstBody { body, expected };
    let (_, typed_body) = infer_body(db, owner);
    let root_expr = body.expr(db);

    if let Some(Expr::Call(_, call_args)) = body
        .exprs(db)
        .get(root_expr)
        .and_then(|e| e.clone().to_opt())
        // Call stores neither a value receiver nor the trait dispatch context.
        && typed_body.call_receiver(db, root_expr).is_none()
        && let Some(callable) = typed_body.callable_expr(root_expr)
        && callable.trait_inst().is_none()
    {
        let mut extracted_args = Vec::with_capacity(call_args.len());
        let mut all_extracted = true;
        for arg in &call_args {
            let arg_ty = typed_body.expr_ty(db, arg.expr);
            if arg_ty.is_type_val(db).is_some() {
                if let Some(ValuePathRef::TypeValue(ty)) = typed_body.value_path_ref(arg.expr) {
                    extracted_args.push(TypeEvalArg::Type(ty));
                } else {
                    all_extracted = false;
                    break;
                }
            } else if let Some(ValuePathRef::TypeConst(ty)) = typed_body.value_path_ref(arg.expr)
                && let TyData::ConstTy(const_ty) = ty.data(db)
            {
                extracted_args.push(TypeEvalArg::Const(*const_ty));
            } else if let Some(Expr::Lit(LitKind::Int(int_id))) = body
                .exprs(db)
                .get(arg.expr)
                .and_then(|e| e.clone().to_opt())
            {
                let value = num_bigint::BigInt::from(int_id.data(db).clone());
                let const_ty = ConstTyId::integer(db, arg_ty, value);
                extracted_args.push(TypeEvalArg::Const(const_ty));
            } else if let Some(Expr::Lit(LitKind::Bool(b))) = body
                .exprs(db)
                .get(arg.expr)
                .and_then(|e| e.clone().to_opt())
            {
                let const_ty = crate::analysis::ty::const_ty::const_ty_from_sem_const(
                    db,
                    crate::analysis::semantic::bool_const(db, b),
                );
                extracted_args.push(TypeEvalArg::Const(const_ty));
            } else {
                all_extracted = false;
                break;
            }
        }
        if all_extracted {
            let eval_ty = TyId::type_eval_with_profile(
                db,
                TypeEvalData::Call {
                    callee: callable.callable_def(),
                    generic_args: callable.generic_args().to_vec(),
                    args: extracted_args,
                },
                expected_kind,
                profile,
            );
            return match capture {
                ConstCaptureEnv::Bound(subst) => {
                    crate::analysis::ty::subst::substitute_complete(db, eval_ty, &subst)
                        .unwrap_or_else(|_| TyId::invalid(db, InvalidCause::Other))
                }
                ConstCaptureEnv::Empty | ConstCaptureEnv::Identity(_) => eval_ty,
            };
        }
    }

    TyId::type_eval_with_profile(
        db,
        TypeEvalData::Expr { body, capture },
        expected_kind,
        profile,
    )
}

/// How an anonymous constant that is a lone path lowers: to the constant,
/// trait constant, const type or unit variant it names. `None` when the body
/// is not such a path, and lowering checks it as a body of its own.
pub(crate) fn lower_const_body_path<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Option<ConstTyId<'db>> {
    let path = const_body_simple_path(db, body)?;
    let assumptions = with_enclosing_trait_self_predicate(db, scope, assumptions);
    Some(
        match lowering_cx.without_recording(|| {
            resolve_path_with_minter(db, path, scope, assumptions, true, lowering_cx)
        }) {
            Ok(PathRes::Const(const_def, ty)) => {
                if let Some(body) = const_def.body(db).to_opt() {
                    ConstTyId::from_body(db, body, Some(ty), Some(const_def))
                } else {
                    ConstTyId::invalid(db, InvalidCause::ParseError)
                }
            }
            Ok(PathRes::TraitConst(recv_ty, inst, name)) => {
                let mut args = inst.args(db).clone();
                if let Some(self_arg) = args.first_mut() {
                    *self_arg = recv_ty;
                }
                let inst = TraitInstId::new(
                    db,
                    inst.def(db),
                    args,
                    inst.assoc_type_bindings(db).clone(),
                    inst.mode(db),
                );

                if let Some(expected_ty) = inst
                    .def(db)
                    .const_(db, name)
                    .and_then(|v| v.ty_binder(db))
                    .map(|b| b.instantiate(db, inst.args(db)))
                {
                    // Defer evaluation: the use position's expected type may
                    // differ in integer shape from the const's declared type
                    // (e.g. a `u256` trait const used as an array length).
                    let assoc = AssocConstUse::new(scope, assumptions, inst, name);
                    super::const_ty::abstract_const_ty_from_assoc_const_use(db, assoc, expected_ty)
                } else {
                    ConstTyId::invalid(db, InvalidCause::Other)
                }
            }
            Ok(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) => match ty.data(db) {
                TyData::ConstTy(const_ty) => *const_ty,
                _ => return None,
            },
            Ok(PathRes::EnumVariant(variant)) if variant.ty.is_unit_variant_only_enum(db) => {
                const_ty_from_sem_const(
                    db,
                    enum_const(
                        db,
                        variant.ty,
                        VariantIndex(variant.variant.idx),
                        Box::new([]),
                    ),
                )
            }
            _ => return None,
        },
    )
}

fn lower_path_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    path: Partial<PathId<'db>>,
    assumptions: PredicateListId<'db>,
    position: TypePosition,
    lowering_cx: &LoweringContext<'db>,
) -> TyId<'db> {
    let Some(path) = path.to_opt() else {
        return TyId::invalid(db, InvalidCause::ParseError);
    };
    lower_type_position_path(db, path, scope, assumptions, position, lowering_cx)
        .unwrap_or_else(|err| {
            let cause = match err.kind {
                crate::analysis::name_resolution::path_resolver::PathResErrorKind::PendingDependency(module) => InvalidCause::PendingDependency(crate::analysis::ty::trait_resolution::PendingReason::GeneratedModule, Some(module)),
                crate::analysis::name_resolution::path_resolver::PathResErrorKind::PendingMember(reason) => InvalidCause::PendingDependency(reason, None),
                _ => InvalidCause::PathResolutionFailed { path },
            };
            TyId::invalid(db, cause)
        })
}

/// Lowers the family `trait Name<..>`: the head of the trait applied to the
/// arguments written after the subject and then to the values of the written
/// associated bindings, in the order of their names. The subject is applied
/// where the family is used.
///
/// Not inlined: `lower_hir_ty_impl` recurses once for every level of a nested
/// type, and the locals of this path would otherwise add to its stack frame.
#[inline(never)]
fn lower_trait_family<'db>(
    db: &'db dyn HirAnalysisDb,
    reference: Partial<crate::hir_def::TraitRefId<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> TyId<'db> {
    let Some(path) = reference.to_opt().and_then(|r| r.path(db).to_opt()) else {
        return TyId::invalid(db, InvalidCause::ParseError);
    };
    let Some(trait_) = resolve_valid_trait_path(db, path, scope, assumptions, lowering_cx) else {
        return TyId::invalid(db, InvalidCause::PathResolutionFailed { path });
    };
    if let Some(param) = first_non_plain_const_param(db, trait_) {
        return TyId::invalid(
            db,
            InvalidCause::Family(Box::new(FamilyFault::NonPlainConstParam {
                trait_,
                param_idx: param.param_idx,
                param: param.name,
            })),
        );
    }
    let parts = lower_trait_ref_parts(db, path, scope, assumptions, trait_, lowering_cx);
    lowering_cx.record_const_dependencies(|terms| {
        terms.extend(parts.explicit.iter().zip(trait_.original_params(db)).map(
            |(&arg, &param)| match (arg.data(db), param.const_ty_ty(db)) {
                (TyData::ConstTy(value), Some(expected)) => {
                    TyId::const_ty(db, value.with_ty(db, expected))
                }
                _ => arg,
            },
        ));
        terms.extend(parts.bindings.values().copied());
    });
    // As for the arguments of any generic type, one that failed to lower fails
    // the family, and the error is reported where it is written.
    if let Some(cause) = parts
        .explicit
        .iter()
        .chain(parts.bindings.values())
        .filter(|ty| !ty.is_const_ty(db))
        .find_map(|&ty| super::ty_error::first_invalid_ty_cause(db, ty))
    {
        return TyId::invalid(db, cause);
    }
    // Lowering needs only the first fault. Syntax faults for duplicate
    // bindings or non-arguments precede the checks of their lowered values.
    if let Some(fault) = family_faults(db, trait_, path, |name, _| {
        parts
            .bindings
            .get(&AssocBinding {
                name,
                mode: Some(ShapeMode::Ref),
            })
            .copied()
    })
    .into_iter()
    .next()
    {
        return TyId::invalid(db, InvalidCause::Family(Box::new(fault)));
    }
    // Never form a family on a trait whose const parameter type is invalid,
    // whatever its cause and regardless of how many arguments are written.
    if let Some((param, _)) = first_invalid_const_param(db, trait_) {
        let formal = trait_.original_params(db)[param.param_idx];
        let expected = formal.const_ty_ty(db).unwrap_or(formal);
        let cause = super::visitor::pending_reason(db, expected)
            .map_or(InvalidCause::Other, |reason| {
                InvalidCause::PendingDependency(reason, None)
            });
        return TyId::invalid(db, cause);
    }
    let TraitRefParts {
        explicit: mut args,
        bindings,
        ..
    } = parts;
    super::generic_defaults::complete_closed_family_defaults(db, trait_, lowering_cx, &mut args);
    let mut bindings: Vec<(AssocBinding<'db>, TyId<'db>)> = bindings.into_iter().collect();
    bindings.sort_by(|(lhs, _), (rhs, _)| lhs.canonical_cmp(db, rhs));
    let head = TyId::new(
        db,
        TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
            db,
            trait_,
            args.len(),
            bindings.iter().map(|&(binding, _)| binding).collect(),
        ))),
    );
    // As for the arguments of any generic type, a tuple written for a shape
    // lists views.
    if !args.is_empty() {
        for (arg, param) in args.iter_mut().zip(trait_.original_params(db)) {
            *arg = tuple_as_shape(db, param.kind(db), *arg);
        }
    }
    args.extend(bindings.into_iter().map(|(_, value)| value));
    let mut obs = crate::analysis::semantic::access::trust::EvalObservations::EMPTY;
    let ty = TyId::foldl_with_observations(db, head, &args, &mut obs);
    lowering_cx.record_observations(db, obs);
    ty
}

/// A super trait of `trait_`, directly or through others, that declares the
/// associated type `name`. The super traits are read from the declarations
/// ([`declared_super_traits`]): lowering them evaluates the parameters of each,
/// which is not safe where a family is formed.
pub(crate) fn super_trait_declaring<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: crate::hir_def::Trait<'db>,
    name: crate::hir_def::IdentId<'db>,
) -> Option<crate::hir_def::Trait<'db>> {
    let mut seen = vec![trait_];
    let mut pending = vec![trait_];
    while let Some(current) = pending.pop() {
        for super_trait in declared_super_traits(db, current) {
            if seen.contains(&super_trait) {
                continue;
            }
            if super_trait.assoc_ty(db, name).is_some() {
                return Some(super_trait);
            }
            seen.push(super_trait);
            pending.push(super_trait);
        }
    }
    None
}

/// Lowers `path`, written in a type `position`, from its single resolution
/// ([`resolve_type_position_path_with_minter`]): to the type or constant it
/// names, or to `NotAType` for anything else. The error is why `path` does
/// not resolve.
pub(crate) fn lower_type_position_path<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    position: TypePosition,
    lowering_cx: &LoweringContext<'db>,
) -> PathResolutionResult<'db, TyId<'db>> {
    let assumptions = with_enclosing_trait_self_predicate(db, scope, assumptions);
    let res = resolve_type_position_path_with_minter(
        db,
        path,
        scope,
        assumptions,
        position,
        lowering_cx,
    )?;
    Ok(match res {
        PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) | PathRes::Func(ty) => ty,
        res => lower_non_type_path_resolution(db, res, scope, assumptions, position, lowering_cx),
    })
}

// Ordinary nested type paths only need the resolved type. Keep the locals for
// lowering values and errors out of the frame used for recursive resolution.
#[inline(never)]
fn lower_non_type_path_resolution<'db>(
    db: &'db dyn HirAnalysisDb,
    res: PathRes<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    position: TypePosition,
    lowering_cx: &LoweringContext<'db>,
) -> TyId<'db> {
    match res {
        PathRes::Const(const_def, ty) => {
            if let Some(body) = const_def.body(db).to_opt() {
                let const_ty = ConstTyId::from_body(db, body, Some(ty), Some(const_def));
                TyId::const_ty(db, const_ty)
            } else {
                TyId::invalid(db, InvalidCause::ParseError)
            }
        }
        PathRes::TraitConst(recv_ty, inst, name) => {
            let mut args = inst.args(db).clone();
            if let Some(self_arg) = args.first_mut() {
                *self_arg = recv_ty;
            }
            let inst = TraitInstId::new(
                db,
                inst.def(db),
                args,
                inst.assoc_type_bindings(db).clone(),
                inst.mode(db),
            );

            if let Some(expected_ty) = inst
                .def(db)
                .const_(db, name)
                .and_then(|v| v.ty_binder(db))
                .map(|b| b.instantiate(db, inst.args(db)))
            {
                let assoc = AssocConstUse::new(scope, assumptions, inst, name);
                let (const_ty, obs) =
                    super::const_ty::const_ty_or_abstract_from_assoc_const_use_with_observations(
                        db,
                        assoc,
                        expected_ty,
                    );
                lowering_cx.record_observations(db, obs);
                if let Some(const_ty) = const_ty {
                    TyId::const_ty(db, const_ty)
                } else {
                    TyId::invalid(db, InvalidCause::Other)
                }
            } else {
                TyId::invalid(db, InvalidCause::Other)
            }
        }
        PathRes::InherentConst(recv_ty, impl_, name) => {
            if let Some(expected_ty) =
                super::const_ty::inherent_const_expected_ty(db, impl_, recv_ty, name)
            {
                let use_ = InherentConstUse::new(scope, assumptions, impl_, recv_ty, name);
                let (const_ty, obs) =
                    super::const_ty::const_ty_or_abstract_from_inherent_const_use_with_observations(
                        db,
                        use_,
                        expected_ty,
                    );
                lowering_cx.record_observations(db, obs);
                if let Some(const_ty) = const_ty {
                    TyId::const_ty(db, const_ty)
                } else {
                    TyId::invalid(db, InvalidCause::Other)
                }
            } else {
                TyId::invalid(db, InvalidCause::Other)
            }
        }
        PathRes::EnumVariant(variant)
            if position == TypePosition::GenericArg && variant.ty.is_unit_variant_only_enum(db) =>
        {
            let const_ty = const_ty_from_sem_const(
                db,
                enum_const(
                    db,
                    variant.ty,
                    VariantIndex(variant.variant.idx),
                    Box::new([]),
                ),
            );
            TyId::const_ty(db, const_ty)
        }
        res => TyId::invalid(db, InvalidCause::NotAType(res)),
    }
}

fn lower_hir_ty_with_evidence_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _ty: HirTyId<'db>,
    _scope: ScopeId<'db>,
    _assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    // On cycles during type lowering, treat the type as invalid. The cause
    // renders a diagnostic at the use site: cyclic shapes are normally
    // rejected by dedicated checks first (alias cycles, recursive types,
    // cyclic trait bounds), so any cycle that converges to this value is a
    // shape those checks missed and must not be silently invalid.
    (
        TyId::invalid(db, InvalidCause::TypeLoweringCycle),
        crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
    )
}

fn lower_hir_ty_with_evidence_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &(
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    mut value: (
        TyId<'db>,
        crate::analysis::semantic::access::trust::EvalObservations<'db>,
    ),
    _ty: HirTyId<'db>,
    _scope: ScopeId<'db>,
    _assumptions: PredicateListId<'db>,
) -> (
    TyId<'db>,
    crate::analysis::semantic::access::trust::EvalObservations<'db>,
) {
    value.1 = last.1.union(db, value.1);
    value
}

fn lower_const_ty_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: HirTyId<'db>,
    assumptions: PredicateListId<'db>,
) -> TyId<'db> {
    let HirTyKind::Path(path) = ty.data(db) else {
        return TyId::invalid(db, InvalidCause::InvalidConstParamTy);
    };

    let Some(path) = path.to_opt() else {
        return TyId::invalid(db, InvalidCause::ParseError);
    };
    if !path.generic_args(db).is_empty(db) {
        return TyId::invalid(db, InvalidCause::InvalidConstParamTy);
    }
    let ty = normalize_ty(
        db,
        lower_path_impl(
            db,
            scope,
            Partial::Present(path),
            assumptions,
            TypePosition::Type,
            &LoweringContext::new(),
        ),
        scope,
        assumptions,
    );

    if ty.has_invalid(db)
        || ty.is_integral(db)
        || ty.is_bool(db)
        || ty.is_unit_variant_only_enum(db)
    {
        ty
    } else {
        TyId::invalid(db, InvalidCause::InvalidConstParamTy)
    }
}

pub(crate) fn generic_param_owner_assumptions<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> PredicateListId<'db> {
    GenericParamOwner::from_item_opt(scope.item()).map_or_else(
        || PredicateListId::empty_list(db),
        |owner| match owner {
            GenericParamOwner::Func(func) => {
                collect_func_decl_constraints(db, func.into(), true).instantiate_identity()
            }
            _ => collect_constraints(db, owner).instantiate_identity(),
        },
    )
}

/// Collects the generic parameters of the given generic parameter owner.
#[salsa::tracked(returns(copy), cycle_initial=collect_generic_params_cycle_initial)]
pub(crate) fn collect_generic_params<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> GenericParamTypeSet<'db> {
    GenericParamCollector::new(db, owner, true).finalize()
}

/// Stable declaration parameters for shape discovery. This query must never
/// depend on the hidden slots whose number is being discovered.
#[salsa::tracked(returns(copy))]
pub(crate) fn collect_source_generic_params<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> GenericParamTypeSet<'db> {
    GenericParamCollector::new(db, owner, false).finalize()
}

fn collect_generic_params_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    owner: GenericParamOwner<'db>,
) -> GenericParamTypeSet<'db> {
    // Explicit parameters are available before signature-derived parameters.
    // Retaining them lets anonymous signature constants resolve their binders
    // while the implicit layout plan converges.
    match owner {
        GenericParamOwner::Func(func) if func.is_free_or_inherent(db) => {
            GenericParamCollector::new(db, owner, false).finalize()
        }
        _ => GenericParamTypeSet::empty(db, owner.scope()),
    }
}

/// The parameters a function adds after its inherited ones: the provider
/// type of each effect whose key is a trait, in effect order.
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub(crate) struct FuncImplicitParamPlan<'db> {
    pub(crate) implicit_precursors: Vec<TyParamPrecursor<'db>>,
    pub(crate) provider_param_index_by_effect: Vec<Option<usize>>,
}

fn func_inherited_param_precursors<'db>(
    db: &'db dyn HirAnalysisDb,
    func: crate::hir_def::Func<'db>,
) -> Vec<TyParamPrecursor<'db>> {
    if !func.is_associated_func(db) {
        return Vec::new();
    }

    let parent = GenericParamOwner::Func(func).parent(db).unwrap();
    collect_generic_params(db, parent)
        .params_precursor(db)
        .to_vec()
}

pub(crate) fn func_implicit_param_plan<'db>(
    db: &'db dyn HirAnalysisDb,
    func: crate::hir_def::Func<'db>,
) -> FuncImplicitParamPlan<'db> {
    let prefix_len = func_inherited_param_precursors(db, func).len();
    let mut implicit_precursors = Vec::new();
    let mut provider_param_index_by_effect = vec![None; func.effects(db).data(db).len()];
    // A key is a trait by the definition its path names alone, whether or
    // not it is a valid key. Lowering the key depends on the explicit
    // parameters after this prefix; letting it add or remove slots makes
    // their indices oscillate during generic-parameter query recovery.
    for (provider_idx, effect) in func
        .effect_params(db)
        .filter(|effect| {
            effect
                .key_ty(db)
                .and_then(|key| key.as_path(db))
                .is_some_and(|path| {
                    !path.is_self_ty(db)
                        && matches!(
                            resolve_type_path_definition(db, path, func.scope()),
                            Some(NameResKind::Scope(ScopeId::Item(ItemKind::Trait(_))))
                        )
                })
        })
        .enumerate()
    {
        let lowered_idx = prefix_len + implicit_precursors.len();
        let name = IdentId::new(db, format!("__effprov{provider_idx}"));
        implicit_precursors.push(TyParamPrecursor::effect_provider_param(Partial::Present(
            name,
        )));
        provider_param_index_by_effect[effect.index()] = Some(lowered_idx);
    }

    FuncImplicitParamPlan {
        implicit_precursors,
        provider_param_index_by_effect,
    }
}

/// Lowers the given type alias to [`TyAlias`].
#[salsa::tracked(
    cycle_initial = lower_type_alias_cycle_initial,
    cycle_fn = lower_type_alias_cycle_fn
)]
pub(crate) fn lower_type_alias<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: HirTypeAlias<'db>,
) -> TyAlias<'db> {
    crate::core::semantic::lower_type_alias_body(db, alias)
}

#[salsa::tracked(
    cycle_initial = lower_type_alias_cycle_initial,
    cycle_fn = lower_type_alias_cycle_fn
)]
pub(crate) fn lower_type_alias_deferred<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: HirTypeAlias<'db>,
) -> TyAlias<'db> {
    crate::core::semantic::lower_type_alias_body_deferred(db, alias)
}

pub(crate) fn lower_type_alias_from_hir<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: HirTypeAlias<'db>,
    alias_type_ref: Option<HirTyId<'db>>,
) -> TyAlias<'db> {
    lower_type_alias_from_hir_in_mode(db, alias, alias_type_ref, ConstBodyLowering::Eager)
}

pub(crate) fn lower_type_alias_from_hir_deferred<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: HirTypeAlias<'db>,
    alias_type_ref: Option<HirTyId<'db>>,
) -> TyAlias<'db> {
    lower_type_alias_from_hir_in_mode(db, alias, alias_type_ref, ConstBodyLowering::Deferred)
}

/// A recursive alias can occur beneath a constructor alongside pending
/// inputs. Retaining that constructor would grow the type on each iteration.
fn alias_cycle_cause<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: HirTypeAlias<'db>,
    ty: TyId<'db>,
) -> Option<InvalidCause<'db>> {
    struct Finder<'db> {
        db: &'db dyn HirAnalysisDb,
        seen: FxHashSet<TyId<'db>>,
        cause: Option<InvalidCause<'db>>,
    }
    impl<'db> TyVisitor<'db> for Finder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.cause.is_none() && ty.has_invalid(self.db) && self.seen.insert(ty) {
                super::visitor::walk_ty(self, ty);
            }
        }

        fn visit_invalid(&mut self, cause: &InvalidCause<'db>) {
            match cause {
                InvalidCause::AliasCycle(_) => self.cause = Some(cause.clone()),
                InvalidCause::TypeLoweringCycle | InvalidCause::ConstEvalRecursiveConst { .. } => {
                    self.cause = Some(InvalidCause::AliasCycle(smallvec![]));
                }
                _ => {}
            }
        }
    }

    let mut finder = Finder {
        db,
        seen: FxHashSet::default(),
        cause: None,
    };
    finder.visit_ty(ty);
    if let Some(InvalidCause::AliasCycle(cycle)) = &mut finder.cause
        && !cycle.contains(&alias)
    {
        cycle.push(alias);
    }
    finder.cause
}

fn lower_type_alias_from_hir_in_mode<'db>(
    db: &'db dyn HirAnalysisDb,
    alias: HirTypeAlias<'db>,
    alias_type_ref: Option<HirTyId<'db>>,
    const_bodies: ConstBodyLowering,
) -> TyAlias<'db> {
    let param_set = collect_generic_params(db, alias.into());

    let Some(hir_ty) = alias_type_ref else {
        return TyAlias {
            alias,
            template: TyAliasTemplate::new(
                db,
                TyId::invalid(db, InvalidCause::ParseError),
                Vec::new(),
                crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
            ),
            param_set,
        };
    };

    let assumptions = match const_bodies {
        ConstBodyLowering::Eager => collect_constraints(db, alias.into()),
        ConstBodyLowering::Deferred => collect_candidate_constraints(db, alias.into()),
    }
    .instantiate_identity();
    let lowered = lower_hir_ty_with_resolutions(
        db,
        hir_ty,
        alias.scope(),
        assumptions,
        TypePosition::Type,
        const_bodies,
    );
    let alias_to = lowered.ty;
    let alias_to = if let Some(cause) = alias_cycle_cause(db, alias, alias_to) {
        TyId::invalid(db, cause)
    } else if alias_to.has_pending(db) {
        // Instantiation still needs the rigid parts of the alias to decide
        // whether a pending implementation can match.
        alias_to
    } else if alias_to.has_invalid(db) {
        if let Some(ref cause @ InvalidCause::ConstEvalInvalidOperation { ref message, .. }) =
            crate::analysis::ty::ty_error::first_invalid_ty_cause(db, alias_to)
            && message.contains(crate::analysis::semantic::access::trust::CTFE_TRUST_ERROR_FRAGMENT)
        {
            TyId::invalid(db, cause.clone())
        } else {
            // Should be reported by TypeAliasAnalysisPass
            TyId::invalid(db, InvalidCause::Other)
        }
    } else if let Some(space) = crate::core::semantic::type_alias_pointer_space(db, alias) {
        match alias_to.as_ptr(db) {
            Some((target, AddressSpace::Memory)) => TyId::ptr_in(db, space, target),
            _ => TyId::invalid(db, InvalidCause::Other),
        }
    } else {
        alias_to
    };
    let observations = lowered.observations;
    let formed_types = lowered.into_template_types(db);
    TyAlias {
        alias,
        template: TyAliasTemplate::new(db, alias_to, formed_types, observations),
        param_set,
    }
}

fn lower_type_alias_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    alias: HirTypeAlias<'db>,
) -> TyAlias<'db> {
    TyAlias {
        alias,
        template: TyAliasTemplate::new(
            db,
            TyId::invalid(db, InvalidCause::AliasCycle(smallvec![alias])),
            Vec::new(),
            crate::analysis::semantic::access::trust::EvalObservations::EMPTY,
        ),
        param_set: GenericParamTypeSet::empty(db, alias.scope()),
    }
}

fn lower_type_alias_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    _cycle: &salsa::Cycle,
    last: &TyAlias<'db>,
    mut value: TyAlias<'db>,
    _alias: HirTypeAlias<'db>,
) -> TyAlias<'db> {
    let obs = last.observations(db).union(db, value.observations(db));
    if obs != value.observations(db) {
        value.template = TyAliasTemplate::new(
            db,
            value.template.rhs(db),
            value.template.formed_types(db).clone(),
            obs,
        );
    }
    value
}

#[doc(hidden)]
#[salsa::tracked(cycle_initial=evaluate_params_precursor_cycle_initial)]
pub(crate) fn evaluate_params_precursor<'db>(
    db: &'db dyn HirAnalysisDb,
    set: GenericParamTypeSet<'db>,
) -> Vec<TyId<'db>> {
    set.params_precursor(db)
        .iter()
        .enumerate()
        .map(|(i, p)| p.evaluate(db, set.scope(db), i, set.offset_to_explicit(db)))
        .collect()
}

fn evaluate_params_precursor_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    set: GenericParamTypeSet<'db>,
) -> Vec<TyId<'db>> {
    // Preserve parameter identities so substitutions can match their slots.
    // A const parameter keeps its slot while its declared type is unknown.
    set.params_precursor(db)
        .iter()
        .enumerate()
        .map(|(i, p)| {
            p.evaluate_with(db, set.scope(db), i, set.offset_to_explicit(db), || {
                TyId::invalid(db, InvalidCause::CycleRecovery)
            })
        })
        .collect()
}

/// Represents a lowered type alias. `TyAlias` itself isn't a type, but
/// can be instantiated to a `TyId` by substituting its type
/// parameters with actual types.
///
/// NOTE: `TyAlias` can't become an alias to partial applied types, i.e., the
/// right hand side of the alias declaration must be a fully applied type.
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct TyAlias<'db> {
    pub alias: HirTypeAlias<'db>,
    template: TyAliasTemplate<'db>,
    pub param_set: GenericParamTypeSet<'db>,
}

/// A path result also fits in the compiler's type error representation.
/// Keep the alias's operand list behind the same handle as its right side.
#[salsa::interned]
#[derive(Debug)]
struct TyAliasTemplate<'db> {
    #[returns(copy)]
    rhs: TyId<'db>,
    formed_types: Vec<TyId<'db>>,
    #[returns(copy)]
    observations: crate::analysis::semantic::access::trust::EvalObservations<'db>,
}

impl<'db> TyAlias<'db> {
    pub fn params(&self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        self.param_set.params(db)
    }

    pub fn alias_to(&self, db: &'db dyn HirAnalysisDb) -> Binder<'db, TyId<'db>> {
        Binder::bind(self.alias.into(), self.template.rhs(db))
    }

    pub(crate) fn observations(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> crate::analysis::semantic::access::trust::EvalObservations<'db> {
        self.template.observations(db)
    }

    pub(crate) fn formed_types(&self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        self.template.formed_types(db)
    }

    pub(crate) fn instantiated_formed_types(
        &self,
        db: &'db dyn HirAnalysisDb,
        args: &[TyId<'db>],
    ) -> Vec<TyId<'db>> {
        let forms = self.template.formed_types(db);
        if forms.is_empty() {
            Vec::new()
        } else {
            Binder::bind(self.alias.into(), forms.clone()).instantiate(db, args)
        }
    }

    /// Instantiates the alias with `args` and the defaults of the parameters
    /// after them. `missing` gives the argument of each parameter left
    /// without one, if it can; otherwise the alias is unbound. Returns the
    /// type and, unless it is invalid for want of them, the arguments of all
    /// the alias's parameters, which its parameters' bounds are stated on.
    pub(crate) fn instantiate(
        &self,
        db: &'db dyn HirAnalysisDb,
        args: &[TyId<'db>],
        lowering_cx: &LoweringContext<'db>,
        missing: impl FnMut(TyId<'db>) -> Option<TyId<'db>>,
    ) -> (TyId<'db>, Option<Vec<TyId<'db>>>) {
        self.instantiate_reporting(db, args, lowering_cx, missing, |_, _| {})
    }

    pub(crate) fn instantiate_reporting(
        &self,
        db: &'db dyn HirAnalysisDb,
        args: &[TyId<'db>],
        lowering_cx: &LoweringContext<'db>,
        mut missing: impl FnMut(TyId<'db>) -> Option<TyId<'db>>,
        mut report: impl FnMut(Option<usize>, &InvalidCause<'db>),
    ) -> (TyId<'db>, Option<Vec<TyId<'db>>>) {
        let expected = self.param_set.explicit_param_count(db);
        debug_assert!(
            args.len() <= expected,
            "type alias path arity should be checked before instantiation"
        );
        let completed = self
            .param_set
            .complete_args(
                db,
                &[],
                args,
                DefaultApplication::StructuralMetadata(lowering_cx),
            )
            .map_err(|error| {
                if error.origin == ArgumentFailureOrigin::Application {
                    report((!error.from_default).then_some(error.index), &error.cause);
                }
                error.into_application_cause()
            })
            .and_then(|mut args| {
                let n_given_args = args.len();
                for &param in &self.params(db)[n_given_args..expected] {
                    let arg = missing(param).ok_or_else(|| {
                        let cause = InvalidCause::UnboundTypeAliasParam {
                            alias: self.alias,
                            n_given_args,
                        };
                        report(None, &cause);
                        cause
                    })?;
                    args.push(arg);
                }
                Ok(args)
            });
        match completed {
            Ok(args) => (self.alias_to(db).instantiate(db, &args), Some(args)),
            Err(cause) => (TyId::invalid(db, cause), None),
        }
    }
}

pub(crate) fn lower_generic_arg_list<'db>(
    db: &'db dyn HirAnalysisDb,
    args: GenericArgListId<'db>,
    owner: Option<GenericParamOwner<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Vec<TyId<'db>> {
    lower_generic_arg_list_reporting(db, args, owner, scope, assumptions, lowering_cx, |_, _| {})
}

pub(crate) fn lower_generic_arg_list_reporting<'db>(
    db: &'db dyn HirAnalysisDb,
    args: GenericArgListId<'db>,
    owner: Option<GenericParamOwner<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
    mut report: impl FnMut(usize, &InvalidCause<'db>),
) -> Vec<TyId<'db>> {
    let mut params = owner.into_iter().flat_map(|owner| owner.params(db));
    let mut invalid_argument = |index, cause| {
        report(index, &cause);
        TyId::invalid(db, cause)
    };
    args.data(db)
        .iter()
        .enumerate()
        .map(|(index, arg)| {
            // Associated bindings do not consume positional parameters.
            let param = if matches!(arg, GenericArg::AssocType(_)) {
                None
            } else {
                params.next()
            };
            match arg {
                // A declared type slot (e.g. K in Code<K>) looks up a type
                // first. A pending value import cannot displace that type.
                GenericArg::Type(ty_arg)
                    if param.is_some_and(|view| matches!(view.param, GenericParam::Type(_)))
                        && let Some(HirTyKind::Path(path)) =
                            ty_arg.ty.to_opt().map(|ty| ty.data(db)) =>
                {
                    lower_path_impl(
                        db,
                        scope,
                        *path,
                        assumptions,
                        TypePosition::Type,
                        lowering_cx,
                    )
                }
                GenericArg::Type(ty_arg) => {
                    lower_type_arg(db, ty_arg.ty, scope, assumptions, lowering_cx)
                }
                GenericArg::Mode(_) => invalid_argument(index, InvalidCause::ModeArgNotShape),
                // A call infers `_` itself, and nothing else takes it.
                GenericArg::Infer => TyId::invalid(db, InvalidCause::InferArgOutsideCall),
                GenericArg::Const(const_arg) => TyId::const_ty(
                    db,
                    lower_opt_const_body(db, const_arg.value, scope, assumptions, lowering_cx),
                ),

                // A trait path lowers its bindings itself.
                GenericArg::AssocType(_) => {
                    invalid_argument(index, InvalidCause::AssocBindingNotOnTrait)
                }
                // Kind arguments are only valid on `Type<K>`, handled in path resolution.
                GenericArg::Kind(_) => invalid_argument(index, InvalidCause::KindArgOutsideType),
            }
        })
        .collect()
}

/// Lowers the type written as a type argument. Generic args are syntactically
/// ambiguous: `String<N>` may parse `N` as a type even when `String` expects
/// a const generic arg, so a path is lowered as the constant it names, if it
/// names one.
pub(crate) fn lower_type_arg<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: Partial<HirTyId<'db>>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> TyId<'db> {
    match ty.to_opt().map(|ty| (ty, ty.data(db))) {
        Some((_, HirTyKind::Path(path))) => lower_path_impl(
            db,
            scope,
            *path,
            assumptions,
            TypePosition::GenericArg,
            lowering_cx,
        ),
        // A tuple whose parts carry modes or name a shape is a parameter
        // list, a shape: `Fn<(own A, B)>`.
        Some((ty, HirTyKind::Tuple(_)))
            if let Some(list) = lower_shape_list(db, ty, scope, assumptions, lowering_cx) =>
        {
            list
        }
        _ => lower_opt_hir_ty_impl(db, ty, scope, assumptions, lowering_cx),
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct GenericParamTypeSet<'db> {
    pub(crate) params_precursor: Vec<TyParamPrecursor<'db>>,
    #[returns(copy)]
    pub(crate) scope: ScopeId<'db>,
    #[returns(copy)]
    offset_to_explicit: usize,
    #[returns(copy)]
    pub(crate) basis: ParamBasis,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ParamBasis {
    Source,
    Full,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct SourceParamIndex(pub usize);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub struct LoweredSlot(pub usize);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ParamKey<'db> {
    TraitSelf(crate::hir_def::Trait<'db>),
    Source {
        owner: GenericParamOwner<'db>,
        index: SourceParamIndex,
    },
    EffectProvider {
        func: crate::hir_def::Func<'db>,
        effect_idx: usize,
    },
}

/// A view of the existing structural parameter plan. Source and full bases
/// share logical keys, while hidden slots appear only in the full view.
#[salsa::interned]
#[derive(Debug)]
pub struct ParamSchemaId<'db> {
    #[returns(copy)]
    pub owner: GenericParamOwner<'db>,
    #[returns(copy)]
    pub basis: ParamBasis,
    pub keys: Vec<ParamKey<'db>>,
}

impl<'db> ParamSchemaId<'db> {
    pub fn full(db: &'db dyn HirAnalysisDb, owner: GenericParamOwner<'db>) -> Self {
        param_schema(db, owner, ParamBasis::Full)
    }

    pub fn callable(db: &'db dyn HirAnalysisDb, callable: CallableDef<'db>) -> Self {
        Self::full(db, callable.generic_owner())
    }

    fn param_set(self, db: &'db dyn HirAnalysisDb) -> GenericParamTypeSet<'db> {
        match self.basis(db) {
            ParamBasis::Source => collect_source_generic_params(db, self.owner(db)),
            ParamBasis::Full => collect_generic_params(db, self.owner(db)),
        }
    }

    pub fn slot_for(self, db: &'db dyn HirAnalysisDb, key: ParamKey<'db>) -> Option<LoweredSlot> {
        self.keys(db)
            .iter()
            .position(|candidate| *candidate == key)
            .map(LoweredSlot)
    }

    pub fn key_at(self, db: &'db dyn HirAnalysisDb, slot: LoweredSlot) -> Option<ParamKey<'db>> {
        self.keys(db).get(slot.0).copied()
    }

    pub fn source_key(
        self,
        db: &'db dyn HirAnalysisDb,
        index: SourceParamIndex,
    ) -> Option<ParamKey<'db>> {
        let key = ParamKey::Source {
            owner: self.owner(db),
            index,
        };
        self.slot_for(db, key).map(|_| key)
    }

    pub fn formal_at(self, db: &'db dyn HirAnalysisDb, slot: LoweredSlot) -> Option<TyId<'db>> {
        self.param_set(db).params(db).get(slot.0).copied()
    }

    /// Resolves an original parameter occurrence in this schema's coordinate
    /// basis. Associated methods can also refer to their parent's original
    /// parameters, even though inherited formals are reminted in method scope.
    pub fn original_key(self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<ParamKey<'db>> {
        let param = ty.as_generic_param(db)?;
        let slot = LoweredSlot(param.idx);
        if self
            .formal_at(db, slot)
            .and_then(|formal| formal.as_generic_param(db))
            == Some(param)
        {
            return self.key_at(db, slot);
        }
        let key = self.parent_schema(db)?.original_key(db, ty)?;
        self.slot_for(db, key).map(|_| key)
    }

    pub(crate) fn original_key_from_precursor(
        self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
    ) -> Option<ParamKey<'db>> {
        let param = ty.as_generic_param(db)?;
        let set = self.param_set(db);
        let precursor = set.params_precursor(db).get(param.idx)?;
        let identity = precursor.identity(db, set.scope(db), param.idx, set.offset_to_explicit(db));
        if identity.as_ref() == Some(param) {
            self.key_at(db, LoweredSlot(param.idx))
        } else {
            None
        }
    }

    /// The formal for `slot` in declaration coordinates. An associated
    /// method's inherited slots use its parent's formals, since that is how
    /// the parent's declarations refer to them.
    pub fn declared_formal_at(
        self,
        db: &'db dyn HirAnalysisDb,
        slot: LoweredSlot,
    ) -> Option<TyId<'db>> {
        self.parent_schema(db)
            .zip(self.key_at(db, slot))
            .and_then(|(parent, key)| parent.formal_at(db, parent.slot_for(db, key)?))
            .or_else(|| self.formal_at(db, slot))
    }

    fn parent_schema(self, db: &'db dyn HirAnalysisDb) -> Option<Self> {
        match self.owner(db) {
            GenericParamOwner::Func(func) if func.is_associated_func(db) => {
                Some(Self::full(db, self.owner(db).parent(db)?))
            }
            _ => None,
        }
    }

    /// Resolves a declared occurrence in an explicitly chosen source basis.
    /// Source-only discovery must not query the full slot plan; only a full
    /// mapping may rebase a source occurrence into its corresponding key.
    pub fn original_key_in_basis(
        self,
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        basis: ParamBasis,
    ) -> Option<ParamKey<'db>> {
        if self.basis(db) == basis {
            return self.original_key(db, ty);
        }
        if self.basis(db) == ParamBasis::Full && basis == ParamBasis::Source {
            let source = param_schema(db, self.owner(db), ParamBasis::Source);
            let key = source.original_key(db, ty)?;
            return self.slot_for(db, key).map(|_| key);
        }
        None
    }

    pub fn allowed_default_dependencies(
        self,
        db: &'db dyn HirAnalysisDb,
        index: SourceParamIndex,
    ) -> Option<ParamDomainId<'db>> {
        let set = self.param_set(db);
        (index.0 < set.explicit_param_count(db)).then(|| {
            ParamDomainId::prefix(
                db,
                self,
                set.offset_to_explicit_params_position(db) + index.0,
            )
        })
    }

    pub(crate) fn explicit_default_dependencies(
        self,
        db: &'db dyn HirAnalysisDb,
        index: SourceParamIndex,
    ) -> Option<ParamDomainId<'db>> {
        let set = self.param_set(db);
        let offset = set.offset_to_explicit_params_position(db);
        (index.0 < set.explicit_param_count(db))
            .then(|| ParamDomainId::range(db, self, offset, index.0))
    }

    /// The source parameter whose allowed default dependencies are the
    /// leading `len` slots; the inverse of `allowed_default_dependencies`.
    pub(crate) fn default_dependency_index(
        self,
        db: &'db dyn HirAnalysisDb,
        len: usize,
    ) -> Option<SourceParamIndex> {
        let set = self.param_set(db);
        len.checked_sub(set.offset_to_explicit_params_position(db))
            .filter(|&index| index < set.explicit_param_count(db))
            .map(SourceParamIndex)
    }
}

/// A contiguous slice `start..start + len` of one parameter schema: the full
/// schema, a default's allowed prefix, an explicit-only default slice, or a
/// deferred const's capture set.
#[salsa::interned]
#[derive(Debug)]
pub struct ParamDomainId<'db> {
    #[returns(copy)]
    pub schema: ParamSchemaId<'db>,
    #[returns(copy)]
    pub start: usize,
    #[returns(copy)]
    pub len: usize,
}

impl<'db> ParamDomainId<'db> {
    pub fn full(db: &'db dyn HirAnalysisDb, schema: ParamSchemaId<'db>) -> Self {
        Self::range(db, schema, 0, schema.keys(db).len())
    }

    pub(crate) fn prefix(
        db: &'db dyn HirAnalysisDb,
        schema: ParamSchemaId<'db>,
        len: usize,
    ) -> Self {
        Self::range(db, schema, 0, len)
    }

    pub(crate) fn range(
        db: &'db dyn HirAnalysisDb,
        schema: ParamSchemaId<'db>,
        start: usize,
        len: usize,
    ) -> Self {
        assert!(
            start + len <= schema.keys(db).len(),
            "parameter domain exceeds schema"
        );
        Self::new(db, schema, start, len)
    }

    pub fn slots(self, db: &'db dyn HirAnalysisDb) -> impl Iterator<Item = LoweredSlot> {
        let start = self.start(db);
        (start..start + self.len(db)).map(LoweredSlot)
    }

    pub fn position_for(self, db: &'db dyn HirAnalysisDb, key: ParamKey<'db>) -> Option<usize> {
        let slot = self.schema(db).slot_for(db, key)?;
        let start = self.start(db);
        (slot.0 >= start && slot.0 < start + self.len(db)).then(|| slot.0 - start)
    }
}

#[derive(Debug, Clone)]
pub enum SubstError<'db> {
    InvalidDomain(ParamDomainId<'db>),
    WrongArity {
        domain: ParamDomainId<'db>,
        expected: usize,
        given: usize,
    },
    KeyOutsideDomain {
        domain: ParamDomainId<'db>,
        key: ParamKey<'db>,
    },
    ConflictingBinding {
        domain: ParamDomainId<'db>,
        key: ParamKey<'db>,
        first: TyId<'db>,
        second: TyId<'db>,
    },
    MissingArgument {
        domain: ParamDomainId<'db>,
        key: ParamKey<'db>,
    },
    WrongBasis {
        schema: ParamSchemaId<'db>,
        occurrence: TyId<'db>,
    },
    InvalidOperand(TyId<'db>),
}

#[derive(Debug, Clone)]
pub struct PartialSubst<'db> {
    domain: ParamDomainId<'db>,
    values: Vec<Option<TyId<'db>>>,
}

impl<'db> PartialSubst<'db> {
    pub fn domain(&self) -> ParamDomainId<'db> {
        self.domain
    }

    pub fn new(db: &'db dyn HirAnalysisDb, domain: ParamDomainId<'db>) -> Self {
        Self {
            domain,
            values: vec![None; domain.len(db)],
        }
    }

    pub fn bind(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        key: ParamKey<'db>,
        value: TyId<'db>,
    ) -> Result<(), SubstError<'db>> {
        let position = self
            .domain
            .position_for(db, key)
            .ok_or(SubstError::KeyOutsideDomain {
                domain: self.domain,
                key,
            })?;
        if let Some(first) = self.values[position]
            && first != value
        {
            return Err(SubstError::ConflictingBinding {
                domain: self.domain,
                key,
                first,
                second: value,
            });
        }
        self.values[position] = Some(value);
        Ok(())
    }

    pub fn get(&self, db: &'db dyn HirAnalysisDb, key: ParamKey<'db>) -> Option<TyId<'db>> {
        self.domain
            .position_for(db, key)
            .and_then(|position| self.values[position])
    }

    /// Completes the substitution, leaving unbound slots at their declaration
    /// formals.
    pub fn residualize(&self, db: &'db dyn HirAnalysisDb) -> CompleteSubst<'db> {
        let start = self.domain.start(db);
        CompleteSubst::from_optional_values(db, self.domain, |slot| self.values[slot.0 - start])
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct CompleteSubst<'db> {
    domain: ParamDomainId<'db>,
    values: Vec<TyId<'db>>,
}

impl<'db> CompleteSubst<'db> {
    pub fn new(
        domain: ParamDomainId<'db>,
        db: &'db dyn HirAnalysisDb,
        values: Vec<TyId<'db>>,
    ) -> Result<Self, SubstError<'db>> {
        if values.len() != domain.len(db) {
            return Err(SubstError::WrongArity {
                domain,
                expected: domain.len(db),
                given: values.len(),
            });
        }
        Ok(Self { domain, values })
    }

    /// A substitution over `owner`'s full parameter schema.
    pub fn for_owner(
        db: &'db dyn HirAnalysisDb,
        owner: GenericParamOwner<'db>,
        values: Vec<TyId<'db>>,
    ) -> Result<Self, SubstError<'db>> {
        Self::new(
            ParamDomainId::full(db, ParamSchemaId::full(db, owner)),
            db,
            values,
        )
    }

    /// Binds the leading slots of `domain` to `prefix` and leaves the remaining
    /// slots at their declaration formals.
    pub fn with_prefix(
        db: &'db dyn HirAnalysisDb,
        domain: ParamDomainId<'db>,
        prefix: &[TyId<'db>],
    ) -> Self {
        assert!(
            prefix.len() <= domain.len(db),
            "substitution prefix exceeds its domain"
        );
        let start = domain.start(db);
        Self::from_optional_values(db, domain, |slot| prefix.get(slot.0 - start).copied())
    }

    fn from_optional_values(
        db: &'db dyn HirAnalysisDb,
        domain: ParamDomainId<'db>,
        mut value: impl FnMut(LoweredSlot) -> Option<TyId<'db>>,
    ) -> Self {
        let schema = domain.schema(db);
        let values = domain
            .slots(db)
            .map(|slot| {
                value(slot).unwrap_or_else(|| {
                    schema
                        .formal_at(db, slot)
                        .expect("domain slot has a formal")
                })
            })
            .collect();
        Self { domain, values }
    }

    /// Extend a slice to a prefix, leaving earlier slots at their formals.
    pub(crate) fn with_leading_formals(self, db: &'db dyn HirAnalysisDb) -> Self {
        let start = self.domain.start(db);
        if start == 0 {
            return self;
        }
        let prefix = ParamDomainId::prefix(db, self.domain.schema(db), start + self.domain.len(db));
        Self::from_optional_values(db, prefix, |slot| {
            self.values.get(slot.0.checked_sub(start)?).copied()
        })
    }

    /// Maps each value while keeping the domain.
    pub fn map_values(&self, f: impl FnMut(TyId<'db>) -> TyId<'db>) -> Self {
        Self {
            domain: self.domain,
            values: self.values.iter().copied().map(f).collect(),
        }
    }

    pub fn domain(&self) -> ParamDomainId<'db> {
        self.domain
    }

    pub fn get(&self, db: &'db dyn HirAnalysisDb, key: ParamKey<'db>) -> Option<TyId<'db>> {
        self.domain
            .position_for(db, key)
            .and_then(|position| self.values.get(position).copied())
    }

    pub fn values(&self) -> &[TyId<'db>] {
        &self.values
    }

    pub fn into_values(self) -> Vec<TyId<'db>> {
        self.values
    }
}

#[salsa::tracked(returns(copy))]
pub fn param_schema<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    basis: ParamBasis,
) -> ParamSchemaId<'db> {
    let set = match basis {
        ParamBasis::Source => collect_source_generic_params(db, owner),
        ParamBasis::Full => collect_generic_params(db, owner),
    };
    debug_assert_eq!(set.basis(db), basis);
    let mut keys = vec![None; set.params_precursor(db).len()];
    if let GenericParamOwner::Func(func) = owner
        && func.is_associated_func(db)
        && let Some(parent) = owner.parent(db)
    {
        let parent_schema = param_schema(db, parent, ParamBasis::Full);
        for (slot, key) in parent_schema.keys(db).iter().copied().enumerate() {
            keys[slot] = Some(key);
        }
    } else if let GenericParamOwner::Trait(trait_) = owner
        && let Some(first) = keys.first_mut()
    {
        *first = Some(ParamKey::TraitSelf(trait_));
    }

    if let (GenericParamOwner::Func(func), ParamBasis::Full) = (owner, basis) {
        let plan = func_implicit_param_plan(db, func);
        for (effect_idx, slot) in plan.provider_param_index_by_effect.iter().enumerate() {
            if let Some(slot) = slot {
                keys[*slot] = Some(ParamKey::EffectProvider { func, effect_idx });
            }
        }
    }

    let offset = set.offset_to_explicit_params_position(db);
    for source_idx in 0..set.explicit_param_count(db) {
        keys[offset + source_idx] = Some(ParamKey::Source {
            owner,
            index: SourceParamIndex(source_idx),
        });
    }
    ParamSchemaId::new(
        db,
        owner,
        basis,
        keys.into_iter()
            .map(|key| key.expect("structural parameter has no logical identity"))
            .collect::<Vec<_>>(),
    )
}

impl<'db> GenericParamTypeSet<'db> {
    pub(crate) fn params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        evaluate_params_precursor(db, self)
    }

    pub(crate) fn explicit_params(self, db: &'db dyn HirAnalysisDb) -> &'db [TyId<'db>] {
        let offset = self.offset_to_explicit(db);
        &self.params(db)[offset..]
    }

    pub(crate) fn explicit_param_count(self, db: &'db dyn HirAnalysisDb) -> usize {
        self.params_precursor(db)
            .len()
            .saturating_sub(self.offset_to_explicit(db))
    }

    pub(crate) fn required_explicit_param_count(self, db: &'db dyn HirAnalysisDb) -> usize {
        self.params_precursor(db)[self.offset_to_explicit(db)..]
            .iter()
            .rposition(|param| param.default_hir_ty.is_none() && param.default_hir_const.is_none())
            .map_or(0, |idx| idx + 1)
    }

    pub(crate) fn empty(db: &'db dyn HirAnalysisDb, scope: ScopeId<'db>) -> Self {
        Self::new(db, Vec::new(), scope, 0, ParamBasis::Full)
    }

    pub(crate) fn trait_self(&self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let params = self.params_precursor(db);
        let cand = params.first()?;

        if cand.is_trait_self() {
            Some(cand.evaluate(db, self.scope(db), 0, self.offset_to_explicit(db)))
        } else {
            None
        }
    }

    pub(crate) fn offset_to_explicit_params_position(&self, db: &dyn HirAnalysisDb) -> usize {
        self.offset_to_explicit(db)
    }

    pub(crate) fn param_by_original_idx(
        &self,
        db: &'db dyn HirAnalysisDb,
        original_idx: usize,
    ) -> Option<TyId<'db>> {
        let idx = self.offset_to_explicit(db) + original_idx;
        self.params_precursor(db)
            .get(idx)
            .map(|p| p.evaluate(db, self.scope(db), idx, self.offset_to_explicit(db)))
    }
}

struct GenericParamCollector<'db> {
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    params: Vec<TyParamPrecursor<'db>>,
    offset_to_original: usize,
    basis: ParamBasis,
}

impl<'db> GenericParamCollector<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        owner: GenericParamOwner<'db>,
        include_func_implicit_params: bool,
    ) -> Self {
        let mut params = match owner {
            GenericParamOwner::Trait(_) => {
                vec![TyParamPrecursor::trait_self(db, None)]
            }

            GenericParamOwner::Func(func) if func.is_associated_func(db) => {
                func_inherited_param_precursors(db, func)
            }

            _ => vec![],
        };

        if include_func_implicit_params && let GenericParamOwner::Func(func) = owner {
            params.extend(func_implicit_param_plan(db, func).implicit_precursors);
        }

        let offset_to_original = params.len();
        Self {
            db,
            owner,
            params,
            offset_to_original,
            basis: if include_func_implicit_params {
                ParamBasis::Full
            } else {
                ParamBasis::Source
            },
        }
    }

    fn collect_generic_params(&mut self) {
        let hir_db = self.db;
        let params = self.owner.params(hir_db);
        for GenericParamView { param, .. } in params {
            match param {
                GenericParam::Type(param) => {
                    let name = param.name;

                    let kind = lower_kind_in_bounds_in_scope(
                        hir_db,
                        self.owner.scope(),
                        param.bounds.as_slice(),
                    );
                    let default_hir_ty = param.default_ty;
                    self.params
                        .push(TyParamPrecursor::ty_param(name, kind, default_hir_ty));
                }

                GenericParam::Const(param) => {
                    let name = param.name;
                    let hir_ty = param.ty.to_opt();
                    let default = param.default;

                    self.params
                        .push(TyParamPrecursor::const_ty_param(name, hir_ty, default))
                }
            }
        }
    }

    fn collect_kind_in_where_clause(&mut self) {
        let Some(where_clause_owner) = self.owner.where_clause_owner() else {
            return;
        };

        let hir_db = self.db;
        let where_clause = where_clause_owner.clause(hir_db);
        for pred in where_clause.predicates(hir_db) {
            let Some(kind) = pred.kind(self.db) else {
                continue;
            };

            // Kind bound on a concrete type parameter in this owner.
            if let Some(orig_idx) = pred.param_original_index(hir_db) {
                let idx = orig_idx + self.offset_to_original;
                if let Some(param) = self.params.get_mut(idx)
                    && param.kind.is_none()
                    && !param.is_const_ty()
                {
                    param.kind = Some(kind.clone());
                }
                continue;
            }

            // Kind bound on `Self` in a trait owner.
            if pred.is_self_subject(hir_db)
                && matches!(self.owner, GenericParamOwner::Trait(_))
                && let Some(trait_self) = self.trait_self_ty_mut()
                && trait_self.kind.is_none()
            {
                trait_self.kind = Some(kind);
            }
        }
    }

    fn finalize(mut self) -> GenericParamTypeSet<'db> {
        self.collect_generic_params();
        self.collect_kind_in_where_clause();

        GenericParamTypeSet::new(
            self.db,
            self.params,
            self.owner.scope(),
            self.offset_to_original,
            self.basis,
        )
    }

    fn trait_self_ty_mut(&mut self) -> Option<&mut TyParamPrecursor<'db>> {
        let cand = self.params.get_mut(0)?;
        cand.is_trait_self().then_some(cand)
    }
}

#[doc(hidden)]
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct TyParamPrecursor<'db> {
    name: Partial<IdentId<'db>>,
    kind: Option<Kind<'db>>,
    variant: Variant<'db>,
    default_hir_ty: Option<HirTyId<'db>>, // Only used for type params
    default_hir_const: Option<Body<'db>>, // Only used for const params
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
enum Variant<'db> {
    TraitSelf,
    Normal,
    Const(Option<HirTyId<'db>>),
    EffectProvider,
}

impl<'db> TyParamPrecursor<'db> {
    fn evaluate(
        &self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        lowered_idx: usize,
        explicit_offset: usize,
    ) -> TyId<'db> {
        self.evaluate_with(db, scope, lowered_idx, explicit_offset, || {
            self.declared_const_ty(db, scope)
                .unwrap_or_else(|| TyId::invalid(db, InvalidCause::Other))
        })
    }

    /// The parameter, with `const_ty` giving the type of a const parameter.
    fn evaluate_with(
        &self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        lowered_idx: usize,
        explicit_offset: usize,
        const_ty: impl FnOnce() -> TyId<'db>,
    ) -> TyId<'db> {
        let Some(param) = self.identity(db, scope, lowered_idx, explicit_offset) else {
            return TyId::invalid(db, InvalidCause::Other);
        };
        if self.is_const_ty() {
            let ty = non_recursive_const_param_ty(db, &param, const_ty());
            let const_ty = ConstTyId::new(db, ConstTyData::TyParam(param, ty));
            TyId::const_ty(db, const_ty)
        } else {
            TyId::new(db, TyData::TyParam(param))
        }
    }

    fn identity(
        &self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        lowered_idx: usize,
        explicit_offset: usize,
    ) -> Option<TyParam<'db>> {
        let name = self.name.to_opt()?;
        let kind = self.kind.clone().unwrap_or(Kind::Star);
        Some(match self.variant {
            Variant::TraitSelf => TyParam::trait_self(db, kind, scope),
            Variant::Normal | Variant::Const(Some(_)) => TyParam::normal_param(
                name,
                lowered_idx,
                kind,
                scope,
                lowered_idx.checked_sub(explicit_offset),
            ),
            Variant::EffectProvider => TyParam::effect_provider_param(name, lowered_idx, scope),
            Variant::Const(None) => return None,
        })
    }

    fn ty_param(
        name: Partial<IdentId<'db>>,
        kind: Option<Kind<'db>>,
        default_hir_ty: Option<HirTyId<'db>>,
    ) -> Self {
        Self {
            name,
            kind,
            variant: Variant::Normal,
            default_hir_ty,
            default_hir_const: None,
        }
    }

    fn const_ty_param(
        name: Partial<IdentId<'db>>,
        ty: Option<HirTyId<'db>>,
        default: Option<Body<'db>>,
    ) -> Self {
        Self {
            name,
            kind: None,
            variant: Variant::Const(ty),
            default_hir_ty: None,
            default_hir_const: default,
        }
    }

    fn effect_provider_param(name: Partial<IdentId<'db>>) -> Self {
        Self {
            name,
            kind: Some(Kind::Star),
            variant: Variant::EffectProvider,
            default_hir_ty: None,
            default_hir_const: None,
        }
    }

    fn trait_self(db: &'db dyn HirAnalysisDb, kind: Option<Kind<'db>>) -> Self {
        let name = Partial::Present(IdentId::make_self_ty(db));
        Self {
            name,
            kind,
            variant: Variant::TraitSelf,
            default_hir_ty: None,
            default_hir_const: None,
        }
    }

    fn is_trait_self(&self) -> bool {
        matches!(self.variant, Variant::TraitSelf)
    }

    fn is_const_ty(&self) -> bool {
        matches!(self.variant, Variant::Const(_))
    }

    fn declared_const_ty(
        &self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
    ) -> Option<TyId<'db>> {
        let Variant::Const(Some(ty)) = self.variant else {
            return None;
        };
        let assumptions = generic_param_owner_assumptions(db, scope);
        Some(lower_const_ty_ty(db, scope, ty, assumptions))
    }
}

/// `ty` as the declared type of the const parameter `param`, or an error if
/// it names `param` itself or a const parameter whose type is that error.
/// Such a type has no finite value: in `trait Tr<const N: Self::A>`, `N` has
/// the type `<Self as Tr<N>>::A`, in which `N` again has that type, so
/// evaluating the parameter list would not settle. The error settles it and
/// is reported at the written type.
fn non_recursive_const_param_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    param: &TyParam<'db>,
    ty: TyId<'db>,
) -> TyId<'db> {
    struct Recursive<'a, 'db> {
        db: &'db dyn HirAnalysisDb,
        param: &'a TyParam<'db>,
        found: bool,
    }
    impl<'db> TyVisitor<'db> for Recursive<'_, 'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_const_param(&mut self, param: &TyParam<'db>, _: TyId<'db>) {
            self.found |= param == self.param;
        }
        fn visit_invalid(&mut self, cause: &InvalidCause<'db>) {
            self.found |= matches!(cause, InvalidCause::RecursiveConstParamTy);
        }
    }
    let mut visitor = Recursive {
        db,
        param,
        found: false,
    };
    visitor.visit_ty(ty);
    if visitor.found {
        TyId::invalid(db, InvalidCause::RecursiveConstParamTy)
    } else {
        ty
    }
}

/// Returns the universal kind binders (`kind K`) declared on `owner`.
/// Only `Trait` and `ImplTrait` headers admit kind binders.
pub(crate) fn owner_kind_params<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Vec<super::ty_def::KindParam<'db>> {
    if !matches!(
        owner,
        GenericParamOwner::Trait(_) | GenericParamOwner::ImplTrait(_)
    ) {
        return Vec::new();
    }
    let scope = owner.scope();
    owner
        .params_list(db)
        .kind_params(db)
        .iter()
        .enumerate()
        .filter_map(|(idx, kp)| {
            let name = kp.name.to_opt()?;
            Some(super::ty_def::KindParam { scope, idx, name })
        })
        .collect()
}

/// Index the header once for both kind lowering and unbound-name checks.
/// A duplicate is diagnosed separately and still resolves to the first binder.
#[salsa::tracked(returns(ref))]
fn kind_params_by_name<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> FxHashMap<IdentId<'db>, super::ty_def::KindParam<'db>> {
    let mut params = FxHashMap::default();
    for param in owner_kind_params(db, owner) {
        params.entry(param.name).or_insert(param);
    }
    params
}

/// Resolves a kind variable name `name` in `scope`, checking `Trait` and
/// `ImplTrait` headers (and the enclosing `Trait` or `ImplTrait` for a method).
fn resolve_kind_param_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    name: IdentId<'db>,
) -> Option<super::ty_def::KindParam<'db>> {
    let find_in_owner = |owner| kind_params_by_name(db, owner).get(&name).copied();
    match scope.item() {
        ItemKind::Trait(t) => find_in_owner(GenericParamOwner::Trait(t)),
        ItemKind::ImplTrait(it) => find_in_owner(GenericParamOwner::ImplTrait(it)),
        ItemKind::Func(_) => {
            let parent = scope.parent(db)?;
            match parent.item() {
                ItemKind::Trait(t) => find_in_owner(GenericParamOwner::Trait(t)),
                ItemKind::ImplTrait(it) => find_in_owner(GenericParamOwner::ImplTrait(it)),
                _ => None,
            }
        }
        _ => None,
    }
}

/// Computes the solved kind substitution for a `TraitInstId`'s `kind K`
/// parameters by unifying the trait's formal parameter kinds against the
/// actual argument kinds in `trait_inst`.
pub(crate) fn solve_trait_kind_subst<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_inst: super::trait_def::TraitInstId<'db>,
) -> Option<KindSubst<'db>> {
    let trait_ = trait_inst.def(db);
    let kind_params = owner_kind_params(db, GenericParamOwner::Trait(trait_));
    if kind_params.is_empty() {
        return Some(KindSubst::new());
    }
    let mut unifier = super::ty_def::KindMatcher::default();
    let var_map: KindSubst<'db> = kind_params
        .iter()
        .map(|&kp| (kp, unifier.fresh_var()))
        .collect();
    let formals = trait_.params(db);
    let actuals = trait_inst.args(db);
    if formals.len() != actuals.len() {
        return None;
    }
    for (&formal, &actual) in formals.iter().zip(actuals.iter()) {
        let expected = formal.kind(db).subst_kind_params(&var_map);
        unifier.unify(&expected, actual.kind(db)).ok()?;
    }
    var_map
        .into_iter()
        .map(|(kp, kv)| unifier.solution(&kv).map(|kind| (kp, kind)))
        .collect()
}

fn lower_kind_with<'db>(
    kind: &HirKindBound,
    resolve: &mut impl FnMut(&str) -> Kind<'db>,
) -> Kind<'db> {
    match kind {
        HirKindBound::Mono => Kind::Star,
        HirKindBound::Constraint => Kind::Constraint,
        HirKindBound::Shape => Kind::Shape,
        HirKindBound::Param(name) => resolve(name),
        HirKindBound::Abs(lhs, rhs) => {
            let mut lower = |part: &Partial<Box<HirKindBound>>| match part {
                Partial::Present(inner) => lower_kind_with(inner, resolve),
                Partial::Absent => Kind::Any,
            };
            Kind::abs(lower(lhs), lower(rhs))
        }
    }
}

pub(crate) fn lower_kind<'db>(kind: &HirKindBound) -> Kind<'db> {
    lower_kind_with(kind, &mut |_| Kind::Any)
}

pub(crate) fn kind_bound_has_param(kind: &HirKindBound) -> bool {
    match kind {
        HirKindBound::Param(_) => true,
        HirKindBound::Abs(lhs, rhs) => {
            matches!(lhs, Partial::Present(l) if kind_bound_has_param(l))
                || matches!(rhs, Partial::Present(r) if kind_bound_has_param(r))
        }
        HirKindBound::Mono | HirKindBound::Constraint | HirKindBound::Shape => false,
    }
}

/// Keep the recovered kind and the first unbound name from the same traversal.
/// An unknown name becomes `Any` for recovery, but is an error at the bound.
pub(crate) fn resolve_kind_bound<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    kind: &HirKindBound,
) -> (Kind<'db>, Option<IdentId<'db>>) {
    let mut missing = None;
    let resolved = lower_kind_with(kind, &mut |name| {
        let name = IdentId::new(db, name);
        match resolve_kind_param_in_scope(db, scope, name) {
            Some(param) => Kind::Param(Box::new(param)),
            None => {
                missing.get_or_insert(name);
                Kind::Any
            }
        }
    });
    (resolved, missing)
}

pub(crate) fn lower_kind_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    kind: &HirKindBound,
) -> Kind<'db> {
    resolve_kind_bound(db, scope, kind).0
}

/// Helper for extracting a lowered kind from a slice of HIR `TypeBound`s.
/// Returns the first kind bound if present.
pub(crate) fn lower_kind_in_bounds<'db>(bounds: &[TypeBound<'db>]) -> Option<Kind<'db>> {
    for bound in bounds {
        if let TypeBound::Kind(Partial::Present(k)) = bound {
            return Some(lower_kind(k));
        }
    }
    None
}

pub(crate) fn lower_kind_in_bounds_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    bounds: &[TypeBound<'db>],
) -> Option<Kind<'db>> {
    for bound in bounds {
        if let TypeBound::Kind(Partial::Present(k)) = bound {
            return Some(lower_kind_in_scope(db, scope, k));
        }
    }
    None
}

#[cfg(test)]
mod trait_family_repr_tests {
    use super::*;
    use crate::{
        hir_def::{
            AssocTypeGenericArg, PathKind, TraitRefId, TypeGenericArg, TypeId, TypeKind,
            prim_ty::{PrimTy as HirPrimTy, UintTy as HirUintTy},
        },
        test_db::HirAnalysisTestDb,
    };

    fn path_from_segs<'db>(
        db: &'db HirAnalysisTestDb,
        segs: &[(&str, GenericArgListId<'db>)],
    ) -> PathId<'db> {
        let mut parent = None;
        for &(name, args) in segs {
            parent = Some(PathId::new(
                db,
                PathKind::Ident {
                    ident: Partial::Present(IdentId::new(db, name.to_string())),
                    generic_args: args,
                },
                parent,
            ));
        }
        parent.expect("non-empty segment list")
    }

    fn path_hir_ty<'db>(db: &'db HirAnalysisTestDb, name: &str) -> TypeId<'db> {
        TypeId::new(
            db,
            TypeKind::Path(Partial::Present(PathId::from_str(db, name))),
        )
    }

    fn mk_assoc<'db>(db: &'db HirAnalysisTestDb, name: &str, ty: TypeId<'db>) -> GenericArg<'db> {
        GenericArg::AssocType(AssocTypeGenericArg {
            name: Partial::Present(IdentId::new(db, name.to_string())),
            mode: None,
            ty: Partial::Present(ty),
        })
    }

    #[test]
    fn valid_trait_path_agrees_with_ordinary_resolver_while_definition_lookup_recovers_faults() {
        use crate::analysis::name_resolution::{
            resolve_trait_path_definition, resolve_trait_path_with_observer_and_minter,
        };

        let mut db = HirAnalysisTestDb::default();
        let source = r#"
pub trait Top {}
mod m {
    pub trait Tr {}
}
mod sub {
    fn anchor() {}
}
struct S {}
trait Outer {
    type Assoc
}
trait Gen<A> {}
"#;
        let file = db.new_stand_alone("trait_path_def.fe".into(), source);
        let (top_mod, _) = db.top_mod(file);
        let root_scope = top_mod.scope();
        let assumptions = PredicateListId::empty_list(&db);
        let cx = LoweringContext::new();
        let sub_scope = top_mod
            .all_mods(&db)
            .iter()
            .find(|m| m.name(&db).to_opt().is_some_and(|n| n.data(&db) == "sub"))
            .unwrap()
            .scope();
        let outer_trait = *top_mod
            .all_traits(&db)
            .iter()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Outer"))
            .unwrap();
        let gen_trait = *top_mod
            .all_traits(&db)
            .iter()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Gen"))
            .unwrap();
        let m_tr = *top_mod
            .all_traits(&db)
            .iter()
            .find(|t| t.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Tr"))
            .unwrap();

        let empty = GenericArgListId::given(&db, vec![]);
        let one_u8 = GenericArgListId::given1_type(&db, path_hir_ty(&db, "u8"));
        let none = GenericArgListId::none(&db);
        let ordinary_trait = |path, scope| match resolve_trait_path_with_observer_and_minter(
            &db,
            path,
            scope,
            assumptions,
            &mut |_, _| {},
            &cx,
        ) {
            Ok(PathRes::Trait(inst)) => Some(inst.def(&db)),
            _ => None,
        };

        // Module, self, ingot, and super with none or empty `<>` are valid; with `<u8>` they are
        // invalid, while declaration lookup for diagnostics still finds the trait declaration.
        for (prefix, tail, scope) in [
            ("m", "Tr", root_scope),
            ("self", "Top", root_scope),
            ("ingot", "Top", root_scope),
            ("super", "Top", sub_scope),
        ] {
            let p_none = path_from_segs(&db, &[(prefix, none), (tail, none)]);
            let p_empty = path_from_segs(&db, &[(prefix, empty), (tail, none)]);
            let p_arg = path_from_segs(&db, &[(prefix, one_u8), (tail, none)]);
            let expected = resolve_valid_trait_path(&db, p_none, scope, assumptions, &cx);
            assert!(expected.is_some(), "{prefix}::{tail} should resolve");
            assert_eq!(expected, ordinary_trait(p_none, scope));
            assert_eq!(
                resolve_valid_trait_path(&db, p_empty, scope, assumptions, &cx),
                expected,
                "{prefix}<>::{tail} must agree with ordinary resolver"
            );
            assert_eq!(
                resolve_valid_trait_path(&db, p_arg, scope, assumptions, &cx),
                None,
                "{prefix}<u8>::{tail} must be rejected as an invalid trait path"
            );
            assert_eq!(
                resolve_trait_path_definition(&db, p_arg, scope),
                expected,
                "{prefix}<u8>::{tail} must still resolve to its declaration for diagnostics"
            );
        }

        // Library root `core` with none, `<>`, `<u8>`.
        let core_none = path_from_segs(&db, &[("core", none), ("ops", none), ("Add", none)]);
        let core_empty = path_from_segs(&db, &[("core", empty), ("ops", none), ("Add", none)]);
        let core_arg = path_from_segs(&db, &[("core", one_u8), ("ops", none), ("Add", none)]);
        let add_trait = resolve_valid_trait_path(&db, core_none, root_scope, assumptions, &cx);
        assert!(add_trait.is_some());
        assert_eq!(
            resolve_valid_trait_path(&db, core_empty, root_scope, assumptions, &cx),
            add_trait
        );
        assert_eq!(
            resolve_valid_trait_path(&db, core_arg, root_scope, assumptions, &cx),
            None
        );
        assert_eq!(
            resolve_trait_path_definition(&db, core_arg, root_scope),
            add_trait
        );

        // Paths through a trait must match the ordinary resolver by construction.
        let trait_self = path_from_segs(&db, &[("Outer", none), ("Self", none)]);
        assert_eq!(
            resolve_valid_trait_path(&db, trait_self, root_scope, assumptions, &cx),
            Some(outer_trait)
        );
        assert_eq!(ordinary_trait(trait_self, root_scope), Some(outer_trait));

        let mod_trait_self = path_from_segs(&db, &[("m", none), ("Tr", none), ("Self", none)]);
        assert_eq!(
            resolve_valid_trait_path(&db, mod_trait_self, root_scope, assumptions, &cx),
            Some(m_tr)
        );
        assert_eq!(ordinary_trait(mod_trait_self, root_scope), Some(m_tr));

        let double_self = path_from_segs(&db, &[("Outer", none), ("Self", none), ("Self", none)]);
        assert_eq!(
            resolve_valid_trait_path(&db, double_self, root_scope, assumptions, &cx),
            Some(outer_trait)
        );
        assert_eq!(ordinary_trait(double_self, root_scope), Some(outer_trait));

        let gen_self_ok = path_from_segs(&db, &[("Gen", one_u8), ("Self", one_u8)]);
        assert_eq!(
            resolve_valid_trait_path(&db, gen_self_ok, root_scope, assumptions, &cx),
            Some(gen_trait)
        );
        assert_eq!(ordinary_trait(gen_self_ok, root_scope), Some(gen_trait));

        let gen_self_missing = path_from_segs(&db, &[("Gen", none), ("Self", one_u8)]);
        assert_eq!(
            resolve_valid_trait_path(&db, gen_self_missing, root_scope, assumptions, &cx),
            None
        );
        assert_eq!(ordinary_trait(gen_self_missing, root_scope), None);

        let trait_assoc = path_from_segs(&db, &[("Outer", none), ("Assoc", none)]);
        assert_eq!(
            resolve_valid_trait_path(&db, trait_assoc, root_scope, assumptions, &cx),
            None
        );
        assert_eq!(ordinary_trait(trait_assoc, root_scope), None);

        // Non-trait non-final segments and bare `Self` are rejected identically.
        for bad_prefix in ["S", "Outer", "u8"] {
            let p = path_from_segs(&db, &[(bad_prefix, none), ("Top", none)]);
            assert_eq!(
                resolve_valid_trait_path(&db, p, root_scope, assumptions, &cx),
                None
            );
            assert_eq!(ordinary_trait(p, root_scope), None);
        }
        assert_eq!(
            resolve_valid_trait_path(
                &db,
                PathId::self_ty(&db, none),
                root_scope,
                assumptions,
                &cx
            ),
            None
        );
        assert_eq!(
            resolve_valid_trait_path(
                &db,
                PathId::self_ty(&db, none),
                outer_trait.scope(),
                assumptions,
                &cx
            ),
            None
        );
        assert_eq!(
            resolve_trait_path_definition(&db, PathId::self_ty(&db, none), outer_trait.scope()),
            Some(outer_trait)
        );
    }

    #[test]
    fn infer_or_mode_arg_before_cyclic_assoc_binding_does_not_cycle() {
        for (name, arg, expected_code) in [
            ("infer_cycle.fe", "_", "3-0094"),
            ("mode_cycle.fe", "ref", "3-0083"),
        ] {
            let mut db = HirAnalysisTestDb::default();
            let source = format!(
                r#"
trait Tr<T> {{
    type Out
}}
fn caller<X: Tr<{arg}, Out = [u8; {{ helper() }}]>>() {{}}
const fn helper() -> usize {{
    let _f = caller<u8>
    1
}}
"#
            );
            let file = db.new_stand_alone(name.into(), &source);
            let (top_mod, _) = db.top_mod(file);
            let codes: Vec<String> = db
                .run_on_top_mod(top_mod)
                .into_iter()
                .map(|diag| diag.to_complete(&db).error_code.to_string())
                .collect();
            assert_eq!(codes, vec![expected_code.to_string()]);
        }
    }

    #[test]
    fn nested_ref_bindings_lower_their_payload_once() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "nested_ref_bindings.fe".into(),
            "trait D { shape Step }\nstruct Fam<P: * -> Constraint> {}\n",
        );
        let (top_mod, _) = db.top_mod(file);
        let leaf = path_hir_ty(&db, "u8");
        let mut nested = leaf;
        let depth = 8;
        for _ in 0..depth {
            let payload = TypeId::new(&db, TypeKind::Mode(TypeMode::Ref, Partial::Present(nested)));
            let binding = GenericArg::AssocType(AssocTypeGenericArg {
                name: Partial::Present(IdentId::new(&db, "Step")),
                mode: Some(TypeMode::Ref),
                ty: Partial::Present(payload),
            });
            let args = GenericArgListId::given(&db, vec![binding]);
            let path = path_from_segs(&db, &[("D", args)]);
            let family = TypeId::new(
                &db,
                TypeKind::TraitFamily(Partial::Present(TraitRefId::new(
                    &db,
                    Partial::Present(path),
                ))),
            );
            let args = GenericArgListId::given(
                &db,
                vec![GenericArg::Type(TypeGenericArg {
                    ty: Partial::Present(family),
                })],
            );
            nested = TypeId::new(
                &db,
                TypeKind::Path(Partial::Present(path_from_segs(&db, &[("Fam", args)]))),
            );
        }
        let lowering = LoweringContext::new().recording_resolutions();
        let lowered = lower_hir_ty_with_minter(
            &db,
            nested,
            top_mod.scope(),
            PredicateListId::empty_list(&db),
            &lowering,
        );
        assert!(!lowered.has_invalid(&db));
        let resolvings = lowering.into_resolutions();
        let resolution_count = |name: &str| {
            resolvings
                .iter()
                .filter(|(path, _)| {
                    path.ident(&db)
                        .to_opt()
                        .is_some_and(|id| id.data(&db).as_str() == name)
                })
                .count()
        };
        assert_eq!(resolution_count("u8"), 1);
        assert_eq!(resolution_count("Fam"), depth);
    }

    #[test]
    fn lower_trait_family_builds_canonical_constraint_constructor() {
        let mut db = HirAnalysisTestDb::default();
        let source = r#"
mod m {
    pub trait HasItems<A> {
        type First
        type Second
    }
}
"#;
        let file = db.new_stand_alone("family_repr.fe".into(), source);
        let (top_mod, _) = db.top_mod(file);
        let scope = top_mod.scope();
        let assumptions = PredicateListId::empty_list(&db);

        let none = GenericArgListId::none(&db);
        let empty = GenericArgListId::given(&db, vec![]);
        let u8_ty = path_hir_ty(&db, "u8");
        let bool_ty = path_hir_ty(&db, "bool");
        let args_ab = GenericArgListId::given(
            &db,
            vec![
                GenericArg::Type(TypeGenericArg {
                    ty: Partial::Present(u8_ty),
                }),
                mk_assoc(&db, "First", u8_ty),
                mk_assoc(&db, "Second", bool_ty),
            ],
        );
        let args_ba = GenericArgListId::given(
            &db,
            vec![
                GenericArg::Type(TypeGenericArg {
                    ty: Partial::Present(u8_ty),
                }),
                mk_assoc(&db, "Second", bool_ty),
                mk_assoc(&db, "First", u8_ty),
            ],
        );

        let path_ab = path_from_segs(&db, &[("m", none), ("HasItems", args_ab)]);
        let path_ba = path_from_segs(&db, &[("m", empty), ("HasItems", args_ba)]);
        let lower_fam = |path| {
            lower_hir_ty(
                &db,
                TypeId::new(
                    &db,
                    TypeKind::TraitFamily(Partial::Present(TraitRefId::new(
                        &db,
                        Partial::Present(path),
                    ))),
                ),
                scope,
                assumptions,
            )
        };
        let fam_ab = lower_fam(path_ab);
        let fam_ba = lower_fam(path_ba);

        // Order of associated bindings and empty `<>` on `m` produce the same canonical family.
        assert_eq!(fam_ab, fam_ba);
        assert!(!fam_ab.has_invalid(&db));
        assert!(matches!(
            fam_ab.base_ty(&db).data(&db),
            TyData::TyBase(TyBase::TraitFamily(_))
        ));
        assert_eq!(*fam_ab.kind(&db), Kind::abs(Kind::Star, Kind::Constraint));
        assert!(fam_ab.kind(&db).yields_constraint());
        assert!(!fam_ab.is_star_kind(&db));

        // Applying the family to a subject yields a Constraint-kinded goal.
        let subject = TyId::from_hir_prim_ty(&db, HirPrimTy::Uint(HirUintTy::U8));
        let applied = TyId::app(&db, fam_ab, subject);
        assert_eq!(*applied.kind(&db), Kind::Constraint);
        assert!(applied.kind(&db).yields_constraint());
        assert!(!applied.is_star_kind(&db));
        assert_eq!(
            applied.pretty_print(&db),
            "u8: HasItems<u8, First = u8, Second = bool>"
        );
        assert_eq!(subject.kind(&db), &Kind::Star);
    }

    #[test]
    fn caller_kind_variables_survive_family_application() {
        use crate::analysis::ty::{ty_def::TyVarSort, unify::UnificationTable};
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "caller_kinds.fe".into(),
            "trait Both<kind K, A: (K), B: (K)> {}",
        );
        let (module, _) = db.top_mod(file);
        let family = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                module.all_traits(&db)[0],
                2,
                Vec::new(),
            ))),
        );
        let mut table = UnificationTable::new(&db);
        for _ in 0..3 {
            let kind = table.fresh_kind_var();
            let arg = table.new_var(TyVarSort::General, &kind);
            let partial = TyId::app(&db, family, arg);
            assert_eq!(partial.applicable_ty(&db).unwrap().kind, kind);
            assert!(!TyId::app(&db, partial, arg).has_invalid(&db));
        }
    }

    #[test]
    fn recursive_family_keeps_distinct_caller_and_callee_binders() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "two_kinds.fe".into(),
            "trait Multi<kind K, kind L, A: (K), B: (L), C: (K)> {}",
        );
        let (module, _) = db.top_mod(file);
        let multi = module.all_traits(&db)[0];
        let rigid = multi.params(&db)[2];
        let family = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                multi,
                3,
                Vec::new(),
            ))),
        );
        let prefix = TyId::app(&db, TyId::app(&db, family, rigid), TyId::bool(&db));
        assert_eq!(prefix.applicable_ty(&db).unwrap().kind, *rigid.kind(&db));
        assert!(!TyId::app(&db, prefix, rigid).has_invalid(&db));
        assert!(TyId::app(&db, prefix, TyId::bool(&db)).has_invalid(&db));
    }

    #[test]
    fn recursive_family_keeps_the_first_rigid_argument() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "recursive_kind.fe".into(),
            "trait Both<kind K, A: (K), B: (K)> {}",
        );
        let (module, _) = db.top_mod(file);
        let both = module.all_traits(&db)[0];
        let params = both.params(&db);
        let family = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                both,
                2,
                Vec::new(),
            ))),
        );
        let first = TyId::app(&db, family, params[1]);
        assert!(!TyId::app(&db, first, params[2]).has_invalid(&db));
        assert!(TyId::app(&db, first, TyId::bool(&db)).has_invalid(&db));
        assert_eq!(
            GenericParamOwner::Trait(both)
                .params_list(&db)
                .pretty_print_params(&db),
            "<kind K, A: (K), B: (K)>"
        );
    }

    #[test]
    fn trait_kind_solution_rejects_conflict_and_incomplete_arguments() {
        use crate::analysis::ty::trait_def::TraitInstId;
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "kind_solution.fe".into(),
            "trait Both<kind K, A: (K), B: (K)> {}",
        );
        let (module, _) = db.top_mod(file);
        let both = module.all_traits(&db)[0];
        let byte = TyId::from_hir_prim_ty(&db, HirPrimTy::Uint(HirUintTy::U8));
        let family = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                both,
                0,
                Vec::new(),
            ))),
        );
        let solve =
            |args| super::solve_trait_kind_subst(&db, TraitInstId::new_simple(&db, both, args));
        assert!(solve(vec![byte, byte, family]).is_none());
        assert!(solve(vec![byte, byte]).is_none());
        let binder = owner_kind_params(&db, GenericParamOwner::Trait(both))[0];
        let solution = solve(vec![byte, byte, byte]).unwrap();
        assert_eq!(solution.get(&binder), Some(&Kind::Star));
    }

    #[test]
    fn const_slot_family_uses_typed_const_arrow_kind() {
        let mut db = HirAnalysisTestDb::default();
        let source = "trait Fixed<const N: usize> {}\n";
        let file = db.new_stand_alone("family_const_kind.fe".into(), source);
        let (top_mod, _) = db.top_mod(file);
        let fixed = top_mod.all_traits(&db)[0];

        let usize_ty = TyId::from_hir_prim_ty(&db, HirPrimTy::Uint(HirUintTy::Usize));
        let u8_ty = TyId::from_hir_prim_ty(&db, HirPrimTy::Uint(HirUintTy::U8));
        let head = TyId::new(
            &db,
            TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
                &db,
                fixed,
                1,
                Vec::new(),
            ))),
        );

        let expected_head_kind =
            Kind::const_arrow(&db, usize_ty, Kind::abs(Kind::Star, Kind::Constraint));
        assert_eq!(*head.kind(&db), expected_head_kind);
        assert!(head.kind(&db).yields_constraint());
        assert!(!head.is_star_kind(&db));
        assert_eq!(
            head.kind(&db).pretty_print(&db),
            "const usize -> * -> Constraint"
        );
        let two_type_slots = Kind::abs(Kind::Star, Kind::abs(Kind::Star, Kind::Constraint));
        assert!(!two_type_slots.does_match(head.kind(&db)));

        // Applying a matching usize constant produces `* -> Constraint`;
        // applying a type or a bool constant fails via `TyId::app`'s single rule.
        let four = TyId::const_ty(&db, ConstTyId::integer(&db, usize_ty, 4usize.into()));
        let fam = TyId::app(&db, head, four);
        assert!(!fam.has_invalid(&db));
        assert_eq!(*fam.kind(&db), Kind::abs(Kind::Star, Kind::Constraint));

        let bad_ty = TyId::app(&db, head, u8_ty);
        assert!(bad_ty.has_invalid(&db));
        assert_eq!(
            super::super::ty_error::first_invalid_ty_cause(&db, bad_ty),
            Some(InvalidCause::ConstTyExpected { expected: usize_ty })
        );

        let bad_const = TyId::const_ty(&db, ConstTyId::integer(&db, u8_ty, 1usize.into()));
        let bad_const_app = TyId::app(&db, head, bad_const);
        assert!(bad_const_app.has_invalid(&db));
        assert_eq!(
            super::super::ty_error::first_invalid_ty_cause(&db, bad_const_app),
            Some(InvalidCause::ConstTyMismatch {
                expected: usize_ty,
                given: u8_ty,
            })
        );
    }

    #[test]
    fn explicit_only_domain_position_for_excluded_self_slot_returns_none() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("excluded_self_slot.fe".into(), "trait Foo<T, U> {}\n");
        let (top_mod, _) = db.top_mod(file);
        let trait_ = top_mod.all_traits(&db)[0];
        let owner = GenericParamOwner::Trait(trait_);
        let schema = ParamSchemaId::full(&db, owner);
        let explicit_domain = ParamDomainId::range(&db, schema, 1, schema.keys(&db).len() - 1);
        let self_key = schema.keys(&db)[0];
        assert_eq!(explicit_domain.start(&db), 1);
        assert_eq!(explicit_domain.position_for(&db, self_key), None);
        let first_explicit_key = schema.keys(&db)[1];
        assert_eq!(
            explicit_domain.position_for(&db, first_explicit_key),
            Some(0)
        );
    }
}
