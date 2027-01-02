mod callable;
mod const_requirements;
use const_requirements::PathRequirements;
pub(crate) use const_requirements::{
    ConstructedAliasInstantiation, ConstructedTypeValidity, canonical_size_equality_const,
    check_declared_type_requirements, check_formed_alias_apps_validity, constructed_type_validity,
    instantiate_constructed_alias, written_type_bounds,
};
pub use const_requirements::{EvaluationStop, RequirementFailure};
mod contract;
mod effect_env;
pub(crate) mod env;
mod expr;
mod owner;
mod pat;
mod path;
mod projection;
pub(crate) use projection::constructed_variant;
mod stmt;

pub use self::contract::{
    RecvArmLookup, RecvArmResolution, RecvArmVariant, RecvMsg, RecvMsgResolution,
    check_contract_field_address_spaces, check_contract_field_slots,
    check_contract_immutable_fields_initialized, check_contract_init_body,
    check_contract_recv_arm_body, check_contract_recv_block, check_contract_recv_blocks,
    recv_arm_resolution, recv_msg,
};
pub(crate) use self::contract::{contract_field_slot, eval_msg_variant_selector};
pub(crate) use self::env::{func_declared_bounds, func_signature};
pub use self::path::RecordLike;
use crate::analysis::name_resolution::{ResolvedVariant, is_scope_visible_from};
pub use crate::analysis::ty::AddressSpace;
use crate::analysis::ty::adt_def::AdtRef;
use crate::analysis::ty::const_check::const_body_language_failure;
use crate::analysis::ty::fold::TyFoldable;
use crate::analysis::ty::method_table::ProbedMethod;
use crate::analysis::ty::provider::{ProviderKind, provider_semantics};
use crate::analysis::ty::shape::{Shape, maybe_mut_kind, view_param_misuse};
use crate::analysis::ty::trait_lower::lower_impl_trait;
use crate::analysis::ty::trait_resolution::constraint::{
    PredicateSource, collect_func_decl_constraint_pairs,
};
use crate::analysis::ty::visitor::{TyVisitable, TyVisitor, walk_const_ty, walk_ty};
use crate::hir_def::{
    CallArg, CallableDef, FieldParent, GenericArgListId, ImplTrait, ModeMarker, Trait,
    params::FuncParamMode, scope_graph::ScopeId,
};
use crate::{
    diagnosable::is_c_scalar,
    hir_def::{
        ArithBinOp, BinOp, BindingMarker, Body, CondId, Const, Contract, ContractRecvArm, Expr,
        ExprId, Func, GenericParam, GenericParamOwner, IntegerId, ItemKind, LitKind,
        ManualContractRootAttr, Mod, Partial, Pat, PatId, PathId, PathKind, StaticAssert,
        StaticAssertComparison, Stmt, StmtId, StringId, TypeId as HirTyId, TypeKind, UnOp,
        WhereClauseOwner,
    },
    span::{
        DynLazySpan, expr::LazyExprSpan, item::LazyItemSpan, pat::LazyPatSpan, path::LazyPathSpan,
        stmt::LazyStmtSpan, types::LazyTySpan,
    },
    visitor::{Visitor, VisitorCtxt, walk_expr, walk_pat, walk_stmt},
};
use callable::{CallGenericArgPhase, CallGenericArgUnifyError, unify_explicit_call_generic_args};
pub use callable::{
    CallParam, Callable, EffectArgProvider, EffectProviderProvenance, EffectProviderSpecialization,
};
use common::{diagnostics::Severity, indexmap::IndexMap};
use cranelift_entity::{PrimaryMap, SecondaryMap, entity_impl, packed_option::PackedOption};
use ena::unify::InPlace;
pub use env::{
    BindingAccess, ClosureCapture, ClosureInfo, EffectParamSite, ExprProp, LocalBinding, ParamSite,
    PatBindingMode, PathReadSemantics,
};
use env::{ProvidedEffect, TyCheckEnv, func_param_bindings, func_row_components};
pub(super) use expr::TraitOps;
use num_traits::ToPrimitive;
pub use owner::BodyOwner;
pub use owner::EffectParamOwner;
use std::{collections::BTreeMap, iter, sync::Arc};
pub use stmt::{ForLoopCall, ForLoopPlan, ForLoopStep};

use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;

use crate::analysis::place::{
    Place, PlaceBase, PlaceProjection, is_grant_place_expr, is_pointer_place_expr,
};
use crate::core::semantic::ProviderSource;

use super::{
    adt_def::ConcreteTypeView,
    assoc_const::{AssocConstUse, InherentConstUse},
    canonical::Canonical,
    diagnostics::{
        BodyDiag, ConstraintDiagInfo, FuncBodyDiag, MarkerPosition, RevealedBy,
        StaticAssertComparisonValues, TraitConstraintDiag, TyDiagCollection, TyLowerDiag,
    },
    effects::{EffectKeyKind, ResolvedEffectKey, resolve_effect_key, rows::RowPath},
    evidence::{
        Evidence, EvidenceId, EvidenceList, declared_bound_evidence, impl_const_bound_evidence,
        instantiated_selection,
    },
    generic_defaults::{GenericDefault, default_assumptions, generic_default},
    instantiate_trait_self,
    trait_def::{TraitInstId, selected_assoc_const_body_template},
    trait_resolution::{
        CanonicalGoalQuery, FamilyGoalError, GoalSatisfiability, PredicateListId, TraitSolveCx,
        WellFormedness, check_goals_wf, check_trait_requirements_without_self, check_ty_wf,
        check_written_type_wf,
        constraint::{AssocItemPathRes, resolve_assoc_item_path},
        explicit_trait_ty_arg_count, is_goal_query_satisfiable, is_goal_satisfiable,
    },
    ty_def::{
        BorrowKind, InvalidCause, Kind, MAX_INLINE_STRING_BYTES, StringFallback, TyId, TyVarSort,
        int_literal_fits_prim,
    },
    ty_lower::{
        CompleteSubst, collect_generic_params, lower_generic_arg_list, lower_hir_ty,
        lower_hir_ty_deferred,
    },
    unify::{InferenceKey, Snapshot, UnificationError, UnificationTable},
    unsafe_check::check_unsafe_ops,
};
use crate::analysis::semantic::SemanticCodeRegionRef;
use crate::analysis::semantic::{
    BinaryOp, BlockedInfo, ConstDependency, ConstUsePolicy, CtfeConfig, CtfeError,
    EffectProviderSubst, EvalFailure, EvalOutcome, GenericSubst, ImplEnv, Overflow,
    RuntimeSizeError, SemConstId, SemConstScalar, SemConstValue, SemOrigin, SemanticDiagnosticId,
    SemanticInstance, SemanticInstanceKey, UnaryOp, const_computation_for_instance,
    describe_const_computation, eval_body_owner_const, eval_const_instance,
    reify_runtime_const_for_ty, runtime_size_bytes_with_source,
};
use crate::analysis::ty::ty_def::{ClosureCallKind, ClosureDef, ClosureTy, TyBase, TyData};
use crate::analysis::ty::{
    closure::{CallableTrait, CallableValue, ClosureRegions, closure_regions},
    const_ty::{
        CallableInputOrigin, ConstBodyLowering, ConstTyData, ConstTyId, LoweringContext,
        const_body_assumptions, invalid_cause_from_eval_failure, origin_expr_for_const_eval_diag,
        root_ctfe_error,
    },
    normalize::{normalize_ty, normalize_with_trait_evidence},
    pattern_ir::{
        ConstructorKind, PatternAnalysisStatus, PatternStore, ValidatedPatId, ValidatedPatKind,
    },
    ty_error::{
        WrittenPath, check_written_path, check_written_ty, diag_from_invalid_cause,
        emit_invalid_ty_error, written_path_diags,
    },
};
use crate::analysis::{
    HirAnalysisDb, Spanned,
    name_resolution::{
        PathRes, PathResError, PathResErrorKind, diagnostics::PathResDiag,
        method_selection::MethodSelectionError, resolve_path_with_observer_and_minter,
        segment_visibility_error,
    },
    ty::{
        ty_def::{TyFlags, inference_keys},
        visitor::collect_flags,
    },
};

/// A function's checked body. A `mut?` function's bodies, one per mode,
/// report together, a diagnostic both report once; the typed body is the
/// `ref` one's.
#[salsa::tracked]
pub fn check_func_body<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    let mut bodies = BodyOwner::func_bodies(db, func).map(|owner| check_body(db, owner));
    let (mut diags, typed) = bodies.next().expect("a function has a body");
    for diag in bodies.flat_map(|(diags, _)| diags) {
        // An effect the `ref` body's call misses at `ref` and the `mut`
        // body's at `mut` is missing at `mut?`.
        if let FuncBodyDiag::Body(BodyDiag::MissingEffect {
            primary,
            func: callee,
            key,
            mode: ModeMarker::Mut,
            site,
            compile_time_only,
        }) = &diag
            && let Some(FuncBodyDiag::Body(BodyDiag::MissingEffect { mode, .. })) =
                diags.iter_mut().find(|other| {
                    **other
                        == FuncBodyDiag::Body(BodyDiag::MissingEffect {
                            primary: primary.clone(),
                            func: *callee,
                            key: *key,
                            mode: ModeMarker::None,
                            site: *site,
                            compile_time_only: *compile_time_only,
                        })
                })
        {
            *mode = ModeMarker::MaybeMut;
            continue;
        }
        if !diags.contains(&diag) {
            diags.push(diag);
        }
    }
    (diags, typed)
}

fn receives_target_root<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>) -> bool {
    func.is_test(db)
        || func.is_main_entry(db)
        || func.is_exported(db)
        || func.is_manual_contract_root(db)
}

fn restricted_effect_binding<'db>(
    db: &'db dyn HirAnalysisDb,
    site: EffectParamSite<'db>,
    idx: usize,
) -> bool {
    use crate::core::semantic::{EffectEnvView, EffectRequirementKey};
    if let EffectParamSite::Func(func, _) = site
        && receives_target_root(db, func)
        && let Ok(root) = super::provider::required_root(db, site)
        && super::is_restricted_root_provider_ty(db, root)
    {
        return true;
    }
    EffectEnvView::new(site).requirements(db).iter().any(|req| {
        req.binding_idx as usize == idx && matches!(req.key, EffectRequirementKey::Trait(inst) if super::is_root_only_trait(db, inst.def(db)))
    })
}

#[salsa::tracked]
pub fn check_const_body<'db>(
    db: &'db dyn HirAnalysisDb,
    const_: Const<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    let (mut diags, body) = check_body(db, BodyOwner::Const(const_));
    // An invalid declared type suppresses body/value checking. Diagnose the
    // declaration itself rather than passing an invalid constant to CTFE.
    if let Some(hir_ty) = const_.hir_ty(db) {
        let errors = check_written_ty(
            db,
            const_.scope(),
            hir_ty,
            const_.span().ty(),
            PredicateListId::empty_list(db),
            ConstBodyLowering::Eager,
        );
        if errors.is_empty() {
            diags.extend(
                const_type_diag(
                    db,
                    const_.span().ty().into(),
                    normalize_ty(
                        db,
                        const_.ty(db),
                        const_.scope(),
                        PredicateListId::empty_list(db),
                    ),
                )
                .map(Into::into),
            );
        }
        diags.extend(errors.into_iter().map(Into::into));
    }
    (diags, body)
}

/// A const is an owned value, copied at each use, so its type must have kind
/// `*` and be neither a `#[view]` type, whose values are made only in its own
/// module, nor a state-only one.
pub(crate) fn const_type_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    span: DynLazySpan<'db>,
    ty: TyId<'db>,
) -> Option<TyDiagCollection<'db>> {
    if !ty.is_star_kind(db) {
        if ty.is_const_ty(db) {
            // An invalid const type has already been reported where it was written.
            if ty.has_invalid(db) {
                return None;
            }
            return Some(TyLowerDiag::NormalTypeExpected { span, given: ty }.into());
        }
        return Some(TyLowerDiag::ExpectedStarKind(span).into());
    }
    let shape = ty.runtime_shape(db, PredicateListId::empty_list(db));
    if shape != crate::analysis::ty::adt_def::RuntimeShape::Representable {
        return Some(
            TyLowerDiag::CompileTimeOnlyType {
                span,
                shape,
                ty,
                position: "the type of a `const`",
            }
            .into(),
        );
    }
    if ty.contains_root_only_provider(db) {
        return Some(
            TyLowerDiag::RootEffectTypeInValuePosition {
                span,
                ty,
                position: "the type of a `const`",
            }
            .into(),
        );
    }
    if ty.contains_denied_primitive(db, span.top_mod(db).map(|module| module.scope())) {
        return Some(TyLowerDiag::GpuU64RequiresCapability { span }.into());
    }
    if let Some(view) = ty.is_view(db).then_some(ty).or_else(|| ty.view_part(db)) {
        return Some(
            TyLowerDiag::ViewTypeMode {
                span,
                ty: view,
                mode: "the type of a `const`",
            }
            .into(),
        );
    }
    let collection = ty.pinned_part(db)?;
    Some(
        TyLowerDiag::StateOnlyValue {
            span,
            ty,
            collection,
            position: "the type of a `const`",
        }
        .into(),
    )
}

#[salsa::tracked]
pub fn check_mod_generate_body<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: Mod<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    let Some(body) = mod_.generate_body_item(db) else {
        return (Vec::new(), TypedBody::empty(db));
    };
    check_body(db, BodyOwner::ModGenerate { mod_, body })
}

#[salsa::tracked]
pub fn check_anon_const_body<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    check_body(db, BodyOwner::AnonConstBody { body, expected })
}

/// Type-checks the value bodies of an `impl Trait` block's associated consts.
/// Bodies are checked against the trait's declared type for the const
/// (instantiated with the impl's trait args) so a wrong impl-side header
/// doesn't cascade; consts not declared in the trait fall back to their own
/// header type. Header-vs-trait conformance itself is reported by the
/// `ImplTrait` item diagnostics.
#[salsa::tracked]
pub fn check_impl_trait_const_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let generated_origin = match impl_trait.origin(db) {
        crate::span::HirOrigin::Raw(_) | crate::span::HirOrigin::Expanded(_) => None,
        crate::span::HirOrigin::Desugared(crate::span::DesugaredOrigin::Event(_)) => {
            Some("generated `#[event]` implementation")
        }
        crate::span::HirOrigin::Desugared(crate::span::DesugaredOrigin::Error(_)) => {
            Some("generated `#[error]` implementation")
        }
        crate::span::HirOrigin::Desugared(crate::span::DesugaredOrigin::AbiStruct(_)) => {
            Some("generated `#[abi]` implementation")
        }
        _ => return Vec::new(),
    };
    let Some(implementor) = lower_impl_trait(db, impl_trait) else {
        return Vec::new();
    };
    let trait_hir = implementor.trait_def(db);
    let trait_args = implementor.trait_(db).args(db);
    let policy = if generated_origin.is_some() {
        ConstUsePolicy::RequireValue
    } else {
        // Associated values may retain a contextual selection until use.
        // Reached body failures still report under AllowDependent.
        ConstUsePolicy::AllowDependent
    };

    let mut diags = Vec::new();
    for impl_const in impl_trait.assoc_consts(db) {
        let Some(body) = impl_const.value_body(db) else {
            continue;
        };
        let trait_const = impl_const
            .name(db)
            .and_then(|name| trait_hir.const_(db, name));
        let expected_ty = if let Some(trait_const) = trait_const {
            if trait_const.hir_ty(db).is_some_and(|hir_ty| {
                written_type_bounds(db, trait_hir.into()).is_ill_formed(hir_ty)
            }) {
                TyId::invalid(db, InvalidCause::Other)
            } else if let Some(binder) = trait_const.ty_binder(db) {
                binder.instantiate(db, trait_args)
            } else {
                continue;
            }
        } else if impl_const
            .hir_ty(db)
            .is_some_and(|hir_ty| written_type_bounds(db, impl_trait.into()).is_ill_formed(hir_ty))
        {
            TyId::invalid(db, InvalidCause::Other)
        } else if let Some(ty) = impl_const.ty(db) {
            ty
        } else {
            continue;
        };
        let body_diags = &check_anon_const_body(db, body, expected_ty).0;
        if generated_origin.is_none() {
            diags.extend(body_diags.iter().cloned());
        }
        if body_diags.is_empty() {
            let context = generated_origin.map(|origin| ConstDiagContext {
                const_name: impl_const.name(db).map_or_else(
                    || "<associated const>".to_string(),
                    |name| name.data(db).clone(),
                ),
                origin: origin.to_string(),
            });
            diags.extend(
                const_body_ctfe_diags_with_context(db, body, expected_ty, policy, context)
                    .into_iter()
                    .filter(|diag| {
                        // ImplTrait::diags_assoc_const_evaluability owns the
                        // dedicated cycle diagnostic for these declarations.
                        !matches!(
                            diag,
                            FuncBodyDiag::Ty(TyDiagCollection::Ty(
                                TyLowerDiag::ConstEvalRecursiveConst(_)
                            ))
                        )
                    }),
            );
        }
    }
    diags
}

/// Type-checks the default value bodies of a trait's associated consts
/// against their declared types. Nothing else checks these: impls that don't
/// override a default only force its evaluation transitively, and a trait
/// with no concrete impl never checks it at all.
#[salsa::tracked]
pub fn check_trait_const_default_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    if !matches!(trait_.origin(db), crate::span::HirOrigin::Raw(_)) {
        return Vec::new();
    }

    let mut diags = Vec::new();
    for trait_const in trait_.assoc_consts(db) {
        let Some(body) = trait_const.default_body(db) else {
            continue;
        };
        let Some(expected_ty) = trait_const.ty(db) else {
            continue;
        };
        let flags = expected_ty.flags(db);
        if flags.contains(TyFlags::HAS_INVALID) {
            continue;
        }
        let expected_ty = if trait_const
            .hir_ty(db)
            .is_some_and(|hir_ty| written_type_bounds(db, trait_.into()).is_ill_formed(hir_ty))
        {
            TyId::invalid(db, InvalidCause::Other)
        } else {
            expected_ty
        };
        let body_diags = &check_anon_const_body(db, body, expected_ty).0;
        if flags.contains(TyFlags::HAS_PARAM) {
            // A declared type mentioning `Self` or generic params (`const C:
            // T = 1`) types the default per instantiation: impl overrides are
            // checked with the impl's bindings, and an inherited default that
            // fails here is inferred at the type its selection gives
            // (`selected_assoc_const_body_template`). Mismatches against the
            // rigid param are expected here; instantiation-independent errors
            // (unresolved names, bad calls, ...) still must surface.
            diags.extend(
                body_diags
                    .iter()
                    .filter(|diag| !diag_depends_on_param_instantiation(db, diag))
                    .cloned(),
            );
        } else {
            diags.extend(body_diags.iter().cloned());
        }
        if body_diags.is_empty() {
            diags.extend(const_body_ctfe_diags(
                db,
                body,
                expected_ty,
                ConstUsePolicy::AllowDependent,
            ));
        }
    }
    diags
}

/// Checks const bodies in generic defaults at their declarations: a const
/// parameter's default, and every anonymous constant written in a type
/// parameter's default, including one that the lowered default does not hold
/// (`written_type_const_args`). A use may omit or override a default, so
/// applications cannot own these diagnostics.
#[salsa::tracked]
pub fn check_generic_default_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let mut diags = Vec::new();
    for view in owner.params(db) {
        for checked in check_generic_default_body_types(db, owner, view.idx) {
            diags.extend(checked.diagnostics.iter().cloned());
            if checked.ctfe_ready {
                diags.extend(const_body_ctfe_diags(
                    db,
                    checked.body,
                    checked.expected,
                    ConstUsePolicy::AllowDependent,
                ));
            }
        }
    }
    diags
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct DefaultConstBodyCheck<'db> {
    pub(crate) body: Body<'db>,
    pub(crate) expected: TyId<'db>,
    pub(crate) diagnostics: Vec<FuncBodyDiag<'db>>,
    pub(crate) ctfe_ready: bool,
}

/// Name/type checking stays separate from const execution so structural
/// default discovery can remain cycle-free and checked symbolic defaults can
/// retain their concrete-evaluation obligations.
#[salsa::tracked]
pub(crate) fn check_generic_default_body_types<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: GenericParamOwner<'db>,
    param_idx: usize,
) -> Vec<DefaultConstBodyCheck<'db>> {
    let default = generic_default(db, owner, param_idx);
    let bodies = match default {
        Ok(Some(GenericDefault::Const { value, expected })) => {
            vec![(*value, expected.instantiate_identity())]
        }
        // The constants written in the default, not only those its lowering
        // holds: an alias can drop one, and a qualifier can use one only to
        // select an impl.
        _ => {
            let view = owner.param_view(db, param_idx);
            let GenericParam::Type(param) = view.param else {
                return Vec::new();
            };
            let Some(hir_ty) = param.default_ty else {
                return Vec::new();
            };
            // Refusal rejects the family but still leaves types for some of
            // its written const slots. Check those even if no default formed.
            let slots = if matches!(default, Ok(Some(GenericDefault::Type { .. }))) {
                const_requirements::TypeDefaultConstSlots::All
            } else {
                const_requirements::TypeDefaultConstSlots::RefusedFamilies
            };
            const_requirements::written_type_const_args(
                db,
                hir_ty,
                view.span().into_type_param().default_ty(),
                owner.scope(),
                default_assumptions(db, owner),
                slots,
            )
        }
    };
    bodies
        .into_iter()
        .filter(|(_, expected)| !expected.has_invalid(db))
        .map(|(body, expected)| {
            let body_diags = &check_anon_const_body(db, body, expected).0;
            let diagnostics = if expected.has_param(db) {
                body_diags
                    .iter()
                    .filter(|diag| !diag_depends_on_param_instantiation(db, diag))
                    .cloned()
                    .collect()
            } else {
                body_diags.clone()
            };
            DefaultConstBodyCheck {
                body,
                expected,
                diagnostics,
                ctfe_ready: body_diags.is_empty(),
            }
        })
        .collect()
}

/// The anonymous constant bodies that `tys`, lowered with deferred const
/// bodies, still hold, each with the type its position checks it against.
pub(super) fn unevaluated_const_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    tys: &[TyId<'db>],
) -> Vec<(Body<'db>, TyId<'db>)> {
    struct NestedConstBodies<'db> {
        db: &'db dyn HirAnalysisDb,
        seen: FxHashSet<(Body<'db>, TyId<'db>)>,
        bodies: Vec<(Body<'db>, TyId<'db>)>,
    }

    impl<'db> TyVisitor<'db> for NestedConstBodies<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            if let ConstTyData::UnEvaluated {
                body,
                template_ty,
                ty,
                ..
            } = const_ty.data(self.db)
                && let Some(expected) = template_ty.or(*ty)
                && self.seen.insert((*body, expected))
            {
                self.bodies.push((*body, expected));
            }
            walk_const_ty(self, const_ty);
        }
    }

    let mut nested = NestedConstBodies {
        db,
        seen: FxHashSet::default(),
        bodies: Vec::new(),
    };
    for ty in tys {
        ty.visit_with(&mut nested);
    }
    nested.bodies
}

/// Whether a default-body diagnostic could be an artifact of checking
/// against a rigid generic param instead of a per-instantiation type.
pub(crate) fn diag_depends_on_param_instantiation<'db>(
    db: &'db dyn HirAnalysisDb,
    diag: &FuncBodyDiag<'db>,
) -> bool {
    match diag {
        FuncBodyDiag::Body(BodyDiag::TypeMismatch {
            expected, given, ..
        }) => expected.has_param(db) || given.has_param(db),
        FuncBodyDiag::Body(BodyDiag::TypeAnnotationNeeded { .. }) => true,
        _ => false,
    }
}

/// Ground predicates are declaration obligations. Ordinary generic functions
/// and ADTs retain parameter-dependent predicates for substitution at uses.
/// A failed or unsupported evaluation must never count as a satisfied condition.
pub(crate) fn check_where_const_predicates<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: WhereClauseOwner<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let predicates = owner.where_clause(db).const_predicates(db);
    if predicates.is_empty() {
        return Vec::new();
    }
    // `where T` parses as a const predicate. When the lone path names a type,
    // the author most likely left out the trait bound, so say that instead of
    // reporting a type used as a value.
    let (missing_bounds, predicates): (Vec<Body<'db>>, Vec<Body<'db>>) = predicates
        .iter()
        .partition(|body| predicate_names_a_type(db, **body));
    let mut diags: Vec<FuncBodyDiag<'db>> = missing_bounds
        .iter()
        .map(|body| BodyDiag::WhereTypeBoundMissing(body.span().into()).into())
        .collect();
    if predicates.is_empty() {
        return diags;
    }
    let generic_declaration = match owner {
        WhereClauseOwner::Func(func) if func.is_free_or_inherent(db) => {
            Some(GenericParamOwner::Func(func))
        }
        WhereClauseOwner::Struct(record) => Some(GenericParamOwner::Struct(record)),
        WhereClauseOwner::Enum(enum_) => Some(GenericParamOwner::Enum(enum_)),
        _ => None,
    };
    // Inherent method parameter lists include their impl's generic parameters.
    // Requirement substitution reconciles their owners. Other generic contexts remain
    // unsupported, including trait methods and nested generic declarations.
    let inherited_impl = match owner {
        WhereClauseOwner::Func(func) => func
            .scope()
            .parent_item(db)
            .filter(|item| matches!(item, crate::hir_def::ItemKind::Impl(_))),
        _ => None,
    };
    let mut item = Some(crate::hir_def::ItemKind::from(owner));
    while let Some(current) = item {
        if let Some(params) = GenericParamOwner::from_item_opt(current)
            && !collect_generic_params(db, params).params(db).is_empty()
            && generic_declaration
                .is_none_or(|declaration| current != crate::hir_def::ItemKind::from(declaration))
            && Some(current) != inherited_impl
        {
            diags.extend(
                predicates.iter().map(|body| {
                    BodyDiag::GenericConstPredicateUnsupported(body.span().into()).into()
                }),
            );
            return diags;
        }
        item = current.scope().parent_item(db);
    }

    for &body in &predicates {
        let formation = const_requirements::check_predicate_formation(db, body);
        if formation.well_formed().is_none() {
            diags.extend(formation.diags.iter().cloned());
            continue;
        }
        if let Some(declaration) = generic_declaration
            && !collect_generic_params(db, declaration)
                .params(db)
                .is_empty()
            && const_requirements::predicate_may_depend_on_params(db, body)
        {
            continue;
        }
        let owner = BodyOwner::const_predicate(db, body);
        let outcome = condition_outcome(db, owner, GenericSubst::none(db));
        diags.extend(const_predicate_outcome_diag(db, body, outcome));
    }
    diags
}

/// What a boolean compile-time condition evaluated to. Only `True` holds: a
/// blocked or failed evaluation never counts as a satisfied condition.
pub(super) enum ConditionOutcome<'db> {
    True,
    False,
    /// Evaluation finished with a value that is not a `bool`.
    NotBool,
    Blocked(BlockedInfo<'db>),
    Failed(InvalidCause<'db>),
}

pub(super) fn condition_outcome<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
) -> ConditionOutcome<'db> {
    condition_outcome_from(db, owner, eval_body_owner_const(db, owner, subst))
}

/// `condition_outcome` with `impl_env` deciding the impls `subst` selects:
/// a substitution that mentions a caller's parameters selects impls under
/// the caller's assumptions.
pub(super) fn condition_outcome_in<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
    impl_env: ImplEnv<'db>,
) -> ConditionOutcome<'db> {
    let key = SemanticInstanceKey::of(
        db,
        owner,
        subst,
        EffectProviderSubst::empty(db),
        impl_env,
        EvidenceList::none(db),
    );
    let outcome = eval_const_instance(db, SemanticInstance::new(db, key));
    condition_outcome_from(db, owner, outcome)
}

fn condition_outcome_from<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    outcome: EvalOutcome<'db, SemConstId<'db>>,
) -> ConditionOutcome<'db> {
    match outcome {
        EvalOutcome::Ready(value) => match static_assert_bool_value(db, value) {
            Some(true) => ConditionOutcome::True,
            Some(false) => ConditionOutcome::False,
            None => ConditionOutcome::NotBool,
        },
        EvalOutcome::Blocked(info) => ConditionOutcome::Blocked(info),
        EvalOutcome::Failed(failure) => {
            ConditionOutcome::Failed(invalid_cause_from_eval_failure(db, owner, failure))
        }
    }
}

/// The error of a condition whose evaluation was blocked on an unknown
/// dependency.
fn blocked_condition_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    condition: Body<'db>,
    info: &BlockedInfo<'db>,
) -> FuncBodyDiag<'db> {
    let (primary, dependency) = blocked_const_detail(db, condition, info);
    BodyDiag::ConstDependencyMustBeKnown {
        primary,
        dependency,
    }
    .into()
}

/// The error of a condition whose evaluation failed, when the failure has a
/// rendered form.
fn failed_condition_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    condition: Body<'db>,
    cause: InvalidCause<'db>,
) -> Option<FuncBodyDiag<'db>> {
    TyId::invalid(db, cause)
        .emit_diag(db, condition.span().into())
        .map(FuncBodyDiag::from)
}

/// Reports a const predicate's outcome at its declaration. The predicate
/// holds only when it evaluates to `true`, and any other outcome is an error.
fn const_predicate_outcome_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    predicate: Body<'db>,
    outcome: ConditionOutcome<'db>,
) -> Option<FuncBodyDiag<'db>> {
    let unknown = || BodyDiag::ConstValueMustBeKnown(predicate.span().into()).into();
    Some(match outcome {
        ConditionOutcome::True => return None,
        ConditionOutcome::False => {
            BodyDiag::WhereConstPredicateFailed(predicate.span().into()).into()
        }
        ConditionOutcome::NotBool => unknown(),
        ConditionOutcome::Blocked(info) => blocked_condition_diag(db, predicate, &info),
        ConditionOutcome::Failed(cause) => {
            if matches!(cause, InvalidCause::PendingDependency(..)) {
                return None;
            }
            failed_condition_diag(db, predicate, cause).unwrap_or_else(unknown)
        }
    })
}

/// Whether a const predicate is a lone path that names a type, as in `where T`.
/// A const generic parameter also resolves to a type, but it is a value here,
/// matching how the type checker reads a path expression.
fn predicate_names_a_type<'db>(db: &'db dyn HirAnalysisDb, body: Body<'db>) -> bool {
    let Partial::Present(Expr::Path(Partial::Present(path))) = body.expr(db).data(db, body) else {
        return false;
    };
    let resolved = crate::analysis::name_resolution::resolve_path(
        db,
        *path,
        body.scope(),
        PredicateListId::empty_list(db),
        true,
    );
    matches!(
        resolved,
        Ok(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) if ty.const_ty_ty(db).is_none()
    )
}

/// Reports a written error on an invalid effect key, or reports an
/// unresolved key when its written diagnostics do not explain the failure.
pub(crate) fn invalid_effect_key_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: EffectParamOwner<'db>,
    idx: usize,
    key: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let span = owner.effect_param_ty_span(db, idx);
    let (written, unresolved) = match key.data(db) {
        TypeKind::Path(Partial::Present(path)) => check_written_path(
            db,
            *path,
            span.into_path_type().path(),
            scope,
            assumptions,
            WrittenPath::UnresolvedEffectKey,
        ),
        _ => (
            check_written_ty(db, scope, key, span, assumptions, ConstBodyLowering::Eager),
            false,
        ),
    };
    let mut diags: Vec<_> = written.into_iter().map(FuncBodyDiag::Ty).collect();
    if unresolved || diags.is_empty() {
        diags.push(BodyDiag::InvalidEffectKey { owner, key, idx }.into());
    }
    diags
}

/// The diagnostic for an effect key that names a trait whose requirements its
/// arguments do not meet. The types a key writes have their bounds checked
/// with the item's written types (`written_type_bounds`). A trait key's
/// `Self` is its provider, which answers for the trait's requirements on it;
/// a default the key applies names it as the trait's own `Self`.
pub(crate) fn effect_key_wf_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: EffectParamOwner<'db>,
    idx: usize,
    key_ty: HirTyId<'db>,
    key: &ResolvedEffectKey<'db>,
    (scope, solve_cx): (ScopeId<'db>, TraitSolveCx<'db>),
    report: impl FnMut(FuncBodyDiag<'db>),
) -> Option<FuncBodyDiag<'db>> {
    let span = owner.effect_param_ty_span(db, idx);
    if !super::scope_allows_all_primitives(db, scope)
        && key
            .clone()
            .into_requirement_key(db)
            .contains_denied_primitive(db, scope, solve_cx.assumptions())
    {
        return Some(
            TyDiagCollection::from(TyLowerDiag::GpuU64RequiresCapability { span: span.into() })
                .into(),
        );
    }
    if let ResolvedEffectKey::Row(row) = key
        && let TypeKind::Path(Partial::Present(path)) = key_ty.data(db)
        && let Some(parent) = path.parent(db)
        && let PathKind::QualifiedType { type_, .. } = parent.kind(db)
    {
        let pred_inst = match resolve_assoc_item_path(
            db,
            *path,
            scope,
            solve_cx.assumptions(),
            &LoweringContext::new(),
            |trait_def, name| {
                trait_def
                    .rows(db)
                    .iter()
                    .position(|row| row.name.to_opt() == Some(name))
            },
        ) {
            AssocItemPathRes::Found(inst, _) => inst,
            _ => row.inst,
        };
        if matches!(
            is_goal_satisfiable(db, solve_cx, pred_inst),
            GoalSatisfiability::UnSat(_)
        ) {
            let ty = match pred_inst.self_ty(db).data(db) {
                TyData::TyParam(param) if param.is_effect_provider() => {
                    type_.pretty_print(db).to_string()
                }
                _ => pred_inst.self_ty(db).pretty_print(db).to_string(),
            };
            return pred_inst.def(db).name(db).to_opt().map(|trait_name| {
                BodyDiag::TraitNotImplemented {
                    primary: span.into(),
                    ty,
                    trait_name,
                }
                .into()
            });
        }
    }
    if matches!(
        key,
        ResolvedEffectKey::Type(_) | ResolvedEffectKey::Trait(_)
    ) {
        let assumptions = solve_cx.assumptions();
        let diags = match key_ty.data(db) {
            TypeKind::Path(Partial::Present(path)) => written_path_diags(
                db,
                *path,
                span.clone().into_path_type().path(),
                scope,
                assumptions,
                WrittenPath::EffectKey,
            ),
            _ => check_written_ty(
                db,
                scope,
                key_ty,
                span.clone(),
                assumptions,
                ConstBodyLowering::Eager,
            ),
        };
        diags.into_iter().map(FuncBodyDiag::Ty).for_each(report);
    }
    let ResolvedEffectKey::Trait(schema) = key else {
        return None;
    };
    let wf = check_trait_requirements_without_self(
        db,
        solve_cx,
        instantiate_trait_self(
            db,
            schema.clone().into_trait_inst(db),
            schema.def.self_param(db),
        ),
        explicit_trait_ty_arg_count(db, key_ty),
    );
    wf.diag(db, span.into(), true).map(FuncBodyDiag::Ty)
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub(super) struct ConstEffects<'db> {
    pub(super) diags: Vec<FuncBodyDiag<'db>>,
    pub(super) caps: super::const_check::EvalCaps,
}

// Resolve against the concrete root without assuming the effects being checked.
#[salsa::tracked]
pub(super) fn resolve_const_effects<'db>(
    db: &'db dyn HirAnalysisDb,
    const_: Const<'db>,
) -> ConstEffects<'db> {
    use super::const_check::{EvalCaps, root_effect_caps};
    let mut diags = Vec::new();
    if !const_.has_effects(db) {
        return ConstEffects {
            diags,
            caps: EvalCaps::NONE,
        };
    }
    let effects = const_.effects(db);
    let assumptions = PredicateListId::empty_list(db);
    let mut valid = true;
    let mut caps = EvalCaps::NONE;
    let root_ty = match super::provider::required_root(db, EffectParamSite::Const(const_)) {
        Ok(root) => root,
        Err(reason) => {
            diags.push(
                BodyDiag::RootUnavailable {
                    primary: const_.span().into(),
                    reason,
                }
                .into(),
            );
            return ConstEffects {
                diags,
                caps: EvalCaps::NONE,
            };
        }
    };
    for (idx, effect) in effects.data(db).iter().enumerate() {
        if effect.mode == ModeMarker::MaybeMut {
            diags.push(
                BodyDiag::MaybeMutWithoutMode {
                    primary: EffectParamOwner::Const(const_)
                        .effect_param_ty_span(db, idx)
                        .into(),
                }
                .into(),
            );
        } else if effect.mode == ModeMarker::Mut {
            diags.push(
                BodyDiag::ConstItemMutableEffect(
                    EffectParamOwner::Const(const_)
                        .effect_param_ty_span(db, idx)
                        .into(),
                )
                .into(),
            );
        }
        let Some(key_ty) = effect.key_ty.to_opt() else {
            valid = false;
            continue;
        };
        let key = resolve_effect_key(db, key_ty, const_.scope(), assumptions);
        if let ResolvedEffectKey::AmbiguousRow(candidates) = key {
            diags.push(
                BodyDiag::AmbiguousEffectRow {
                    owner: EffectParamOwner::Const(const_),
                    key: key_ty,
                    idx,
                    candidates,
                }
                .into(),
            );
        } else if matches!(key, ResolvedEffectKey::Invalid | ResolvedEffectKey::Other) {
            valid = false;
            for diag in invalid_effect_key_diags(
                db,
                EffectParamOwner::Const(const_),
                idx,
                key_ty,
                const_.scope(),
                assumptions,
            ) {
                diags.push(diag);
            }
        } else if EffectParamOwner::Const(const_).key_is_ill_formed(db, key_ty) {
            valid = false; // Reported with the const's written types.
        } else if let Some(diag) = effect_key_wf_diag(
            db,
            EffectParamOwner::Const(const_),
            idx,
            key_ty,
            &key,
            (
                const_.scope(),
                TraitSolveCx::new(db, const_.scope()).with_assumptions(assumptions),
            ),
            |diag| diags.push(diag),
        ) {
            diags.push(diag);
        } else if let Some(grant) =
            root_effect_caps(db, const_.scope(), root_ty, key.into_requirement_key(db))
        {
            caps = caps.merge(grant);
        } else {
            diags.push(
                BodyDiag::EntryEffectNotProvided {
                    owner: EffectParamOwner::Const(const_),
                    key: key_ty,
                    idx,
                    root_ty,
                }
                .into(),
            );
        }
    }
    ConstEffects {
        caps: if valid && diags.is_empty() {
            caps
        } else {
            EvalCaps::NONE
        },
        diags,
    }
}

fn check_effect_key_at<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: EffectParamOwner<'db>,
    idx: usize,
    key_ty: HirTyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    solve_cx: TraitSolveCx<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let key = resolve_effect_key(db, key_ty, scope, assumptions);
    if let ResolvedEffectKey::AmbiguousRow(candidates) = key {
        vec![
            BodyDiag::AmbiguousEffectRow {
                owner,
                key: key_ty,
                idx,
                candidates,
            }
            .into(),
        ]
    } else if matches!(key, ResolvedEffectKey::Invalid | ResolvedEffectKey::Other) {
        invalid_effect_key_diags(db, owner, idx, key_ty, scope, assumptions)
    } else if owner.key_is_ill_formed(db, key_ty) {
        Vec::new()
    } else {
        let mut diags = Vec::new();
        let wf = effect_key_wf_diag(db, owner, idx, key_ty, &key, (scope, solve_cx), |diag| {
            diags.push(diag);
        });
        diags.extend(wf);
        diags
    }
}

/// Validates every effect key written in an `impl Trait` block's `uses E = (...)`
/// rows at the row declaration's own spans.
pub(crate) fn check_impl_trait_row_effect_keys<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    if lower_impl_trait(db, impl_trait).is_none() {
        return Vec::new();
    }
    let scope = impl_trait.scope();
    let assumptions = crate::semantic::param_env(db, impl_trait.into());
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    let mut diags = Vec::new();
    for (row_idx, row) in impl_trait.rows(db).iter().enumerate() {
        let Some(effects) = row.effects else {
            continue;
        };
        let owner = EffectParamOwner::ImplTraitRow {
            impl_trait,
            row_idx: row_idx as u32,
        };
        for (idx, effect) in effects.data(db).iter().enumerate() {
            if let Some(key_ty) = effect.key_ty.to_opt() {
                diags.extend(check_effect_key_at(
                    db,
                    owner,
                    idx,
                    key_ty,
                    scope,
                    assumptions,
                    solve_cx,
                ));
            }
        }
    }
    diags
}

/// Validates every written effect key on a function without a body (a bodyless
/// trait method or `extern` function).
fn check_bodyless_func_effect_keys<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> Vec<FuncBodyDiag<'db>> {
    let scope = func.scope();
    let assumptions = func_declared_bounds(db, func, mode).extend_all_bounds(db);
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    let mut diags = Vec::new();
    for (idx, effect) in func.effects(db).data(db).iter().enumerate() {
        if func.effect_from_row(db, idx) {
            continue;
        }
        if let Some(key_ty) = effect.key_ty.to_opt() {
            diags.extend(check_effect_key_at(
                db,
                EffectParamOwner::Func(func),
                idx,
                key_ty,
                scope,
                assumptions,
                solve_cx,
            ));
        }
    }
    diags
}

#[salsa::tracked]
pub fn check_static_assert<'db>(
    db: &'db dyn HirAnalysisDb,
    assert_: StaticAssert<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    let condition = assert_.condition(db);
    let expected = TyId::bool(db);
    let owner = BodyOwner::AnonConstBody {
        body: condition,
        expected,
    };
    let (body_diags, typed_body) = check_anon_const_body(db, condition, expected);
    if !diags_allow_evaluation(db, body_diags) {
        return body_diags.clone();
    }

    match condition_outcome(db, owner, GenericSubst::none(db)) {
        ConditionOutcome::True => Vec::new(),
        ConditionOutcome::False => {
            let mut diags = body_diags.clone();
            let comparison = if body_diags.is_empty() {
                assert_.comparison(db).and_then(|comparison| {
                    static_assert_comparison_values(db, condition, typed_body, comparison)
                })
            } else {
                None
            };
            diags.push(
                BodyDiag::StaticAssertFailed {
                    primary: condition.span().into(),
                    comparison,
                }
                .into(),
            );
            diags
        }
        ConditionOutcome::NotBool => {
            let cause = InvalidCause::ConstEvalInvariant {
                body: condition,
                expr: condition.expr(db),
                message: "static assertion CTFE returned a non-boolean value".into(),
            };
            failed_condition_diag(db, condition, cause)
                .into_iter()
                .collect()
        }
        ConditionOutcome::Blocked(info) => vec![blocked_condition_diag(db, condition, &info)],
        ConditionOutcome::Failed(cause) => failed_condition_diag(db, condition, cause)
            .into_iter()
            .collect(),
    }
}

fn static_assert_bool_value<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
) -> Option<bool> {
    let SemConstValue::Scalar {
        value: SemConstScalar::Bool(value),
        ..
    } = value.value(db)
    else {
        return None;
    };
    Some(*value)
}

/// Whether a const body with these diagnostics can still be evaluated: it
/// has none, or only integer literals whose type inference left open, which
/// evaluation defaults.
pub(crate) fn diags_allow_evaluation<'db>(
    db: &'db dyn HirAnalysisDb,
    diags: &[FuncBodyDiag<'db>],
) -> bool {
    diags.iter().all(|diag| {
        matches!(
            diag,
            FuncBodyDiag::Body(BodyDiag::TypeAnnotationNeeded { ty, .. })
                if ty.is_integral_var(db)
        ) || diag.severity() == Severity::Warning
    })
}

fn static_assert_comparison_values<'db>(
    db: &'db dyn HirAnalysisDb,
    condition: Body<'db>,
    typed_body: &TypedBody<'db>,
    comparison: StaticAssertComparison<'db>,
) -> Option<StaticAssertComparisonValues> {
    let Partial::Present(Expr::Bin(lhs_expr, rhs_expr, BinOp::Comp(op))) =
        condition.expr(db).data(db, condition)
    else {
        return None;
    };
    if *op != comparison.op {
        return None;
    }

    let lhs = eval_static_assert_comparison_operand(
        db,
        comparison.lhs,
        typed_body.expr_ty(db, *lhs_expr),
    )?;
    let rhs = eval_static_assert_comparison_operand(
        db,
        comparison.rhs,
        typed_body.expr_ty(db, *rhs_expr),
    )?;

    Some(StaticAssertComparisonValues {
        op: comparison.op,
        lhs: lhs.pretty_print(db),
        rhs: rhs.pretty_print(db),
    })
}

fn eval_static_assert_comparison_operand<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
) -> Option<SemConstId<'db>> {
    if expected.has_invalid(db) {
        return None;
    }
    let owner = BodyOwner::AnonConstBody { body, expected };
    let body_diags = &check_anon_const_body(db, body, expected).0;
    if !diags_allow_evaluation(db, body_diags) {
        return None;
    }
    eval_body_owner_const(db, owner, GenericSubst::none(db)).into_ready()
}

/// The checked body of `owner`, with its own diagnostics: one mode's of a
/// `mut?` function.
pub fn check_body<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    let CheckedBody { diags, typed, .. } = checked_body(db, owner);
    (diags, typed)
}

/// How the bindings of a pattern take what its source grants.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum AccessBinding {
    /// A place matched by component: a `ref` or `mut` binding opens that
    /// access on its component's path, and the others take its value.
    Place(ExprId),
    /// A single name bound to an access its initializer names (`ref p`,
    /// `mut p`): the binding is that access.
    Named,
    /// A projection's result, or the components of a named access: each
    /// binding takes a value or an access by `TyChecker::binding_access_kind`.
    Result,
    /// A projection's result bound whole to the single name of a `let`: a
    /// `mut` result of a type with no values stays the access, as `let s`
    /// of a call returning `mut MemSpan`.
    LetResult,
    /// A destructured parameter's parts, bound as a result's are; a name
    /// binds an opaque part whole, as an opaque parameter is.
    Param,
}

/// A body checked by the pipeline every kind of body takes: inference with
/// its const-language checks (`infer_body`), then, when inference leaves the
/// body evaluable, its requirement checks.
pub(super) struct CheckedBody<'db> {
    pub(super) diags: Vec<FuncBodyDiag<'db>>,
    pub(super) typed: TypedBody<'db>,
    /// Whether a requirement the body uses depends on itself.
    pub(super) recursive: bool,
}

pub(super) fn checked_body<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> CheckedBody<'db> {
    let (mut diags, typed) = infer_body(db, owner).clone();
    let mut recursive = false;
    if diags_allow_evaluation(db, &diags) {
        let requirements = const_requirements::check_body_requirements(db, owner, &typed);
        recursive = requirements.recursive;
        diags.extend(requirements.diags);
    }
    CheckedBody {
        diags,
        typed,
        recursive,
    }
}

/// Inference and const-language checking, without requirement discharge.
/// CTFE consumes this completed template. It must not re-enter the enclosing
/// discharge query by requesting a checked body while evaluating a predicate.
/// Compiler diagnostics still use the checked body entry points above.
pub(crate) fn infer_body<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> &'db (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    infer_body_query(db, BodyInferenceKey::new(db, owner))
}

pub(crate) fn inferred_unsafe_constants<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
) -> &'db [url::Url] {
    unsafe_constant_packages(db, BodyInferenceKey::new(db, owner))
}

// Reading a Salsa accumulator marks the caller as untracked. Keep that read
// here so a revision that preserves the evidence also preserves generation.
#[salsa::tracked]
fn unsafe_constant_packages<'db>(
    db: &'db dyn HirAnalysisDb,
    key: BodyInferenceKey<'db>,
) -> Vec<url::Url> {
    use crate::analysis::semantic::access::trust::UnsafeConstUse;
    let mut packages = infer_body_query::accumulated::<UnsafeConstUse>(db, key)
        .into_iter()
        .map(|entry| entry.0.clone())
        .collect::<Vec<_>>();
    packages.sort();
    packages.dedup();
    packages
}

#[salsa::interned]
struct BodyInferenceKey<'db> {
    #[returns(copy)]
    owner: BodyOwner<'db>,
}

#[salsa::tracked(
    cycle_initial = infer_body_cycle_initial,
    cycle_fn = infer_body_cycle_fn
)]
fn infer_body_query<'db>(
    db: &'db dyn HirAnalysisDb,
    key: BodyInferenceKey<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    let owner = key.owner(db);
    // A closure's body is checked inline in its parent's.
    if let BodyOwner::Closure { ty, def, receiver } = owner {
        let body = BodyOwner::closure_parent(db, def).map_or_else(
            || TypedBody::empty(db),
            |parent| infer_body(db, parent).1.for_closure(db, ty, receiver),
        );
        return (Vec::new(), body);
    }
    let Ok(checker) = TyChecker::new(db, owner) else {
        return match owner {
            BodyOwner::Func(func, mode) => (
                check_bodyless_func_effect_keys(db, func, mode),
                typed_body_for_bodyless_func(db, func, mode),
            ),
            BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::ContractInit { .. }
            | BodyOwner::ContractRecvArm { .. }
            | BodyOwner::Closure { .. } => (Vec::new(), TypedBody::empty(db)),
        };
    };

    let (mut diags, typed_body) = checker.run();
    diags.extend(check_unsafe_ops(db, owner, &typed_body));
    if let BodyOwner::Func(func, mode) = owner
        && func.is_const(db)
        && !func.is_extern(db)
    {
        diags.extend(crate::analysis::ty::const_check::check_const_fn_body(
            db,
            func,
            mode,
            &typed_body,
        ));
    }
    // A `where` condition is held to the const language as a const
    // function's body is, once it type checks. This adds no edge that can
    // close a query cycle: recognizing a condition reads only its item's
    // lowered `where` clause, and the check reads each callee's declaration,
    // effect requirements and trait method resolution, as it does for a
    // const function above. None of those infers a condition: only
    // requirement checking, declaration checks, borrow checking and layout
    // evidence do, and type lowering and compile-time evaluation, which
    // those reads can reach, never call them.
    if let BodyOwner::AnonConstBody { body, .. } = owner
        && owner.is_const_predicate(db)
        && diags_allow_evaluation(db, &diags)
    {
        diags.extend(
            crate::analysis::ty::const_check::check_const_body_expressions(db, body, &typed_body),
        );
    }

    (diags, typed_body)
}

// A constant evaluated from a type expression can call the body currently
// being inferred. Start that cycle with a failed template, never a
// provisional successful value; existing query handlers may still iterate.
fn infer_body_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    key: BodyInferenceKey<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    let mut typed = TypedBody::empty(db);
    typed.tables_mut().result_ty = TyId::invalid(db, InvalidCause::TypeLoweringCycle);
    let span = key
        .owner(db)
        .body(db)
        .map(|body| body.span().into())
        .unwrap_or_else(DynLazySpan::invalid);
    (
        vec![FuncBodyDiag::Ty(
            TyLowerDiag::TypeLoweringCycle(span).into(),
        )],
        typed,
    )
}

/// Keeps an oscillating ill-formed body-inference cycle from toggling between
/// real diagnostics and an empty diagnostic list past the bounded fixpoint
/// window, locking in the failure once seen.
fn infer_body_cycle_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &(Vec<FuncBodyDiag<'db>>, TypedBody<'db>),
    value: (Vec<FuncBodyDiag<'db>>, TypedBody<'db>),
    _key: BodyInferenceKey<'db>,
) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
    if last.1.pending_dependency().is_some()
        || (value.1.pending_dependency().is_none()
            && cycle.iteration() >= 8
            && !last.0.is_empty()
            && !inference_met_lowering_cycle(db, last))
    {
        last.clone()
    } else {
        value
    }
}

/// Whether inference met a type lowering cycle, in the body or in the
/// result type it checks the body against. Its typed body is then a
/// provisional fixpoint value, which compile-time evaluation must not run:
/// a value computed from it could make the cycle converge on a success.
pub(crate) fn inference_met_lowering_cycle<'db>(
    db: &'db dyn HirAnalysisDb,
    (diags, typed_body): &(Vec<FuncBodyDiag<'db>>, TypedBody<'db>),
) -> bool {
    diags.iter().any(|diag| {
        matches!(
            diag,
            FuncBodyDiag::Ty(TyDiagCollection::Ty(TyLowerDiag::TypeLoweringCycle(_)))
        )
    }) || matches!(
        typed_body.result_ty().invalid_cause(db),
        Some(InvalidCause::TypeLoweringCycle)
    )
}

/// Forces evaluation of a const item's value and reports failures
/// (unknowable values, recursion, arithmetic errors). This is deliberately a
/// separate query from `check_const_body`: forcing evaluates *other* consts
/// the body references, and their `ensure_const_evaluable` checks call
/// `check_const_body` back — if typing and forcing were one query, a
/// recursive const definition would be an unrecoverable salsa cycle through
/// body checking instead of converging to a `RecursiveConst` error in the
/// eval queries.
#[salsa::tracked]
pub fn check_const_value<'db>(
    db: &'db dyn HirAnalysisDb,
    const_: Const<'db>,
) -> Vec<FuncBodyDiag<'db>> {
    if !check_const_body(db, const_).0.is_empty() {
        return Vec::new();
    }
    let Some(body) = const_.body(db).to_opt() else {
        return Vec::new();
    };
    if const_.ty(db).has_invalid(db)
        || const_
            .hir_ty(db)
            .is_some_and(|hir_ty| written_type_bounds(db, const_.into()).is_ill_formed(hir_ty))
    {
        return Vec::new();
    }

    const_body_ctfe_diags(db, body, const_.ty(db), ConstUsePolicy::RequireValue)
}

/// CTFE-validates an anonymous const body (a top-level `const` initializer or
/// an inherent associated-const value). Mirrors the validation top-level
/// consts get, so a body that type-checks but is not const-evaluable (e.g.
/// `const C: u256 = ordinary_fn()`) is rejected here rather than only when
/// referenced.
///
/// `AllowDependent` applies to consts on generic impls: their value
/// (e.g. `256 / BITS`) is legitimately parametric and is fully evaluated per
/// instantiation, so a dependent description is expected. A
/// genuinely non-const body still yields `NotConstEvaluable` and is flagged
/// regardless.
pub(crate) fn const_body_ctfe_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
    policy: ConstUsePolicy,
) -> Vec<FuncBodyDiag<'db>> {
    const_body_ctfe_diags_with_context(db, body, expected, policy, None)
}

struct ConstDiagContext {
    const_name: String,
    origin: String,
}

fn const_body_ctfe_diags_with_context<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expected: TyId<'db>,
    policy: ConstUsePolicy,
    context: Option<ConstDiagContext>,
) -> Vec<FuncBodyDiag<'db>> {
    if expected.has_invalid(db) || !expected.is_star_kind(db) {
        return Vec::new();
    }
    let owner = BodyOwner::AnonConstBody { body, expected };
    let mut diags = Vec::new();
    let require_value = match policy {
        ConstUsePolicy::AllowDependent => false,
        ConstUsePolicy::RequireValue => true,
        ConstUsePolicy::OptionalFold => {
            unreachable!("optional folding does not produce declaration diagnostics")
        }
    };
    // A dependent body waits on its parameters before reaching a call it may
    // not make, so the const language is checked before any evaluation.
    let language_failure = const_body_language_failure(
        db,
        body,
        &infer_body(db, owner).1,
        crate::analysis::ty::const_check::body_supports_const_closures(db, body),
    );
    let outcome = if let Some(cause) = language_failure {
        Err(cause)
    } else if require_value {
        Ok(eval_body_owner_const(db, owner, GenericSubst::none(db)))
    } else {
        // A dependent declaration may describe opaque computations, such as
        // extern const calls, that only a value demand has to execute.
        let key = SemanticInstanceKey::of(
            db,
            owner,
            GenericSubst::none(db),
            EffectProviderSubst::empty(db),
            ImplEnv::empty(db, owner.scope()),
            EvidenceList::none(db),
        );
        let request = const_computation_for_instance(db, key, Vec::new());
        let config = CtfeConfig {
            profile: crate::analysis::ty::const_check::requested_eval_profile_for_body(db, body),
            ..CtfeConfig::default()
        };
        match describe_const_computation(db, request, config) {
            EvalOutcome::Failed(failure) => Ok(EvalOutcome::Failed(failure)),
            EvalOutcome::Ready(_) | EvalOutcome::Blocked(_) => return diags,
        }
    };
    // A function is evaluated only through its callers, so a fault in one is
    // revealed by what this body evaluates. A constant's declaration reports
    // a fault in its own body.
    let mut revealed_at = None;
    let cause = match outcome {
        Err(cause) => cause,
        Ok(EvalOutcome::Failed(failure)) => {
            if let EvalFailure::Ctfe(error @ CtfeError::CalleeError { origin, .. }) = &failure
                && matches!(
                    root_ctfe_error(db, owner, error).0,
                    BodyOwner::Func(..) | BodyOwner::Closure { .. }
                )
            {
                revealed_at = Some(origin_expr_for_const_eval_diag(db, body, *origin));
            }
            invalid_cause_from_eval_failure(db, owner, failure)
        }
        Ok(EvalOutcome::Ready(value)) => {
            if matches!(value.value(db), SemConstValue::Description(..)) {
                let cause = InvalidCause::ConstEvalInvariant {
                    body,
                    expr: body.expr(db),
                    message: "CTFE published an unresolved value as complete".into(),
                };
                if let Some(context) = context {
                    diags.push(
                        BodyDiag::ConstEvaluationFailed {
                            primary: body.span().into(),
                            const_name: context.const_name,
                            origin: context.origin,
                            reason: "hit a compiler invariant: CTFE published an unresolved value as complete".into(),
                        }
                        .into(),
                    );
                } else if let Some(diag) =
                    TyId::invalid(db, cause).emit_diag(db, body.span().into())
                {
                    diags.push(diag.into());
                }
            } else if require_value {
                let key = SemanticInstanceKey::of(
                    db,
                    owner,
                    GenericSubst::none(db),
                    EffectProviderSubst::empty(db),
                    ImplEnv::empty(db, owner.scope()),
                    EvidenceList::none(db),
                );
                let semantic = SemanticInstance::new(db, key);
                if reify_runtime_const_for_ty(db, semantic, expected, value).is_none() {
                    push_const_eval_diag(
                        &mut diags,
                        body,
                        context,
                        "could not be reified for runtime lowering",
                    );
                }
            }
            return diags;
        }
        Ok(EvalOutcome::Blocked(info)) => {
            if require_value {
                let (primary, dependency) = blocked_const_detail(db, body, &info);
                if let Some(context) = context {
                    diags.push(
                        BodyDiag::ConstEvaluationFailed {
                            primary,
                            const_name: context.const_name,
                            origin: context.origin,
                            reason: format!("requires unresolved {dependency}"),
                        }
                        .into(),
                    );
                } else {
                    diags.push(
                        BodyDiag::ConstDependencyMustBeKnown {
                            primary,
                            dependency,
                        }
                        .into(),
                    );
                }
            }
            return diags;
        }
    };
    if matches!(cause, InvalidCause::PendingDependency(..)) {
        return diags;
    }
    // An explicit report already identifies both the selected declaration
    // and the call. Neither generic wrapper should move its primary label.
    let (context, revealed_at) = match cause {
        InvalidCause::ConstEvalUserFail { .. } => (None, None),
        _ => (context, revealed_at),
    };
    if let Some(context) = context {
        let reason = match &cause {
            InvalidCause::ConstEvalAssertionFailed { message, .. } => message.as_ref().map_or_else(
                || "failed an assertion".to_string(),
                |message| format!("failed an assertion: {message}"),
            ),
            InvalidCause::ConstEvalAborted { abort, .. } => abort.reason(db),
            InvalidCause::ConstEvalDivisionByZero { .. } => "divided by zero".into(),
            InvalidCause::ConstEvalOutOfBounds { .. } => "indexed out of bounds".into(),
            InvalidCause::ConstEvalInvalidOperation { message, .. } => message.clone(),
            InvalidCause::ConstEvalInvalidBorrow { .. } => "used an invalid borrow".into(),
            InvalidCause::ConstEvalInvalidProviderUse { .. } => {
                "used an invalid effect provider".into()
            }
            InvalidCause::ConstEvalVariantMismatch { .. } => {
                "selected the wrong enum variant".into()
            }
            InvalidCause::ConstEvalUninitializedLocal { .. } => {
                "read an uninitialized value".into()
            }
            InvalidCause::ConstEvalArithmeticOverflow { .. } => "overflowed".into(),
            InvalidCause::ConstEvalNegativeExponent { .. } => "used a negative exponent".into(),
            InvalidCause::ConstEvalStepLimitExceeded { .. } => {
                "exceeded the CTFE step limit".into()
            }
            InvalidCause::ConstEvalRecursionLimitExceeded { .. } => {
                "exceeded the CTFE recursion limit".into()
            }
            InvalidCause::ConstEvalRecursiveConst { .. } => "depends recursively on itself".into(),
            InvalidCause::ConstEvalNonConstCall { .. } => {
                "called a function not supported in const context".into()
            }
            InvalidCause::ConstEvalCapabilityDenied { required, .. } => {
                format!(
                    "required `{}` compile-time capability profile",
                    required.name()
                )
            }
            InvalidCause::ConstEvalInvariant { message, .. } => {
                format!("hit a compiler invariant: {message}")
            }
            _ => "failed during compile-time evaluation".into(),
        };
        diags.push(
            BodyDiag::ConstEvaluationFailed {
                primary: body.span().into(),
                const_name: context.const_name,
                origin: context.origin,
                reason,
            }
            .into(),
        );
    } else if let Some(fault) = TyId::invalid(db, cause).emit_diag(db, body.span().into()) {
        diags.push(FuncBodyDiag::Ty(match revealed_at {
            Some(expr) => TyLowerDiag::RevealedConstFault {
                site: expr.span(body).into(),
                revealed_by: RevealedBy::Evaluation,
                fault: Box::new(fault),
            }
            .into(),
            None => fault,
        }));
    }
    diags
}

fn blocked_const_detail<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    info: &BlockedInfo<'db>,
) -> (DynLazySpan<'db>, String) {
    let origin_body = info
        .trace
        .first()
        .and_then(|key| key.owner(db).body(db))
        .or_else(|| match info.origin {
            SemOrigin::Body(owner) => owner.body(db),
            SemOrigin::Expr(_) | SemOrigin::Stmt(_) | SemOrigin::Pat(_) | SemOrigin::Synthetic => {
                None
            }
        })
        .unwrap_or(body);
    let primary = origin_expr_for_const_eval_diag(db, origin_body, info.origin)
        .span(origin_body)
        .into();
    let dependency = match info.first_dependency {
        ConstDependency::Value(ty) => format!("value `{}`", ty.pretty_print(db)),
        ConstDependency::Type(ty) => format!("type `{}`", ty.pretty_print(db)),
        ConstDependency::Selection(expr) => format!("selection `{}`", expr.pretty_print(db)),
        ConstDependency::Computation(computation) => format!(
            "constant computation producing `{}`",
            computation.result_ty(db).pretty_print(db)
        ),
        ConstDependency::AssociatedSelection(use_) => {
            format!("associated constant `{}`", use_.name().data(db))
        }
        ConstDependency::InherentSelection(use_) => {
            format!("inherent constant `{}`", use_.name().data(db))
        }
    };
    (primary, dependency)
}

fn push_const_eval_diag<'db>(
    diags: &mut Vec<FuncBodyDiag<'db>>,
    body: Body<'db>,
    context: Option<ConstDiagContext>,
    reason: &str,
) {
    if let Some(context) = context {
        diags.push(
            BodyDiag::ConstEvaluationFailed {
                primary: body.span().into(),
                const_name: context.const_name,
                origin: context.origin,
                reason: reason.to_string(),
            }
            .into(),
        );
    } else {
        diags.push(BodyDiag::ConstValueMustBeKnown(body.span().into()).into());
    }
}

fn typed_body_for_bodyless_func<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
    mode: Option<BorrowKind>,
) -> TypedBody<'db> {
    let assumptions = crate::semantic::func_body_assumptions(db, func)
        .at_mode(db, mode)
        .extend_all_bounds(db);
    let mut result_ty = func.return_ty(db);
    if !result_ty.is_star_kind(db) {
        result_ty = TyId::invalid(db, InvalidCause::Other);
    }
    let bindings = func_param_bindings(db, func, mode);
    TypedBodyTables {
        pending_dependency: None,
        written_target_types: Vec::new(),
        body: None,
        result_ty,
        signature: assumptions,
        assumptions,
        pat_ty: SecondaryMap::new(),
        expr_ty: SecondaryMap::new(),
        rejected_exprs: FxHashSet::default(),
        rejected_stmts: FxHashSet::default(),
        try_plans: SecondaryMap::new(),
        yield_shapes: SecondaryMap::new(),
        place_entries: FxHashSet::default(),
        never_coercions: FxHashSet::default(),
        unsafe_splits: FxHashSet::default(),
        product_args: FxHashSet::default(),
        value_calls: FxHashSet::default(),
        builtin_ops: FxHashMap::default(),
        operator_assigns: FxHashSet::default(),
        matched_places: FxHashSet::default(),
        inspected_places: FxHashSet::default(),
        covered_providers: FxHashSet::default(),
        const_refs: SecondaryMap::new(),
        value_path_refs: SecondaryMap::new(),
        type_construct_lowerings: BTreeMap::new(),
        semantic_expr_lowering: BTreeMap::new(),
        record_init_lowering: SecondaryMap::new(),
        closure_infos: SecondaryMap::new(),
        resolved_field_index: SecondaryMap::new(),
        call_effect_args: SecondaryMap::new(),
        return_borrow_provider: None,
        param_bindings: bindings.params,
        input_bindings: bindings.inputs,
        param_products: bindings.products,
        transport_parts: Vec::new(),
        pat_bindings: SecondaryMap::new(),
        pat_binding_modes: SecondaryMap::new(),
        pattern_store: PatternStore::default(),
        pattern_status: SecondaryMap::with_default(PatternAnalysisStatus::Invalid),
        for_loop_plans: SecondaryMap::new(),
        expr_place: SecondaryMap::new(),
        expr_places: PrimaryMap::new(),
        path_applications: Vec::new(),
        const_dependencies: Vec::new(),
    }
    .into()
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum BodyPathSite<'db> {
    Expr(Body<'db>, ExprId),
    Pat(Body<'db>, PatId),
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum PathUse {
    Value,
    /// A type value whose written arguments determine its remaining kind.
    TypeValue,
    /// The stripped head of a type application evaluated at compile time.
    ConstructorHead,
}

struct PathFormedTypes<'db> {
    scope: ScopeId<'db>,
    types: Vec<TyId<'db>>,
}

/// A call whose result consumers may need a projection grant. A declaration
/// can supply a shape before it is confirmed, never a lowering plan or effects.
#[derive(Clone, Copy, PartialEq, Eq)]
enum DeferredResult {
    AwaitingSelection,
    AwaitingConfirmation,
}

enum MethodSignature<'db> {
    Preview(Trait<'db>),
    Selected(TraitInstId<'db>),
}

pub struct TyChecker<'db> {
    refutable_pattern: bool,
    pub(crate) db: &'db dyn HirAnalysisDb,
    pub(crate) env: TyCheckEnv<'db>,
    pub(crate) table: UnificationTable<'db>,
    expected: TyId<'db>,
    /// Control flow belongs to the lexical body, independently of when
    /// inference visits an argument or resumes a call.
    closure_results: FxHashMap<ExprId, TyId<'db>>,
    /// Only a declaration can cross an elaboration boundary. Its arguments,
    /// receiver, modes and effects belong to this pass's inference table.
    projection_methods: FxHashMap<ExprId, (Func<'db>, Trait<'db>)>,
    deferred_results: FxHashMap<ExprId, DeferredResult>,
    /// The return shape of the projection being checked.
    projection_shape: Option<Shape<'db>>,
    /// Whether the body yields with `yield` statements. Every yield is then
    /// explicit, and the body's tail ends the slide.
    explicit_yields: bool,
    effect_provider_keys: FxHashSet<InferenceKey<'db>>,
    first_return_borrow_provider: Option<AddressSpace>,
    /// Plain names a reported marker on their initializer marks, so the body
    /// checks as the fix reads.
    implied_markers: FxHashMap<PatId, BindingMarker>,
    /// Markers on initializers, reported once their pattern's names are
    /// known: the marked expression, whether it is `mut`, where it stands
    /// and the plain names it implies a marker for.
    initializer_markers: Vec<(ExprId, bool, MarkerPosition, Vec<PatId>)>,
    /// Plain names that take a value from a mutable place or grant, which
    /// `mut` would write through.
    mutable_sources: FxHashSet<PatId>,
    /// The names parameter patterns bind, with the parameters' site.
    param_pattern_sites: FxHashMap<PatId, ParamSite<'db>>,
    /// The names a product parameter's pattern binds to its `ref` parts,
    /// which the parts' modes in the signature keep read-only.
    ref_part_bindings: FxHashSet<PatId>,
    /// Names bound to a shape whole, which is reported where they bind.
    shape_bindings: FxHashSet<PatId>,
    /// The missing effects of `mut?` calls at `ref`, reported once the calls'
    /// modes are final: the call, the effect's binding index in its callee,
    /// and the report.
    missing_effects: Vec<(ExprId, u32, BodyDiag<'db>)>,
    /// The provider each effect of a `mut?` call at `ref` resolved to, by the
    /// call and the effect's binding index, which a raise to `mut` requires
    /// mutable as resolution does.
    effect_providers: FxHashMap<(ExprId, u32), ProvidedEffect<'db>>,
    /// The unsafe split whose `mut` binding is asking its accesses for
    /// `mut`, which the errors that asks for name.
    split_demand: Option<ExprId>,
    /// The read accesses of the unsafe split a pattern is bound to that
    /// kept it from granting `mut`, which a `mut` binding of it names.
    split_reads: Vec<DynLazySpan<'db>>,
    diags: Vec<FuncBodyDiag<'db>>,
    /// Set once deferred work is resolved for the last time, after which type
    /// equalities are decided rather than retained.
    final_pass: bool,
    /// The open string literals checked so far, with where each is written.
    string_literal_spans: Vec<(TyId<'db>, DynLazySpan<'db>)>,
    /// The calls on an open string literal that wait for its type.
    deferred_literal_calls: Vec<expr::DeferredLiteralCall<'db>>,
    /// Capture reads waiting on a call's selected parameter shapes.
    capture_operands: FxHashMap<ExprId, Vec<(env::PendingCaptureUse<'db>, TyId<'db>)>>,
    /// What the arithmetic operators written in the body do on overflow, by
    /// its arithmetic mode. They wrap in unchecked code.
    overflow: Overflow,
    /// Set to the exact expression and expected sort of a type-position
    /// quotation hole while checking that direct hole expression, allowing
    /// direct type paths to act as `Type` values without leaking into nested
    /// subexpressions.
    direct_type_quote_hole: Option<(ExprId, crate::core::meta::QuoteHoleExpect)>,
    /// The fresh result expected of a reflection operand. A block tail or
    /// branch shares it, but unrelated expressions have their own expectations.
    reflected_type_input: Option<TyId<'db>>,
}

pub(crate) struct TyCheckerSnapshot<'db> {
    table: Snapshot<InPlace<InferenceKey<'db>>>,
    deferred_len: usize,
    pending_dependency: Option<String>,
}

enum TraitObligationOutcome<'db> {
    Discharged,
    Progressed,
    Requeue(env::TraitObligation<'db>),
}

enum Viability {
    /// The known parts fit, but the argument list is still pending.
    PendingSpread(crate::analysis::ty::trait_resolution::PendingReason),
    Viable,
    Incompatible,
    /// Incompatible by a comparison with a projection that waits on
    /// inference, such as `T::Output` of a `T` a later use infers, so the
    /// candidate may fit once the projection normalizes.
    Undecided,
    ReturnTypeMismatch,
}

/// How a candidate fits a deferred method call, probed without committing
/// to it.
struct CandidateFit<'db> {
    viability: Viability,
    pending_dependency: Option<String>,
    /// Whether the call's open string literals keep their default types.
    keeps_literal_defaults: bool,
    /// The candidate's return type, if the receiver and arguments fix it.
    ret_ty: Option<TyId<'db>>,
}

/// Whether a projection or const computation in `ty` still waits on inference.
fn depends_on_type_inference<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    struct Computation<'db> {
        db: &'db dyn HirAnalysisDb,
        found: bool,
    }
    impl<'db> TyVisitor<'db> for Computation<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.found || !ty.has_var(self.db) {
                return;
            }
            self.found = match ty.data(self.db) {
                TyData::ConstTy(const_ty) => matches!(
                    const_ty.data(self.db),
                    ConstTyData::Abstract(..)
                        | ConstTyData::Computation { .. }
                        | ConstTyData::UnEvaluated { .. }
                ),
                TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_) => true,
                _ => false,
            };
            if !self.found {
                walk_ty(self, ty);
            }
        }
    }
    let mut visitor = Computation { db, found: false };
    ty.visit_with(&mut visitor);
    visitor.found
}

impl<'db> TyChecker<'db> {
    fn new(db: &'db dyn HirAnalysisDb, owner: BodyOwner<'db>) -> Result<Self, ()> {
        let env = TyCheckEnv::new(db, owner)?;
        let expected = env.compute_expected_return();
        let mut checker = Self::new_internal(db, env, expected);
        checker.seed_effect_witnesses();
        Ok(checker)
    }

    fn run(mut self) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
        loop {
            self.check_root();
            self.resolve_deferred();
            // A projection can change everything downstream of a binding,
            // including the captures of a different closure. Elaborate those
            // consumers with the selected declaration in scope. Each restart
            // learns at least one new call site. Ordinary values never restart.
            let mut projections = std::mem::take(&mut self.projection_methods);
            let known = projections.len();
            for (&expr, &state) in &self.deferred_results {
                if state == DeferredResult::AwaitingSelection
                    && let Some(callable) = self.env.callable_expr(expr)
                    && let CallableDef::Func(method) = callable.callable_def()
                    && let Some(inst) = callable.trait_inst()
                    && callable.ret_shape(self.db).is_some()
                {
                    projections
                        .entry(expr)
                        .or_insert((method, inst.def(self.db)));
                }
            }
            if projections.len() == known {
                break;
            }
            tracing::trace!(
                known,
                learned = projections.len() - known,
                "rechecking projection consumers"
            );
            self = Self::new(self.db, self.env.owner()).expect("the body has already been opened");
            self.projection_methods = projections;
        }
        for (expr, state) in std::mem::take(&mut self.deferred_results) {
            if state != DeferredResult::AwaitingConfirmation {
                continue;
            }
            self.env.reject_expr_for_lowering(expr);
            if !self.diags.iter().any(|d| d.severity() == Severity::Error) {
                self.push_diag(BodyDiag::TypeMustBeKnown(expr.span(self.body()).into()));
            }
        }
        // A deferred argument can consume an access or introduce a binding.
        self.check_access_uses();
        self.check_marked_bindings();
        self.report_initializer_markers();
        self.check_access_captures();
        for (_, _, diag) in std::mem::take(&mut self.missing_effects) {
            self.push_diag(diag);
        }
        TyCheckerFinalizer::new(self).finish()
    }

    fn check_root(&mut self) {
        self.check_effect_param_keys_resolve();
        self.check_own_param_types();
        self.check_param_effect_names();

        if let BodyOwner::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } = self.env.owner()
        {
            let arm_span = self.env.owner().recv_arm_span().unwrap();
            let arm = contract
                .recv_arm(self.db, recv_idx as usize, arm_idx as usize)
                .expect("recv arm exists");
            let (pat_ty, ret_ty) =
                self.resolve_recv_arm_types(contract, recv_idx, arm_idx, arm, arm_span);
            self.expected = ret_ty;
            let view = contract
                .recv(self.db, recv_idx)
                .and_then(|recv| recv.arm(self.db, arm_idx))
                .expect("recv arm exists");
            self.check_recv_arm_pat(view, arm.pat, pat_ty);
            // A message selects its arm by its variant alone, so the arm's
            // pattern must match every value of that variant.
            if let Some(root) = self.env.pattern_store().root(arm.pat)
                && !self.env.pattern_store().is_irrefutable(self.db, root)
            {
                self.push_diag(BodyDiag::RefutableRecvArmPattern {
                    primary: arm.pat.span(self.body()).into(),
                });
            }
            self.seed_pat_bindings(arm.pat);
            self.check_arm_effect_names(arm.pat);
            self.env.flush_pending_bindings();
        }

        let root_expr = self.env.body().expr(self.db);
        if self.explicit_yields && self.projection_shape.is_some() {
            self.check_expr(root_expr, TyId::unit(self.db));
        } else {
            self.check_expr(root_expr, self.expected);
            if let Some(shape) = self.projection_shape.clone() {
                self.check_yield_site(root_expr, &shape);
            } else if self.expected.has_invalid(self.db) {
                // A result reported where it is declared takes the tail,
                // whatever it is.
                self.consume_access(root_expr);
            }
        }
    }

    /// A closure may capture an access only of a `Copy` value, which it
    /// copies: checked here for the accesses whose types were still being
    /// inferred where they were captured.
    fn check_access_captures(&mut self) {
        for (expr, binding, ty) in self.env.take_access_captures() {
            let ty = self.probe_pending(ty, false);
            let ty = self.normalize_ty(ty);
            if !ty.has_var(self.db) && !ty.has_invalid(self.db) && !self.ty_is_copy(ty) {
                self.env.reject_expr_for_lowering(expr);
                self.push_diag(BodyDiag::AccessCapture {
                    primary: expr.span(self.body()).into(),
                    name: binding.binding_name(&self.env),
                });
            }
        }
    }

    fn check_own_param_types(&mut self) {
        match self.env.owner() {
            BodyOwner::Func(_, _) => {}
            BodyOwner::ContractInit { contract } => {
                let Some(init) = contract.init(self.db) else {
                    return;
                };
                let scope = self.env.scope();
                let assumptions = self.env.assumptions();
                for (idx, param) in init.params(self.db).data(self.db).iter().enumerate() {
                    let Some(hir_ty) = param.ty.to_opt() else {
                        continue;
                    };
                    let ty_span = contract.span().init_block().params().param(idx).ty();
                    // The type's errors are reported where it is written. The
                    // outer mode belongs to the parameter, not to its type.
                    let (inner_ty, inner_span) = match hir_ty.data(self.db) {
                        TypeKind::Mode(_, inner) => {
                            (inner.to_opt(), ty_span.clone().into_mode_type().inner())
                        }
                        _ => (Some(hir_ty), ty_span.clone()),
                    };
                    let errors = inner_ty.map_or_else(Vec::new, |inner_ty| {
                        check_written_ty(
                            self.db,
                            scope,
                            inner_ty,
                            inner_span,
                            assumptions,
                            ConstBodyLowering::Eager,
                        )
                    });
                    if !errors.is_empty() {
                        errors.into_iter().for_each(|diag| self.push_diag(diag));
                        continue;
                    }
                    // A type whose bounds don't hold has no size to check.
                    if written_type_bounds(self.db, ItemKind::Contract(contract))
                        .is_ill_formed(hir_ty)
                    {
                        continue;
                    }
                    // A parameter has its normalized type's size.
                    let ty = normalize_ty(
                        self.db,
                        lower_hir_ty(self.db, hir_ty, scope, assumptions),
                        scope,
                        assumptions,
                    );
                    let span: DynLazySpan<'db> = ty_span.into();
                    let shape = ty.runtime_shape(self.db, assumptions);
                    if shape != crate::analysis::ty::adt_def::RuntimeShape::Representable {
                        self.push_diag(TyDiagCollection::from(TyLowerDiag::CompileTimeOnlyType {
                            shape,
                            span,
                            ty,
                            position: "a contract `init` parameter",
                        }));
                        continue;
                    }
                    if ty.contains_root_only_provider(self.db) {
                        self.push_diag(TyDiagCollection::from(
                            TyLowerDiag::RootEffectTypeInValuePosition {
                                span,
                                ty,
                                position: "a contract `init` parameter",
                            },
                        ));
                        continue;
                    }
                    if ty.contains_denied_primitive(self.db, Some(scope)) {
                        self.push_diag(TyDiagCollection::from(
                            TyLowerDiag::GpuU64RequiresCapability { span },
                        ));
                        continue;
                    }
                    let source = normalize_ty(
                        self.db,
                        lower_hir_ty_deferred(self.db, hir_ty, scope, assumptions),
                        scope,
                        assumptions,
                    );
                    match runtime_size_bytes_with_source(self.db, ConcreteTypeView::new(ty, source))
                    {
                        Err(RuntimeSizeError::InvalidType(cause)) => {
                            // A divergent associated type is reported at
                            // its definition.
                            if let Some(diag) = diag_from_invalid_cause(span.clone(), &cause) {
                                self.push_diag(diag);
                            } else if cause != InvalidCause::DivergentAssocTy {
                                self.push_diag(BodyDiag::TypeMustBeKnown(span));
                            }
                            continue;
                        }
                        Err(RuntimeSizeError::Overflow) => {
                            self.push_diag(BodyDiag::TypeSizeOverflow { primary: span, ty });
                            continue;
                        }
                        Err(RuntimeSizeError::UnavailableConcrete) | Ok(None) => {
                            self.push_diag(BodyDiag::TypeMustBeKnown(span));
                            continue;
                        }
                        Ok(Some(_)) => {}
                    }
                    if !param.is_self_param(self.db) {
                        match crate::analysis::ty::abi_ty::semantic_ty_to_abi_desc_with_source(
                            self.db,
                            ConcreteTypeView::new(ty, source),
                        ) {
                            Ok(_)
                            | Err(crate::analysis::ty::abi_ty::AbiTypeError::Recursive {
                                reported_at_definition: true,
                                ..
                            }) => {}
                            Err(crate::analysis::ty::abi_ty::AbiTypeError::Recursive {
                                message,
                                reported_at_definition: false,
                            }) => {
                                self.push_diag(BodyDiag::UnsupportedContractInitParamAbiType {
                                    primary: span,
                                    ty,
                                    reason: message,
                                });
                            }
                            Err(crate::analysis::ty::abi_ty::AbiTypeError::InvalidConst {
                                cause,
                                message,
                            }) => {
                                if let Some(diag) = diag_from_invalid_cause(span.clone(), &cause) {
                                    self.push_diag(diag);
                                } else {
                                    self.push_diag(BodyDiag::UnsupportedContractInitParamAbiType {
                                        primary: span,
                                        ty,
                                        reason: message,
                                    });
                                }
                            }
                            Err(crate::analysis::ty::abi_ty::AbiTypeError::Unsupported(reason)) => {
                                self.push_diag(BodyDiag::UnsupportedContractInitParamAbiType {
                                    primary: span,
                                    ty,
                                    reason,
                                });
                            }
                        }
                    }
                }
            }
            BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::ContractRecvArm { .. }
            | BodyOwner::Closure { .. } => {}
        }
    }

    fn check_effect_param_keys_resolve(&mut self) {
        match self.env.owner() {
            BodyOwner::Func(func, _) => {
                self.check_free_func_effect_list(func, func.effects(self.db))
            }
            BodyOwner::Const(const_) => self
                .diags
                .extend_from_slice(&resolve_const_effects(self.db, const_).diags),
            BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::Closure { .. } => {}
            owner @ BodyOwner::ContractInit { contract } => {
                self.check_contract_scoped_effect_list(owner, contract, owner.effects(self.db));
            }
            owner @ BodyOwner::ContractRecvArm { contract, .. } => {
                self.check_contract_scoped_effect_list(owner, contract, owner.effects(self.db));
            }
        }
    }

    fn check_free_func_effect_list(
        &mut self,
        func: Func<'db>,
        effects: crate::hir_def::EffectParamListId<'db>,
    ) {
        // An entry has no caller: the target's root effect supplies its
        // effects.
        let root_ty = if receives_target_root(self.db, func)
            && (!effects.data(self.db).is_empty() || func.is_manual_contract_root(self.db))
        {
            match super::provider::required_root(self.db, EffectParamSite::Func(func, None)) {
                Ok(root) => Some(root),
                Err(reason) => {
                    self.push_diag(BodyDiag::RootUnavailable {
                        primary: func.span().into(),
                        reason,
                    });
                    return;
                }
            }
        } else {
            None
        };
        for (idx, effect) in effects.data(self.db).iter().enumerate() {
            let Some(key_ty) = effect.key_ty.to_opt() else {
                continue;
            };
            // An effect spliced from an `impl` row is validated at the row
            // declaration (`check_impl_trait_row_effect_keys`).
            let from_row = func.effect_from_row(self.db, idx);

            let key = resolve_effect_key(self.db, key_ty, func.scope(), self.env.assumptions());
            if let ResolvedEffectKey::AmbiguousRow(candidates) = key {
                if !from_row {
                    self.push_diag(BodyDiag::AmbiguousEffectRow {
                        owner: EffectParamOwner::Func(func),
                        key: key_ty,
                        idx,
                        candidates,
                    });
                }
            } else if matches!(key, ResolvedEffectKey::Invalid | ResolvedEffectKey::Other) {
                if !from_row {
                    for diag in invalid_effect_key_diags(
                        self.db,
                        EffectParamOwner::Func(func),
                        idx,
                        key_ty,
                        func.scope(),
                        self.env.assumptions(),
                    ) {
                        self.push_diag(diag);
                    }
                }
            } else if !from_row && EffectParamOwner::Func(func).key_is_ill_formed(self.db, key_ty) {
                // Its bounds are reported with the function's written types.
            } else if !from_row
                && let Some(diag) = effect_key_wf_diag(
                    self.db,
                    EffectParamOwner::Func(func),
                    idx,
                    key_ty,
                    &key,
                    (
                        func.scope(),
                        TraitSolveCx::new(self.db, func.scope())
                            .with_assumptions(self.env.assumptions()),
                    ),
                    |diag| self.diags.push(diag),
                )
            {
                self.push_diag(diag);
            } else if let Some(root_ty) = root_ty {
                // The root provides a trait it implements, and a type key
                // only as its own type: on a native target, `Host` is no
                // `Evm`.
                use crate::core::semantic::EffectRequirementKey;
                let db = self.db;
                let supplies = |key: &EffectRequirementKey<'db>| {
                    super::provider::root_supplies(db, func, self.env.assumptions(), root_ty, key)
                };
                let requirement = key.into_requirement_key(db);
                let provided = if matches!(requirement, EffectRequirementKey::Row(_)) {
                    func.effect_requirements(db, None)
                        .iter()
                        .find(|req| req.binding_idx as usize == idx)
                        .is_some_and(|req| {
                            if req.key != requirement {
                                return false;
                            }
                            let rows = super::effects::rows::expand_rows(
                                db,
                                std::slice::from_ref(req),
                                func.scope(),
                                self.env.assumptions(),
                            );
                            !rows.instantiation_failed
                                && rows.abstract_rows.is_empty()
                                && rows
                                    .components
                                    .iter()
                                    .all(|part| supplies(&part.requirement.key))
                        })
                } else {
                    supplies(&requirement)
                };
                if !provided {
                    self.push_diag(BodyDiag::EntryEffectNotProvided {
                        owner: EffectParamOwner::Func(func),
                        key: key_ty,
                        idx,
                        root_ty,
                    });
                }
            }
        }
    }

    fn check_contract_scoped_effect_list(
        &mut self,
        owner: BodyOwner<'db>,
        contract: Contract<'db>,
        effects: crate::hir_def::EffectParamListId<'db>,
    ) {
        let (owner, site) = match owner {
            BodyOwner::Func(func, mode) => (
                EffectParamOwner::Func(func),
                EffectParamSite::Func(func, mode),
            ),
            BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::Closure { .. } => {
                unreachable!()
            }
            BodyOwner::ContractInit { contract } => (
                EffectParamOwner::ContractInit { contract },
                EffectParamSite::ContractInit { contract },
            ),
            BodyOwner::ContractRecvArm {
                contract,
                recv_idx,
                arm_idx,
            } => (
                EffectParamOwner::ContractRecvArm {
                    contract,
                    recv_idx,
                    arm_idx,
                },
                EffectParamSite::ContractRecvArm {
                    contract,
                    recv_idx,
                    arm_idx,
                },
            ),
        };
        let view = crate::core::semantic::EffectEnvView::new(site);

        let assumptions = PredicateListId::empty_list(self.db);
        let Ok(root_effect_ty) =
            super::provider::required_root(self.db, EffectParamSite::Contract(contract))
        else {
            // The contract analysis pass reports the error at the declaration.
            return;
        };
        for (idx, effect) in effects.data(self.db).iter().enumerate() {
            // A contract's bodies have no mode.
            if effect.mode == ModeMarker::MaybeMut {
                self.push_diag(BodyDiag::MaybeMutWithoutMode {
                    primary: owner.effect_param_ty_span(self.db, idx).into(),
                });
            }
            let Some(key_ty) = effect.key_ty.to_opt() else {
                continue;
            };

            // Labeled effects are always type/trait keyed: `name: Type`.
            if effect.name.is_some() {
                // Its bounds are reported with the contract's written types.
                if owner.key_is_ill_formed(self.db, key_ty) {
                    continue;
                }
                let key = resolve_effect_key(self.db, key_ty, contract.scope(), assumptions);
                if let Some(diag) = effect_key_wf_diag(
                    self.db,
                    owner,
                    idx,
                    key_ty,
                    &key,
                    (
                        contract.scope(),
                        TraitSolveCx::new(self.db, contract.scope()).with_assumptions(assumptions),
                    ),
                    |diag| self.diags.push(diag),
                ) {
                    self.push_diag(diag);
                    continue;
                }
                match key {
                    ResolvedEffectKey::Trait(schema) => {
                        let trait_req = instantiate_trait_self(
                            self.db,
                            schema.into_trait_inst(self.db),
                            root_effect_ty,
                        );
                        if !matches!(
                            is_goal_satisfiable(
                                self.db,
                                TraitSolveCx::new(self.db, contract.scope()),
                                trait_req
                            ),
                            GoalSatisfiability::Satisfied(_)
                        ) {
                            self.push_diag(BodyDiag::ContractRootEffectTraitNotImplemented {
                                owner,
                                idx,
                                root_ty: root_effect_ty,
                                trait_req,
                            });
                        }
                    }
                    ResolvedEffectKey::Type(schema) => {
                        let given =
                            normalize_ty(self.db, schema.carrier, contract.scope(), assumptions);
                        if given != root_effect_ty {
                            self.push_diag(BodyDiag::ContractRootEffectTypeMismatch {
                                owner,
                                key: key_ty,
                                idx,
                                given,
                            });
                        }
                    }
                    ResolvedEffectKey::Row(_) | ResolvedEffectKey::AmbiguousRow(_) => {
                        self.push_diag(BodyDiag::InvalidEffectKey {
                            owner,
                            key: key_ty,
                            idx,
                        });
                    }
                    ResolvedEffectKey::Invalid | ResolvedEffectKey::Other => {
                        for diag in invalid_effect_key_diags(
                            self.db,
                            owner,
                            idx,
                            key_ty,
                            contract.scope(),
                            assumptions,
                        ) {
                            self.push_diag(diag);
                        }
                    }
                }
                continue;
            }

            match view.resolved_binding(self.db, idx) {
                Some(binding)
                    if matches!(
                        binding.provider.source,
                        ProviderSource::ContractField { .. } | ProviderSource::RootProvider { .. }
                    ) =>
                {
                    match binding.provider.source {
                        // Contract fields are immutable unless declared `mut`.
                        // The one exception — assigning immutable code-backed
                        // fields in `init` — is already reflected in the
                        // provider's site-specific mutability.
                        ProviderSource::ContractField { field }
                            if binding.requirement.is_mut && !binding.provider.is_mut =>
                        {
                            self.push_diag(BodyDiag::ImmutableContractFieldMutBinding {
                                primary: owner.effect_param_ty_span(self.db, idx).into(),
                                field: binding.requirement.binding_name,
                                field_span: FieldParent::Contract(field.contract)
                                    .field_name_span(field.index as usize),
                            });
                        }
                        // Every contract effect comes from the contract's
                        // root, which is always mutable; the contract's own
                        // declaration says whether the effect may be `mut`.
                        ProviderSource::RootProvider { .. } if binding.requirement.is_mut => {
                            if let Some(decl) = contract
                                .effect_requirements(self.db)
                                .iter()
                                .find(|decl| decl.binding_name == binding.requirement.binding_name)
                                && !decl.is_mut
                            {
                                self.push_diag(BodyDiag::ImmutableContractEffectMutBinding {
                                    primary: owner.effect_param_ty_span(self.db, idx).into(),
                                    effect: decl.binding_name,
                                    effect_span: contract
                                        .span()
                                        .effects()
                                        .param_idx(decl.binding_idx as usize)
                                        .into(),
                                });
                            }
                        }
                        _ => {}
                    }
                }
                // A field whose layout failed has reported its own error.
                _ if key_ty
                    .as_path(self.db)
                    .filter(|path| path.len(self.db) == 1)
                    .and_then(|path| path.ident(self.db).to_opt())
                    .is_some_and(|name| {
                        contract
                            .storage_layout(self.db)
                            .field_errors(&name)
                            .is_some()
                    }) => {}
                _ => {
                    self.push_diag(BodyDiag::InvalidEffectKey {
                        owner,
                        key: key_ty,
                        idx,
                    });
                }
            }
        }
    }

    pub(crate) fn snapshot_state(&mut self) -> TyCheckerSnapshot<'db> {
        TyCheckerSnapshot {
            table: self.table.snapshot(),
            deferred_len: self.env.deferred_len(),
            pending_dependency: self.env.pending_dependency.clone(),
        }
    }

    pub(crate) fn rollback_state(&mut self, snapshot: TyCheckerSnapshot<'db>) {
        self.table.rollback_to(snapshot.table);
        self.env.truncate_deferred_tasks(snapshot.deferred_len);
        self.env.pending_dependency = snapshot.pending_dependency;
    }

    fn commit_state(&mut self, snapshot: TyCheckerSnapshot<'db>) {
        self.table.commit(snapshot.table);
    }

    fn concrete_borrow_provider_for_capability_ty(&self, ty: TyId<'db>) -> Option<AddressSpace> {
        let semantics = provider_semantics(self.db, ty);
        // Root-object defaults are binding-site semantics, not type-implied address spaces.
        (!matches!(semantics.kind, ProviderKind::RootObject)).then_some(semantics.address_space)
    }

    fn concrete_borrow_provider_for_effect_field(
        &self,
        site: EffectParamSite<'db>,
        idx: usize,
    ) -> Option<AddressSpace> {
        Some(
            self.env
                .resolved_provider_binding(site, idx)?
                .semantics
                .address_space,
        )
    }

    fn concrete_borrow_provider_for_binding(
        &self,
        binding: LocalBinding<'db>,
    ) -> Option<AddressSpace> {
        match binding {
            LocalBinding::Local { pat, .. } => self.env.local_borrow_provider(pat),
            LocalBinding::EffectParam {
                site, provider_idx, ..
            } => self
                .env
                .provider_binding(site, provider_idx)
                .map(|provider| provider.semantics.address_space),
            LocalBinding::Param {
                site: ParamSite::EffectField(site),
                idx,
                ..
            } => self.concrete_borrow_provider_for_effect_field(site, idx),
            _ => None,
        }
        .or_else(|| {
            matches!(
                binding,
                LocalBinding::Local { .. }
                    | LocalBinding::Param { .. }
                    | LocalBinding::ParamPart { .. }
            )
            .then(|| {
                self.env
                    .binding_access(&binding)
                    .map(|_| AddressSpace::Memory)
            })?
        })
    }

    fn concrete_borrow_provider_for_place(&self, place: &Place<'db>) -> Option<AddressSpace> {
        let PlaceBase::Binding(binding) = place.base;
        let binding_ty = normalize_ty(
            self.db,
            self.env.lookup_binding_ty(&binding),
            self.env.scope(),
            self.env.assumptions(),
        );
        let place_result_ty = normalize_ty(
            self.db,
            place
                .projections
                .last()
                .map_or(binding_ty, |projection| projection.result_ty()),
            self.env.scope(),
            self.env.assumptions(),
        );
        // A place under a dereference lies in its pointer's space.
        let mut ty = binding_ty;
        let mut deref_space = None;
        for projection in &place.projections {
            if matches!(projection, PlaceProjection::Deref { .. }) {
                deref_space = ty
                    .as_capability(self.db)
                    .map_or(ty, |(_, inner)| inner)
                    .as_ptr(self.db)
                    .map(|(_, space)| space);
            }
            ty = normalize_ty(
                self.db,
                projection.result_ty(),
                self.env.scope(),
                self.env.assumptions(),
            );
        }
        if deref_space.is_some() {
            return deref_space;
        }
        if self.env.binding_access(&binding).is_some() {
            return self.concrete_borrow_provider_for_binding(binding);
        }
        let binding_provider = match binding {
            LocalBinding::EffectParam { .. } => self.concrete_borrow_provider_for_binding(binding),
            LocalBinding::Param {
                site: ParamSite::EffectField(..),
                ..
            } => self.concrete_borrow_provider_for_binding(binding),
            LocalBinding::Local { .. }
            | LocalBinding::Param { .. }
            | LocalBinding::ParamPart { .. } => None,
        };
        binding_provider
            .or_else(|| self.concrete_borrow_provider_for_capability_ty(place_result_ty))
            .or_else(|| {
                matches!(
                    binding,
                    LocalBinding::Local { .. }
                        | LocalBinding::Param { .. }
                        | LocalBinding::ParamPart { .. }
                )
                .then_some(AddressSpace::Memory)
            })
    }

    fn regions(&self) -> &'db ClosureRegions {
        closure_regions(self.db, self.body())
    }

    /// A closure has its own result and is never a projection.
    fn return_target(&self, region: Option<ExprId>) -> (TyId<'db>, Option<&Shape<'db>>) {
        match region {
            Some(closure) => (self.closure_results[&closure], None),
            None => (self.expected, self.projection_shape.as_ref()),
        }
    }

    fn has_dead_inference_keys<T>(&self, value: &T) -> bool
    where
        T: TyVisitable<'db>,
    {
        inference_keys(self.db, value)
            .into_iter()
            .any(|key| key.0 as usize >= self.table.len())
    }

    /// Refresh a stored inference result, including closures whose argument
    /// checking has finished since it was stored. Literal defaults apply only
    /// after the ordinary fixed-point pass stops making progress.
    fn probe_pending<T: TyFoldable<'db>>(&mut self, value: T, fallback: bool) -> T {
        let scope = self.env.scope();
        let finalized = &self.env.finalized_closures;
        let mut prober = if fallback {
            env::Prober::new(&mut self.table, scope, finalized)
        } else {
            env::Prober::inference(&mut self.table, scope, finalized)
        };
        value.fold_with(self.db, &mut prober)
    }

    pub(super) fn normalize_trait_goal(&mut self, goal: TraitInstId<'db>) -> TraitInstId<'db> {
        let db = self.db;
        let scope = self.env.scope();
        let assumptions = self.env.assumptions();
        let goal = self.probe_pending(goal, false);
        let args: Vec<_> = goal
            .args(db)
            .iter()
            .copied()
            .map(|ty| normalize_ty(db, ty, scope, assumptions))
            .collect();
        let assoc_type_bindings: IndexMap<_, _> = goal
            .assoc_type_bindings(db)
            .iter()
            .map(|(&name, &ty)| (name, normalize_ty(db, ty, scope, assumptions)))
            .collect();
        TraitInstId::new(db, goal.def(db), args, assoc_type_bindings, goal.mode(db))
    }

    fn trait_goal_is_concrete_for_diagnostics(&self, goal: TraitInstId<'db>) -> bool {
        !collect_flags(self.db, goal).intersects(TyFlags::HAS_VAR | TyFlags::HAS_INVALID)
    }

    fn dedup_equivalent_pending_method_candidates(
        &self,
        candidates: Vec<env::PendingMethodCandidate<'db>>,
    ) -> Vec<env::PendingMethodCandidate<'db>> {
        let db = self.db;
        let mut seen = FxHashSet::default();
        let mut unique = Vec::new();
        for candidate in candidates {
            if seen.insert((Canonical::new(db, candidate.inst), candidate.refinements)) {
                unique.push(candidate);
            }
        }
        unique
    }

    fn call_constraint_diag_info(
        &self,
        callable_def: CallableDef<'db>,
        constraint_idx: usize,
    ) -> Option<ConstraintDiagInfo<'db>> {
        let pairs = collect_func_decl_constraint_pairs(self.db, callable_def);
        let &(_, source) = pairs.get(constraint_idx)?;
        let bound_span = match source {
            PredicateSource::Default {
                owner,
                ast_idx,
                origin,
            } => {
                let binder = match (ast_idx, owner) {
                    (Some(idx), _) => owner
                        .params_span()
                        .param(idx)
                        .into_type_param()
                        .name()
                        .into(),
                    (None, GenericParamOwner::Trait(trait_)) => trait_.span().name().into(),
                    (None, _) => owner.params_span().into(),
                };
                return Some(ConstraintDiagInfo::Default {
                    binder,
                    policy: origin.file,
                    entry: origin.entry,
                });
            }
            PredicateSource::GenericParam {
                owner,
                ast_idx,
                bound_idx,
            } => owner
                .params_span()
                .param(ast_idx)
                .into_type_param()
                .bounds()
                .bound(bound_idx)
                .trait_bound()
                .into(),
            PredicateSource::WherePredicate {
                owner,
                pred_idx,
                bound_idx,
            } => match owner {
                WhereClauseOwner::Func(func) => func
                    .span()
                    .where_clause()
                    .predicate(pred_idx)
                    .bounds()
                    .bound(bound_idx)
                    .trait_bound()
                    .into(),
                WhereClauseOwner::Struct(struct_) => struct_
                    .span()
                    .where_clause()
                    .predicate(pred_idx)
                    .bounds()
                    .bound(bound_idx)
                    .trait_bound()
                    .into(),
                WhereClauseOwner::Enum(enum_) => enum_
                    .span()
                    .where_clause()
                    .predicate(pred_idx)
                    .bounds()
                    .bound(bound_idx)
                    .trait_bound()
                    .into(),
                WhereClauseOwner::Impl(impl_) => impl_
                    .span()
                    .where_clause()
                    .predicate(pred_idx)
                    .bounds()
                    .bound(bound_idx)
                    .trait_bound()
                    .into(),
                WhereClauseOwner::Trait(trait_) => trait_
                    .span()
                    .where_clause()
                    .predicate(pred_idx)
                    .bounds()
                    .bound(bound_idx)
                    .trait_bound()
                    .into(),
                WhereClauseOwner::ImplTrait(impl_trait) => impl_trait
                    .span()
                    .where_clause()
                    .predicate(pred_idx)
                    .bounds()
                    .bound(bound_idx)
                    .trait_bound()
                    .into(),
            },
        };
        Some(ConstraintDiagInfo::Call {
            callable_def,
            bound_span,
        })
    }

    fn process_trait_obligation(
        &mut self,
        mut obligation: env::TraitObligation<'db>,
        final_pass: bool,
    ) -> TraitObligationOutcome<'db> {
        let db = self.db;
        let scope = self.env.scope();
        let assumptions = self.env.assumptions();

        if self.has_dead_inference_keys(&obligation.goal) {
            return TraitObligationOutcome::Discharged;
        }

        if final_pass {
            // Apply literal fallbacks (e.g. string type variables defaulting to
            // `String<N>`) before the last solving attempt. The typed body will
            // contain the fallback types anyway, and without this an
            // unsatisfied goal that mentions a literal variable would be
            // discharged as "not concrete" below, silently suppressing the
            // diagnostic and letting the error surface as an ICE in later
            // lowering stages.
            obligation.goal = self.probe_pending(obligation.goal, true);
        }

        obligation.goal = self.normalize_trait_goal(obligation.goal);
        let goal = obligation.goal;
        let flags = collect_flags(db, goal);
        if let Some(reason) = crate::analysis::ty::visitor::pending_reason(db, goal) {
            self.env.defer_for(reason);
        }
        if flags.contains(TyFlags::HAS_INVALID) || self.has_dead_inference_keys(&goal) {
            return TraitObligationOutcome::Discharged;
        }

        let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
        let query = CanonicalGoalQuery::new(db, goal, assumptions);
        match is_goal_query_satisfiable(db, solve_cx, &query) {
            GoalSatisfiability::Satisfied(solution) => {
                // A function item's shape determines its generic arguments:
                // the function is known, so solving does not invent it.
                let self_ty = goal.self_ty(db);
                if self_ty.has_var(db)
                    && !(CallableTrait::of(db, goal.def(db)).is_some()
                        && CallableValue::of(db, self_ty).is_some())
                {
                    let outcome = if final_pass {
                        // Don't invent the self type at the end either; leave it alone
                        TraitObligationOutcome::Discharged
                    } else {
                        TraitObligationOutcome::Requeue(obligation)
                    };
                    return outcome;
                }
                let solved = query.extract_solution(&mut self.table, solution).inst;
                if self.has_dead_inference_keys(&solved) {
                    return TraitObligationOutcome::Discharged;
                }
                self.table.unify(goal, solved).unwrap();
                if self.normalize_trait_goal(goal) != goal {
                    TraitObligationOutcome::Progressed
                } else {
                    TraitObligationOutcome::Discharged
                }
            }
            GoalSatisfiability::NeedsConfirmation {
                solutions: ambiguous,
                completion,
            } => {
                let answers_complete_for_inference =
                    completion.covers_projected_answers(db, solve_cx, &query, &ambiguous);

                // Compare answers in the canonical universe. Applying an answer
                // binds caller kinds, so only materialize a unique inference.
                let mut seen = FxHashSet::default();
                let candidates: Vec<_> = ambiguous
                    .into_iter()
                    .filter(|answer| {
                        seen.insert((Canonical::new(db, answer.value.inst), answer.refinements))
                    })
                    .collect();

                if let [answer] = candidates.as_slice()
                    && answers_complete_for_inference
                    && !goal.self_ty(db).has_var(db)
                {
                    let snapshot = self.table.snapshot();
                    let solution = query.extract_solution(&mut self.table, *answer).inst;
                    if self.has_dead_inference_keys(&solution)
                        || self.table.unify(goal, solution).is_err()
                    {
                        self.table.rollback_to(snapshot);
                        return TraitObligationOutcome::Discharged;
                    }
                    self.table.commit(snapshot);
                    if self.normalize_trait_goal(goal) != goal {
                        TraitObligationOutcome::Progressed
                    } else {
                        TraitObligationOutcome::Discharged
                    }
                } else {
                    if final_pass && self.trait_goal_is_concrete_for_diagnostics(goal) {
                        let required_by = match obligation.origin {
                            env::TraitObligationOrigin::CallConstraint {
                                callable_def,
                                constraint_idx,
                                ..
                            } => self.call_constraint_diag_info(callable_def, constraint_idx),
                            env::TraitObligationOrigin::GenericConfirmation => None,
                        };
                        self.push_diag(BodyDiag::AmbiguousTraitInst {
                            primary: obligation.span.clone(),
                            cands: candidates
                                .into_iter()
                                .map(|answer| answer.value.inst)
                                .collect(),
                            required_by,
                        });
                        return TraitObligationOutcome::Discharged;
                    }

                    if final_pass {
                        TraitObligationOutcome::Discharged
                    } else {
                        TraitObligationOutcome::Requeue(obligation)
                    }
                }
            }
            GoalSatisfiability::UnSat(subgoal) => {
                // A function item's callable shape is its own, whatever its
                // effect providers infer to.
                let function_item = CallableTrait::of(db, goal.def(db)).is_some()
                    && matches!(
                        goal.self_ty(db).decompose_ty_app(db).0.data(db),
                        TyData::TyBase(TyBase::Func(_))
                    );
                if final_pass
                    && (self.trait_goal_is_concrete_for_diagnostics(goal) || function_item)
                {
                    let required_by = match obligation.origin {
                        env::TraitObligationOrigin::CallConstraint {
                            callable_def,
                            constraint_idx,
                            ..
                        } => self.call_constraint_diag_info(callable_def, constraint_idx),
                        env::TraitObligationOrigin::GenericConfirmation => None,
                    };
                    let unsat = subgoal.map(|goal| query.extract_subgoal(&mut self.table, goal));
                    self.push_diag(TyDiagCollection::from(
                        TraitConstraintDiag::TraitBoundNotSat {
                            span: obligation.span.clone(),
                            primary_goal: goal,
                            unsat_subgoal: unsat,
                            required_by,
                        },
                    ));
                    TraitObligationOutcome::Discharged
                } else if final_pass {
                    TraitObligationOutcome::Discharged
                } else {
                    TraitObligationOutcome::Requeue(obligation)
                }
            }
            GoalSatisfiability::PendingDependency(_)
                if !final_pass && flags.contains(TyFlags::HAS_VAR) =>
            {
                TraitObligationOutcome::Requeue(obligation)
            }
            GoalSatisfiability::PendingDependency(reason) => {
                self.env.defer_for(reason);
                TraitObligationOutcome::Discharged
            }
            GoalSatisfiability::ContainsInvalid => TraitObligationOutcome::Discharged,
        }
    }

    fn process_type_equality(&mut self, mut equality: env::TypeEquality<'db>) -> bool {
        if self.final_pass {
            let mut prober = env::Prober::new(
                &mut self.table,
                self.env.scope(),
                &self.env.finalized_closures,
            );
            equality.actual = equality.actual.fold_with(self.db, &mut prober);
            equality.expected = equality.expected.fold_with(self.db, &mut prober);
        }
        let expected_had_type_eval = equality.expected.contains_type_eval(self.db);
        equality.actual = self.normalize_ty(equality.actual);
        equality.expected = self.normalize_ty(equality.expected);
        if expected_had_type_eval {
            self.report_instantiated_param_const_fault(
                equality.expected,
                TyId::invalid(self.db, InvalidCause::Other),
                equality.span.clone(),
            );
        }
        match self.table.unify(equality.actual, equality.expected) {
            Err(UnificationError::PendingDependency) => {
                self.env
                    .defer_for(crate::analysis::ty::trait_resolution::PendingReason::Input);
                true
            }
            Ok(()) => true,
            Err(UnificationError::TypeMismatch) => !self.retain_or_report_mismatch(equality),
            Err(UnificationError::OccursCheckFailed) => {
                self.push_diag(BodyDiag::InfiniteOccurrence(equality.span));
                true
            }
        }
    }

    /// Retains a mismatched equality while a projection or const computation
    /// in it still waits on inference, to decide it once other constraints
    /// and literal fallback settle, and otherwise reports the mismatch.
    /// Returns whether the equality was retained.
    fn retain_or_report_mismatch(&mut self, equality: env::TypeEquality<'db>) -> bool {
        if !self.final_pass
            && (depends_on_type_inference(self.db, equality.actual)
                || depends_on_type_inference(self.db, equality.expected))
        {
            self.env.register_type_equality(equality);
            return true;
        }
        if !equality.actual.has_invalid(self.db) && !equality.expected.has_invalid(self.db) {
            self.push_diag(BodyDiag::TypeMismatch {
                span: equality.span,
                expected: equality.expected,
                given: equality.actual,
            });
        }
        false
    }

    fn resolve_deferred(&mut self) {
        self.resolve_pending(None);
        // A row that still waits sees a literal's fallback type only once
        // nothing else resolves without it. Its effects can settle more.
        loop {
            let effects = self.env.take_pending_effects();
            if effects.is_empty() {
                break;
            }
            for pending in effects {
                self.resolve_pending_effects(pending, true);
            }
            self.resolve_pending(None);
        }
        let db = self.db;
        let body = self.env.body();
        self.close_unresolved_captures();
        // Final trait solving can still bind types after literal fallback.
        // Check retained equalities after those constraints have settled.
        self.final_pass = true;
        let mut equalities = Vec::new();
        for task in self.env.take_deferred_tasks() {
            match task {
                env::DeferredTask::TypeEquality(equality) => {
                    equalities.push(equality);
                }
                env::DeferredTask::Obligation(obligation) => {
                    let _ = self.process_trait_obligation(obligation, true);
                }
                env::DeferredTask::Method(pending) => {
                    // No selected declaration exists. A recovery type (even a
                    // common return type) is insufficient to lower the call.
                    self.env.reject_expr_for_lowering(pending.expr);
                    let Some(expr_prop) = self.env.typed_expr(pending.expr) else {
                        continue;
                    };
                    let [expr_ty, recv_ty] =
                        [expr_prop.ty, pending.recv_ty].map(|ty| self.probe_pending(ty, true));
                    if expr_ty.has_invalid(db) {
                        continue;
                    }

                    let Some(parts) = pending_call_parts(db, body, &self.env, pending.expr) else {
                        continue;
                    };

                    let mut pending_dependency = None;
                    let mut pending_spread = None;
                    let viable: Vec<_> = pending
                        .candidates
                        .iter()
                        .copied()
                        .filter(|&candidate| {
                            let fit =
                                self.method_viability(&pending, recv_ty, expr_ty, parts, candidate);
                            if let Viability::PendingSpread(reason) = fit.viability {
                                pending_spread.get_or_insert(reason);
                                return false;
                            }
                            if pending_dependency.is_none()
                                && matches!(fit.viability, Viability::Viable)
                            {
                                pending_dependency = fit.pending_dependency;
                            }
                            !matches!(
                                fit.viability,
                                Viability::Incompatible | Viability::Undecided
                            )
                        })
                        .collect();
                    if let Some(reason) = pending_spread {
                        self.env.defer_for(reason);
                        continue;
                    }
                    let viable = self.dedup_equivalent_pending_method_candidates(viable);
                    if viable.len() > 1 {
                        if self.env.pending_dependency.is_none() {
                            self.env.pending_dependency = pending_dependency;
                        }
                        self.push_diag(BodyDiag::AmbiguousTrait {
                            primary: pending.span.clone(),
                            method_name: pending.method_name,
                            traits: viable.into_iter().map(|candidate| candidate.inst).collect(),
                        });
                    } else if viable.is_empty()
                        && !self
                            .diags
                            .iter()
                            .any(|diag| diag.severity() == Severity::Error)
                        && self.env.callable_expr(pending.expr).is_none()
                    {
                        // No candidate fits and no callee was registered: report it,
                        // as a body without an error is lowered, and its call has no
                        // plan.
                        let diag = expr::body_diag_from_method_selection_err(
                            db,
                            MethodSelectionError::NotFound,
                            Spanned::new(recv_ty, parts.0.span(body).into()),
                            Spanned::new(pending.method_name, pending.span.clone()),
                        );
                        self.push_diag(diag);
                    }
                }
                env::DeferredTask::ClosureCall { expr, .. } => {
                    self.env.reject_expr_for_lowering(expr);
                    if !self
                        .diags
                        .iter()
                        .any(|diag| diag.severity() == Severity::Error)
                    {
                        self.push_diag(BodyDiag::TypeMustBeKnown(expr.span(body).into()));
                    }
                }
                env::DeferredTask::TryExit(exit) => {
                    let _ = self.check_try_exit(exit, true);
                }
                env::DeferredTask::Negation(pending) => {
                    self.check_pending_negation(pending);
                }
                env::DeferredTask::Effects(pending) => {
                    self.resolve_pending_effects(pending, true);
                }
            }
        }
        for equality in equalities {
            self.process_type_equality(equality);
        }
    }

    /// Supply the same argument modes to capture inference as to the call
    /// itself, including the parts of a product parameter.
    fn resolve_capture_operands(&mut self, expr: ExprId) {
        let Some(operands) = self.capture_operands.remove(&expr) else {
            return;
        };
        let Some(callable) = self.env.callable_expr(expr).cloned() else {
            // A rejected call has its own diagnostic.
            return;
        };
        let Some(params) = self.call_params(&callable, expr.span(self.body()).into()) else {
            return;
        };
        for (operand, term) in operands {
            let Some(param) = params.get(operand.argument) else {
                // Arity errors are diagnosed by check_args.
                continue;
            };
            let shape = env::operand_shape(&param.shape, &operand.tuple_path, operand.ty);
            self.equate_ty(
                term,
                TyId::shape_term(self.db, &shape),
                operand.site.span(self.body()).into(),
            );
        }
    }

    /// Resolves deferred tasks until none progresses. A method call resolves
    /// at its call site: see `CallSite`. With `closure`, whose body has just
    /// been checked, only the calls in that body do, while its row can still
    /// take what they need, and the pass ends once none of them waits.
    ///
    /// A method call sees a literal's fallback type (`"a"` as `String<1>`)
    /// only once nothing resolves without it, and not with `closure`: the
    /// enclosing body can still fix the type of a literal the closure uses.
    fn resolve_pending(&mut self, closure: Option<ClosureDef<'db>>) {
        let db = self.db;
        let body = self.env.body();
        // Fixed-point pass over deferred tasks.
        let mut fallback = false;
        let mut progressed = true;
        loop {
            if !progressed {
                if fallback || closure.is_some() {
                    break;
                }
                // A literal that only `DynString` satisfies the bounds of is
                // that type before any literal takes its default.
                if !self.settle_literals_by_bounds() {
                    fallback = true;
                }
            }
            let Some(tasks) = self.env.pending_round(closure) else {
                break;
            };
            progressed = false;
            for task in tasks {
                match task {
                    env::DeferredTask::TypeEquality(equality) => {
                        progressed |= self.process_type_equality(equality);
                    }
                    env::DeferredTask::Obligation(obligation) => {
                        match self.process_trait_obligation(obligation, false) {
                            TraitObligationOutcome::Discharged => {}
                            TraitObligationOutcome::Progressed => progressed = true,
                            TraitObligationOutcome::Requeue(obligation) => {
                                self.env.register_trait_obligation(obligation);
                            }
                        }
                    }
                    env::DeferredTask::ClosureCall { expr, mut site } => {
                        let Some((callee, _, args)) = pending_call_parts(db, body, &self.env, expr)
                        else {
                            unreachable!("a deferred closure invocation has a receiver")
                        };
                        let mut prop = self.env.typed_expr(callee).expect("checked closure callee");
                        prop.ty = self.probe_pending(prop.ty, fallback);
                        if let Some(ty) = prop.ty.as_closure(db)
                            && ClosureCallKind::resolved(db, ty).is_none()
                        {
                            self.env.register_pending_closure_call(expr, site);
                            continue;
                        }
                        let context = self.env.enter_call_site(&mut site);
                        if self.env.is_value_call(expr) {
                            self.check_value_call(expr, callee, prop, args, true);
                        } else {
                            let Partial::Present(data) = self.env.expr_data(expr) else {
                                unreachable!("a deferred method has a call expression")
                            };
                            let expected = self.env.typed_expr(expr).expect("deferred result").ty;
                            self.env.enter_expr(expr);
                            let result = self.check_method_call(expr, data, expected, Some(prop));
                            self.env.leave_expr();
                            let actual = result.ty;
                            self.unify_ty(Typeable::Expr(expr, result), actual, expected);
                        }
                        self.env.leave_call_site(context);
                        self.complete_dispatch(site);
                        // Lookup can hand off to ordinary overload resolution.
                        if self.env.callable_expr(expr).is_some() {
                            self.resolve_capture_operands(expr);
                        }
                        progressed = true;
                    }
                    env::DeferredTask::Method(mut pending) => {
                        let Some(parts) = pending_call_parts(db, body, &self.env, pending.expr)
                        else {
                            continue;
                        };

                        let Some(expr_prop) = self.env.typed_expr(pending.expr) else {
                            continue;
                        };
                        let [expr_ty, recv_ty] = [expr_prop.ty, pending.recv_ty]
                            .map(|ty| self.probe_pending(ty, fallback));
                        if expr_ty.has_invalid(db) {
                            self.env.register_pending_method(pending);
                            continue;
                        }

                        let (viable, _) = self
                            .viable_pending_candidates(&pending, recv_ty, expr_ty, parts, fallback);
                        if let [candidate] = viable.as_slice() {
                            let context = self.env.enter_call_site(&mut pending.site);
                            self.resolve_pending_method(
                                &pending,
                                *candidate,
                                recv_ty,
                                expr_prop.ty,
                                parts,
                            );
                            self.env.leave_call_site(context);
                            self.resolve_capture_operands(pending.expr);
                            self.complete_dispatch(pending.site);
                            progressed = true;
                        } else {
                            self.env.register_pending_method(pending);
                        }
                    }
                    env::DeferredTask::Effects(pending) => {
                        progressed |= self.resolve_pending_effects(pending, false);
                    }
                    env::DeferredTask::TryExit(exit) => {
                        progressed |= self.check_try_exit(exit, false).is_some();
                    }
                    env::DeferredTask::Negation(pending) => {
                        if !self.check_pending_negation(pending) {
                            self.env.register_pending_negation(pending);
                        }
                    }
                }
            }
        }
    }

    /// The candidates of the deferred call `pending` that fit its receiver
    /// type `recv_ty` and its arguments: those that also fit its type
    /// `expr_ty`, if any do. With `literal_defaults`, several candidates
    /// narrow to those under which its open string literals take their
    /// default types, as an operator's do. Also whether a candidate it
    /// rejects is `Viability::Undecided`, so it may fit later.
    fn viable_pending_candidates(
        &mut self,
        pending: &env::PendingMethod<'db>,
        recv_ty: TyId<'db>,
        expr_ty: TyId<'db>,
        parts: PendingCallParts<'db>,
        literal_defaults: bool,
    ) -> (Vec<env::PendingMethodCandidate<'db>>, bool) {
        let mut undecided = false;
        let mut strict = Vec::new();
        let mut soft = Vec::new();
        for &candidate in &pending.candidates {
            let fit = self.method_viability(pending, recv_ty, expr_ty, parts, candidate);
            let entry = (candidate, fit.keeps_literal_defaults || !literal_defaults);
            match fit.viability {
                // Neither a sole candidate nor a literal default can settle
                // the call until the spread's arity and types are known.
                Viability::PendingSpread(_) => return (Vec::new(), true),
                Viability::Undecided => undecided = true,
                Viability::Incompatible => {}
                Viability::Viable => strict.push(entry),
                Viability::ReturnTypeMismatch => soft.push(entry),
            }
        }
        let viable = if strict.is_empty() { soft } else { strict };
        let viable = prefer_literal_defaults(viable);
        (
            self.dedup_equivalent_pending_method_candidates(viable),
            undecided,
        )
    }

    /// Resolves the deferred call `pending`, typed `expr_ty`, to `candidate`
    /// at the current call site.
    fn resolve_pending_method(
        &mut self,
        pending: &env::PendingMethod<'db>,
        candidate: env::PendingMethodCandidate<'db>,
        recv_ty: TyId<'db>,
        expr_ty: TyId<'db>,
        parts: PendingCallParts<'db>,
    ) {
        if candidate
            .refinements
            .is_some_and(|eqs| !eqs.apply(&mut self.table))
        {
            return;
        }
        let inst = self.probe_pending(candidate.inst, false);
        if candidate.needs_confirmation {
            self.env.register_trait_obligation(env::TraitObligation {
                goal: inst,
                origin: env::TraitObligationOrigin::GenericConfirmation,
                span: pending.expr.span(self.body()).into(),
            });
        }
        self.check_pending_signature(
            pending,
            candidate.method,
            MethodSignature::Selected(inst),
            recv_ty,
            expr_ty,
            parts,
        );
    }

    fn check_pending_signature(
        &mut self,
        pending: &env::PendingMethod<'db>,
        method: Func<'db>,
        signature: MethodSignature<'db>,
        recv_ty: TyId<'db>,
        expr_ty: TyId<'db>,
        (receiver, generic_args, call_args): PendingCallParts<'db>,
    ) {
        let db = self.db;
        let body = self.env.body();
        let inst = match signature {
            MethodSignature::Preview(owner) => self.trait_inst_for_receiver(owner, recv_ty),
            MethodSignature::Selected(inst) => inst,
        };
        let func_ty = self.instantiate_trait_method_to_term(method, recv_ty, inst);

        let mut callable = match Callable::new(db, func_ty, receiver.span(body).into(), Some(inst))
        {
            Ok(callable) => callable,
            Err(diag) => {
                self.push_diag(diag);
                return;
            }
        };

        let expr = pending.expr;
        if matches!(signature, MethodSignature::Selected(_))
            && self.confirm_projection(expr, &callable).is_some()
        {
            return;
        }
        let span = pending.span.clone();
        let method_name = pending.method_name;
        let call_span = expr.span(body);

        let receiver_prop = self
            .env
            .typed_expr(receiver)
            .unwrap_or_else(|| ExprProp::invalid(db));

        // A value call `f(..)` has no explicit generic arguments of its own.
        let args_span = if self.env.is_value_call(expr) {
            call_span.into_call_expr().args()
        } else {
            let call_span = call_span.into_method_call_expr();
            if !callable.unify_generic_args(
                self,
                expr,
                generic_args,
                call_span.clone().generic_args(),
            ) {
                return;
            }
            call_span.args()
        };

        callable.check_args(
            self,
            expr,
            call_args,
            args_span,
            Some((receiver, receiver_prop)),
            true,
        );

        callable.process_constraints(self, expr, span);

        let ret_ty = self.normalize_ty(callable.ret_ty(db));
        match self.table.unify(expr_ty, ret_ty) {
            Err(UnificationError::PendingDependency) => {
                self.env
                    .defer_for(crate::analysis::ty::trait_resolution::PendingReason::Input);
                return;
            }
            Ok(()) => {}
            Err(UnificationError::TypeMismatch) => {
                self.push_diag(BodyDiag::TypeMismatch {
                    span: expr.span(body).into(),
                    expected: expr_ty,
                    given: ret_ty,
                });
                return;
            }
            Err(UnificationError::OccursCheckFailed) => {
                let span = expr.span(body).into();
                self.push_diag(BodyDiag::InfiniteOccurrence(span));
                return;
            }
        }

        if matches!(signature, MethodSignature::Preview(_)) {
            // Consumers may request a stronger mode. Keep the provisional
            // callable for that purpose without publishing a semantic call.
            let result = self.call_result(&callable, ret_ty);
            self.env.register_callable(expr, callable);
            self.deferred_results
                .insert(expr, DeferredResult::AwaitingConfirmation);
            self.retype_expr_or_pat(Typeable::Expr(expr, result), expr_ty);
            return;
        }

        self.check_callable_effects(expr, &mut callable);

        if let Some(kind) = self.code_region_method_kind(recv_ty, method_name)
            && call_args.len() == 1
        {
            self.env
                .register_code_region_intrinsic(expr, callable, call_args[0].expr, kind);
        } else {
            let result = self.finish_call(expr, callable);
            self.retype_expr_or_pat(Typeable::Expr(expr, result), expr_ty);
        }
    }

    /// Discharge the signature assumed by consumers against the method
    /// selected by the ordinary visibility and applicability rules.
    fn confirm_projection(
        &mut self,
        expr: ExprId,
        selected: &Callable<'db>,
    ) -> Option<ExprProp<'db>> {
        if self.deferred_results.get(&expr) != Some(&DeferredResult::AwaitingConfirmation) {
            return None;
        }
        self.deferred_results.remove(&expr);
        let mut checked = self.env.take_preview(expr);
        if checked.callable_def() == selected.callable_def()
            && let (Some(prior), Some(actual)) = (checked.trait_inst(), selected.trait_inst())
            && self.table.unify(actual, prior).is_ok()
        {
            // Authorize the consumer's final mode only at the original
            // selection site, under its lexical effect policy.
            self.check_callable_effects(expr, &mut checked);
            return Some(self.finish_call(expr, checked));
        }
        self.env.reject_expr_for_lowering(expr);
        self.push_diag(BodyDiag::TypeMustBeKnown(expr.span(self.body()).into()));
        Some(ExprProp::invalid(self.db))
    }

    /// Binds to `DynString` each open string literal that a pending trait
    /// bound or retained type equality rules out as an inline `String` and
    /// none rules out as a `DynString`, before any literal takes its default.
    /// Each literal is judged against the same state and the bindings follow,
    /// so the result does not depend on the order the tasks were registered
    /// in. Returns whether any literal was bound.
    fn settle_literals_by_bounds(&mut self) -> bool {
        let db = self.db;
        let goals: Vec<_> = self
            .env
            .pending_obligation_goals()
            .into_iter()
            .map(|goal| self.normalize_trait_goal(goal))
            .filter(|goal| !collect_flags(db, *goal).contains(TyFlags::HAS_INVALID))
            .collect();
        let mut equalities = Vec::new();
        for mut equality in self.env.pending_type_equalities() {
            equality.actual = self.normalize_ty(equality.actual);
            equality.expected = self.normalize_ty(equality.expected);
            equalities.push(equality);
        }
        let mut literals = BTreeMap::new();
        let mut collect = |this: &mut Self, keys: Vec<InferenceKey<'db>>| {
            for key in keys {
                if let Some(TyVarSort::String {
                    min_len,
                    fallback: StringFallback::Fixed,
                }) = this.table.unbound_sort(key)
                {
                    literals.insert(key, min_len);
                }
            }
        };
        for goal in &goals {
            collect(self, inference_keys(db, goal).into_iter().collect());
        }
        for equality in &equalities {
            let keys = inference_keys(db, &equality.actual)
                .into_iter()
                .chain(inference_keys(db, &equality.expected))
                .collect();
            collect(self, keys);
        }
        let Some(dyn_ty) = self.dyn_string_ty() else {
            return false;
        };
        let mut dyn_literals = Vec::new();
        for (key, min_len) in literals {
            let sort = TyVarSort::String {
                min_len,
                fallback: StringFallback::Fixed,
            };
            let literal = TyId::ty_var(db, sort, Kind::Star, key);
            let goals_of: Vec<_> = goals
                .iter()
                .copied()
                .filter(|goal| inference_keys(db, goal).contains(&key))
                .collect();
            let equalities_of: Vec<_> = equalities
                .iter()
                .filter(|equality| {
                    inference_keys(db, &equality.actual).contains(&key)
                        || inference_keys(db, &equality.expected).contains(&key)
                })
                .cloned()
                .collect();
            let inline_ty = TyId::string_with_len(db, min_len);
            if self.constraints_unsatisfiable_with(literal, inline_ty, &goals_of, &equalities_of)
                == Some(true)
                && self.constraints_unsatisfiable_with(literal, dyn_ty, &goals_of, &equalities_of)
                    == Some(false)
            {
                dyn_literals.push(literal);
            }
        }
        for &literal in &dyn_literals {
            let _ = self.table.unify(literal, dyn_ty);
        }
        !dyn_literals.is_empty()
    }

    /// Whether some of `goals` is unsatisfiable, or some of `equalities`
    /// cannot hold, when `literal` is `ty`; or `None` if `literal` cannot be
    /// `ty`. An equality that still waits on inference, such as a projection
    /// of another open literal, is not decided.
    fn constraints_unsatisfiable_with(
        &mut self,
        literal: TyId<'db>,
        ty: TyId<'db>,
        goals: &[TraitInstId<'db>],
        equalities: &[env::TypeEquality<'db>],
    ) -> Option<bool> {
        let db = self.db;
        let solve_cx =
            TraitSolveCx::new(db, self.env.scope()).with_assumptions(self.env.assumptions());
        let snapshot = self.snapshot_state();
        let unsatisfiable = self.table.unify(literal, ty).ok().map(|()| {
            let goal_unsat = goals.iter().any(|&goal| {
                let goal = self.normalize_trait_goal(goal);
                let query = CanonicalGoalQuery::new(db, goal, self.env.assumptions());
                matches!(
                    is_goal_query_satisfiable(db, solve_cx, &query),
                    GoalSatisfiability::UnSat(_)
                )
            });
            goal_unsat
                || equalities.iter().any(|equality| {
                    let inner = self.snapshot_state();
                    let actual = self.normalize_ty(equality.actual);
                    let expected = self.normalize_ty(equality.expected);
                    let violated = !depends_on_type_inference(db, actual)
                        && !depends_on_type_inference(db, expected)
                        && self.table.unify(actual, expected).is_err();
                    self.rollback_state(inner);
                    violated
                })
        });
        self.rollback_state(snapshot);
        unsatisfiable
    }

    /// Whether each open string literal among `operands`, as unified so far,
    /// keeps its default type: an inline `String` while it fits one, else a
    /// `DynString`.
    fn keeps_literal_defaults(&mut self, operands: impl IntoIterator<Item = TyId<'db>>) -> bool {
        operands.into_iter().all(|operand| {
            let TyData::TyVar(var) = operand.data(self.db) else {
                return true;
            };
            let TyVarSort::String { fallback, .. } = var.sort else {
                return true;
            };
            let operand = operand.fold_with(self.db, &mut self.table);
            match fallback {
                StringFallback::Fixed => !operand.is_core_dyn_string(self.db),
                StringFallback::Dynamic => !operand.is_string(self.db),
            }
        })
    }

    /// Pending types can still match. Keep probing so a later, definite
    /// mismatch can exclude this overload and roll back the dependency.
    fn probe_method_types(&mut self, lhs: TyId<'db>, rhs: TyId<'db>) -> bool {
        match self.table.probe_partial_match(lhs, rhs) {
            Ok(()) => true,
            Err(UnificationError::PendingDependency) => {
                self.env
                    .defer_for(crate::analysis::ty::trait_resolution::PendingReason::Input);
                true
            }
            Err(_) => false,
        }
    }

    /// How `candidate` fits the deferred method call `pending` on a receiver
    /// of type `recv_ty`, typed `expr_ty`.
    fn method_viability(
        &mut self,
        pending: &env::PendingMethod<'db>,
        recv_ty: TyId<'db>,
        expr_ty: TyId<'db>,
        (receiver, generic_args, call_args): PendingCallParts<'db>,
        candidate: env::PendingMethodCandidate<'db>,
    ) -> CandidateFit<'db> {
        let db = self.db;
        let body = self.env.body();
        let scope = pending.site.scope;
        let previous = self.env.replace_scope(scope);
        let assumptions = self.env.assumptions();
        let snap = self.snapshot_state();

        // A comparison that fails on a projection waiting on inference can
        // succeed once the projection normalizes.
        let rejection = |lhs: TyId<'db>, rhs: TyId<'db>| {
            if depends_on_type_inference(db, lhs) || depends_on_type_inference(db, rhs) {
                Viability::Undecided
            } else {
                Viability::Incompatible
            }
        };
        let mut undecided_generic_arg = false;
        let mut keeps_literal_defaults = false;
        let mut fixed_ret_ty = None;
        let viability = (|| {
            if candidate
                .refinements
                .is_some_and(|eqs| !eqs.apply(&mut self.table))
            {
                return Viability::Incompatible;
            }
            let inst = self.probe_pending(candidate.inst, false);
            let inst_self = self.table.instantiate_to_term(inst.self_ty(db));
            if self.table.unify(inst_self, recv_ty).is_err() {
                return rejection(inst_self, recv_ty);
            }
            // A candidate whose `Self` is an open literal fits the type the literal
            // takes only if that type implements its trait. While the literal is
            // open, nothing is ruled out here.
            if candidate.literal_self {
                let goal = self.normalize_trait_goal(inst);
                let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
                let query = CanonicalGoalQuery::new(db, goal, assumptions);
                if matches!(
                    is_goal_query_satisfiable(db, solve_cx, &query),
                    GoalSatisfiability::UnSat(_)
                ) {
                    return Viability::Incompatible;
                }
            }

            let Ok(func_ty) =
                try_instantiate_trait_method(db, candidate.method, &mut self.table, recv_ty, inst)
            else {
                return Viability::Incompatible;
            };
            let func_ty = self.table.instantiate_to_term(func_ty);
            let Ok(mut callable) =
                Callable::new(db, func_ty, receiver.span(body).into(), Some(inst))
            else {
                return Viability::Incompatible;
            };

            match unify_explicit_call_generic_args(
                &mut callable,
                self,
                generic_args,
                CallGenericArgPhase::Probe,
                |this, _, given, current| {
                    let unifies = this.probe_method_types(given, *current);
                    undecided_generic_arg |=
                        !unifies && matches!(rejection(given, *current), Viability::Undecided);
                    unifies
                },
            ) {
                Ok(()) => {}
                Err(CallGenericArgUnifyError::UnificationFailed) if undecided_generic_arg => {
                    return Viability::Undecided;
                }
                Err(CallGenericArgUnifyError::InvalidArgument(error))
                    if matches!(error.cause, InvalidCause::PendingDependency(..)) =>
                {
                    self.env
                        .defer_for(crate::analysis::ty::trait_resolution::PendingReason::Input);
                }
                Err(CallGenericArgUnifyError::TooManyArgs { .. })
                | Err(CallGenericArgUnifyError::UnificationFailed)
                | Err(CallGenericArgUnifyError::InvalidArgument(_)) => {
                    return Viability::Incompatible;
                }
            }

            let (params, pending_spread) = match callable.params_resolving(db, |shape| {
                normalize_ty(db, shape.fold_with(db, &mut self.table), scope, assumptions)
            }) {
                Ok(params) => (params, None),
                Err(callable::UnresolvedSpread { prefix, shape }) => {
                    let Some(reason) = crate::analysis::ty::visitor::pending_reason(db, shape)
                    else {
                        return Viability::Incompatible;
                    };
                    (prefix, Some(reason))
                }
            };
            let arity = call_args.len() + 1;
            if params.len() > arity || (pending_spread.is_none() && params.len() != arity) {
                return Viability::Incompatible;
            }

            let mut all_arg_tys = Vec::with_capacity(arity);
            let operands = std::iter::once(receiver).chain(call_args.iter().map(|arg| arg.expr));
            for (operand, param) in operands.zip(&params) {
                let expected = normalize_ty(
                    db,
                    param.shape.erased_ty(db).fold_with(db, &mut self.table),
                    scope,
                    assumptions,
                );
                // A literal can be probed against a parameter without typing
                // it. A callback awaiting its parameter types rules nothing out.
                let given = match self.env.typed_expr(operand) {
                    Some(prop) => prop.ty,
                    None => {
                        let Some(ty) = self.override_argument_ty(&callable, operand, expected)
                        else {
                            continue;
                        };
                        ty
                    }
                };
                all_arg_tys.push(given);
                let given = normalize_ty(db, self.probe_pending(given, false), scope, assumptions);
                if !self.probe_method_types(given, expected) {
                    return rejection(given, expected);
                }
            }
            if pending_spread.is_none() {
                keeps_literal_defaults = self.keeps_literal_defaults(all_arg_tys);
                callable.process_constraints(self, pending.expr, pending.span.clone());
            }

            let ret_ty = normalize_ty(
                db,
                callable.ret_ty(db).fold_with(db, &mut self.table),
                scope,
                assumptions,
            );
            // Only a fixed result can outlive this probe's inference table.
            fixed_ret_ty = (!ret_ty.has_var(db)).then_some(ret_ty);

            match (self.probe_method_types(expr_ty, ret_ty), pending_spread) {
                (true, Some(reason)) => Viability::PendingSpread(reason),
                (false, Some(_)) => Viability::Incompatible,
                (true, None) => Viability::Viable,
                (false, None) => Viability::ReturnTypeMismatch,
            }
        })();
        if let Some(reason) = candidate.pending {
            self.env.defer_for(reason);
        }
        let pending_dependency = self.env.pending_dependency.take();
        self.rollback_state(snap);
        self.env.replace_scope(previous);
        CandidateFit {
            pending_dependency,
            viability,
            keeps_literal_defaults,
            ret_ty: fixed_ret_ty,
        }
    }

    fn new_internal(db: &'db dyn HirAnalysisDb, env: TyCheckEnv<'db>, expected: TyId<'db>) -> Self {
        let table = UnificationTable::new(db);
        // A shape whose impl is known is the parts it lists. A result
        // reported where it is declared has no yields to check.
        let projection_shape = match env.owner() {
            BodyOwner::Func(func, mode) if !expected.has_invalid(db) => func
                .return_shape(db, mode)
                .map(|shape| normalize_ty(db, shape.clone(), env.scope(), env.assumptions())),
            _ => None,
        };
        let body = env.body();
        let explicit_yields = body.stmts(db).iter().any(|(stmt, data)| {
            matches!(data, Partial::Present(Stmt::Yield(_)))
                && closure_regions(db, body).stmt(stmt).is_none()
        });
        Self {
            refutable_pattern: false,
            db,
            table,
            expected,
            closure_results: FxHashMap::default(),
            projection_methods: FxHashMap::default(),
            deferred_results: FxHashMap::default(),
            projection_shape,
            explicit_yields,
            effect_provider_keys: FxHashSet::default(),
            first_return_borrow_provider: None,
            implied_markers: FxHashMap::default(),
            initializer_markers: Vec::new(),
            mutable_sources: FxHashSet::default(),
            param_pattern_sites: FxHashMap::default(),
            ref_part_bindings: FxHashSet::default(),
            shape_bindings: FxHashSet::default(),
            missing_effects: Vec::new(),
            effect_providers: FxHashMap::default(),
            split_demand: None,
            split_reads: Vec::new(),
            diags: Vec::new(),
            final_pass: false,
            string_literal_spans: Vec::new(),
            deferred_literal_calls: Vec::new(),
            capture_operands: FxHashMap::default(),
            overflow: env.owner().scope().arithmetic_mode(db).into(),
            direct_type_quote_hole: None,
            reflected_type_input: None,
            env,
        }
    }

    /// Resolves the pattern type and return type for a recv arm.
    /// Returns (pattern_type, return_type).
    fn resolve_recv_arm_types(
        &mut self,
        contract: Contract<'db>,
        recv_idx: u32,
        arm_idx: u32,
        arm: ContractRecvArm<'db>,
        arm_span: crate::span::item::LazyRecvArmSpan<'db>,
    ) -> (TyId<'db>, TyId<'db>) {
        if arm.is_fallback(self.db) {
            return (TyId::unit(self.db), TyId::unit(self.db));
        }

        let resolution = contract::recv_arm_resolution(self.db, contract, recv_idx, arm_idx);
        // The arm's pattern doesn't resolve its path again, so what the path
        // requires is checked from here.
        self.env.register_path_requirements(
            BodyPathSite::Pat(self.body(), arm.pat),
            arm.pat.span(self.body()).into(),
            resolution.requirements.clone(),
        );
        let Some(variant) = resolution.variant else {
            // Invalid types suppress spurious type mismatch errors when the
            // pattern doesn't name a msg variant, which the recv block reports.
            let invalid_ty = TyId::invalid(self.db, InvalidCause::Other);
            return (invalid_ty, invalid_ty);
        };
        let pat_ty = variant.ty;

        // The arm's return type is written in the contract, whose written
        // types' bounds are checked with it. An ill-formed one isn't compared
        // with the message's.
        let arm_ret_span = arm_span.clone().ret_ty();
        let annotated = arm.ret_ty.map(|hir_ty| {
            let ty = self.lower_ty(hir_ty, arm_ret_span.clone());
            if written_type_bounds(self.db, ItemKind::Contract(contract)).is_ill_formed(hir_ty) {
                TyId::invalid(self.db, InvalidCause::Other)
            } else {
                ty
            }
        });
        let variant_ret = contract::get_msg_variant_return_type(self.db, pat_ty, self.env.scope());

        let ret_ty = match (variant_ret, annotated) {
            (Some(var_ty), Some(annot_ty)) => {
                self.equate_ty(annot_ty, var_ty, arm_ret_span.into());
                var_ty
            }
            (Some(var_ty), None) => {
                // Only require annotation if return type is not unit
                if var_ty != TyId::unit(self.db) {
                    self.push_diag(BodyDiag::RecvArmRetTypeMissing {
                        primary: arm_span.pat().into(),
                        expected: var_ty,
                    });
                }
                var_ty
            }
            (None, Some(annot_ty)) => annot_ty,
            (None, None) => TyId::unit(self.db),
        };

        (pat_ty, ret_ty)
    }

    fn push_diag(&mut self, diag: impl Into<FuncBodyDiag<'db>>) {
        self.diags.push(diag.into())
    }

    fn body(&self) -> Body<'db> {
        self.env.body()
    }

    fn ty_is_copy(&self, ty: TyId<'db>) -> bool {
        crate::analysis::ty::ty_is_copy(self.db, self.env.scope(), ty, self.env.assumptions())
    }

    /// Whether a provider supplies `binding`, whose reads then forward the
    /// provider's interface.
    fn binding_has_provider(&self, binding: LocalBinding<'db>) -> bool {
        if self.env.binding_access(&binding).is_some() {
            return false;
        }
        match binding {
            LocalBinding::EffectParam {
                site, provider_idx, ..
            } => self.env.provider_binding(site, provider_idx).is_some(),
            LocalBinding::Param {
                site: ParamSite::EffectField(site),
                idx,
                ..
            } => self.env.resolved_provider_binding(site, idx).is_some(),
            LocalBinding::Local { .. }
            | LocalBinding::Param { .. }
            | LocalBinding::ParamPart { .. } => false,
        }
    }

    fn binding_path_read_semantics(
        &mut self,
        binding: LocalBinding<'db>,
        expr_ty: TyId<'db>,
    ) -> PathReadSemantics {
        let expr_ty = self.normalize_ty(expr_ty);
        let binding_ty = self.normalize_ty(self.env.lookup_binding_ty(&binding));
        if binding_ty == expr_ty {
            PathReadSemantics::ReuseLocal
        } else if self.binding_has_provider(binding) {
            PathReadSemantics::ForwardInterface
        } else {
            PathReadSemantics::MaterializeValue
        }
    }

    fn lit_ty(&mut self, lit: &LitKind<'db>) -> TyId<'db> {
        match lit {
            LitKind::Bool(_) => TyId::bool(self.db),
            LitKind::Byte(_) => TyId::u8(self.db),
            LitKind::Int(_) => self.table.new_var(TyVarSort::Integral, &Kind::Star),
            LitKind::String(s) => {
                let len_bytes = s.len_bytes(self.db);
                if len_bytes > MAX_INLINE_STRING_BYTES {
                    return TyId::invalid(
                        self.db,
                        InvalidCause::StringTooLarge {
                            max: MAX_INLINE_STRING_BYTES,
                            given: len_bytes,
                        },
                    );
                }
                self.table.new_var(
                    TyVarSort::String {
                        min_len: len_bytes,
                        fallback: StringFallback::Fixed,
                    },
                    &Kind::Star,
                )
            }
        }
    }

    pub(crate) fn string_literal_ty(
        &mut self,
        string_id: StringId<'db>,
        expected: TyId<'db>,
    ) -> TyId<'db> {
        if self.string_literal_should_use_byte_array(expected) {
            return self.string_literal_byte_array_ty(string_id.len_bytes(self.db));
        }
        if expected.is_core_dyn_string(self.db) {
            return expected;
        }

        // A literal whose context leaves its type open is an inline
        // `String<len>` while an inline string holds it faithfully: it fits in
        // one word and does not begin with a zero byte, which the inline
        // string's length drops. Otherwise it is a `DynString`.
        let len_bytes = string_id.len_bytes(self.db);
        let begins_with_zero_byte = string_id.data(self.db).as_bytes().first() == Some(&0);
        let fallback = if len_bytes > MAX_INLINE_STRING_BYTES || begins_with_zero_byte {
            StringFallback::Dynamic
        } else {
            StringFallback::Fixed
        };
        self.table.new_var(
            TyVarSort::String {
                min_len: len_bytes,
                fallback,
            },
            &Kind::Star,
        )
    }

    pub(crate) fn string_literal_byte_array_ty(&self, len_bytes: usize) -> TyId<'db> {
        let u8_ty = TyId::new(
            self.db,
            TyData::TyBase(TyBase::Prim(crate::analysis::ty::ty_def::PrimTy::U8)),
        );
        TyId::array_with_len(self.db, u8_ty, len_bytes)
    }

    pub(crate) fn string_literal_should_use_byte_array(&self, expected: TyId<'db>) -> bool {
        let expected = normalize_ty(self.db, expected, self.env.scope(), self.env.assumptions());
        let (base, args) = expected.decompose_ty_app(self.db);
        matches!(
            base.data(self.db),
            TyData::TyBase(TyBase::Prim(crate::analysis::ty::ty_def::PrimTy::Array))
        ) && args.len() == 2
            && matches!(
                args[0].data(self.db),
                TyData::TyBase(TyBase::Prim(crate::analysis::ty::ty_def::PrimTy::U8))
            )
    }

    fn records_const_dependencies(&self) -> bool {
        matches!(self.env.owner(), BodyOwner::AnonConstBody { .. })
    }

    fn operand_lowering_context(&self) -> LoweringContext<'db> {
        let cx = LoweringContext::new().recording_formed_types();
        if self.records_const_dependencies() {
            cx.recording_const_dependencies()
        } else {
            cx
        }
    }

    fn lower_ty(&mut self, hir_ty: HirTyId<'db>, span: LazyTySpan<'db>) -> TyId<'db> {
        let scope = self.env.scope();
        let assumptions = self.env.assumptions();
        let ty = if self.records_const_dependencies() {
            let (ty, operands) =
                super::ty_lower::lower_const_body_type(self.db, hir_ty, scope, assumptions);
            self.env.const_dependencies.extend(operands);
            *ty
        } else {
            lower_hir_ty(self.db, hir_ty, scope, assumptions)
        };

        if let Some(reason) = crate::analysis::ty::visitor::pending_reason(self.db, ty) {
            self.env.defer_for(reason);
        } else if ty.has_projection(self.db)
            && scope.ingot_view(self.db).stage(self.db) == common::ingot::Stage::InterfaceInput
        {
            let normalized = self.normalize_ty(ty);
            if normalized.has_pending(self.db) {
                return normalized;
            }
        }
        // The written type's errors; its bounds are checked with every other
        // type written where it is (`written_types`).
        let errors = check_written_ty(
            self.db,
            self.env.scope(),
            hir_ty,
            span.clone(),
            self.env.assumptions(),
            ConstBodyLowering::Eager,
        );
        let reported = !errors.is_empty();
        for diag in errors {
            self.push_diag(diag);
        }
        // Avoid cascading kind errors for already-invalid types
        if reported
            && (ty.has_invalid(self.db)
                || (ty.has_projection(self.db)
                    && normalize_ty(self.db, ty, self.env.scope(), self.env.assumptions())
                        .has_invalid(self.db)))
        {
            return TyId::invalid(self.db, InvalidCause::Other);
        }

        if ty.is_star_kind(self.db) {
            ty
        } else if ty.is_const_ty(self.db) {
            if ty.has_invalid(self.db) {
                return TyId::invalid(self.db, InvalidCause::Other);
            }
            let diag: TyDiagCollection = TyLowerDiag::NormalTypeExpected {
                span: span.into(),
                given: ty,
            }
            .into();
            self.push_diag(diag);
            TyId::invalid(self.db, InvalidCause::Other)
        } else {
            let diag: TyDiagCollection = TyLowerDiag::ExpectedStarKind(span.into()).into();
            self.push_diag(diag);
            TyId::invalid(self.db, InvalidCause::Other)
        }
    }

    /// Returns the fresh type variable for pattern and expr type checking. The
    /// kind of the type variable is `*`, and the sort is `General`.
    fn fresh_ty(&mut self) -> TyId<'db> {
        self.table.new_var(TyVarSort::General, &Kind::Star)
    }

    fn fresh_tys_n(&mut self, n: usize) -> Vec<TyId<'db>> {
        (0..n).map(|_| self.fresh_ty()).collect()
    }

    fn pattern_binds_any(&self, pat: PatId) -> bool {
        let Partial::Present(pat_data) = pat.data(self.db, self.body()) else {
            return false;
        };
        match pat_data {
            Pat::WildCard | Pat::Rest | Pat::Lit(_) => false,
            Pat::Path(..) => self
                .env
                .pat_binding(pat)
                .is_some_and(|binding| matches!(binding, LocalBinding::Local { .. })),
            Pat::Tuple(pats) | Pat::PathTuple(_, pats) => {
                pats.iter().any(|pat| self.pattern_binds_any(*pat))
            }
            Pat::Record(_, fields) => fields.iter().any(|field| self.pattern_binds_any(field.pat)),
            Pat::Or(lhs, rhs) => self.pattern_binds_any(*lhs) || self.pattern_binds_any(*rhs),
        }
    }

    /// Binds `pat`, the pattern of a `let` when `is_let`, to what `source`
    /// grants, when it grants accesses: see `AccessBinding` for how each kind
    /// of source binds.
    fn bind_pattern_source(
        &mut self,
        pat: PatId,
        source: ExprId,
        prop: &ExprProp<'db>,
        is_let: bool,
    ) {
        let Some(shape) = &prop.shape else {
            return;
        };
        // A `mut` binding of an access component asks the `mut?` call the
        // source grants through for `mut`, as an earlier arm may have.
        let split_reads = if self.pattern_asks_mut(pat, shape) && !self.select_mut_place(source) {
            self.split_read_accesses(source)
        } else {
            Vec::new()
        };
        let selected = self.env.typed_expr(source).and_then(|source| source.shape);
        let shape = selected.as_ref().unwrap_or(shape);
        self.consume_access(source);
        let authority = self.expr_has_authority(source);
        let single_name = matches!(
            pat.data(self.db, self.body()),
            Partial::Present(Pat::Path(..))
        );
        // The `let` a destructured product parameter's body begins with.
        let product = self.destructured_param(prop.binding).is_some()
            && prop
                .binding
                .is_some_and(|binding| self.env.param_product(&binding).is_some());
        let binding = if self.env.is_matched_place(source) {
            AccessBinding::Place(source)
        } else if product {
            AccessBinding::Param
        } else if single_name && self.is_named_access(source) {
            AccessBinding::Named
        } else if single_name && is_let {
            AccessBinding::LetResult
        } else {
            AccessBinding::Result
        };
        self.split_reads = split_reads;
        self.bind_pattern_accesses(pat, shape, authority, binding);
        self.split_reads.clear();
    }

    /// Whether `expr` names the accesses it grants: `ref p`, `mut p`, an
    /// unsafe split of them, or a block ending in one.
    fn is_named_access(&self, expr: ExprId) -> bool {
        match self.env.expr_data(expr) {
            Partial::Present(Expr::Un(_, UnOp::Ref | UnOp::Mut | UnOp::MaybeMut)) => true,
            Partial::Present(Expr::Tuple(_)) => self.env.is_unsafe_split(expr),
            Partial::Present(Expr::Block(stmts, _)) => {
                matches!(
                    stmts.last().map(|stmt| stmt.data(self.db, self.body())),
                    Some(Partial::Present(Stmt::Expr(tail))) if self.is_named_access(*tail)
                )
            }
            _ => false,
        }
    }

    /// Whether the place `expr` names, or a projection result derives from,
    /// carries effect authority (`binding_has_authority`).
    pub(super) fn expr_has_authority(&self, expr: ExprId) -> bool {
        if let Some(place) = self.env.expr_place(expr) {
            let PlaceBase::Binding(binding) = place.base;
            return self.env.binding_has_authority(&binding);
        }
        match expr.data(self.db, self.body()) {
            Partial::Present(Expr::Un(inner, UnOp::Mut | UnOp::MaybeMut | UnOp::Ref)) => {
                self.expr_has_authority(*inner)
            }
            Partial::Present(Expr::Bin(base, _, BinOp::Index)) => self.expr_has_authority(*base),
            Partial::Present(Expr::MethodCall(receiver, _, _, args)) => {
                self.expr_has_authority(*receiver)
                    || args.iter().any(|arg| self.expr_has_authority(arg.expr))
            }
            Partial::Present(Expr::Call(callee, args)) => {
                (self.env.is_value_call(expr) && self.expr_has_authority(*callee))
                    || args.iter().any(|arg| self.expr_has_authority(arg.expr))
            }
            _ => false,
        }
    }

    /// The address space of the place an access of `expr` names, if known.
    pub(super) fn access_provider(&self, expr: ExprId) -> Option<AddressSpace> {
        self.env
            .expr_place(expr)
            .and_then(|place| self.concrete_borrow_provider_for_place(&place))
            .or_else(|| {
                self.env
                    .is_pointer_place_expr(expr)
                    .then_some(AddressSpace::Memory)
            })
    }

    /// A pattern matched against a place binds its components there: a `mut`
    /// binding opens a `mut` access on its component's path and a `ref`
    /// binding a read access, and the other bindings take their component's
    /// value, or a read access to a component with no value reading. A
    /// non-`Copy` place is matched there even without markers, so a pattern
    /// moves only what its names bind; its tests read the place's value
    /// (`is_inspected_place`). Index syntax `t[i]` calls `index` at `mut` for
    /// a `mut` binding and is destructured as that projection's result.
    fn open_matched_place(
        &mut self,
        scrutinee: ExprId,
        prop: ExprProp<'db>,
        pats: impl IntoIterator<Item = PatId>,
    ) -> ExprProp<'db> {
        let pats: Vec<_> = pats.into_iter().collect();
        if prop.is_mut && self.env.is_place_expr(scrutinee) {
            self.record_mutable_sources(&pats);
        }
        let marked = |this: &Self, marker| {
            pats.iter()
                .find_map(|pat| this.first_marked_binding(*pat, marker))
        };
        let mut_pat = marked(self, BindingMarker::Mut);
        let ty = prop.ty.fold_with(self.db, &mut self.table);
        let inspected = mut_pat.is_none()
            && marked(self, BindingMarker::Ref).is_none()
            && ty.has_value_reading(self.db);
        if inspected && (ty.has_invalid(self.db) || self.ty_is_copy(ty))
            || !self.env.is_place_expr(scrutinee)
        {
            return prop;
        }
        let prop = if mut_pat.is_some() && !prop.is_mut && self.select_mut_place(scrutinee) {
            self.env
                .typed_expr(scrutinee)
                .expect("selected place is typed")
        } else {
            prop
        };
        if prop.shape.is_some() {
            return prop;
        }
        if let Some(mut_pat) = mut_pat
            && !prop.is_mut
        {
            self.report_cannot_borrow_mut(scrutinee, mut_pat.span(self.body()).into());
        }
        let kind = if mut_pat.is_some() {
            BorrowKind::Mut
        } else {
            BorrowKind::Ref
        };
        let prop = ExprProp {
            borrow_provider: self.access_provider(scrutinee),
            shape: Some(Shape::Access(kind, prop.ty)),
            ..prop
        };
        self.env
            .open_matched_place(scrutinee, prop.clone(), inspected);
        prop
    }

    /// The first binding in `pat` marked `marker`.
    pub(super) fn first_marked_binding(&self, pat: PatId, marker: BindingMarker) -> Option<PatId> {
        let Partial::Present(pat_data) = pat.data(self.db, self.body()) else {
            return None;
        };
        match pat_data {
            Pat::Path(_, binding) if self.binding_marker(pat, *binding) == marker => Some(pat),
            Pat::WildCard | Pat::Rest | Pat::Lit(_) | Pat::Path(..) => None,
            Pat::Tuple(pats) | Pat::PathTuple(_, pats) => pats
                .iter()
                .find_map(|pat| self.first_marked_binding(*pat, marker)),
            Pat::Record(_, fields) => fields
                .iter()
                .find_map(|field| self.first_marked_binding(field.pat, marker)),
            Pat::Or(lhs, rhs) => self
                .first_marked_binding(*lhs, marker)
                .or_else(|| self.first_marked_binding(*rhs, marker)),
        }
    }

    /// The marker the binding `pat`, written with `marker`, takes: its own,
    /// for a plain name the one a reported marker on its initializer
    /// implies, and for `mut? x` the body's mode.
    pub(super) fn binding_marker(&self, pat: PatId, marker: BindingMarker) -> BindingMarker {
        match marker {
            BindingMarker::Plain => self.implied_markers.get(&pat).copied().unwrap_or(marker),
            BindingMarker::MaybeMut => self.maybe_mut_marker(),
            _ => marker,
        }
    }

    /// The marker `mut?` is in this body: `mut` at `mut`, `ref` at `ref`.
    fn maybe_mut_marker(&self) -> BindingMarker {
        match self.maybe_mut_kind() {
            BorrowKind::Mut => BindingMarker::Mut,
            BorrowKind::Ref => BindingMarker::Ref,
        }
    }

    /// The access `mut?` is in this body: its mode's.
    pub(super) fn maybe_mut_kind(&self) -> BorrowKind {
        maybe_mut_kind(self.env.owner().mode())
    }

    /// `ref p` or `mut p` standing as `source`, the scrutinee or initializer
    /// of `pats` or a loop's base, where markers belong on the names the
    /// patterns bind. Each plain name takes the marker, so the body checks
    /// as the fix reads; the report waits until the names are known.
    /// Returns the marker.
    pub(super) fn take_initializer_marker(
        &mut self,
        source: ExprId,
        pats: &[PatId],
        position: MarkerPosition,
    ) -> Option<BindingMarker> {
        let (marked, marker) = self.initializer_marker(source)?;
        let mut names = Vec::new();
        for &pat in pats {
            self.collect_plain_names(pat, &mut names);
        }
        for &name in &names {
            self.implied_markers.insert(name, marker);
        }
        self.initializer_markers
            .push((marked, marker == BindingMarker::Mut, position, names));
        Some(marker)
    }

    /// The `ref p`, `mut p` or `mut? p` that `expr` is or ends in, with its
    /// marker.
    fn initializer_marker(&self, expr: ExprId) -> Option<(ExprId, BindingMarker)> {
        match self.env.expr_data(expr) {
            Partial::Present(Expr::Un(_, UnOp::Ref)) => Some((expr, BindingMarker::Ref)),
            Partial::Present(Expr::Un(_, UnOp::Mut)) => Some((expr, BindingMarker::Mut)),
            Partial::Present(Expr::Un(_, UnOp::MaybeMut)) => Some((expr, self.maybe_mut_marker())),
            Partial::Present(Expr::Block(stmts, _)) => {
                match stmts.last()?.data(self.db, self.body()) {
                    Partial::Present(Stmt::Expr(tail)) => self.initializer_marker(*tail),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// The unmarked path patterns in `pat`, which are its plain names once
    /// resolved.
    fn collect_plain_names(&self, pat: PatId, names: &mut Vec<PatId>) {
        let Partial::Present(pat_data) = pat.data(self.db, self.body()) else {
            return;
        };
        match pat_data {
            Pat::Path(_, BindingMarker::Plain) => names.push(pat),
            Pat::WildCard | Pat::Rest | Pat::Lit(_) | Pat::Path(..) => {}
            Pat::Tuple(pats) | Pat::PathTuple(_, pats) => {
                for &pat in pats {
                    self.collect_plain_names(pat, names);
                }
            }
            Pat::Record(_, fields) => {
                for field in fields {
                    self.collect_plain_names(field.pat, names);
                }
            }
            Pat::Or(lhs, rhs) => {
                self.collect_plain_names(*lhs, names);
                self.collect_plain_names(*rhs, names);
            }
        }
    }

    /// Notes the plain names in `pats` as taking values from a mutable place
    /// or grant.
    pub(super) fn record_mutable_sources(&mut self, pats: &[PatId]) {
        let mut names = Vec::new();
        for &pat in pats {
            self.collect_plain_names(pat, &mut names);
        }
        self.mutable_sources.extend(names);
    }

    /// Reports the markers on initializers, labelling the plain names the
    /// marker belongs on.
    fn report_initializer_markers(&mut self) {
        let body = self.body();
        for (marked, marker, position, names) in std::mem::take(&mut self.initializer_markers) {
            let names = names
                .into_iter()
                .filter(|&pat| {
                    matches!(self.env.pat_binding(pat), Some(LocalBinding::Local { .. }))
                })
                .filter_map(|pat| {
                    let Partial::Present(Pat::Path(Partial::Present(path), _)) =
                        pat.data(self.db, body)
                    else {
                        return None;
                    };
                    Some((path.as_ident(self.db)?, pat.span(body).into()))
                })
                .collect();
            self.push_diag(BodyDiag::InitializerMarker {
                primary: marked.span(body).into_un_expr().op().into(),
                marker,
                position,
                names,
            });
        }
    }

    /// Whether `pat` binds a component of `shape` that is a `ref` access with
    /// a `mut` binding, which needs the access to be `mut`.
    fn pattern_asks_mut(&self, pat: PatId, shape: &Shape<'db>) -> bool {
        self.access_pats(pat, shape).into_iter().any(|(pat, kind)| {
            kind == BorrowKind::Ref && self.first_marked_binding(pat, BindingMarker::Mut).is_some()
        })
    }

    /// The parts of `pat` that bind the access components of `shape`, with
    /// each component's kind.
    pub(super) fn access_pats(&self, pat: PatId, shape: &Shape<'db>) -> Vec<(PatId, BorrowKind)> {
        let Partial::Present(pat_data) = pat.data(self.db, self.body()) else {
            return Vec::new();
        };
        match (shape, pat_data) {
            (Shape::Access(kind, _), _) => vec![(pat, *kind)],
            (_, Pat::Or(lhs, rhs)) => {
                let mut pats = self.access_pats(*lhs, shape);
                pats.extend(self.access_pats(*rhs, shape));
                pats
            }
            (Shape::Tuple(elems), Pat::Tuple(pats)) => {
                let rest = pats
                    .iter()
                    .position(|pat| pat.is_rest(self.db, self.body()));
                pats.iter()
                    .enumerate()
                    .flat_map(|(idx, &pat)| {
                        let elem = match rest {
                            Some(rest) if idx > rest => (elems.len() + idx).checked_sub(pats.len()),
                            _ => Some(idx),
                        };
                        elem.and_then(|elem| elems.get(elem))
                            .map_or_else(Vec::new, |elem| self.access_pats(pat, elem))
                    })
                    .collect()
            }
            (Shape::Sum { payload, .. }, Pat::PathTuple(_, pats)) => match pats.as_slice() {
                [payload_pat] => self.access_pats(*payload_pat, payload),
                _ => Vec::new(),
            },
            _ => Vec::new(),
        }
    }

    /// Gives the bindings of `pat` the accesses its source grants. An access
    /// destructures uniformly: every binding below it is an access of its
    /// kind. Tuple and sum shapes assign their components, and owned
    /// components bind by value. A shape is not a value, so a single binding
    /// cannot hold a whole tuple or sum shape.
    pub(super) fn bind_pattern_accesses(
        &mut self,
        pat: PatId,
        shape: &Shape<'db>,
        authority: bool,
        binding: AccessBinding,
    ) {
        let Partial::Present(pat_data) = pat.data(self.db, self.body()) else {
            return;
        };
        match (shape, pat_data) {
            (Shape::Owned(_), _) | (_, Pat::WildCard | Pat::Rest | Pat::Lit(_)) => {}
            (Shape::Access(kind, _), _) => self.set_pattern_access(pat, *kind, authority, binding),
            (_, Pat::Or(lhs, rhs)) => {
                self.bind_pattern_accesses(*lhs, shape, authority, binding);
                self.bind_pattern_accesses(*rhs, shape, authority, binding);
            }
            (Shape::Tuple(elems), Pat::Tuple(pats)) => {
                let rest = pats
                    .iter()
                    .position(|pat| pat.is_rest(self.db, self.body()));
                for (idx, &pat) in pats.iter().enumerate() {
                    let elem = match rest {
                        Some(rest) if idx > rest => (elems.len() + idx).checked_sub(pats.len()),
                        _ => Some(idx),
                    };
                    if let Some(elem) = elem.and_then(|elem| elems.get(elem)) {
                        self.bind_pattern_accesses(pat, elem, authority, binding);
                    }
                }
            }
            (
                Shape::Sum {
                    variant, payload, ..
                },
                Pat::PathTuple(_, pats),
            ) => {
                if self.pattern_variant(pat) == Some(*variant)
                    && let [payload_pat] = pats.as_slice()
                {
                    self.bind_pattern_accesses(*payload_pat, payload, authority, binding);
                }
            }
            // A value of an opaque shape is only passed on, never bound but
            // as a parameter's part.
            (Shape::Opaque(term), Pat::Path(..)) if self.env.pat_binding(pat).is_some() => {
                match self.env.pat_binding(pat) {
                    Some(LocalBinding::Local { pat: name, .. })
                        if binding == AccessBinding::Param =>
                    {
                        self.env.register_transport_part(name, shape.clone());
                    }
                    _ => {
                        self.shape_bindings.insert(pat);
                        self.push_diag(BodyDiag::OpaqueShapeBound {
                            primary: pat.span(self.body()).into(),
                            shape: *term,
                        });
                    }
                }
            }
            (_, Pat::Path(..)) if self.env.pat_binding(pat).is_some() => {
                self.shape_bindings.insert(pat);
                self.push_diag(BodyDiag::ShapeNotDestructured {
                    primary: pat.span(self.body()).into(),
                    part: binding == AccessBinding::Param,
                });
            }
            _ => {}
        }
    }

    /// The enum variant a checked constructor pattern matches.
    fn pattern_variant(&self, pat: PatId) -> Option<u16> {
        let root = self.env.pattern_store().root(pat)?;
        match self.env.pattern_store().node(root).kind() {
            ValidatedPatKind::Constructor {
                ctor: ConstructorKind::Variant(variant, _),
                ..
            } => Some(variant.idx),
            _ => None,
        }
    }

    /// Gives each binding of `pat`, below an access of `kind`, what `binding`
    /// says it takes: the access, a weaker read access, or a copy.
    fn set_pattern_access(
        &mut self,
        pat: PatId,
        kind: BorrowKind,
        authority: bool,
        binding: AccessBinding,
    ) {
        let Partial::Present(pat_data) = pat.data(self.db, self.body()) else {
            return;
        };
        match pat_data {
            Pat::Path(_, marker) => {
                let Some(LocalBinding::Local { .. }) = self.env.pat_binding(pat) else {
                    return;
                };
                let Some(ty) = self.env.pat_ty(pat) else {
                    return;
                };
                let ty = ty.fold_with(self.db, &mut self.table);
                let marker = self.binding_marker(pat, *marker);
                let Some(access) = self.binding_access_kind(pat, ty, marker, kind, binding) else {
                    if let AccessBinding::Place(source) = binding {
                        self.env.record_pattern_value(source, ty);
                    }
                    if kind == BorrowKind::Mut && marker == BindingMarker::Plain {
                        self.mutable_sources.insert(pat);
                    }
                    return;
                };
                if binding == AccessBinding::Param && kind == BorrowKind::Ref {
                    self.ref_part_bindings.insert(pat);
                }
                self.env.set_pat_binding_mode(
                    pat,
                    PatBindingMode::Access {
                        kind: access,
                        authority,
                    },
                );
            }
            Pat::Tuple(pats) | Pat::PathTuple(_, pats) => {
                for pat in pats {
                    self.set_pattern_access(*pat, kind, authority, binding);
                }
            }
            Pat::Record(_, fields) => {
                for field in fields {
                    self.set_pattern_access(field.pat, kind, authority, binding);
                }
            }
            Pat::Or(lhs, rhs) => {
                self.set_pattern_access(*lhs, kind, authority, binding);
                self.set_pattern_access(*rhs, kind, authority, binding);
            }
            Pat::WildCard | Pat::Rest | Pat::Lit(..) => {}
        }
    }

    /// The access a binding marked `marker`, of type `ty`, takes below an
    /// access of `kind`, or `None` when it takes a value.
    ///
    /// `ref x` is a read access and `mut x` a `mut` access, never a copy;
    /// `var x` is a mutable value. A plain name takes a value as `let x = e`
    /// does, except that a type with no value reading (`#[view]` or
    /// state-only) binds a read access, whatever the grant's mode, and a
    /// `let` binding such a `mut` result whole keeps it. A `let` binding a
    /// `mut` result of any other type whole needs `mut`. A value of a read
    /// result is a copy, so a non-`Copy` one needs `ref`; one of a `mut`
    /// result may move, as through any `mut` access.
    fn binding_access_kind(
        &mut self,
        pat: PatId,
        ty: TyId<'db>,
        marker: BindingMarker,
        kind: BorrowKind,
        binding: AccessBinding,
    ) -> Option<BorrowKind> {
        let primary = || pat.span(self.body()).into();
        match (binding, marker) {
            (_, BindingMarker::MaybeMut) => unreachable!("`binding_marker` resolves `mut?`"),
            (_, BindingMarker::Ref) => Some(BorrowKind::Ref),
            (_, BindingMarker::Var) if !ty.has_value_reading(self.db) => {
                self.push_diag(BodyDiag::VarOfNoValue {
                    primary: primary(),
                    ty,
                });
                Some(BorrowKind::Ref)
            }
            (AccessBinding::Place(_), BindingMarker::Mut) => Some(BorrowKind::Mut),
            (AccessBinding::Place(_), BindingMarker::Plain) if !ty.has_value_reading(self.db) => {
                Some(BorrowKind::Ref)
            }
            (AccessBinding::Place(_), _) => None,
            (AccessBinding::Named, BindingMarker::Var) => {
                self.push_diag(BodyDiag::VarOfAccess { primary: primary() });
                None
            }
            (AccessBinding::Named, _) => Some(kind),
            _ if ty.has_invalid(self.db) => Some(kind),
            (_, BindingMarker::Mut) if kind == BorrowKind::Mut => Some(kind),
            (_, BindingMarker::Mut) => {
                self.push_diag(BodyDiag::MutBindingOfRead {
                    primary: primary(),
                    split_reads: self.split_reads.clone(),
                });
                Some(BorrowKind::Ref)
            }
            (AccessBinding::LetResult, BindingMarker::Plain) if kind == BorrowKind::Mut => {
                if ty.has_value_reading(self.db) {
                    self.push_diag(BodyDiag::MutBindingRequired {
                        primary: primary(),
                        ty,
                    });
                }
                Some(kind)
            }
            (_, BindingMarker::Plain) if !ty.has_value_reading(self.db) => Some(BorrowKind::Ref),
            (_, BindingMarker::Var) if self.ty_is_copy(ty) => {
                if kind == BorrowKind::Mut {
                    self.push_diag(BodyDiag::MutAccessCopied {
                        primary: primary(),
                        ty,
                    });
                }
                None
            }
            (_, BindingMarker::Plain) if self.ty_is_copy(ty) => None,
            (_, BindingMarker::Plain | BindingMarker::Var) if kind == BorrowKind::Mut => None,
            (_, BindingMarker::Plain | BindingMarker::Var) => {
                self.push_diag(BodyDiag::RefBindingRequired {
                    primary: primary(),
                    ty,
                });
                Some(BorrowKind::Ref)
            }
        }
    }

    /// Reports `ref` and `mut` bindings that bind a value: of an owned value
    /// or component, or a copied element, which has no access to hold. A
    /// name bound to a shape whole is reported already.
    fn check_marked_bindings(&mut self) {
        let body = self.body();
        for (pat, data) in body.pats(self.db).iter() {
            if !self.shape_bindings.contains(&pat)
                && let Partial::Present(Pat::Path(_, marker)) = data
                && let marker @ (BindingMarker::Ref | BindingMarker::Mut) =
                    self.binding_marker(pat, *marker)
                && let Some(binding @ LocalBinding::Local { .. }) = self.env.pat_binding(pat)
                && self.env.binding_access(&binding).is_none()
                && self
                    .env
                    .pat_ty(pat)
                    .is_some_and(|ty| !ty.fold_with(self.db, &mut self.table).has_invalid(self.db))
            {
                self.push_diag(BodyDiag::MarkedBindingWithoutAccess {
                    primary: pat.span(body).into(),
                    marker: marker == BindingMarker::Mut,
                });
            }
        }
    }

    /// Ensure all binding patterns are registered in the current scope.
    fn seed_pat_bindings(&mut self, pat: PatId) {
        let Partial::Present(pat_data) = pat.data(self.db, self.env.body()) else {
            return;
        };

        match pat_data {
            Pat::Path(path, marker) => {
                let Partial::Present(path) = path else {
                    return;
                };
                let Some(LocalBinding::Local { .. }) = self.env.pat_binding(pat) else {
                    return;
                };
                if let Some(ident) = path.as_ident(self.db) {
                    let current = self.env.current_block_idx();
                    if self.env.get_block(current).lookup_var(ident).is_none() {
                        let binding = LocalBinding::local(
                            pat,
                            matches!(
                                self.binding_marker(pat, *marker),
                                BindingMarker::Var | BindingMarker::Mut
                            ),
                        );
                        self.env.register_pending_binding(ident, binding);
                    }
                }
            }
            Pat::Tuple(pats) | Pat::PathTuple(_, pats) => {
                for &p in pats {
                    self.seed_pat_bindings(p);
                }
            }
            Pat::Record(_, fields) => {
                for field in fields {
                    self.seed_pat_bindings(field.pat);
                }
            }
            Pat::Or(lhs, rhs) => {
                self.seed_pat_bindings(*lhs);
                self.seed_pat_bindings(*rhs);
            }
            Pat::WildCard | Pat::Rest | Pat::Lit(..) => {}
        }
    }

    fn unify_ty<T>(&mut self, t: T, actual: TyId<'db>, expected: TyId<'db>) -> TyId<'db>
    where
        T: Into<Typeable<'db>>,
    {
        let t = t.into();
        let span = t.clone().span(self.env.body());
        let actual = self.equate_ty(actual, expected, span);

        self.retype_expr_or_pat(t, actual);
        actual
    }

    fn retype_expr_or_pat(&mut self, typeable: Typeable<'db>, ty: TyId<'db>) {
        match typeable {
            Typeable::Expr(expr, mut typed_expr) => {
                if typed_expr
                    .ty
                    .fold_with(self.db, &mut self.table)
                    .is_never(self.db)
                    && !ty.is_never(self.db)
                {
                    self.env.set_never_coercion(expr, true);
                }
                typed_expr.ty = ty;
                if typed_expr.borrow_provider.is_none() {
                    typed_expr.borrow_provider =
                        self.concrete_borrow_provider_for_capability_ty(ty);
                }
                typed_expr.path_read_semantics = typed_expr
                    .binding
                    .map(|binding| self.binding_path_read_semantics(binding, ty));
                self.env.type_expr(expr, typed_expr);
            }
            Typeable::Pat(pat) => self.env.type_pat(pat, ty),
        }
    }

    fn equate_ty(
        &mut self,
        actual: TyId<'db>,
        expected: TyId<'db>,
        span: DynLazySpan<'db>,
    ) -> TyId<'db> {
        // FIXME: This is a temporary workaround, this should be removed when we
        // implement subtyping.
        if expected.is_never(self.db)
            && !actual
                .fold_with(self.db, &mut self.table)
                .is_diverging(self.db)
        {
            if !actual.has_invalid(self.db) && !expected.has_invalid(self.db) {
                let diag = BodyDiag::TypeMismatch {
                    span,
                    expected,
                    given: actual,
                };
                self.push_diag(diag);
            }
            return TyId::invalid(self.db, InvalidCause::Other);
        };

        // Resolve associated types before unification
        let actual = actual.fold_with(self.db, &mut self.table);
        let expected = expected.fold_with(self.db, &mut self.table);
        let actual = self.normalize_ty(actual);
        let expected = self.normalize_ty(expected);
        // A diverging expression coerces to a variable still open, which only
        // this direction allows: a type doesn't coerce to `!`.
        let unified = match expected.data(self.db) {
            TyData::TyVar(var)
                if actual.is_never(self.db)
                    && var.kind == Kind::Star
                    && matches!(var.sort, TyVarSort::General | TyVarSort::Diverging) =>
            {
                self.table.mark_diverging(var)
            }
            _ => self.table.unify(actual, expected),
        };
        match unified {
            Err(UnificationError::PendingDependency) => {
                self.env
                    .defer_for(crate::analysis::ty::trait_resolution::PendingReason::Input);
                TyId::invalid(
                    self.db,
                    InvalidCause::PendingDependency(
                        crate::analysis::ty::trait_resolution::PendingReason::Input,
                        None,
                    ),
                )
            }
            Ok(()) => {
                // FIXME: This is a temporary workaround, this should be removed when we
                // implement subtyping.
                let actual = actual.fold_with(self.db, &mut self.table);
                if actual.is_never(self.db) {
                    // A diverging expression takes the expected type, except
                    // while that is still unknown: answering with the open
                    // variable would hide that the expression diverges.
                    let expected = expected.fold_with(self.db, &mut self.table);
                    if matches!(expected.data(self.db), TyData::TyVar(_)) {
                        actual
                    } else {
                        expected
                    }
                } else {
                    actual
                }
            }

            Err(UnificationError::TypeMismatch) => {
                let actual = actual.fold_with(self.db, &mut self.table);
                let expected = expected.fold_with(self.db, &mut self.table);
                // A retained equality is decided, and reported, where it is
                // written; enclosing expressions see the type they expect.
                if self.retain_or_report_mismatch(env::TypeEquality {
                    actual,
                    expected,
                    span,
                }) {
                    expected
                } else {
                    TyId::invalid(self.db, InvalidCause::Other)
                }
            }

            Err(UnificationError::OccursCheckFailed) => {
                self.push_diag(BodyDiag::InfiniteOccurrence(span));

                TyId::invalid(self.db, InvalidCause::Other)
            }
        }
    }

    fn defer_path(&mut self, path: PathId<'db>, module: crate::hir_def::Mod<'db>) {
        let db = self.db;
        let name = path
            .ident(db)
            .to_opt()
            .map(|i| i.data(db).as_str())
            .unwrap_or("item");
        let module = module
            .name(db)
            .to_opt()
            .map(|i| i.data(db).as_str())
            .unwrap_or("module");
        self.env.pending_dependency = Some(format!(
            "name `{name}` depends on an unsettled import or path through pending module `{module}`"
        ));
    }

    fn resolve_path(
        &mut self,
        path: PathId<'db>,
        usage: PathUse,
        span: LazyPathSpan<'db>,
        site: DynLazySpan<'db>,
        site_node: BodyPathSite<'db>,
        lowering_cx: &LoweringContext<'db>,
    ) -> Result<PathRes<'db>, PathResError<'db>> {
        let resolve_tail_as_value = usage != PathUse::ConstructorHead;
        let db = self.db;
        let scope = self.env.scope();
        let assumptions = self.env.assumptions();
        let table = &mut self.table;
        let mut invisible = None;
        let mut requirements = PathRequirements::default();
        let mut observe_segment = |segment: PathId<'db>,
                                   reso: &mut PathRes<'db>,
                                   assoc_trait_nameable| {
            // The stripped constructor head has no operands yet. Its bounds
            // and expansion are checked with the actual arguments in CTFE.
            let constructor = !resolve_tail_as_value && segment == path;
            // An alias named without all its arguments infers the rest, as a
            // generic type named without its arguments does.
            if !constructor
                && let PathRes::TyAlias(alias, ty, args) = reso
                && let Some(InvalidCause::UnboundTypeAliasParam { .. }) = ty.invalid_cause(db)
            {
                let given = lower_generic_arg_list(
                    db,
                    segment.generic_args(db),
                    Some(alias.alias.into()),
                    scope,
                    assumptions,
                    lowering_cx,
                );
                // A parameter whose declaration is invalid stands for itself.
                (*ty, *args) = alias.instantiate(db, &given, lowering_cx, |param| {
                    Some(if param.invalid_cause(db).is_some() {
                        param
                    } else {
                        table.new_var_from_param(param)
                    })
                });
            }
            if segment != path
                && let PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) = reso
                && scope.ingot_view(db).stage(db) == common::ingot::Stage::InterfaceInput
            {
                // A method or associated item can erase its receiver.
                let receiver = normalize_ty(db, *ty, scope, assumptions);
                if let Some(reason) = crate::analysis::ty::visitor::pending_reason(db, receiver) {
                    self.env.defer_for(reason);
                }
            }
            if !constructor {
                requirements.add(db, segment, reso, || segment != path);
            }
            if invisible.is_some() {
                return;
            }
            invisible =
                segment_visibility_error(self.db, segment, reso, assoc_trait_nameable, scope);
        };

        let res = resolve_path_with_observer_and_minter(
            db,
            path,
            scope,
            assumptions,
            resolve_tail_as_value,
            &mut observe_segment,
            lowering_cx,
        );
        self.env
            .const_dependencies
            .extend(lowering_cx.take_const_dependencies());

        if let Some((path, deriv_span)) = invisible {
            let span = span.clone().segment(path.segment_index(self.db));
            let diag = PathResDiag::invisible_segment(db, path, span, deriv_span);
            self.diags.push(diag.into());
        }

        if let Err(err) = &res {
            use crate::analysis::name_resolution::path_resolver::PathResErrorKind;
            match err.kind {
                PathResErrorKind::MethodSelection(MethodSelectionError::AmbiguousTraitMethod(
                    ref methods,
                )) => {
                    if let Some(reason) = methods
                        .candidates
                        .iter()
                        .filter_map(|candidate| candidate.pending)
                        .max()
                    {
                        self.env.defer_for(reason);
                    }
                }
                PathResErrorKind::PendingMember(reason) => self.env.defer_for(reason),
                PathResErrorKind::PendingDependency(module) => {
                    self.defer_path(err.failed_at, module)
                }
                PathResErrorKind::MethodSelection(MethodSelectionError::PendingDependency(
                    reason,
                )) => self.env.defer_for(reason),
                _ => {}
            }
        }
        // A path that fails whatever its arguments are reports that alone.
        if let Err(err) = &res
            && err.is_independent_of_args(self.db)
        {
            return res;
        }

        // The path's generic arguments report their errors as a written type's
        // do, and an invalid type that none of them reports is reported for
        // its segment. What resolves through them reports nothing more. A
        // callee's own arguments are a call's, which infers a `_`.
        let call = matches!(
            res,
            Ok(PathRes::Func(_) | PathRes::Method(..) | PathRes::TraitMethod(..))
        );
        let mut arg_diags = written_path_diags(
            self.db,
            path,
            span.clone(),
            scope,
            self.env.assumptions(),
            WrittenPath::Arguments { call },
        );
        if arg_diags.is_empty()
            && path.generic_args(self.db).is_given(self.db)
            && let Ok(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) = res
        {
            let args_span = span.segment(path.segment_index(self.db)).generic_args();
            arg_diags.extend(emit_invalid_ty_error(self.db, ty, args_span.into()));
        }
        if !arg_diags.is_empty() {
            self.diags.extend(arg_diags.into_iter().map(Into::into));
            return Err(PathResError::new(PathResErrorKind::InvalidGenericArg, path));
        }

        let res = res?;
        requirements
            .formed_types
            .extend(lowering_cx.clone_formed_types());
        self.env
            .register_path_requirements(site_node, site, requirements);
        if !resolve_tail_as_value {
            return Ok(res);
        }
        Ok(match res {
            // Keep any supplied prefix. Filling open slots here would turn
            // e.g. Pair<u8> into Pair<u8, _> before checking the expected kind.
            PathRes::Ty(_) | PathRes::TyAlias(..) if usage == PathUse::TypeValue => res,
            // The receiver of a trait constant is the trait's `Self`, so it is
            // applied only as far as that `Self` is. A container-kinded trait
            // takes `Pair`, where an ordinary trait takes `Pair<_>`.
            PathRes::TraitConst(ty, inst, name) => {
                let self_kind = inst.def(self.db).self_param(self.db).kind(self.db);
                let ty = self.table.instantiate_to_kind(ty, self_kind);
                PathRes::TraitConst(ty, inst, name)
            }
            res => res.map_over_ty(|ty| self.instantiate_to_term(ty)),
        })
    }

    fn instantiate_to_term(&mut self, ty: TyId<'db>) -> TyId<'db> {
        let base = ty.base_ty(self.db);
        let TyData::TyBase(TyBase::Func(def)) = base.data(self.db) else {
            return self.table.instantiate_to_term(ty);
        };
        self.instantiate_callable_to_term(ty, *def)
    }

    fn instantiate_trait_method_to_term(
        &mut self,
        method: Func<'db>,
        receiver_ty: TyId<'db>,
        inst: TraitInstId<'db>,
    ) -> TyId<'db> {
        let ty = instantiate_trait_method(self.db, method, &mut self.table, receiver_ty, inst);
        self.instantiate_callable_to_term(ty, method.as_callable(self.db).unwrap())
    }

    fn instantiate_trait_assoc_fn_to_term(
        &mut self,
        method: CallableDef<'db>,
        inst: TraitInstId<'db>,
    ) -> TyId<'db> {
        let ty = instantiate_trait_assoc_fn(self.db, method, inst);
        self.instantiate_callable_to_term(ty, method)
    }

    /// Brings a probed inherent-method candidate into this checker's
    /// inference context: extracts the bound candidate from the probe's
    /// solution, registers effect-provider inference keys for its args, and
    /// unifies the bound probe key against the receiver so the solution's
    /// bindings propagate into receiver inference variables (the inherent
    /// analog of the trait path unifying the instance's self type). The
    /// matching rule itself — key choice, normalization, binder application —
    /// lives in the method-table probe; nothing is re-derived here.
    fn extract_inherent_method_to_term(
        &mut self,
        cand: ProbedMethod<'db>,
        receiver_ty: TyId<'db>,
    ) -> TyId<'db> {
        let receiver_ty = if receiver_ty.contains_type_eval(self.db) {
            self.normalize_ty(receiver_ty)
        } else {
            receiver_ty
        };
        let bound = cand.extract(&mut self.table);
        self.register_effect_provider_args(cand.def, bound.func_ty);
        let snapshot = self.table.snapshot();
        let matched = self.table.unify(bound.key_ty, receiver_ty).is_ok()
            && cand
                .query
                .assumptions
                .list(self.db)
                .iter()
                .zip(bound.assumptions.list(self.db))
                .all(|(&original, &solved)| self.table.unify(original, solved).is_ok());
        if matched {
            self.table.commit(snapshot);
        } else {
            self.table.rollback_to(snapshot);
        }
        bound.func_ty
    }

    fn instantiate_callable_to_term(
        &mut self,
        mut ty: TyId<'db>,
        callable: CallableDef<'db>,
    ) -> TyId<'db> {
        if ty.has_invalid(self.db) {
            return ty;
        }

        while !ty.is_star_kind(self.db)
            && let Some(prop) = ty.applicable_ty(self.db)
        {
            let (_, args) = ty.decompose_ty_app(self.db);
            let param_index = args.len();
            let param_ty = callable.params(self.db).get(param_index).copied();
            let arg = self.table.new_var_for(prop);
            if let Some(param_ty) = param_ty
                && self.is_effect_provider_param(param_ty)
            {
                self.effect_provider_keys
                    .extend(inference_keys(self.db, &arg));
            }
            ty = TyId::app(self.db, ty, arg);
        }

        ty
    }

    fn is_effect_provider_param(&self, param_ty: TyId<'db>) -> bool {
        matches!(param_ty.data(self.db), TyData::TyParam(p) if p.is_effect_provider())
            || matches!(
                param_ty.data(self.db),
                TyData::ConstTy(const_ty)
                    if matches!(
                        const_ty.data(self.db),
                        ConstTyData::TyParam(param, _) if param.is_implicit()
                    )
            )
    }

    /// Registers effect-provider inference keys for the generic args of an
    /// already-applied callable type (the applied counterpart of the
    /// bookkeeping `instantiate_callable_to_term` does while applying).
    fn register_effect_provider_args(&mut self, callable: CallableDef<'db>, ty: TyId<'db>) {
        let params = callable.params(self.db);
        for (param_index, arg) in ty.generic_args(self.db).iter().enumerate() {
            let Some(&param_ty) = params.get(param_index) else {
                break;
            };
            if self.is_effect_provider_param(param_ty) {
                self.effect_provider_keys
                    .extend(inference_keys(self.db, arg));
            }
        }
    }

    fn normalize_nominal_receiver(&mut self, ty: TyId<'db>) -> TyId<'db> {
        if ty.contains_type_eval(self.db) {
            self.normalize_ty(ty)
        } else {
            ty
        }
    }

    /// Resolve associated type to concrete type if possible
    fn normalize_ty(&mut self, ty: TyId<'db>) -> TyId<'db> {
        let normalized = normalize_ty(
            self.db,
            ty.fold_with(self.db, &mut self.table),
            self.env.scope(),
            self.env.assumptions(),
        );
        if let Some(reason) = crate::analysis::ty::visitor::pending_reason(self.db, normalized) {
            self.env.defer_for(reason);
        }
        normalized
    }
}

/// What a call passes for an effect: always a place.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum EffectArg<'db> {
    /// A `with` binding's value, captured where its block is entered: the
    /// place it names, or a temporary holding it.
    With(ExprId),
    /// The caller's own effect binding.
    Binding(LocalBinding<'db>),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct ResolvedEffectArg<'db> {
    /// The callee effect the argument is passed as.
    pub target: EffectArgTarget<'db>,
    pub key: HirTyId<'db>,
    pub arg: EffectArg<'db>,
    pub required_mut: bool,
    pub key_kind: EffectKeyKind,
    pub instantiated_key_ty: Option<TyId<'db>>,
    pub provider_target_ty: Option<TyId<'db>>,
    pub provider: Option<AddressSpace>,
}

/// The callee effect a call passes an argument as. An effect of the callee's
/// rows has no index here: each view of the callee numbers the components it
/// expands them to, and a path names the same one in every view.
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub enum EffectArgTarget<'db> {
    /// The callee's declared effect of this index.
    Declared(u32),
    /// A component of one of the callee's rows, with the provider the call
    /// gives it.
    Component {
        path: RowPath,
        provider: EffectArgProvider<'db>,
    },
    /// One of the callee's rows, which the call forwards from the caller's
    /// own row at `own`: one of its entries, or a component of one.
    Forwarded { callee: RowPath, own: RowPath },
}

/// Resolved reference for a `const`-valued path expression.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ConstRef<'db> {
    Const(Const<'db>),
    TraitConst {
        use_: AssocConstUse<'db>,
        /// The checker's proof of the use's trait goal, as for a call's
        /// [`Callable`].
        evidence: Option<EvidenceId<'db>>,
        /// Proofs, in the checked body, of the bounds the trait's default
        /// value body declares, by their places among the assumptions it is
        /// checked under: the evidence that body's instance receives.
        bound_evidence: Option<EvidenceList<'db>>,
    },
    InherentConst(InherentConstUse<'db>),
}

impl<'db> ConstRef<'db> {
    pub(crate) fn receiver_denied(
        self,
        db: &'db dyn HirAnalysisDb,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> bool {
        match self {
            Self::Const(_) => false,
            Self::TraitConst { use_, .. } => {
                use_.inst()
                    .contains_denied_primitive(db, scope, assumptions, true)
            }
            Self::InherentConst(use_) => normalize_ty(db, use_.receiver_ty(), scope, assumptions)
                .contains_denied_primitive(db, Some(scope)),
        }
    }

    /// A trait constant's defining body, its declared type, the substitution
    /// over the body's owner, and the evidence the body's instance receives:
    /// from the implementation the checker selected, or, for a use the
    /// checker answered by an assumption, the one the use's context selects.
    pub fn trait_const_body(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Option<(Body<'db>, TyId<'db>, CompleteSubst<'db>, EvidenceList<'db>)> {
        let ConstRef::TraitConst {
            use_,
            evidence,
            bound_evidence,
        } = self
        else {
            return None;
        };
        let resolved = instantiated_selection(db, evidence, use_.solve_cx(db), use_.inst())?;
        let (body, ty, subst) =
            selected_assoc_const_body_template(db, use_.solve_cx(db), resolved, use_.name())?;
        let default = use_
            .inst()
            .def(db)
            .const_(db, use_.name())
            .and_then(|constant| constant.default_body(db));
        // The trait's default receives the use's proofs; an implementation's
        // value receives them from the selection's proofs of its conditions.
        let received = match (bound_evidence, evidence) {
            (Some(bound), _) if default == Some(body) => bound,
            (_, Some(selection))
                if default != Some(body) && matches!(selection.data(db), Evidence::Impl { .. }) =>
            {
                impl_const_bound_evidence(
                    db,
                    body,
                    selection,
                    GenericSubst::complete(db, subst.clone()),
                )
            }
            _ => EvidenceList::none(db),
        };
        Some((body, ty, subst, received))
    }

    /// Proves, in the use's context, the bounds the trait's default value
    /// body declares, instantiated for the use, as `declared_bound_evidence`
    /// records them.
    pub(super) fn record_bound_evidence(&mut self, db: &'db dyn HirAnalysisDb) {
        let ConstRef::TraitConst {
            use_,
            bound_evidence,
            ..
        } = self
        else {
            return;
        };
        let trait_ = use_.inst().def(db);
        let (Some(body), Ok(subst)) = (
            trait_
                .const_(db, use_.name())
                .and_then(|constant| constant.default_body(db)),
            CompleteSubst::for_owner(db, trait_.into(), use_.inst().args(db).to_vec()),
        ) else {
            return;
        };
        let declared = const_body_assumptions(db, body.scope());
        *bound_evidence = Some(declared_bound_evidence(
            db,
            declared,
            declared.extend_all_bounds(db),
            &subst,
            use_.solve_cx(db),
        ));
    }
}

impl<'db> TyVisitable<'db> for ConstRef<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        match self {
            ConstRef::Const(_) => {}
            ConstRef::TraitConst {
                use_,
                evidence,
                bound_evidence,
            } => {
                use_.visit_with(visitor);
                if let Some(evidence) = evidence {
                    evidence.visit_with(visitor);
                }
                if let Some(bound_evidence) = bound_evidence {
                    bound_evidence.visit_with(visitor);
                }
            }
            ConstRef::InherentConst(use_) => use_.visit_with(visitor),
        }
    }
}

impl<'db> TyFoldable<'db> for ConstRef<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: crate::analysis::ty::fold::TyFolder<'db>,
    {
        match self {
            ConstRef::Const(const_def) => ConstRef::Const(const_def),
            ConstRef::TraitConst {
                use_,
                evidence,
                bound_evidence,
            } => ConstRef::TraitConst {
                use_: use_.fold_with(db, folder),
                evidence: evidence.map(|evidence| evidence.fold_with(db, folder)),
                bound_evidence: bound_evidence
                    .map(|bound_evidence| bound_evidence.fold_with(db, folder)),
            },
            ConstRef::InherentConst(use_) => ConstRef::InherentConst(use_.fold_with(db, folder)),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
struct ExprPlaceId(u32);
entity_impl!(ExprPlaceId);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum SmirLoweringIssue {
    InvalidExpr(ExprId),
    IncompleteExpr(ExprId),
    InvalidStmt(StmtId),
    IncompleteStmt(StmtId),
    InvalidCond(CondId),
    InvalidPat(PatId),
}

impl SmirLoweringIssue {
    pub(crate) fn is_incomplete(self) -> bool {
        matches!(self, Self::IncompleteExpr(_) | Self::IncompleteStmt(_))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
#[cfg(test)]
pub(crate) enum SmirLoweringReadiness {
    Ready,
    BlockedByInvalidProgram,
    IncompletePlan,
}

/// The result of type checking one body.
///
/// Cloning is cheap: the inferred tables are shared. The checked-body queries
/// (`check_func_body` and friends) return a clone of the `infer_body`
/// template, so each body's tables are stored once rather than twice.
#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub struct TypedBody<'db> {
    // SAFETY: The tables own their data, which is salsa ids and plain values;
    // the entity maps holding them have no `SalsaValue` impls.
    #[salsa_value(unsafe(prove_safe_to_retain_manually))]
    tables: Arc<TypedBodyTables<'db>>,
}

/// The field type of a transparent newtype, which a cast sees through: a
/// one-element tuple, or a struct with one field visible from `scope`.
pub(crate) fn transparent_newtype_field_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
) -> Option<TyId<'db>> {
    if !ty.is_tuple(db) && !ty.is_struct(db) {
        return None;
    }
    let [field_ty] = ty.field_types(db)[..] else {
        return None;
    };
    (!has_invisible_newtype_field(db, scope, ty)).then_some(field_ty)
}

/// Whether `ty` is a single-field struct whose field `scope` cannot see.
pub(crate) fn has_invisible_newtype_field<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    ty: TyId<'db>,
) -> bool {
    let Some(AdtRef::Struct(s)) = ty.adt_def(db).map(|adt| adt.adt_ref(db)) else {
        return false;
    };
    ty.field_types(db).len() == 1
        && !is_scope_visible_from(db, ScopeId::Field(FieldParent::Struct(s), 0), scope)
}

// A private module keeps the shared tables type out of the crate's public
// API.
mod typed_body_tables {
    use super::*;

    /// Shared storage behind [`TypedBody`]; its fields are private to type checking.
    #[derive(Debug, Clone, PartialEq, Eq)]
    pub struct TypedBodyTables<'db> {
        pub(super) pending_dependency: Option<String>,
        pub(super) body: Option<Body<'db>>,
        /// Written annotations and arguments survive specialization even
        /// when the enclosing operation erases them from its result type.
        pub(super) written_target_types: Vec<(TyId<'db>, DynLazySpan<'db>)>,
        pub(super) result_ty: TyId<'db>,
        /// The prefix of `assumptions` the body's owner declares; see
        /// `TypedBody::signature`.
        pub(super) signature: PredicateListId<'db>,
        pub(super) assumptions: PredicateListId<'db>,
        pub(super) pat_ty: SecondaryMap<PatId, Option<TyId<'db>>>,
        pub(super) expr_ty: SecondaryMap<ExprId, Option<ExprProp<'db>>>,
        /// Rejected nodes can retain types for error recovery, but cannot be lowered.
        pub(super) rejected_exprs: FxHashSet<ExprId>,
        pub(super) rejected_stmts: FxHashSet<StmtId>,
        pub(super) try_plans: SecondaryMap<ExprId, Option<TryPlan>>,
        pub(super) yield_shapes: SecondaryMap<ExprId, Option<Shape<'db>>>,
        /// Index expressions naming an entry of a collection whose elements
        /// are places.
        pub(super) place_entries: FxHashSet<ExprId>,
        /// The expressions of type `!` whose recorded type is the type their
        /// context expects.
        pub(super) never_coercions: FxHashSet<ExprId>,
        /// The tuples that are unsafe splits: an `unsafe` block's tail tuple
        /// of accesses, granted by one session.
        pub(super) unsafe_splits: FxHashSet<ExprId>,
        /// The tuples passed to product parameters, a part each.
        pub(super) product_args: FxHashSet<ExprId>,
        /// The calls `f(..)` of callable values: the callee is the receiver
        /// of a callable trait's method.
        pub(super) value_calls: FxHashSet<ExprId>,
        /// The operators on primitive operands, by their built-in operation.
        pub(super) builtin_ops: FxHashMap<ExprId, BuiltinOp>,
        /// The compound assignments that assign their operator method's
        /// result (`x = x.wrapping_add(y)`) rather than call an `*Assign`
        /// method.
        pub(super) operator_assigns: FxHashSet<ExprId>,
        /// The places a pattern is matched against, which bind each
        /// component where it lies.
        pub(super) matched_places: FxHashSet<ExprId>,
        /// The matched places whose patterns have no `ref` or `mut` binding.
        pub(super) inspected_places: FxHashSet<ExprId>,
        /// `with` values whose resources the function's own authority covers.
        pub(super) covered_providers: FxHashSet<ExprId>,
        pub(super) const_refs: SecondaryMap<ExprId, Option<ConstRef<'db>>>,
        pub(super) value_path_refs: SecondaryMap<ExprId, Option<ValuePathRef<'db>>>,
        pub(super) type_construct_lowerings: BTreeMap<ExprId, TypeConstructLowering<'db>>,
        pub(super) semantic_expr_lowering: BTreeMap<ExprId, SemanticExprLowering<'db>>,
        pub(super) record_init_lowering: SecondaryMap<ExprId, Option<RecordInitLowering<'db>>>,
        pub(super) closure_infos: SecondaryMap<ExprId, Option<ClosureInfo<'db>>>,
        pub(super) resolved_field_index: SecondaryMap<ExprId, Option<u16>>,
        pub(super) call_effect_args: SecondaryMap<ExprId, Option<Vec<ResolvedEffectArg<'db>>>>,
        pub(super) return_borrow_provider: Option<AddressSpace>,
        /// Bindings for function parameters (indexed by param position)
        pub(super) param_bindings: Vec<LocalBinding<'db>>,
        /// The inputs a call passes the body: each parameter, or each part of
        /// a product parameter.
        pub(super) input_bindings: Vec<LocalBinding<'db>>,
        /// The shapes of the product parameters, the body's own and its
        /// closures', by site and index.
        pub(super) param_products: Vec<(ParamSite<'db>, usize, Shape<'db>)>,
        /// The opaque parts of products that destructured parameters bind
        /// whole, by the name's pattern.
        pub(super) transport_parts: Vec<(PatId, Shape<'db>)>,
        /// Bindings for local variables (keyed by the pattern that introduces them)
        pub(super) pat_bindings: SecondaryMap<PatId, Option<LocalBinding<'db>>>,
        /// Binding capture mode for local variables (keyed by the pattern that introduces them)
        pub(super) pat_binding_modes: SecondaryMap<PatId, Option<PatBindingMode>>,
        pub(super) pattern_store: PatternStore<'db>,
        pub(super) pattern_status: SecondaryMap<PatId, PatternAnalysisStatus>,
        /// The Collection protocol plan of each for loop
        pub(super) for_loop_plans: SecondaryMap<StmtId, Option<ForLoopPlan<'db>>>,
        pub(super) expr_place: SecondaryMap<ExprId, PackedOption<ExprPlaceId>>,
        pub(super) expr_places: PrimaryMap<ExprPlaceId, Place<'db>>,
        /// The constrained type applications that resolving the body's paths
        /// passed through, at every segment, each with the span of the
        /// expression or pattern whose path it is. Const requirements check
        /// them there (`check_body_requirements`).
        pub(super) path_applications: Vec<(DynLazySpan<'db>, TyId<'db>)>,
        pub(super) const_dependencies: Vec<TyId<'db>>,
    }
}
use typed_body_tables::TypedBodyTables;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BindingSource {
    pub init_expr: ExprId,
    pub projection: Vec<ReturnProjectionStep>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ReturnProjectionStep {
    Field(u16),
    VariantField {
        variant: u16,
        field: u16,
    },
    ConstantIndex(usize),
    /// An index the call passes: parameter `param`, or its part `part` if it
    /// is a product.
    ParamIndex {
        param: usize,
        part: Option<u16>,
    },
    AnyIndex,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ReturnSource {
    pub result_projection: Vec<ReturnProjectionStep>,
    pub origin: CallableInputOrigin,
    pub projection: Vec<ReturnProjectionStep>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReturnProvenance {
    Fresh,
    Forwarded(Vec<ReturnSource>),
    Unknown,
}

#[salsa::tracked(cycle_initial=func_return_provenance_cycle_initial)]
fn func_return_provenance<'db>(db: &'db dyn HirAnalysisDb, func: Func<'db>) -> ReturnProvenance {
    let (diags, typed_body) = infer_body(db, BodyOwner::func(db, func));
    if !diags.is_empty() {
        return ReturnProvenance::Unknown;
    }
    typed_body.return_provenance_for_func(db, func, &mut FxHashSet::default())
}

fn func_return_provenance_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _func: Func<'db>,
) -> ReturnProvenance {
    ReturnProvenance::Forwarded(Vec::new())
}

/// The receiver, explicit generic arguments and arguments of the deferred
/// method call `expr`: a method call, or a call `f(..)` of a callable value,
/// whose callee is the receiver.
/// A deferred call's receiver, explicit generic arguments and arguments.
type PendingCallParts<'db> = (ExprId, GenericArgListId<'db>, &'db [CallArg<'db>]);

/// Of several candidates, each paired with whether it keeps every open string
/// literal at its default type, those that do, if any.
fn prefer_literal_defaults<T>(mut candidates: Vec<(T, bool)>) -> Vec<T> {
    if candidates.len() > 1 && candidates.iter().any(|(_, keeps_defaults)| *keeps_defaults) {
        candidates.retain(|(_, keeps_defaults)| *keeps_defaults);
    }
    candidates
        .into_iter()
        .map(|(candidate, _)| candidate)
        .collect()
}

fn pending_call_parts<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    env: &TyCheckEnv<'db>,
    expr: ExprId,
) -> Option<PendingCallParts<'db>> {
    match expr.data(db, body) {
        Partial::Present(Expr::MethodCall(receiver, _, generic_args, args)) => {
            Some((*receiver, *generic_args, args.as_slice()))
        }
        Partial::Present(Expr::Call(callee, args)) if env.is_value_call(expr) => {
            Some((*callee, GenericArgListId::none(db), args.as_slice()))
        }
        _ => None,
    }
}

/// The operands of a call-like expression in parameter order: a receiver,
/// including a value call's callee (`value_call`), first.
fn call_like_expr_args(expr: &Expr<'_>, value_call: bool) -> Option<Vec<ExprId>> {
    match expr {
        Expr::Call(callee, args) => Some(
            value_call
                .then_some(*callee)
                .into_iter()
                .chain(args.iter().map(|arg| arg.expr))
                .collect(),
        ),
        Expr::MethodCall(receiver, _, _, args) => {
            let mut call_args = Vec::with_capacity(args.len() + 1);
            call_args.push(*receiver);
            call_args.extend(args.iter().map(|arg| arg.expr));
            Some(call_args)
        }
        Expr::Un(receiver, _) => Some(vec![*receiver]),
        Expr::Bin(receiver, arg, _) | Expr::AugAssign(receiver, arg, _) => {
            Some(vec![*receiver, *arg])
        }
        _ => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, SalsaValue)]
pub enum ValuePathRef<'db> {
    UnitVariant(ResolvedVariant<'db>),
    TypeConst(TyId<'db>),
    /// A static compile-time `Type` value (e.g., `u256`, `Leaf<u256>`, `T`).
    TypeValue(TyId<'db>),
    /// Explicit conversion of a constructor at a reflection or quotation input.
    /// The payload retains the declaration and its original kind.
    ReflectedType(TyId<'db>),
    FunctionItem,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, SalsaValue)]
pub enum TypeConstructArg<'db> {
    Static(TyId<'db>),
    Local(LocalBinding<'db>),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub enum TypeConstructor<'db> {
    Base(TyId<'db>),
    Alias(crate::analysis::ty::ty_lower::TyAlias<'db>),
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub enum TypeConstructLowering<'db> {
    Apply {
        base: TypeConstructor<'db>,
        args: Vec<TypeConstructArg<'db>>,
        formed_types: Vec<TyId<'db>>,
        formed_alias_apps: Vec<crate::analysis::ty::ty_lower::FormedAliasApp<'db>>,
    },
    Tuple,
    Array {
        len: TypeConstructArg<'db>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum CodeRegionIntrinsicKind {
    Offset,
    Len,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ConstIntrinsicKind {
    SizeOf,
    StorageSlots,
}

/// The operation an operator expression on primitive operands performs,
/// which the language defines: no operator trait is called. Its overflow
/// behavior is the arithmetic mode of the body the operator is written in.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum BuiltinOp {
    Unary(UnaryOp),
    Binary(BinaryOp),
}

/// A checked failure exit. A projection of the whole sum is read as
/// a value, while a sum granting its payload passes the grant through.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TryPlan {
    ReadValue,
    GrantPayload,
}

/// A core `Option` or `Result` method called on a sum shape, the optional
/// access a projection grants, which it consumes as `?` does.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum SumShapeOp {
    /// `is_some` or `is_ok` when `payload`, else `is_none` or `is_err`:
    /// whether the shape holds the payload variant.
    Test { payload: bool },
    /// `unwrap`: the payload's access, or a panic, as the method panics.
    Unwrap,
}

#[derive(Debug, Clone, PartialEq, Eq, SalsaValue)]
pub enum SemanticExprLowering<'db> {
    Call {
        callable: Callable<'db>,
    },
    /// `op` on a sum shape receiver. `method` is the core method the call
    /// names; `panic` the core function `unwrap` calls on the empty variant,
    /// `panic` or `panic_unwrap_err` of a `Result`'s error.
    SumShape {
        op: SumShapeOp,
        method: Callable<'db>,
        panic: Option<Callable<'db>>,
    },
    CodeRegionIntrinsic {
        callable: Callable<'db>,
        region_arg: ExprId,
        kind: CodeRegionIntrinsicKind,
    },
    ConstIntrinsic {
        callable: Callable<'db>,
        kind: ConstIntrinsicKind,
    },
}

impl<'db> SemanticExprLowering<'db> {
    /// The callable the expression names: for a sum shape, the core method.
    pub(super) fn callable_mut(&mut self) -> &mut Callable<'db> {
        match self {
            Self::Call { callable }
            | Self::CodeRegionIntrinsic { callable, .. }
            | Self::ConstIntrinsic { callable, .. }
            | Self::SumShape {
                method: callable, ..
            } => callable,
        }
    }

    /// Every callable the expression records.
    pub(super) fn callables_mut(&mut self) -> impl Iterator<Item = &mut Callable<'db>> {
        match self {
            Self::SumShape { method, panic, .. } => [Some(method), panic.as_mut()],
            lowering => [Some(lowering.callable_mut()), None],
        }
        .into_iter()
        .flatten()
    }

    /// The function the expression calls at run time, if any.
    pub fn called(&self) -> Option<&Callable<'db>> {
        match self {
            Self::Call { callable } => Some(callable),
            Self::SumShape { panic, .. } => panic.as_ref(),
            Self::CodeRegionIntrinsic { .. } | Self::ConstIntrinsic { .. } => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum RecordInitLowering<'db> {
    Struct,
    EnumVariant(ResolvedVariant<'db>),
}

impl<'db> TyVisitable<'db> for ValuePathRef<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        match self {
            Self::UnitVariant(variant) => variant.ty.visit_with(visitor),
            Self::TypeConst(ty) | Self::TypeValue(ty) | Self::ReflectedType(ty) => {
                ty.visit_with(visitor)
            }
            Self::FunctionItem => {}
        }
    }
}

impl<'db> TyVisitable<'db> for TypeConstructLowering<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        match self {
            Self::Apply {
                base,
                args,
                formed_types,
                formed_alias_apps,
            } => {
                if let TypeConstructor::Base(ty) = base {
                    ty.visit_with(visitor);
                }
                for arg in args {
                    if let TypeConstructArg::Static(ty) = arg {
                        ty.visit_with(visitor);
                    }
                }
                for ty in formed_types {
                    ty.visit_with(visitor);
                }
                for app in formed_alias_apps {
                    app.visit_with(visitor);
                }
            }
            Self::Tuple => {}
            Self::Array { len } => {
                if let TypeConstructArg::Static(ty) = len {
                    ty.visit_with(visitor);
                }
            }
        }
    }
}

impl<'db> TyFoldable<'db> for TypeConstructLowering<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: crate::analysis::ty::fold::TyFolder<'db>,
    {
        match self {
            Self::Apply {
                base,
                args,
                formed_types,
                formed_alias_apps,
            } => Self::Apply {
                base: match base {
                    TypeConstructor::Base(ty) => TypeConstructor::Base(ty.fold_with(db, folder)),
                    alias => alias,
                },
                args: args
                    .into_iter()
                    .map(|arg| match arg {
                        TypeConstructArg::Static(ty) => {
                            TypeConstructArg::Static(ty.fold_with(db, folder))
                        }
                        TypeConstructArg::Local(binding) => TypeConstructArg::Local(binding),
                    })
                    .collect(),
                formed_types: formed_types
                    .into_iter()
                    .map(|ty| ty.fold_with(db, folder))
                    .collect(),
                formed_alias_apps: formed_alias_apps
                    .into_iter()
                    .map(|app| app.fold_with(db, folder))
                    .collect(),
            },
            Self::Tuple => Self::Tuple,
            Self::Array { len } => Self::Array {
                len: match len {
                    TypeConstructArg::Static(ty) => {
                        TypeConstructArg::Static(ty.fold_with(db, folder))
                    }
                    TypeConstructArg::Local(binding) => TypeConstructArg::Local(binding),
                },
            },
        }
    }
}

impl<'db> TyFoldable<'db> for ValuePathRef<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: crate::analysis::ty::fold::TyFolder<'db>,
    {
        match self {
            Self::UnitVariant(variant) => Self::UnitVariant(ResolvedVariant {
                ty: variant.ty.fold_with(db, folder),
                ..variant
            }),
            // A type-level value path is a symbolic reference into the
            // template owner's generic parameter list. Keep that reference
            // formal: semantic const evaluation applies the instance's
            // substitution explicitly, while runtime lowering needs the
            // original parameter index to select an exact runtime ABI value.
            // Folding it here would retain only the actual value and erase
            // which formal const parameter the expression referenced.
            Self::TypeConst(ty) => Self::TypeConst(ty),
            Self::TypeValue(ty) => Self::TypeValue(ty.fold_with(db, folder)),
            Self::ReflectedType(ty) => Self::ReflectedType(ty.fold_with(db, folder)),
            Self::FunctionItem => Self::FunctionItem,
        }
    }
}

impl<'db> TyVisitable<'db> for SemanticExprLowering<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        match self {
            Self::Call { callable }
            | Self::CodeRegionIntrinsic { callable, .. }
            | Self::ConstIntrinsic { callable, .. } => callable.visit_with(visitor),
            Self::SumShape { method, panic, .. } => {
                method.visit_with(visitor);
                if let Some(panic) = panic {
                    panic.visit_with(visitor);
                }
            }
        }
    }
}

impl<'db> TyFoldable<'db> for SemanticExprLowering<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: crate::analysis::ty::fold::TyFolder<'db>,
    {
        match self {
            Self::Call { callable } => Self::Call {
                callable: callable.fold_with(db, folder),
            },
            Self::CodeRegionIntrinsic {
                callable,
                region_arg,
                kind,
            } => Self::CodeRegionIntrinsic {
                callable: callable.fold_with(db, folder),
                region_arg,
                kind,
            },
            Self::ConstIntrinsic { callable, kind } => Self::ConstIntrinsic {
                callable: callable.fold_with(db, folder),
                kind,
            },
            Self::SumShape { op, method, panic } => Self::SumShape {
                op,
                method: method.fold_with(db, folder),
                panic: panic.map(|panic| panic.fold_with(db, folder)),
            },
        }
    }
}

impl<'db> TyVisitable<'db> for RecordInitLowering<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        if let Self::EnumVariant(variant) = self {
            variant.ty.visit_with(visitor);
        }
    }
}

impl<'db> TyFoldable<'db> for RecordInitLowering<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: crate::analysis::ty::fold::TyFolder<'db>,
    {
        match self {
            Self::Struct => Self::Struct,
            Self::EnumVariant(variant) => Self::EnumVariant(ResolvedVariant {
                ty: variant.ty.fold_with(db, folder),
                ..variant
            }),
        }
    }
}

impl<'db> TyVisitable<'db> for TypedBody<'db> {
    fn visit_with<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        self.tables.assumptions.visit_with(visitor);
        self.visit_body_types(visitor);
    }
}

impl<'db> TypedBody<'db> {
    /// Visits the types the body's expressions, patterns, bindings and
    /// resolutions carry, but not the ambient assumptions the body was
    /// checked under, which are not dependencies of the body itself.
    pub(super) fn visit_body_types<V>(&self, visitor: &mut V)
    where
        V: crate::analysis::ty::visitor::TyVisitor<'db> + ?Sized,
    {
        self.tables.result_ty.visit_with(visitor);
        for (ty, _) in &self.tables.written_target_types {
            ty.visit_with(visitor);
        }
        for ty in self.tables.pat_ty.values().flatten() {
            ty.visit_with(visitor);
        }
        for prop in self.tables.expr_ty.values().flatten() {
            prop.visit_with(visitor);
        }
        for shape in self.tables.yield_shapes.values().flatten() {
            shape.visit_with(visitor);
        }
        for cref in self.tables.const_refs.values().flatten() {
            cref.visit_with(visitor);
        }
        for value_path in self.tables.value_path_refs.values().flatten() {
            value_path.visit_with(visitor);
        }
        for lowering in self.tables.type_construct_lowerings.values() {
            lowering.visit_with(visitor);
        }
        for lowering in self.tables.semantic_expr_lowering.values() {
            lowering.visit_with(visitor);
        }
        for lowering in self.tables.record_init_lowering.values().flatten() {
            lowering.visit_with(visitor);
        }
        for info in self.tables.closure_infos.values().flatten() {
            info.visit_with(visitor);
        }
        for args in self.tables.call_effect_args.values().flatten() {
            args.visit_with(visitor);
        }
        self.tables.param_bindings.visit_with(visitor);
        self.tables.input_bindings.visit_with(visitor);
        for (_, _, product) in &self.tables.param_products {
            product.visit_with(visitor);
        }
        for (_, part) in &self.tables.transport_parts {
            part.visit_with(visitor);
        }
        for binding in self.tables.pat_bindings.values().flatten() {
            binding.visit_with(visitor);
        }
        for place in self.tables.expr_places.values() {
            place.visit_with(visitor);
        }
        self.tables.pattern_store.visit_with(visitor);
        for plan in self.tables.for_loop_plans.values().flatten() {
            plan.visit_with(visitor);
        }
        for (_, ty) in &self.tables.path_applications {
            ty.visit_with(visitor);
        }
    }
}

impl<'db> TyFoldable<'db> for TypedBody<'db> {
    fn super_fold_with<F>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self
    where
        F: crate::analysis::ty::fold::TyFolder<'db>,
    {
        // Folding writes every table, so take the tables, copying them if
        // another `TypedBody` still shares them.
        let mut this = Arc::unwrap_or_clone(self.tables);
        this.result_ty = this.result_ty.fold_with(db, folder);
        for (ty, _) in &mut this.written_target_types {
            *ty = ty.fold_with(db, folder);
        }
        this.signature = this.signature.fold_with(db, folder);
        this.assumptions = this.assumptions.fold_with(db, folder);
        this.pat_ty
            .values_mut()
            .flatten()
            .for_each(|ty| *ty = ty.fold_with(db, folder));
        this.expr_ty
            .values_mut()
            .flatten()
            .for_each(|prop| *prop = prop.clone().fold_with(db, folder));
        this.yield_shapes
            .values_mut()
            .flatten()
            .for_each(|shape| *shape = shape.clone().fold_with(db, folder));
        this.const_refs
            .values_mut()
            .flatten()
            .for_each(|cref| *cref = (*cref).fold_with(db, folder));
        this.value_path_refs
            .values_mut()
            .flatten()
            .for_each(|path| *path = (*path).fold_with(db, folder));
        this.type_construct_lowerings
            .values_mut()
            .for_each(|lowering| *lowering = lowering.clone().fold_with(db, folder));
        this.semantic_expr_lowering
            .values_mut()
            .for_each(|lowering| *lowering = lowering.clone().fold_with(db, folder));
        this.record_init_lowering
            .values_mut()
            .flatten()
            .for_each(|lowering| *lowering = (*lowering).fold_with(db, folder));
        this.closure_infos
            .values_mut()
            .flatten()
            .for_each(|info| *info = info.clone().fold_with(db, folder));
        for args in this.call_effect_args.values_mut().flatten() {
            for arg in args {
                *arg = arg.clone().fold_with(db, folder);
            }
        }
        this.param_bindings
            .iter_mut()
            .for_each(|binding| *binding = binding.fold_with(db, folder));
        this.input_bindings
            .iter_mut()
            .for_each(|binding| *binding = binding.fold_with(db, folder));
        this.param_products
            .iter_mut()
            .for_each(|(_, _, product)| *product = product.clone().fold_with(db, folder));
        this.transport_parts
            .iter_mut()
            .for_each(|(_, part)| *part = part.clone().fold_with(db, folder));
        this.pat_bindings
            .values_mut()
            .flatten()
            .for_each(|binding| *binding = binding.fold_with(db, folder));
        this.pattern_store = this.pattern_store.fold_with(db, folder);
        this.for_loop_plans
            .values_mut()
            .flatten()
            .for_each(|plan| *plan = plan.clone().fold_with(db, folder));
        this.expr_places
            .values_mut()
            .for_each(|place| *place = place.clone().fold_with(db, folder));
        this.path_applications
            .iter_mut()
            .for_each(|(_, ty)| *ty = ty.fold_with(db, folder));
        this.into()
    }
}

impl<'db> From<TypedBodyTables<'db>> for TypedBody<'db> {
    fn from(tables: TypedBodyTables<'db>) -> Self {
        Self {
            tables: Arc::new(tables),
        }
    }
}

impl<'db> TypedBody<'db> {
    pub(crate) fn pending_dependency(&self) -> Option<&str> {
        self.tables.pending_dependency.as_deref()
    }

    pub(crate) fn written_target_types(&self) -> &[(TyId<'db>, DynLazySpan<'db>)] {
        &self.tables.written_target_types
    }

    /// The tables for writing, copied first if another `TypedBody` shares
    /// them.
    fn tables_mut(&mut self) -> &mut TypedBodyTables<'db> {
        Arc::make_mut(&mut self.tables)
    }

    /// Whether `self` and `other` share one allocation of their tables.
    #[cfg(test)]
    pub(crate) fn shares_tables(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.tables, &other.tables)
    }

    /// Replaces the assumptions the body's evidence names with `bound`'s
    /// proofs of them: an instance's own.
    pub(crate) fn bind_evidence(&mut self, db: &'db dyn HirAnalysisDb, bound: EvidenceList<'db>) {
        if bound.entries(db).is_empty() {
            return;
        }
        let tables = self.tables_mut();
        for callable in tables
            .semantic_expr_lowering
            .values_mut()
            .flat_map(SemanticExprLowering::callables_mut)
        {
            callable.bind_evidence(db, bound);
        }
        for plan in tables.for_loop_plans.values_mut().flatten() {
            for call in &mut plan.calls {
                call.callable.bind_evidence(db, bound);
            }
        }
        for const_ref in tables.const_refs.values_mut().flatten() {
            if let ConstRef::TraitConst {
                evidence,
                bound_evidence,
                ..
            } = const_ref
            {
                *evidence = evidence.map(|evidence| evidence.bind(db, bound));
                *bound_evidence =
                    bound_evidence.map(|bound_evidence| bound_evidence.bind(db, bound));
            }
        }
    }

    /// The constrained type applications that resolving the body's paths
    /// passed through, each with the span of the expression or pattern whose
    /// path it is.
    pub(super) fn path_applications(&self) -> &[(DynLazySpan<'db>, TyId<'db>)] {
        &self.tables.path_applications
    }

    pub(super) fn const_dependency_operands(&self) -> &[TyId<'db>] {
        &self.tables.const_dependencies
    }

    pub fn body(&self) -> Option<Body<'db>> {
        self.tables.body
    }

    pub fn result_ty(&self) -> TyId<'db> {
        self.tables.result_ty
    }

    pub(crate) fn smir_lowering_issues(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> Vec<SmirLoweringIssue> {
        let Some(body) = self.tables.body else {
            return Vec::new();
        };

        let mut issues = body
            .exprs(db)
            .iter()
            .filter_map(|(expr, expr_data)| match expr_data {
                Partial::Present(expr_data) => self.expr_smir_lowering_issue(db, expr, expr_data),
                Partial::Absent => Some(SmirLoweringIssue::InvalidExpr(expr)),
            })
            .collect::<Vec<_>>();
        issues.extend(
            body.stmts(db)
                .iter()
                .filter_map(|(stmt, stmt_data)| match stmt_data {
                    Partial::Present(stmt_data) => {
                        self.stmt_smir_lowering_issue(db, stmt, stmt_data)
                    }
                    Partial::Absent => Some(SmirLoweringIssue::InvalidStmt(stmt)),
                }),
        );
        issues.extend(body.conds(db).iter().filter_map(|(cond, cond_data)| {
            matches!(cond_data, Partial::Absent).then_some(SmirLoweringIssue::InvalidCond(cond))
        }));
        // Lowering tests and binds a whole pattern, one no other pattern
        // holds, through its checked form. Checking leaves none for a pattern
        // it rejects, so the body is never lowered.
        let mut sub_pats = FxHashSet::default();
        for (_, pat) in body.pats(db).iter() {
            match pat {
                Partial::Present(Pat::Tuple(pats) | Pat::PathTuple(_, pats)) => {
                    sub_pats.extend(pats.iter().copied())
                }
                Partial::Present(Pat::Record(_, fields)) => {
                    sub_pats.extend(fields.iter().map(|field| field.pat))
                }
                Partial::Present(Pat::Or(lhs, rhs)) => sub_pats.extend([*lhs, *rhs]),
                Partial::Present(Pat::WildCard | Pat::Rest | Pat::Lit(_) | Pat::Path(..))
                | Partial::Absent => {}
            }
        }
        let target = db.compilation_settings().target(db);
        issues.extend(body.pats(db).iter().filter_map(|(pat, pat_data)| {
            let unlowerable_root = !sub_pats.contains(&pat) && self.pattern_root(pat).is_none();
            let out_of_range_int = match pat_data {
                Partial::Present(Pat::Lit(Partial::Present(LitKind::Int(int)))) => {
                    let pat_ty = crate::analysis::place::projectable_place_ty(
                        db,
                        body.scope(),
                        self.pat_ty(db, pat),
                    );
                    pat_ty.as_prim(db).is_some_and(|prim| {
                        prim.is_integral()
                            && !int_literal_fits_prim(target, prim, int.data(db), false)
                    })
                }
                _ => false,
            };
            (unlowerable_root || out_of_range_int).then_some(SmirLoweringIssue::InvalidPat(pat))
        }));
        issues
    }

    #[cfg(test)]
    pub(crate) fn smir_lowering_readiness(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> SmirLoweringReadiness {
        let issues = self.smir_lowering_issues(db);
        if issues.iter().copied().any(SmirLoweringIssue::is_incomplete) {
            SmirLoweringReadiness::IncompletePlan
        } else if issues.is_empty() {
            SmirLoweringReadiness::Ready
        } else {
            SmirLoweringReadiness::BlockedByInvalidProgram
        }
    }

    fn expr_smir_lowering_issue(
        &self,
        db: &'db dyn HirAnalysisDb,
        expr: ExprId,
        expr_data: &Expr<'db>,
    ) -> Option<SmirLoweringIssue> {
        if self.tables.rejected_exprs.contains(&expr) {
            return Some(SmirLoweringIssue::InvalidExpr(expr));
        }
        let expr_ty = self.expr_ty(db, expr);
        let missing_plan = || {
            Some(if expr_ty.has_invalid(db) || expr_ty.has_var(db) {
                SmirLoweringIssue::InvalidExpr(expr)
            } else {
                SmirLoweringIssue::IncompleteExpr(expr)
            })
        };

        match expr_data {
            Expr::Try(_) if self.try_plan(expr).is_none() => missing_plan(),
            Expr::Path(_)
                if expr_ty.has_invalid(db)
                    && self.expr_binding(expr).is_none()
                    && self.expr_const_ref(expr).is_none()
                    && self.expr_code_region_ref(db, expr).is_none()
                    && self.value_path_ref(expr).is_none() =>
            {
                Some(SmirLoweringIssue::InvalidExpr(expr))
            }
            Expr::Call(..) | Expr::MethodCall(..)
                if self.semantic_expr_lowering(expr).is_none() =>
            {
                missing_plan()
            }
            Expr::Call(..) | Expr::MethodCall(..)
                if matches!(
                    self.semantic_expr_lowering(expr),
                    Some(SemanticExprLowering::CodeRegionIntrinsic { region_arg, .. })
                        if {
                            let arg_ty = self.expr_ty(db, *region_arg);
                            arg_ty.has_invalid(db) || arg_ty.has_var(db)
                        }
                ) =>
            {
                Some(SmirLoweringIssue::InvalidExpr(expr))
            }
            // An operator calls an operator method or performs a built-in
            // operation.
            Expr::Bin(_, _, BinOp::Arith(_) | BinOp::Comp(_))
            | Expr::Un(_, UnOp::Minus | UnOp::Not | UnOp::BitNot)
            | Expr::AugAssign(..)
                if !matches!(expr_data, Expr::Bin(_, _, BinOp::Arith(ArithBinOp::Range)))
                    && self.semantic_expr_lowering(expr).is_none()
                    && self.builtin_op(expr).is_none() =>
            {
                missing_plan()
            }
            Expr::UnsupportedMacroCall => Some(SmirLoweringIssue::InvalidExpr(expr)),
            Expr::Assert(_) | Expr::Cast(..) if expr_ty.has_invalid(db) => {
                Some(SmirLoweringIssue::InvalidExpr(expr))
            }
            // A resolved constructor plan can survive a failed contextual
            // unification. Lowering must not use that invalid expression type
            // to resolve record fields or select the aggregate representation.
            Expr::RecordInit(..) if expr_ty.has_invalid(db) || expr_ty.has_var(db) => {
                Some(SmirLoweringIssue::InvalidExpr(expr))
            }
            Expr::RecordInit(..) if self.record_init_lowering(expr).is_none() => missing_plan(),
            Expr::Field(..)
                if self.expr_place(expr).is_none() && self.resolved_field_index(expr).is_none() =>
            {
                missing_plan()
            }
            Expr::Un(
                inner,
                crate::hir_def::expr::UnOp::Mut
                | crate::hir_def::expr::UnOp::MaybeMut
                | crate::hir_def::expr::UnOp::Ref,
            ) if !self.has_lowerable_place(db, *inner)
                && !matches!(self.expr_prop(db, *inner).shape, Some(Shape::Opaque(_))) =>
            {
                missing_plan()
            }
            Expr::Assign(dst, _)
                if self.semantic_expr_lowering(*dst).is_none()
                    && !self.has_lowerable_place(db, *dst) =>
            {
                Some(self.missing_place_issue(db, expr, *dst))
            }
            Expr::AugAssign(dst, _, _)
                if (self.semantic_expr_lowering(expr).is_none()
                    || self.assigns_operator_result(expr))
                    && !self.has_lowerable_place(db, *dst) =>
            {
                Some(self.missing_place_issue(db, expr, *dst))
            }
            Expr::Match(_, Partial::Absent) => Some(SmirLoweringIssue::InvalidExpr(expr)),
            _ => None,
        }
    }

    fn stmt_smir_lowering_issue(
        &self,
        db: &'db dyn HirAnalysisDb,
        stmt: StmtId,
        stmt_data: &Stmt<'db>,
    ) -> Option<SmirLoweringIssue> {
        if self.tables.rejected_stmts.contains(&stmt) {
            return Some(SmirLoweringIssue::InvalidStmt(stmt));
        }
        match stmt_data {
            Stmt::For(pat, expr, ..) if self.for_loop_plan(stmt).is_none() => {
                let iterable_ty = self.expr_ty(db, *expr);
                Some(
                    if iterable_ty.has_invalid(db)
                        || iterable_ty.has_var(db)
                        || self.pat_ty(db, *pat).has_invalid(db)
                    {
                        SmirLoweringIssue::InvalidStmt(stmt)
                    } else {
                        SmirLoweringIssue::IncompleteStmt(stmt)
                    },
                )
            }
            _ => None,
        }
    }

    /// Pointer rvalues are evaluated once before lowering their target place.
    fn has_lowerable_place(&self, db: &'db dyn HirAnalysisDb, expr: ExprId) -> bool {
        self.expr_place(expr).is_some()
            || self.tables.body.is_some_and(|body| {
                is_pointer_place_expr(db, body, expr, &mut |expr| self.expr_ty(db, expr))
                    || is_grant_place_expr(db, body, expr, &|expr| {
                        self.expr_prop(db, expr).access().is_some()
                    })
            })
    }

    fn missing_place_issue(
        &self,
        db: &'db dyn HirAnalysisDb,
        expr: ExprId,
        place: ExprId,
    ) -> SmirLoweringIssue {
        if self.missing_place_is_explained_by_invalid_program(db, place) {
            SmirLoweringIssue::InvalidExpr(expr)
        } else {
            SmirLoweringIssue::IncompleteExpr(expr)
        }
    }

    fn missing_place_is_explained_by_invalid_program(
        &self,
        db: &'db dyn HirAnalysisDb,
        expr: ExprId,
    ) -> bool {
        let Some(body) = self.tables.body else {
            return false;
        };
        let Partial::Present(expr_data) = expr.data(db, body) else {
            return true;
        };
        if self.expr_ty(db, expr).has_invalid(db) {
            return true;
        }
        match expr_data {
            Expr::Path(..) => self.expr_binding(expr).is_none(),
            Expr::Field(base, field) => {
                field.to_opt().is_none()
                    || self.missing_place_is_explained_by_invalid_program(db, *base)
            }
            Expr::Bin(base, _, crate::hir_def::BinOp::Index) => {
                self.semantic_expr_lowering(expr).is_some()
                    || self.missing_place_is_explained_by_invalid_program(db, *base)
            }
            _ => true,
        }
    }

    pub fn assumptions(&self) -> PredicateListId<'db> {
        self.tables.assumptions
    }

    /// The assumptions the body's owner declares, in the order the body's
    /// evidence numbers them: a prefix of `assumptions`, which a closure in
    /// the body extends with its own. An instance receives proofs of these.
    pub fn signature(&self) -> PredicateListId<'db> {
        self.tables.signature
    }

    pub fn expr_ty(&self, db: &'db dyn HirAnalysisDb, expr: ExprId) -> TyId<'db> {
        self.expr_prop(db, expr).ty
    }

    pub fn expr_prop(&self, db: &'db dyn HirAnalysisDb, expr: ExprId) -> ExprProp<'db> {
        self.tables
            .expr_ty
            .get(expr)
            .cloned()
            .flatten()
            .unwrap_or_else(|| ExprProp::invalid(db))
    }

    /// The part of the projection's return shape the yield site `expr`
    /// grants.
    pub fn yield_shape(&self, expr: ExprId) -> Option<&Shape<'db>> {
        self.tables.yield_shapes[expr].as_ref()
    }

    pub(crate) fn try_plan(&self, expr: ExprId) -> Option<TryPlan> {
        self.tables.try_plans[expr]
    }

    /// Whether the index expression `expr` names an entry of a collection
    /// whose elements are places (`core::ops::StateIndex`), a path step.
    pub fn is_place_entry(&self, expr: ExprId) -> bool {
        self.tables.place_entries.contains(&expr)
    }

    /// Whether `expr` has type `!` and its recorded type, [`Self::expr_ty`],
    /// is the type its context expects.
    pub fn is_never_coerced(&self, expr: ExprId) -> bool {
        self.tables.never_coercions.contains(&expr)
    }

    pub fn builtin_op(&self, expr: ExprId) -> Option<BuiltinOp> {
        self.tables.builtin_ops.get(&expr).copied()
    }

    /// Whether the compound assignment `expr`, `x op= y`, assigns the result
    /// of its operator method, `x = x.wrapping_add(y)`, reading and writing
    /// the place once, rather than calling an `*Assign` method.
    pub fn assigns_operator_result(&self, expr: ExprId) -> bool {
        self.tables.operator_assigns.contains(&expr)
    }

    /// Whether `expr` is a place a pattern is matched against: its bindings
    /// take their components where they lie.
    pub fn is_matched_place(&self, expr: ExprId) -> bool {
        self.tables.matched_places.contains(&expr)
    }

    /// Whether the matched place `expr` has no `ref` or `mut` binding, so
    /// its tests read its value rather than open an access to it.
    pub fn is_inspected_place(&self, expr: ExprId) -> bool {
        self.tables.inspected_places.contains(&expr)
    }

    /// Whether the tuple `expr` is an unsafe split: one session granting
    /// each of its components, disjoint by the `unsafe` block's promise.
    pub fn is_unsafe_split(&self, expr: ExprId) -> bool {
        self.tables.unsafe_splits.contains(&expr)
    }

    /// Whether the tuple `expr` is passed to a product parameter, each of its
    /// elements as a part.
    pub fn is_product_arg(&self, expr: ExprId) -> bool {
        self.tables.product_args.contains(&expr)
    }

    /// The receiver of the call `expr`: a method call's receiver, or the
    /// callee of a call `f(..)` of a callable value, which runs a callable
    /// callable trait's method on it.
    pub fn call_receiver(&self, db: &'db dyn HirAnalysisDb, expr: ExprId) -> Option<ExprId> {
        match expr.data(db, self.body()?) {
            Partial::Present(Expr::MethodCall(receiver, ..)) => Some(*receiver),
            Partial::Present(Expr::Call(callee, _)) if self.tables.value_calls.contains(&expr) => {
                Some(*callee)
            }
            _ => None,
        }
    }

    /// Whether the function's own authority covers the resources the `with`
    /// value `expr` names: its place lies in an effect provider, or a
    /// provider in scope holds each static slot handle it holds.
    pub fn provider_covered(&self, expr: ExprId) -> bool {
        self.tables.covered_providers.contains(&expr)
    }

    /// All const references registered in this body, in arbitrary order.
    pub fn const_refs(&self) -> impl Iterator<Item = ConstRef<'db>> + '_ {
        self.tables.const_refs.values().flatten().copied()
    }

    pub fn expr_const_ref(&self, expr: ExprId) -> Option<ConstRef<'db>> {
        self.tables.const_refs[expr]
    }

    pub fn value_path_ref(&self, expr: ExprId) -> Option<ValuePathRef<'db>> {
        self.tables.value_path_refs[expr]
    }

    pub fn type_construct_lowering(&self, expr: ExprId) -> Option<&TypeConstructLowering<'db>> {
        self.tables.type_construct_lowerings.get(&expr)
    }

    pub fn expr_code_region_ref(
        &self,
        db: &'db dyn HirAnalysisDb,
        expr: ExprId,
    ) -> Option<SemanticCodeRegionRef<'db>> {
        self.expr_binding(expr)
            .and_then(|binding| manual_contract_root_ref_from_ty(db, self.binding_ty(db, binding)))
            .or_else(|| manual_contract_root_ref_from_ty(db, self.expr_ty(db, expr)))
    }

    pub fn semantic_expr_lowering(&self, expr: ExprId) -> Option<&SemanticExprLowering<'db>> {
        self.tables.semantic_expr_lowering.get(&expr)
    }

    pub fn record_init_lowering(&self, expr: ExprId) -> Option<RecordInitLowering<'db>> {
        self.tables.record_init_lowering[expr]
    }

    pub fn closure_info(&self, expr: ExprId) -> Option<&ClosureInfo<'db>> {
        self.tables.closure_infos[expr].as_ref()
    }

    /// This (parent) typed body viewed as the body of `closure` called with
    /// a `receiver` environment: its parameters are the environment and the
    /// closure's parameters, and its result is the closure's. A closure's
    /// body is checked inline in its parent's, so every other table is
    /// shared.
    pub(crate) fn for_closure(
        &self,
        db: &'db dyn HirAnalysisDb,
        closure: ClosureTy<'db>,
        receiver: FuncParamMode,
    ) -> Self {
        let params = self
            .closure_info(closure.def(db).expr)
            .map(|info| info.params.clone())
            .unwrap_or_default();
        let mut body = self.clone();
        let tables = body.tables_mut();
        tables.result_ty = closure.ret_ty(db);
        tables.return_borrow_provider = None;
        tables.param_bindings = iter::once(LocalBinding::closure_env(db, closure, receiver))
            .chain(params)
            .collect();
        // A product parameter's inputs are its parts.
        let (products, parts) = (&tables.param_products, &tables.transport_parts);
        tables.input_bindings = tables
            .param_bindings
            .iter()
            .flat_map(
                |binding| match (binding, env::param_product(products, parts, binding)) {
                    (&LocalBinding::Param { site, idx, .. }, Some(product)) => {
                        env::product_inputs(db, site, idx, product).collect()
                    }
                    _ => vec![*binding],
                },
            )
            .collect();
        body
    }

    pub fn resolved_field_index(&self, expr: ExprId) -> Option<u16> {
        self.tables.resolved_field_index[expr]
    }

    // Final typed pattern/binding view. This can intentionally differ from
    // validated-pattern match types when destructuring borrowed carriers.
    pub fn pat_ty(&self, db: &'db dyn HirAnalysisDb, pat: PatId) -> TyId<'db> {
        self.tables
            .pat_ty
            .get(pat)
            .copied()
            .flatten()
            .unwrap_or_else(|| TyId::invalid(db, InvalidCause::Other))
    }

    pub(crate) fn associated_receiver_denied(
        &self,
        db: &'db dyn HirAnalysisDb,
        expr: ExprId,
        scope: ScopeId<'db>,
        assumptions: PredicateListId<'db>,
    ) -> bool {
        let (def, args) = if let Some(call) = self.callable_expr(expr) {
            (call.callable_def, call.generic_args())
        } else {
            let (base, args) = self.expr_ty(db, expr).decompose_ty_app(db);
            let TyData::TyBase(TyBase::Func(def)) = base.data(db) else {
                return false;
            };
            (*def, args)
        };
        let CallableDef::Func(func) = def else {
            return false;
        };
        let Some(receiver) = func.expected_self_ty(db) else {
            return false;
        };
        let ty =
            crate::analysis::ty::binder::Binder::bind(func.into(), receiver).instantiate(db, args);
        normalize_ty(db, ty, scope, assumptions).contains_denied_primitive(db, Some(scope))
    }

    pub fn callable_expr(&self, expr: ExprId) -> Option<&Callable<'db>> {
        match self.semantic_expr_lowering(expr)? {
            SemanticExprLowering::Call { callable }
            | SemanticExprLowering::CodeRegionIntrinsic { callable, .. }
            | SemanticExprLowering::ConstIntrinsic { callable, .. }
            | SemanticExprLowering::SumShape {
                method: callable, ..
            } => Some(callable),
        }
    }

    pub fn code_region_ref(
        &self,
        db: &'db dyn HirAnalysisDb,
        expr: ExprId,
    ) -> Option<SemanticCodeRegionRef<'db>> {
        match self.semantic_expr_lowering(expr)? {
            SemanticExprLowering::CodeRegionIntrinsic { region_arg, .. } => {
                self.expr_code_region_ref(db, *region_arg)
            }
            SemanticExprLowering::Call { .. }
            | SemanticExprLowering::ConstIntrinsic { .. }
            | SemanticExprLowering::SumShape { .. } => None,
        }
    }

    pub fn call_effect_args(&self, call_expr: ExprId) -> Option<&[ResolvedEffectArg<'db>]> {
        self.tables.call_effect_args[call_expr].as_deref()
    }

    pub fn return_borrow_provider(&self) -> Option<AddressSpace> {
        self.tables.return_borrow_provider
    }

    /// Get the binding for a function parameter by index.
    pub fn param_binding(&self, idx: usize) -> Option<LocalBinding<'db>> {
        self.tables.param_bindings.get(idx).copied()
    }

    /// The inputs a call passes the body, in order: each parameter, or each
    /// part of a product parameter.
    pub fn input_bindings(&self) -> &[LocalBinding<'db>] {
        &self.tables.input_bindings
    }

    /// The body of an instance whose opaque parameters' shapes are known, as
    /// `normalize` makes them: each takes the inputs its shape lists, as does
    /// a product with an opaque part.
    pub(crate) fn with_known_params(
        mut self,
        db: &'db dyn HirAnalysisDb,
        mut normalize: impl FnMut(Shape<'db>) -> Shape<'db>,
    ) -> Self {
        // An opaque part is one input, a value of the shape at its mode.
        let known: Vec<_> = self
            .tables
            .param_products
            .iter()
            .map(|(_, _, product)| {
                product
                    .leaves(db)
                    .iter()
                    .any(|(access, ty)| access.is_none() && ty.as_shape_value(db).is_some())
                    .then(|| normalize(product.clone()))
                    .filter(|known| known != product)
            })
            .collect();
        // The tables stay shared unless a shape changes.
        if known.iter().all(Option::is_none) {
            return self;
        }
        let tables = self.tables_mut();
        for ((site, idx, product), known) in tables.param_products.iter_mut().zip(known) {
            let Some(known) = known else {
                continue;
            };
            let part_of = |input: &LocalBinding<'db>| {
                matches!(*input, LocalBinding::ParamPart { site: part_site, idx: part_idx, .. }
                    if part_site == *site && part_idx == *idx)
            };
            if let Some(start) = tables.input_bindings.iter().position(part_of) {
                let end = start
                    + tables.input_bindings[start..]
                        .iter()
                        .take_while(|input| part_of(input))
                        .count();
                let inputs: Vec<_> = env::product_inputs(db, *site, *idx, &known).collect();
                tables.input_bindings.splice(start..end, inputs);
            }
            *product = known;
        }
        self
    }

    /// The body of an instance of `func` whose spread, its parameter
    /// `spread`, lists `listed`: a call passes those parameters last, each
    /// as an input of its own, or a product's parts.
    pub(crate) fn with_spread_inputs(
        mut self,
        db: &'db dyn HirAnalysisDb,
        func: Func<'db>,
        spread: usize,
        listed: Vec<Shape<'db>>,
    ) -> Self {
        let site = ParamSite::Func(func);
        for (idx, shape) in (spread..).zip(listed) {
            let inputs = &mut self.tables_mut().input_bindings;
            match shape.param_mode() {
                Some(mode) => inputs.push(LocalBinding::Param {
                    site,
                    idx,
                    mode,
                    ty: shape.erased_ty(db),
                    is_mut: false,
                }),
                None => inputs.extend(env::product_inputs(db, site, idx, &shape)),
            }
        }
        self
    }

    /// The position of `binding` among the body's inputs.
    pub fn input_index(&self, binding: LocalBinding<'db>) -> Option<usize> {
        self.tables
            .input_bindings
            .iter()
            .position(|input| *input == binding)
    }

    /// The input a return forwarding parameter `param`'s place at
    /// `projection` reads, and the steps it takes from that input's place: a
    /// product parameter's leading field steps select its part.
    pub fn return_source_input<'a>(
        &self,
        param: usize,
        projection: &'a [ReturnProjectionStep],
    ) -> Option<(usize, &'a [ReturnProjectionStep])> {
        let binding = self.param_binding(param)?;
        let Some(mut shape) = self.param_product(binding) else {
            return Some((self.input_index(binding)?, projection));
        };
        let mut part = 0;
        let mut steps = projection;
        while let Shape::Tuple(elems) = shape {
            let (ReturnProjectionStep::Field(field), rest) = steps.split_first()? else {
                return None;
            };
            let field = usize::from(*field);
            part += elems[..field.min(elems.len())]
                .iter()
                .map(Shape::leaf_count)
                .sum::<usize>();
            shape = elems.get(field)?;
            steps = rest;
        }
        Some((
            self.param_input_index(param, Some(u16::try_from(part).ok()?))?,
            steps,
        ))
    }

    /// The position among the body's inputs of parameter `param`, or of its
    /// part `part` if it is a product.
    pub fn param_input_index(&self, param: usize, part: Option<u16>) -> Option<usize> {
        let Some(part) = part else {
            return self.input_index(self.param_binding(param)?);
        };
        self.tables.input_bindings.iter().position(|input| {
            matches!(input, LocalBinding::ParamPart { idx, part: leaf, .. }
                if *idx == param && *leaf == part)
        })
    }

    /// The shape of `binding` if it is a product parameter's, the product
    /// the body destructures, or an opaque part of one bound whole.
    pub fn param_product(&self, binding: LocalBinding<'db>) -> Option<&Shape<'db>> {
        env::param_product(
            &self.tables.param_products,
            &self.tables.transport_parts,
            &binding,
        )
    }

    /// Get the binding for a local variable by its pattern.
    pub fn pat_binding(&self, pat: PatId) -> Option<LocalBinding<'db>> {
        self.tables.pat_bindings[pat]
    }

    /// Get how this local binding is captured by its source pattern destructuring.
    pub fn pat_binding_mode(&self, pat: PatId) -> Option<PatBindingMode> {
        self.tables.pat_binding_modes[pat]
    }

    /// How `binding` refers to its value.
    pub fn binding_access(&self, binding: LocalBinding<'db>) -> Option<BindingAccess> {
        env::binding_access(&binding, |pat| self.pat_binding_mode(pat))
    }

    /// Whether a place rooted in `binding` carries effect authority.
    pub fn binding_has_authority(&self, binding: LocalBinding<'db>) -> bool {
        env::binding_has_authority(&binding, |pat| self.pat_binding_mode(pat))
    }

    /// The semantic-IR type of `binding`: an access binding or a view or
    /// `mut` parameter is a carrier of its place.
    pub fn binding_carrier_ty(
        &self,
        db: &'db dyn HirAnalysisDb,
        binding: LocalBinding<'db>,
    ) -> TyId<'db> {
        if let Some(product) = self.param_product(binding) {
            return product.carrier_ty(db);
        }
        let ty = self.binding_ty(db, binding);
        // A value of an opaque shape is carried by the shape's carrier.
        if let Some(shape) = ty.as_shape_value(db) {
            return Shape::Opaque(shape).carrier_ty(db);
        }
        match self.binding_access(binding) {
            None => ty,
            Some(BindingAccess::View) => TyId::view_of(db, ty),
            Some(BindingAccess::Ref) => TyId::borrow_ref_of(db, ty),
            Some(BindingAccess::Mut) => TyId::borrow_mut_of(db, ty),
        }
    }

    pub fn binding_ty(&self, db: &'db dyn HirAnalysisDb, binding: LocalBinding<'db>) -> TyId<'db> {
        match binding {
            LocalBinding::Local { pat, .. } => self.pat_ty(db, pat),
            LocalBinding::Param { ty, .. } | LocalBinding::ParamPart { ty, .. } => ty,
            LocalBinding::EffectParam { site, idx, .. } => {
                crate::core::semantic::EffectEnvView::new(site)
                    .visible_effect_binding_ty(db, idx)
                    .unwrap_or_else(|| TyId::invalid(db, InvalidCause::Other))
            }
        }
    }

    pub fn path_expr_read_semantics(&self, expr: ExprId) -> Option<PathReadSemantics> {
        self.tables.expr_ty[expr]
            .as_ref()
            .and_then(|prop| prop.path_read_semantics)
    }

    pub fn path_expr_reuses_local(&self, expr: ExprId) -> bool {
        matches!(
            self.path_expr_read_semantics(expr),
            Some(PathReadSemantics::ReuseLocal)
        )
    }

    pub fn pattern_store(&self) -> &PatternStore<'db> {
        &self.tables.pattern_store
    }

    pub fn pattern_status(&self, pat: PatId) -> PatternAnalysisStatus {
        self.tables.pattern_status[pat]
    }

    pub fn pattern_root(&self, pat: PatId) -> Option<ValidatedPatId> {
        self.pattern_status(pat).ready_root()
    }

    /// The Collection protocol plan of a for-loop statement.
    pub fn for_loop_plan(&self, stmt: StmtId) -> Option<&ForLoopPlan<'db>> {
        self.tables.for_loop_plans[stmt].as_ref()
    }

    pub fn binding_source(
        &self,
        db: &'db dyn HirAnalysisDb,
        binding: LocalBinding<'db>,
    ) -> Option<BindingSource> {
        let LocalBinding::Local { pat, .. } = binding else {
            return None;
        };
        let body = self.body()?;

        for (_, stmt) in body.stmts(db).iter() {
            if let Partial::Present(crate::hir_def::Stmt::Let(stmt_pat, _, Some(init_expr), _)) =
                stmt
                && let Some(projection) = self.binding_projection_in_pat(*stmt_pat, pat)
            {
                return Some(BindingSource {
                    init_expr: *init_expr,
                    projection,
                });
            }
        }

        None
    }

    fn binding_projection_in_pat(
        &self,
        pat: PatId,
        binding_pat: PatId,
    ) -> Option<Vec<ReturnProjectionStep>> {
        self.binding_projection_in_validated_pat(self.pattern_root(pat)?, binding_pat)
    }

    fn binding_projection_in_validated_pat(
        &self,
        pat: ValidatedPatId,
        binding_pat: PatId,
    ) -> Option<Vec<ReturnProjectionStep>> {
        match self.tables.pattern_store.node(pat).kind() {
            ValidatedPatKind::Wildcard { binding } => binding
                .filter(|binding| binding.representative_pat == binding_pat)
                .map(|_| Vec::new()),
            ValidatedPatKind::Constructor { ctor, fields } => {
                fields.iter().enumerate().find_map(|(field_idx, child)| {
                    let suffix = self.binding_projection_in_validated_pat(*child, binding_pat)?;
                    let field = u16::try_from(field_idx).ok()?;
                    let step = match ctor {
                        ConstructorKind::Variant(variant, _) => {
                            ReturnProjectionStep::VariantField {
                                variant: variant.idx,
                                field,
                            }
                        }
                        ConstructorKind::Type(_) => ReturnProjectionStep::Field(field),
                        ConstructorKind::Literal(_, _) => return None,
                    };
                    let mut path = Vec::with_capacity(suffix.len() + 1);
                    path.push(step);
                    path.extend(suffix);
                    Some(path)
                })
            }
            ValidatedPatKind::Or(pats) => {
                let mut paths = pats
                    .iter()
                    .filter_map(|pat| self.binding_projection_in_validated_pat(*pat, binding_pat))
                    .collect::<Vec<_>>();
                let first = paths.pop()?;
                paths.into_iter().all(|path| path == first).then_some(first)
            }
        }
    }

    pub fn return_provenance(&self, db: &'db dyn HirAnalysisDb) -> ReturnProvenance {
        let Some(body) = self.body() else {
            return ReturnProvenance::Unknown;
        };
        let Some(func) = body.containing_func(db) else {
            return ReturnProvenance::Unknown;
        };
        match func_return_provenance(db, func) {
            ReturnProvenance::Forwarded(sources) if sources.is_empty() => ReturnProvenance::Fresh,
            provenance => provenance.clone(),
        }
    }

    pub fn forwarded_return_sources(&self, db: &'db dyn HirAnalysisDb) -> Vec<ReturnSource> {
        let Some(body) = self.body() else {
            return Vec::new();
        };
        let Some(func) = body.containing_func(db) else {
            return Vec::new();
        };
        self.collect_return_sources_for_func(db, func, &mut FxHashSet::default())
            .map(|(sources, _)| sources)
            .unwrap_or_default()
    }

    fn return_provenance_for_func(
        &self,
        db: &'db dyn HirAnalysisDb,
        func: Func<'db>,
        seen: &mut FxHashSet<Func<'db>>,
    ) -> ReturnProvenance {
        let Some((sources, saw_non_param)) = self.collect_return_sources_for_func(db, func, seen)
        else {
            return ReturnProvenance::Unknown;
        };
        if !saw_non_param {
            ReturnProvenance::Forwarded(sources)
        } else {
            ReturnProvenance::Fresh
        }
    }

    fn collect_return_sources_for_func(
        &self,
        db: &'db dyn HirAnalysisDb,
        func: Func<'db>,
        seen: &mut FxHashSet<Func<'db>>,
    ) -> Option<(Vec<ReturnSource>, bool)> {
        if !seen.insert(func) {
            return None;
        }

        let (diags, typed_body) = infer_body(db, BodyOwner::func(db, func));
        if !diags.is_empty() {
            seen.remove(&func);
            return None;
        }
        let Some(body) = typed_body.body() else {
            seen.remove(&func);
            return None;
        };
        let Some(func_body) = func.body(db) else {
            seen.remove(&func);
            return None;
        };
        let root_expr = func_body.expr(db);
        let mut out = FxHashSet::default();
        let mut saw_non_param = false;
        typed_body.collect_explicit_return_param_sources_in_expr(
            db,
            body,
            root_expr,
            &mut out,
            &mut saw_non_param,
            seen,
        );
        typed_body.collect_implicit_return_param_sources_from_expr(
            db,
            body,
            root_expr,
            &mut out,
            &mut saw_non_param,
            seen,
        );
        let mut sources = out.into_iter().collect::<Vec<_>>();
        sources.sort_unstable();
        seen.remove(&func);
        Some((sources, saw_non_param))
    }

    fn forwarded_return_param_sources_from_expr(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expr: ExprId,
        seen: &mut FxHashSet<Func<'db>>,
        visited_locals: &mut FxHashSet<PatId>,
    ) -> Option<Vec<ReturnSource>> {
        let Partial::Present(expr_data) = expr.data(db, body) else {
            return None;
        };

        if let Some(SemanticExprLowering::Call { callable }) = self.semantic_expr_lowering(expr) {
            let args = call_like_expr_args(expr_data, self.tables.value_calls.contains(&expr))?;
            // Constructors build an aggregate: `Some(variant)` for tuple
            // variants, `None` for tuple structs.
            let ctor_variant = match callable.callable_def() {
                CallableDef::VariantCtor(variant) => Some(Some(variant.idx)),
                CallableDef::StructCtor(_) => Some(None),
                _ => None,
            };
            if let Some(variant) = ctor_variant {
                let mut sources = Vec::new();
                for (field, arg) in args.into_iter().enumerate() {
                    let Some(mut field_sources) = self.forwarded_return_param_sources_from_expr(
                        db,
                        body,
                        arg,
                        seen,
                        visited_locals,
                    ) else {
                        continue;
                    };
                    let field = u16::try_from(field).ok()?;
                    let projection = variant
                        .map_or(ReturnProjectionStep::Field(field), |variant| {
                            ReturnProjectionStep::VariantField { variant, field }
                        });
                    prefix_return_sources(&mut field_sources, &[projection]);
                    sources.extend(field_sources);
                }
                return (!sources.is_empty()).then_some(sources);
            }
            return self.forwarded_return_param_sources_from_call(
                db,
                body,
                expr,
                &args,
                seen,
                visited_locals,
            );
        }

        if (!matches!(expr_data, Expr::Path(_))
            || matches!(
                self.path_expr_read_semantics(expr),
                Some(PathReadSemantics::ReuseLocal | PathReadSemantics::ForwardInterface)
            )
            || {
                let ty = self.expr_ty(db, expr);
                ty.has_param(db) || ty.has_var(db)
            })
            && let Some(place) = self.expr_place(expr).cloned()
            && let Some(sources) =
                self.forwarded_return_sources_from_place(db, body, &place, seen, visited_locals)
        {
            return Some(sources);
        }

        match expr_data {
            Expr::Block(stmts, _) => {
                let tail = stmts.last()?;
                match tail.data(db, body) {
                    Partial::Present(crate::hir_def::Stmt::Expr(tail_expr)) => self
                        .forwarded_return_param_sources_from_expr(
                            db,
                            body,
                            *tail_expr,
                            seen,
                            visited_locals,
                        ),
                    Partial::Present(crate::hir_def::Stmt::Return(Some(return_expr))) => self
                        .forwarded_return_param_sources_from_expr(
                            db,
                            body,
                            *return_expr,
                            seen,
                            visited_locals,
                        ),
                    _ => None,
                }
            }
            Expr::If(_, then_expr, else_expr) => merge_forwarded_param_sets(
                self.forwarded_return_param_sources_from_expr(
                    db,
                    body,
                    *then_expr,
                    seen,
                    visited_locals,
                ),
                else_expr.and_then(|else_expr| {
                    self.forwarded_return_param_sources_from_expr(
                        db,
                        body,
                        else_expr,
                        seen,
                        visited_locals,
                    )
                }),
            ),
            Expr::Match(_, arms) => {
                let Partial::Present(arms) = arms else {
                    return None;
                };
                let mut merged = FxHashSet::default();
                for arm in arms {
                    for idx in self.forwarded_return_param_sources_from_expr(
                        db,
                        body,
                        arm.body,
                        seen,
                        visited_locals,
                    )? {
                        merged.insert(idx);
                    }
                }
                let mut out = merged.into_iter().collect::<Vec<_>>();
                out.sort_unstable();
                Some(out)
            }
            Expr::With(_, with_body) => self.forwarded_return_param_sources_from_expr(
                db,
                body,
                *with_body,
                seen,
                visited_locals,
            ),
            Expr::Un(
                inner,
                crate::hir_def::UnOp::Mut
                | crate::hir_def::UnOp::MaybeMut
                | crate::hir_def::UnOp::Ref,
            ) => self.forwarded_return_param_sources_from_expr(
                db,
                body,
                *inner,
                seen,
                visited_locals,
            ),
            Expr::RecordInit(_, fields) => {
                let (record_like, variant) = match self.record_init_lowering(expr)? {
                    RecordInitLowering::Struct => (RecordLike::Type(self.expr_ty(db, expr)), None),
                    RecordInitLowering::EnumVariant(variant) => {
                        (RecordLike::from_variant(variant), Some(variant.variant.idx))
                    }
                };
                let mut sources = Vec::new();
                for field in fields {
                    let label = field.label_eagerly(db, body)?;
                    let field_idx = record_like.record_field_idx(db, label)?;
                    let field_idx = u16::try_from(field_idx).ok()?;
                    let Some(mut field_sources) = self.forwarded_return_param_sources_from_expr(
                        db,
                        body,
                        field.expr,
                        seen,
                        visited_locals,
                    ) else {
                        continue;
                    };
                    let projection =
                        variant.map_or(ReturnProjectionStep::Field(field_idx), |variant| {
                            ReturnProjectionStep::VariantField {
                                variant,
                                field: field_idx,
                            }
                        });
                    prefix_return_sources(&mut field_sources, &[projection]);
                    sources.extend(field_sources);
                }
                (!sources.is_empty()).then_some(sources)
            }
            Expr::Tuple(items) | Expr::Array(items) => {
                let is_array = matches!(expr_data, Expr::Array(_));
                let mut sources = Vec::new();
                for (idx, item) in items.iter().copied().enumerate() {
                    let Some(mut item_sources) = self.forwarded_return_param_sources_from_expr(
                        db,
                        body,
                        item,
                        seen,
                        visited_locals,
                    ) else {
                        continue;
                    };
                    let projection = if is_array {
                        ReturnProjectionStep::ConstantIndex(idx)
                    } else {
                        ReturnProjectionStep::Field(u16::try_from(idx).ok()?)
                    };
                    prefix_return_sources(&mut item_sources, &[projection]);
                    sources.extend(item_sources);
                }
                (!sources.is_empty()).then_some(sources)
            }
            Expr::ArrayRep(value, _) => {
                let mut sources = self.forwarded_return_param_sources_from_expr(
                    db,
                    body,
                    *value,
                    seen,
                    visited_locals,
                )?;
                prefix_return_sources(&mut sources, &[ReturnProjectionStep::AnyIndex]);
                Some(sources)
            }
            Expr::Path(_) => None,
            Expr::Call(..) | Expr::MethodCall(..) => None,
            _ => None,
        }
    }

    fn forwarded_return_param_sources_from_call(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expr: ExprId,
        call_args: &[ExprId],
        seen: &mut FxHashSet<Func<'db>>,
        visited_locals: &mut FxHashSet<PatId>,
    ) -> Option<Vec<ReturnSource>> {
        let callable = self.callable_expr(expr)?;
        let CallableDef::Func(mut func) = callable.callable_def() else {
            return None;
        };
        if let Some(method) = callable.selected_method(
            db,
            TraitSolveCx::new(db, body.scope()).with_assumptions(self.assumptions()),
        ) && let Some(body_func) = method.body()
        {
            func = body_func;
        }
        let callee_sources = self.forwarded_return_param_sources_from_callable(db, func)?;
        let mut merged = FxHashSet::default();
        for callee_source in callee_sources {
            let sources = match callee_source.origin {
                CallableInputOrigin::Receiver => self.forwarded_return_param_sources_from_expr(
                    db,
                    body,
                    *call_args.first()?,
                    seen,
                    visited_locals,
                ),
                CallableInputOrigin::ValueParam(param_idx) => self
                    .forwarded_return_param_sources_from_expr(
                        db,
                        body,
                        *call_args.get(param_idx)?,
                        seen,
                        visited_locals,
                    ),
                CallableInputOrigin::Effect(effect_idx) => {
                    // The callee's body numbers the components of its rows; the
                    // call names them by path.
                    let component = func_row_components(db, func, BodyOwner::func(db, func).mode())
                        .iter()
                        .find(|component| component.requirement.binding_idx as usize == effect_idx)
                        .map(|component| &component.path);
                    let effect_args = self.call_effect_args(expr)?;
                    let effect_arg = effect_args.iter().find(|arg| match &arg.target {
                        EffectArgTarget::Declared(idx) => *idx as usize == effect_idx,
                        EffectArgTarget::Component { path, .. } => component == Some(path),
                        EffectArgTarget::Forwarded { .. } => false,
                    })?;
                    match effect_arg.arg {
                        EffectArg::With(value) => match self.expr_place(value) {
                            Some(place) => self.forwarded_return_sources_from_place(
                                db,
                                body,
                                place,
                                seen,
                                visited_locals,
                            ),
                            None => self.forwarded_return_param_sources_from_expr(
                                db,
                                body,
                                value,
                                seen,
                                visited_locals,
                            ),
                        },
                        EffectArg::Binding(binding) => self.forwarded_return_sources_from_place(
                            db,
                            body,
                            &Place::new(PlaceBase::Binding(binding)),
                            seen,
                            visited_locals,
                        ),
                    }
                }
            }?;
            let projection = self.instantiate_return_projection(
                db,
                body,
                expr,
                &callee_source.projection,
                call_args,
            )?;
            let mut sources = project_return_sources(sources, &projection)?;
            prefix_return_sources(&mut sources, &callee_source.result_projection);
            merged.extend(sources);
        }
        let mut out = merged.into_iter().collect::<Vec<_>>();
        out.sort_unstable();
        Some(out)
    }

    fn forwarded_return_sources_from_place(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        place: &Place<'db>,
        seen: &mut FxHashSet<Func<'db>>,
        visited_locals: &mut FxHashSet<PatId>,
    ) -> Option<Vec<ReturnSource>> {
        let projection = place
            .projections
            .iter()
            .map(|projection| match projection {
                // A value read through a raw pointer, or at a collection's
                // entry, is not a part of the binding.
                PlaceProjection::Deref { .. } | PlaceProjection::Entry { .. } => None,
                PlaceProjection::Field { index, .. } => Some(ReturnProjectionStep::Field(*index)),
                PlaceProjection::Index { index_expr, .. } => {
                    self.return_index_projection(db, body, *index_expr)
                }
            })
            .collect::<Option<Vec<_>>>()?;
        let PlaceBase::Binding(binding) = place.base;
        let sources = match binding {
            LocalBinding::Param {
                site: ParamSite::Func(func),
                idx,
                ..
            } => vec![ReturnSource {
                result_projection: Vec::new(),
                origin: if func.is_method(db) && idx == 0 {
                    CallableInputOrigin::Receiver
                } else {
                    CallableInputOrigin::ValueParam(idx)
                },
                projection: Vec::new(),
            }],
            LocalBinding::Param {
                site: ParamSite::EffectField(_),
                idx,
                ..
            }
            | LocalBinding::EffectParam { idx, .. } => vec![ReturnSource {
                result_projection: Vec::new(),
                origin: CallableInputOrigin::Effect(idx),
                projection: Vec::new(),
            }],
            binding @ LocalBinding::Local { pat, .. } => {
                if !visited_locals.insert(pat) {
                    return None;
                }
                let sources = self.binding_source(db, binding).and_then(|binding_source| {
                    let sources = self.forwarded_return_param_sources_from_expr(
                        db,
                        body,
                        binding_source.init_expr,
                        seen,
                        visited_locals,
                    )?;
                    project_return_sources(sources, &binding_source.projection)
                });
                visited_locals.remove(&pat);
                sources?
            }
            // A part is never named, so no place is rooted in one.
            LocalBinding::ParamPart { .. }
            | LocalBinding::Param {
                site: ParamSite::ContractInit(_) | ParamSite::Closure(_) | ParamSite::ClosureEnv(_),
                ..
            } => return None,
        };
        project_return_sources(sources, &projection)
    }

    fn return_index_projection(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expr: ExprId,
    ) -> Option<ReturnProjectionStep> {
        if let Partial::Present(Expr::Lit(LitKind::Int(value))) = expr.data(db, body) {
            return value
                .data(db)
                .to_usize()
                .map(ReturnProjectionStep::ConstantIndex);
        }
        match self.expr_binding(expr)? {
            LocalBinding::Param {
                site: ParamSite::Func(_),
                idx,
                ..
            } => Some(ReturnProjectionStep::ParamIndex {
                param: idx,
                part: None,
            }),
            // A product parameter's part, which the body's leading `let`
            // binds as the call passes it.
            binding @ LocalBinding::Local { pat, is_mut: false }
                if !matches!(
                    self.pat_binding_mode(pat),
                    Some(PatBindingMode::Access {
                        kind: BorrowKind::Mut,
                        ..
                    })
                ) =>
            {
                let source = self.binding_source(db, binding)?;
                let LocalBinding::Param {
                    site: ParamSite::Func(_),
                    idx,
                    ..
                } = self.expr_binding(source.init_expr)?
                else {
                    return None;
                };
                let (input, []) = self.return_source_input(idx, &source.projection)? else {
                    return None;
                };
                let LocalBinding::ParamPart { part, .. } = self.tables.input_bindings[input] else {
                    return None;
                };
                Some(ReturnProjectionStep::ParamIndex {
                    param: idx,
                    part: Some(part),
                })
            }
            LocalBinding::Local { .. }
            | LocalBinding::Param { .. }
            | LocalBinding::ParamPart { .. }
            | LocalBinding::EffectParam { .. } => None,
        }
    }

    /// The expression `arg`, a call's argument to a product parameter of
    /// `product`, passes as the product's `part`th part, if it writes the
    /// parts out.
    fn product_arg_part(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        arg: ExprId,
        product: &Shape<'db>,
        mut part: usize,
    ) -> Option<ExprId> {
        let (Shape::Tuple(parts), Partial::Present(Expr::Tuple(elems))) =
            (product, arg.data(db, body))
        else {
            return None;
        };
        if !self.is_product_arg(arg) {
            return None;
        }
        for (&elem, shape) in elems.iter().zip(parts) {
            let leaves = shape.leaves(db).len();
            if part < leaves {
                return match shape {
                    Shape::Tuple(_) => self.product_arg_part(db, body, elem, shape, part),
                    _ => Some(elem),
                };
            }
            part -= leaves;
        }
        None
    }

    fn instantiate_return_projection(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        call_expr: ExprId,
        projection: &[ReturnProjectionStep],
        call_args: &[ExprId],
    ) -> Option<Vec<ReturnProjectionStep>> {
        projection
            .iter()
            .map(|step| match *step {
                ReturnProjectionStep::ParamIndex { param, part } => {
                    let mut arg = *call_args.get(param)?;
                    if let Some(part) = part {
                        let callable = self.callable_expr(call_expr)?;
                        let product =
                            callable
                                .callable_def()
                                .param_product(db, param, callable.mode())?;
                        arg = self.product_arg_part(
                            db,
                            body,
                            arg,
                            product.skip_binder(),
                            usize::from(part),
                        )?;
                    }
                    self.return_index_projection(db, body, arg)
                }
                ReturnProjectionStep::AnyIndex => Some(ReturnProjectionStep::AnyIndex),
                step => Some(step),
            })
            .collect()
    }

    fn forwarded_return_param_sources_from_callable(
        &self,
        db: &'db dyn HirAnalysisDb,
        func: Func<'db>,
    ) -> Option<Vec<ReturnSource>> {
        match func_return_provenance(db, func) {
            ReturnProvenance::Forwarded(sources) => Some(sources.clone()),
            ReturnProvenance::Fresh | ReturnProvenance::Unknown => None,
        }
    }

    fn collect_explicit_return_param_sources_in_stmt(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        stmt: StmtId,
        out: &mut FxHashSet<ReturnSource>,
        saw_non_param: &mut bool,
        seen: &mut FxHashSet<Func<'db>>,
    ) {
        let Partial::Present(stmt_data) = stmt.data(db, body) else {
            return;
        };

        match stmt_data {
            crate::hir_def::Stmt::Let(_, _, Some(init), else_) => {
                for expr in std::iter::once(init).chain(else_) {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        *expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            crate::hir_def::Stmt::For(_, iter, loop_body, _) => {
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *iter,
                    out,
                    saw_non_param,
                    seen,
                );
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *loop_body,
                    out,
                    saw_non_param,
                    seen,
                );
            }
            crate::hir_def::Stmt::While(cond, loop_body) => {
                self.collect_explicit_return_param_sources_in_cond(
                    db,
                    body,
                    *cond,
                    out,
                    saw_non_param,
                    seen,
                );
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *loop_body,
                    out,
                    saw_non_param,
                    seen,
                );
            }
            crate::hir_def::Stmt::Return(Some(expr)) | crate::hir_def::Stmt::Yield(expr) => {
                let mut visited_locals = FxHashSet::default();
                if let Some(indices) = self.forwarded_return_param_sources_from_expr(
                    db,
                    body,
                    *expr,
                    seen,
                    &mut visited_locals,
                ) {
                    out.extend(indices);
                } else {
                    *saw_non_param = true;
                }
            }
            crate::hir_def::Stmt::Expr(expr) | crate::hir_def::Stmt::Loop(expr) => self
                .collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *expr,
                    out,
                    saw_non_param,
                    seen,
                ),
            crate::hir_def::Stmt::Let(_, _, None, _)
            | crate::hir_def::Stmt::Return(None)
            | crate::hir_def::Stmt::Continue
            | crate::hir_def::Stmt::Break => {}
        }
    }

    fn collect_explicit_return_param_sources_in_expr(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expr: ExprId,
        out: &mut FxHashSet<ReturnSource>,
        saw_non_param: &mut bool,
        seen: &mut FxHashSet<Func<'db>>,
    ) {
        let Partial::Present(expr_data) = expr.data(db, body) else {
            return;
        };

        match expr_data {
            Expr::Block(stmts, _) => {
                for stmt in stmts {
                    self.collect_explicit_return_param_sources_in_stmt(
                        db,
                        body,
                        *stmt,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::Bin(lhs, rhs, _) | Expr::Assign(lhs, rhs) | Expr::AugAssign(lhs, rhs, _) => {
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *lhs,
                    out,
                    saw_non_param,
                    seen,
                );
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *rhs,
                    out,
                    saw_non_param,
                    seen,
                );
            }
            Expr::Un(inner, _)
            | Expr::Cast(inner, _)
            | Expr::Field(inner, _)
            | Expr::Try(inner) => {
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *inner,
                    out,
                    saw_non_param,
                    seen,
                );
            }
            Expr::Call(callee, args) => {
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *callee,
                    out,
                    saw_non_param,
                    seen,
                );
                for arg in args {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        arg.expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::Assert(args) => {
                for arg in args {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        arg.expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::MethodCall(receiver, _, _, args) => {
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *receiver,
                    out,
                    saw_non_param,
                    seen,
                );
                for arg in args {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        arg.expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::RecordInit(_, fields) => {
                for field in fields {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        field.expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::Tuple(items) | Expr::Array(items) => {
                for item in items {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        *item,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::ArrayRep(value, _) => self.collect_explicit_return_param_sources_in_expr(
                db,
                body,
                *value,
                out,
                saw_non_param,
                seen,
            ),
            Expr::If(cond, then_expr, else_expr) => {
                self.collect_explicit_return_param_sources_in_cond(
                    db,
                    body,
                    *cond,
                    out,
                    saw_non_param,
                    seen,
                );
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *then_expr,
                    out,
                    saw_non_param,
                    seen,
                );
                if let Some(else_expr) = else_expr {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        *else_expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::Match(scrutinee, arms) => {
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *scrutinee,
                    out,
                    saw_non_param,
                    seen,
                );
                if let Partial::Present(arms) = arms {
                    for arm in arms {
                        self.collect_explicit_return_param_sources_in_expr(
                            db,
                            body,
                            arm.body,
                            out,
                            saw_non_param,
                            seen,
                        );
                    }
                }
            }
            Expr::With(bindings, with_body) => {
                for binding in bindings {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        binding.value,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *with_body,
                    out,
                    saw_non_param,
                    seen,
                );
            }
            Expr::ItemQuote { holes, .. } => {
                for &(hole, _) in holes {
                    self.collect_explicit_return_param_sources_in_expr(
                        db,
                        body,
                        hole,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::Closure { .. } => {
                *saw_non_param = true;
            }
            Expr::Lit(_) | Expr::Path(_) | Expr::UnsupportedMacroCall => {}
        }
    }

    fn collect_implicit_return_param_sources_from_expr(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expr: ExprId,
        out: &mut FxHashSet<ReturnSource>,
        saw_non_param: &mut bool,
        seen: &mut FxHashSet<Func<'db>>,
    ) {
        let Partial::Present(expr_data) = expr.data(db, body) else {
            return;
        };

        match expr_data {
            Expr::Block(stmts, _) => {
                if let Some(last_stmt) = stmts.last()
                    && let Partial::Present(crate::hir_def::Stmt::Expr(tail_expr)) =
                        last_stmt.data(db, body)
                {
                    self.collect_implicit_return_param_sources_from_expr(
                        db,
                        body,
                        *tail_expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::If(_, then_expr, else_expr) => {
                self.collect_implicit_return_param_sources_from_expr(
                    db,
                    body,
                    *then_expr,
                    out,
                    saw_non_param,
                    seen,
                );
                if let Some(else_expr) = else_expr {
                    self.collect_implicit_return_param_sources_from_expr(
                        db,
                        body,
                        *else_expr,
                        out,
                        saw_non_param,
                        seen,
                    );
                }
            }
            Expr::Match(_, arms) => {
                if let Partial::Present(arms) = arms {
                    for arm in arms {
                        self.collect_implicit_return_param_sources_from_expr(
                            db,
                            body,
                            arm.body,
                            out,
                            saw_non_param,
                            seen,
                        );
                    }
                }
            }
            Expr::With(_, with_body) => self.collect_implicit_return_param_sources_from_expr(
                db,
                body,
                *with_body,
                out,
                saw_non_param,
                seen,
            ),
            _ => {
                let mut visited_locals = FxHashSet::default();
                let Some(indices) = self.forwarded_return_param_sources_from_expr(
                    db,
                    body,
                    expr,
                    seen,
                    &mut visited_locals,
                ) else {
                    *saw_non_param = true;
                    return;
                };
                out.extend(indices);
            }
        }
    }

    fn collect_explicit_return_param_sources_in_cond(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        cond: crate::hir_def::CondId,
        out: &mut FxHashSet<ReturnSource>,
        saw_non_param: &mut bool,
        seen: &mut FxHashSet<Func<'db>>,
    ) {
        let Partial::Present(cond_data) = cond.data(db, body) else {
            return;
        };

        match cond_data {
            crate::hir_def::Cond::Expr(expr) => self.collect_explicit_return_param_sources_in_expr(
                db,
                body,
                *expr,
                out,
                saw_non_param,
                seen,
            ),
            crate::hir_def::Cond::Let(_, value) => {
                self.collect_explicit_return_param_sources_in_expr(
                    db,
                    body,
                    *value,
                    out,
                    saw_non_param,
                    seen,
                );
            }
            crate::hir_def::Cond::Bin(lhs, rhs, _) => {
                self.collect_explicit_return_param_sources_in_cond(
                    db,
                    body,
                    *lhs,
                    out,
                    saw_non_param,
                    seen,
                );
                self.collect_explicit_return_param_sources_in_cond(
                    db,
                    body,
                    *rhs,
                    out,
                    saw_non_param,
                    seen,
                );
            }
        }
    }

    /// Get the definition span for an expression that references a local binding.
    ///
    /// Returns `Some(span)` if the expression references a local variable, parameter,
    /// or effect parameter. Returns `None` if the expression doesn't have a binding
    /// or if no body is available.
    ///
    /// This is used by the language server for goto-definition on local variables.
    pub fn expr_binding_def_span(
        &self,
        db: &'db dyn HirAnalysisDb,
        func: Func<'db>,
        expr: ExprId,
    ) -> Option<DynLazySpan<'db>> {
        let body = self.tables.body?;
        let binding = self.expr_binding(expr)?;
        Some(binding.def_span_with(db, body, func))
    }

    /// Like `expr_binding_def_span` but takes a `Body` directly.
    ///
    /// Use this when the body may not belong to a function (e.g., contract bodies).
    pub fn expr_binding_def_span_in_body(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
        expr: ExprId,
    ) -> Option<DynLazySpan<'db>> {
        let binding = self.expr_binding(expr)?;
        Some(binding.def_span_in_body(db, body))
    }

    pub(crate) fn ordinary_value_exprs(
        &self,
        db: &'db dyn HirAnalysisDb,
        body: Body<'db>,
    ) -> Vec<ExprId> {
        // Effect access consumes a binding directly. Every other expression
        // produces an ordinary value, including discarded aggregates and captures.
        let mut receivers = rustc_hash::FxHashSet::default();
        let mut bindings = rustc_hash::FxHashSet::default();
        for (id, expr) in body.exprs(db).iter() {
            match expr {
                Partial::Present(Expr::Call(_, args))
                    if let Some(call) = self.callable_expr(id)
                        && let CallableDef::Func(func) = call.callable_def
                        && func.is_method(db)
                        && let Some(receiver) = args.first() =>
                {
                    receivers.insert(receiver.expr);
                }
                Partial::Present(Expr::MethodCall(receiver, ..)) => {
                    receivers.insert(*receiver);
                }
                Partial::Present(Expr::With(entries, _)) => {
                    bindings.extend(entries.iter().map(|entry| entry.value));
                }
                _ => {}
            }
        }
        body.exprs(db)
            .iter()
            .filter_map(|(id, expr)| {
                if !expr.is_present() {
                    return None;
                }
                match self.expr_binding(id) {
                    Some(LocalBinding::EffectParam { .. })
                        if receivers.contains(&id) || bindings.contains(&id) =>
                    {
                        None
                    }
                    Some(LocalBinding::Param {
                        site: ParamSite::Func(func),
                        idx: 0,
                        ..
                    }) if receivers.contains(&id) && func.is_method(db) => None,
                    _ => Some(id),
                }
            })
            .collect()
    }

    /// Get the binding kind for an expression that references a local binding.
    ///
    /// Returns the identity of the binding (param index, pattern id, or effect param ident).
    pub fn expr_binding(&self, expr: ExprId) -> Option<LocalBinding<'db>> {
        self.tables.expr_ty[expr]
            .as_ref()
            .and_then(|prop| prop.binding)
    }

    /// Returns a place representation for `expr` if it denotes an assignable location.
    pub fn expr_place(&self, expr: ExprId) -> Option<&Place<'db>> {
        self.tables.expr_place[expr]
            .expand()
            .and_then(|place_id| self.tables.expr_places.get(place_id))
    }

    /// Find all expressions that reference the same local binding as the given expression.
    ///
    /// Returns a list of ExprIds that share the same local binding (variable, parameter,
    /// or effect parameter). Returns an empty list if the expression doesn't have a binding.
    ///
    /// This is used by the language server for find-all-references and rename on local variables.
    pub fn local_references(&self, expr: ExprId) -> Vec<ExprId> {
        let Some(binding) = self.tables.expr_ty[expr]
            .as_ref()
            .and_then(|prop| prop.binding)
        else {
            return vec![];
        };

        self.tables
            .expr_ty
            .iter()
            .filter_map(|(id, prop)| {
                if prop.as_ref().and_then(|prop| prop.binding) == Some(binding) {
                    Some(id)
                } else {
                    None
                }
            })
            .collect()
    }

    /// Find all expressions that reference a binding by its kind.
    ///
    /// This is the general method for finding all references to any kind of binding
    /// (param, local, or effect param).
    pub fn references_by_binding(&self, binding: LocalBinding<'db>) -> Vec<ExprId> {
        self.tables
            .expr_ty
            .iter()
            .filter_map(|(id, prop)| {
                if prop.as_ref().and_then(|prop| prop.binding) == Some(binding) {
                    Some(id)
                } else {
                    None
                }
            })
            .collect()
    }

    pub(crate) fn empty_lowering_cycle(db: &'db dyn HirAnalysisDb) -> Self {
        let mut typed = Self::empty(db);
        typed.tables_mut().result_ty = TyId::invalid(db, InvalidCause::TypeLoweringCycle);
        typed
    }

    fn empty(db: &'db dyn HirAnalysisDb) -> Self {
        TypedBodyTables {
            pending_dependency: None,
            written_target_types: Vec::new(),
            body: None,
            result_ty: TyId::unit(db),
            signature: PredicateListId::empty_list(db),
            assumptions: PredicateListId::empty_list(db),
            pat_ty: SecondaryMap::new(),
            expr_ty: SecondaryMap::new(),
            rejected_exprs: FxHashSet::default(),
            rejected_stmts: FxHashSet::default(),
            try_plans: SecondaryMap::new(),
            yield_shapes: SecondaryMap::new(),
            place_entries: FxHashSet::default(),
            never_coercions: FxHashSet::default(),
            unsafe_splits: FxHashSet::default(),
            product_args: FxHashSet::default(),
            value_calls: FxHashSet::default(),
            builtin_ops: FxHashMap::default(),
            operator_assigns: FxHashSet::default(),
            matched_places: FxHashSet::default(),
            inspected_places: FxHashSet::default(),
            covered_providers: FxHashSet::default(),
            const_refs: SecondaryMap::new(),
            value_path_refs: SecondaryMap::new(),
            type_construct_lowerings: BTreeMap::new(),
            semantic_expr_lowering: BTreeMap::new(),
            record_init_lowering: SecondaryMap::new(),
            closure_infos: SecondaryMap::new(),
            resolved_field_index: SecondaryMap::new(),
            call_effect_args: SecondaryMap::new(),
            return_borrow_provider: None,
            param_bindings: Vec::new(),
            input_bindings: Vec::new(),
            param_products: Vec::new(),
            transport_parts: Vec::new(),
            pat_bindings: SecondaryMap::new(),
            pat_binding_modes: SecondaryMap::new(),
            pattern_store: PatternStore::default(),
            pattern_status: SecondaryMap::with_default(PatternAnalysisStatus::Invalid),
            for_loop_plans: SecondaryMap::new(),
            expr_place: SecondaryMap::new(),
            expr_places: PrimaryMap::new(),
            path_applications: Vec::new(),
            const_dependencies: Vec::new(),
        }
        .into()
    }
}

pub(super) fn manual_contract_root_ref_from_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<SemanticCodeRegionRef<'db>> {
    let ty = strip_code_region_token_wrapper(db, ty);
    let TyData::TyBase(TyBase::Func(CallableDef::Func(func))) = ty.base_ty(db).data(db) else {
        return None;
    };
    match func.manual_contract_root_attr(db)? {
        ManualContractRootAttr::Init { .. } | ManualContractRootAttr::Runtime { .. } => {
            Some(SemanticCodeRegionRef::ManualContractRoot { func: *func })
        }
        ManualContractRootAttr::Error(_) => None,
    }
}

/// Returns true if the trait-const goal's args contain generic params that
/// are not in scope at `scope`. Such params come from the selected impl's or
/// trait's own binder and are existentials awaiting inference (e.g.
/// `GenericForwardStruct<7>::B` selecting through
/// `impl<const N> GenericForward<N> for GenericForwardStruct<N>`); checking
/// the goal with them treated as rigid universals produces false
/// "unsatisfied bound" errors.
pub(super) fn trait_const_goal_has_foreign_params<'db>(
    db: &'db dyn HirAnalysisDb,
    inst: TraitInstId<'db>,
    scope: crate::hir_def::scope_graph::ScopeId<'db>,
) -> bool {
    use crate::analysis::ty::visitor::{TyVisitable, TyVisitor, walk_ty};

    fn is_enclosing_item<'db>(
        db: &'db dyn HirAnalysisDb,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        owner: crate::hir_def::scope_graph::ScopeId<'db>,
    ) -> bool {
        let owner_item = owner.item();
        let mut item = Some(scope.item());
        while let Some(current) = item {
            if current == owner_item {
                return true;
            }
            item = current.scope().parent_item(db);
        }
        false
    }

    struct ForeignParamFinder<'db> {
        db: &'db dyn HirAnalysisDb,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        found: bool,
    }

    impl<'db> TyVisitor<'db> for ForeignParamFinder<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if self.found {
                return;
            }
            let param = match ty.data(self.db) {
                TyData::TyParam(param) => Some(param),
                TyData::ConstTy(const_ty) => match const_ty.data(self.db) {
                    crate::analysis::ty::const_ty::ConstTyData::TyParam(param, _) => Some(param),
                    _ => None,
                },
                _ => None,
            };
            if let Some(param) = param
                && !is_enclosing_item(self.db, self.scope, param.owner)
            {
                self.found = true;
                return;
            }
            walk_ty(self, ty);
        }
    }

    let mut finder = ForeignParamFinder {
        db,
        scope,
        found: false,
    };
    for &arg in inst.args(db) {
        arg.visit_with(&mut finder);
        if finder.found {
            return true;
        }
    }
    false
}

pub(crate) fn strip_code_region_token_wrapper<'db>(
    db: &'db dyn HirAnalysisDb,
    mut ty: TyId<'db>,
) -> TyId<'db> {
    while let Some((_, inner)) = ty.as_capability(db) {
        ty = inner;
    }
    ty
}

fn merge_forwarded_param_sets(
    lhs: Option<Vec<ReturnSource>>,
    rhs: Option<Vec<ReturnSource>>,
) -> Option<Vec<ReturnSource>> {
    let mut merged = FxHashSet::default();
    for source in lhs?.into_iter().chain(rhs?) {
        merged.insert(source);
    }
    let mut out = merged.into_iter().collect::<Vec<_>>();
    out.sort_unstable();
    Some(out)
}

fn return_projection_step_matches(
    pattern: ReturnProjectionStep,
    candidate: ReturnProjectionStep,
) -> bool {
    pattern == candidate
        || matches!(
            (pattern, candidate),
            (
                ReturnProjectionStep::AnyIndex,
                ReturnProjectionStep::AnyIndex
                    | ReturnProjectionStep::ConstantIndex(_)
                    | ReturnProjectionStep::ParamIndex { .. }
            )
        )
}

fn return_projection_is_prefix(
    prefix: &[ReturnProjectionStep],
    path: &[ReturnProjectionStep],
) -> bool {
    prefix.len() <= path.len()
        && prefix
            .iter()
            .copied()
            .zip(path.iter().copied())
            .all(|(pattern, candidate)| return_projection_step_matches(pattern, candidate))
}

fn project_return_sources(
    sources: Vec<ReturnSource>,
    projection: &[ReturnProjectionStep],
) -> Option<Vec<ReturnSource>> {
    let mut projected = FxHashSet::default();
    for mut source in sources {
        if return_projection_is_prefix(&source.result_projection, projection) {
            source
                .projection
                .extend_from_slice(&projection[source.result_projection.len()..]);
            source.result_projection.clear();
            projected.insert(source);
        } else if return_projection_is_prefix(projection, &source.result_projection) {
            source.result_projection.drain(..projection.len());
            projected.insert(source);
        }
    }
    let mut projected = projected.into_iter().collect::<Vec<_>>();
    projected.sort_unstable();
    (!projected.is_empty()).then_some(projected)
}

fn prefix_return_sources(sources: &mut [ReturnSource], prefix: &[ReturnProjectionStep]) {
    for source in sources {
        let mut result_projection = prefix.to_vec();
        result_projection.append(&mut source.result_projection);
        source.result_projection = result_projection;
    }
}

#[derive(Clone, PartialEq, Eq, derive_more::From)]
enum Typeable<'db> {
    Expr(ExprId, ExprProp<'db>),
    Pat(PatId),
}

impl Typeable<'_> {
    fn span(self, body: Body) -> DynLazySpan {
        match self {
            Self::Expr(expr, ..) => expr.span(body).into(),
            Self::Pat(pat) => pat.span(body).into(),
        }
    }
}

fn try_instantiate_trait_method<'db>(
    db: &'db dyn HirAnalysisDb,
    method: Func<'db>,
    table: &mut UnificationTable<'db>,
    receiver_ty: TyId<'db>,
    inst: TraitInstId<'db>,
) -> Result<TyId<'db>, UnificationError> {
    // Positional application is sound here because the args and the binder
    // come from the same definition: a trait method's leading binder params
    // are its trait's params in declaration order, and `inst.args` are
    // exactly their instantiations. Positionally bridging *across*
    // definitions (e.g. a receiver's type args into an impl's binder) is
    // not — an impl's self type is an arbitrary pattern over its params;
    // that binding comes from the method-table probe's unification.
    let ty = TyId::foldl(
        db,
        TyId::func(db, method.as_callable(db).unwrap()),
        inst.args(db),
    );

    let inst_self = table.instantiate_to_term(inst.self_ty(db));
    table.unify(inst_self, receiver_ty)?;

    Ok(normalize_with_trait_evidence(db, ty, method.scope(), inst))
}

fn instantiate_trait_method<'db>(
    db: &'db dyn HirAnalysisDb,
    method: Func<'db>,
    table: &mut UnificationTable<'db>,
    receiver_ty: TyId<'db>,
    inst: TraitInstId<'db>,
) -> TyId<'db> {
    try_instantiate_trait_method(db, method, table, receiver_ty, inst)
        .expect("selected trait method candidate receiver should unify")
}

/// Instantiate a trait-associated function type (no receiver), e.g. `T::make`.
fn instantiate_trait_assoc_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    method: CallableDef<'db>,
    inst: TraitInstId<'db>,
) -> TyId<'db> {
    // Same-definition positional application: see
    // `try_instantiate_trait_method`.
    let ty = TyId::foldl(db, TyId::func(db, method), inst.args(db));

    normalize_with_trait_evidence(db, ty, method.scope(), inst)
}

struct TyCheckerFinalizer<'db> {
    db: &'db dyn HirAnalysisDb,
    body: TypedBody<'db>,
    assumptions: PredicateListId<'db>,
    ty_vars: FxHashSet<InferenceKey<'db>>,
    effect_provider_keys: FxHashSet<InferenceKey<'db>>,
    direct_call_callees: FxHashSet<ExprId>,
    /// Literals a cast or negation already checked against its type.
    range_checked_literals: FxHashSet<ExprId>,
    /// The bounds reported where a type is written in the body, by the
    /// statement they are written in, which the types of that statement's
    /// expressions, nested ones included, are not reported for again.
    written_goals: FxHashSet<(Option<StmtId>, TraitInstId<'db>)>,
    /// Unformable applied-family goal errors reported where a type is written
    /// in the body, by statement, so expressions carrying that type do not
    /// report them again.
    written_unformable: FxHashSet<(Option<StmtId>, FamilyGoalError<'db>)>,
    /// The statements enclosing the one being visited, innermost last.
    stmts: Vec<StmtId>,
    /// The alias bounds that the body's paths require, with inference's
    /// arguments (`TyCheckEnv::register_path_requirements`).
    path_bounds: Vec<(DynLazySpan<'db>, TraitInstId<'db>)>,
    path_formed_types: FxHashMap<BodyPathSite<'db>, PathFormedTypes<'db>>,
    diags: Vec<FuncBodyDiag<'db>>,
}

impl<'db> Visitor<'db> for TyCheckerFinalizer<'db> {
    fn visit_stmt(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyStmtSpan<'db>>,
        stmt: StmtId,
        _: &Stmt<'db>,
    ) {
        self.stmts.push(stmt);
        walk_stmt(self, ctxt, stmt);
        self.stmts.pop();
    }
    fn visit_pat(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyPatSpan<'db>>,
        pat: PatId,
        pat_data: &Pat<'db>,
    ) {
        let ty = self.body.pat_ty(self.db, pat);
        let span = ctxt.span().unwrap();
        self.check_unknown(ty, span.clone().into(), false);
        self.check_wf(
            BodyPathSite::Pat(ctxt.body(), pat),
            None,
            span.clone().into(),
        );
        if let Pat::Lit(Partial::Present(LitKind::Int(int))) = pat_data
            && self.body.body() == Some(ctxt.body())
        {
            self.check_int_literal_range(*int, ty, span.clone().into());
        }
        if self.body.pat_binding(pat).is_some()
            && !matches!(
                self.body.pat_binding_mode(pat),
                Some(PatBindingMode::Access { .. })
            )
        {
            self.check_state_only_value(ty, span.clone().into(), "bound by value");
        }

        walk_pat(self, ctxt, pat)
    }

    fn visit_expr(
        &mut self,
        ctxt: &mut VisitorCtxt<'db, LazyExprSpan<'db>>,
        expr: ExprId,
        expr_data: &Expr<'db>,
    ) {
        // Skip the check if the expr is block.
        if !matches!(expr_data, Expr::Block(..)) {
            let prop = self.body.expr_prop(self.db, expr);
            let span = ctxt.span().unwrap();
            self.check_unknown(prop.ty, span.clone().into(), false);
            // A string literal only gets an oversized `String<N>` type through
            // inference fallback; report it here instead of leaving an invalid
            // literal type for constant evaluation to trip over.
            if let Expr::Lit(LitKind::String(_)) = expr_data
                && let TyData::Invalid(InvalidCause::StringTooLarge { max, given }) =
                    prop.ty.data(self.db)
            {
                let diag = TyLowerDiag::StringTooLarge {
                    span: span.clone().into(),
                    max: *max,
                    given: *given,
                };
                self.diags.push(TyDiagCollection::from(diag).into());
            }
            // A nested body, such as an array length, is typed apart.
            if let Expr::Lit(LitKind::Int(int)) = expr_data
                && self.body.body() == Some(ctxt.body())
                && !self.range_checked_literals.contains(&expr)
            {
                self.check_int_literal_range(*int, prop.ty, span.clone().into());
            }
            let is_direct_call_callee =
                matches!(expr_data, Expr::Path(..)) && self.direct_call_callees.contains(&expr);
            let checked_ty = (prop.binding.is_none() && !is_direct_call_callee).then_some(prop.ty);
            // The resulting type of a call can still carry the callee path's
            // receiver. Check both at the call, using the callee's written
            // span for that path.
            if let Expr::Call(callee, ..) = expr_data
                && self
                    .path_formed_types
                    .contains_key(&BodyPathSite::Expr(ctxt.body(), *callee))
            {
                self.check_wf(
                    BodyPathSite::Expr(ctxt.body(), *callee),
                    checked_ty,
                    callee.span(ctxt.body()).into(),
                );
            } else {
                self.check_wf(
                    BodyPathSite::Expr(ctxt.body(), expr),
                    checked_ty,
                    span.into(),
                );
            }
        }

        // We need this additional check for method call because the callable type is
        // not tied to the expression type. Well-formedness is not re-checked
        // here: the callable's declared constraints were already registered as
        // call-constraint obligations (with a `required by this bound` note),
        // so a WF check would report every unsatisfied bound a second time —
        // the same reason direct-call callees are excluded above.
        if let Expr::MethodCall(..) = expr_data
            && let Some(callable) = self.body.callable_expr(expr)
        {
            let callable_ty = callable.ty(self.db);
            let span = ctxt.span().unwrap().into_method_call_expr().method_name();
            self.check_unknown(callable_ty, span.into(), false);
        }

        // An associated constant's receiver is not part of the expression's
        // type, so inference can leave it unknown, as in `List::CAP`.
        let receiver_args = match self.body.expr_const_ref(expr) {
            Some(ConstRef::InherentConst(use_)) => vec![use_.receiver_ty()],
            Some(ConstRef::TraitConst { use_, .. }) => use_.inst().args(self.db).to_vec(),
            Some(ConstRef::Const(_)) | None => Vec::new(),
        };
        for ty in receiver_args {
            self.check_unknown(ty, ctxt.span().unwrap().into(), false);
        }

        match expr_data {
            Expr::RecordInit(..) | Expr::Path(..)
                if matches!(expr_data, Expr::RecordInit(..))
                    || matches!(
                        self.body.value_path_ref(expr),
                        Some(ValuePathRef::UnitVariant(_))
                    ) =>
            {
                let ty = self.body.expr_prop(self.db, expr).ty;
                self.check_view_construction(ty, ctxt.span().unwrap().into());
                // A unit variant at a projection's yield site builds the sum
                // shape it yields, not a value.
                if !matches!(self.body.yield_shape(expr), Some(Shape::Sum { .. })) {
                    self.check_state_only_value(
                        ty,
                        ctxt.span().unwrap().into(),
                        "constructed as a value",
                    );
                }
            }
            // A tuple of accesses is a projection's yield, an unsafe split or
            // reported as an access used as a value. A product argument is no
            // value: its elements are arguments of their own.
            Expr::Tuple(elems) | Expr::Array(elems)
                if !self.body.yield_shape(expr).is_some_and(Shape::has_access)
                    && !self.body.is_product_arg(expr)
                    && !elems
                        .iter()
                        .any(|&elem| self.body.expr_prop(self.db, elem).shape.is_some()) =>
            {
                let ty = self.body.expr_prop(self.db, expr).ty;
                self.check_state_only_value(
                    ty,
                    ctxt.span().unwrap().into(),
                    "constructed as a value",
                );
            }
            // A closure's signature takes `#[view]` and state-only types
            // only where a function's may.
            Expr::Closure { ret_ty, .. } => {
                let db = self.db;
                if let Some(closure) = self.body.expr_prop(db, expr).ty.as_closure(db)
                    && let Some(body) = self.body.body()
                {
                    let normalize = |ty| normalize_ty(db, ty, body.scope(), self.assumptions);
                    let span = ctxt.span().unwrap().into_closure_expr();
                    let mut diags = Vec::new();
                    // Each part of a product is checked as a parameter of its
                    // mode.
                    let parts = closure
                        .params(db)
                        .iter()
                        .enumerate()
                        .flat_map(|(idx, param)| {
                            param
                                .part_modes(db)
                                .into_iter()
                                .map(move |part| (idx, part))
                        });
                    for (idx, (mode, ty)) in parts {
                        let ty = normalize(ty);
                        let span: DynLazySpan<'db> = span.clone().params().param(idx).into();
                        if let Some((ty, mode)) = view_param_misuse(db, mode, ty) {
                            diags.push(TyLowerDiag::ViewTypeMode {
                                span: span.clone(),
                                ty,
                                mode,
                            });
                        }
                        if mode == FuncParamMode::Own
                            && let Some(collection) = ty.pinned_part(db)
                        {
                            diags.push(TyLowerDiag::StateOnlyValue {
                                span,
                                ty,
                                collection,
                                position: "an `own` parameter",
                            });
                        }
                    }
                    let ret_span: DynLazySpan<'db> = if ret_ty.is_some() {
                        span.ret_ty().into()
                    } else {
                        span.body().into()
                    };
                    let ret = Shape::Owned(normalize(closure.ret_ty(db)));
                    if let Some((ty, mode)) = ret.view_misuse(db) {
                        diags.push(TyLowerDiag::ViewTypeMode {
                            span: ret_span.clone(),
                            ty,
                            mode,
                        });
                    }
                    if let Some((ty, collection)) = ret.state_only_value(db) {
                        diags.push(TyLowerDiag::StateOnlyValue {
                            span: ret_span,
                            ty,
                            collection,
                            position: "returned by value",
                        });
                    }
                    self.diags.extend(
                        diags
                            .into_iter()
                            .map(|diag| TyDiagCollection::from(diag).into()),
                    );
                }
            }
            // Values cross only into what the expression calls at run time:
            // a sum shape method tests or unwraps its shape in place, as `?`
            // does, and passes a `Result`'s error to its panic.
            Expr::Call(..) | Expr::MethodCall(..) => {
                if let Some(callable) = self
                    .body
                    .semantic_expr_lowering(expr)
                    .and_then(SemanticExprLowering::called)
                    .cloned()
                {
                    self.check_view_call(&callable, expr, ctxt.span().unwrap().into());
                    self.check_state_only_call(&callable, expr, ctxt.span().unwrap().into());
                    if let Expr::Call(_, args) = expr_data {
                        self.check_variadic_args(&callable, args);
                    }
                }
            }
            _ => {}
        }

        walk_expr(self, ctxt, expr);
    }

    fn visit_item(&mut self, _: &mut VisitorCtxt<'db, LazyItemSpan<'db>>, _: ItemKind<'db>) {}
}

impl<'db> TyCheckerFinalizer<'db> {
    fn new(mut checker: TyChecker<'db>) -> Self {
        let assumptions = checker.env.assumptions();
        let bounds = checker.env.take_path_bounds();
        let mut path_formed_types = checker.env.take_path_formed_types();
        let mut prober = env::Prober::new(
            &mut checker.table,
            checker.env.scope(),
            &checker.env.finalized_closures,
        );
        let path_bounds = bounds
            .into_iter()
            .map(|(site, bound)| (site, bound.fold_with(checker.db, &mut prober)))
            .collect();
        path_formed_types.retain(|_, entry| {
            entry.types.retain_mut(|receiver| {
                *receiver = receiver.fold_with(checker.db, &mut prober);
                receiver
                    .flags(checker.db)
                    .intersects(TyFlags::HAS_FAMILY | TyFlags::HAS_PROJECTION)
            });
            !entry.types.is_empty()
        });
        let mut body = checker.env.finish(&mut checker.table);
        body.tables_mut().return_borrow_provider = checker.first_return_borrow_provider;
        let direct_call_callees = body.body().map_or_else(FxHashSet::default, |body_id| {
            body_id
                .exprs(checker.db)
                .iter()
                .filter_map(|(_expr, expr_data)| match expr_data {
                    Partial::Present(Expr::Call(callee, ..)) => Some(*callee),
                    _ => None,
                })
                .collect()
        });
        let range_checked_literals = body.body().map_or_else(FxHashSet::default, |body_id| {
            body_id
                .exprs(checker.db)
                .iter()
                .filter_map(|(_expr, expr_data)| match expr_data {
                    Partial::Present(Expr::Cast(operand, _)) => {
                        match operand.data(checker.db, body_id) {
                            Partial::Present(Expr::Un(inner, UnOp::Plus)) => Some(*inner),
                            _ => Some(*operand),
                        }
                    }
                    Partial::Present(Expr::Un(operand, UnOp::Minus)) => Some(*operand),
                    _ => None,
                })
                .collect()
        });

        Self {
            db: checker.db,
            body,
            assumptions,
            ty_vars: FxHashSet::default(),
            effect_provider_keys: checker.effect_provider_keys,
            direct_call_callees,
            range_checked_literals,
            written_goals: FxHashSet::default(),
            written_unformable: FxHashSet::default(),
            stmts: Vec::new(),
            path_bounds,
            path_formed_types,
            diags: checker.diags,
        }
    }

    fn finish(mut self) -> (Vec<FuncBodyDiag<'db>>, TypedBody<'db>) {
        self.check_written_tys();
        self.check_unknown_types();
        self.check_path_bounds();
        self.check_root_provider_locals();
        self.check_target_primitive_uses();
        (self.diags, self.body)
    }

    /// Rejects local variable bindings and non-effect value expressions (such
    /// as generic call arguments or composite literals) whose type contains a
    /// restricted target root provider (`std::{native,wasm,gpu}::Host`, or
    /// `std::evm::effects::Evm` on non-EVM targets).
    fn check_root_provider_locals(&mut self) {
        let Some(body) = self.body.body() else {
            return;
        };
        let db = self.db;
        let scope = body.scope();
        let assumptions = self.assumptions;
        for (pat_id, pat_partial) in body.pats(db).iter() {
            if !pat_partial.is_present() {
                continue;
            }
            let ty = normalize_ty(db, self.body.pat_ty(db, pat_id), scope, assumptions);
            if ty.contains_root_only_provider(db) {
                self.diags.push(
                    TyDiagCollection::from(TyLowerDiag::RootEffectTypeInValuePosition {
                        span: pat_id.span(body).into(),
                        ty,
                        position: "a local variable",
                    })
                    .into(),
                );
            }
        }
        if crate::analysis::ty::ingot_exempt_from_target_prim_gate(scope.ingot(db).kind(db)) {
            return;
        }
        for id in self.body.ordinary_value_exprs(db, body) {
            let sealed_binding = matches!(self.body.expr_binding(id), Some(LocalBinding::EffectParam { site, idx, .. }) if restricted_effect_binding(db, site, idx));
            let ty = normalize_ty(db, self.body.expr_ty(db, id), scope, assumptions);
            if sealed_binding || ty.contains_root_only_provider(db) {
                self.diags.push(
                    TyDiagCollection::from(TyLowerDiag::RootEffectTypeInValuePosition {
                        span: id.span(body).into(),
                        ty,
                        position: "a value expression",
                    })
                    .into(),
                );
            }
        }
    }

    /// On `Target::Gpu`, rejects bare `u64` across all expressions and pattern
    /// bindings unless the enclosing function declares `std::root::U64`.
    fn check_target_primitive_uses(&mut self) {
        let Some(body) = self.body.body() else {
            return;
        };
        if crate::analysis::ty::scope_allows_all_primitives(self.db, body.scope()) {
            return;
        }
        let db = self.db;
        let scope = body.scope();
        let assumptions = self.assumptions;
        for (expr_id, expr_partial) in body.exprs(db).iter() {
            let Partial::Present(expr) = expr_partial else {
                continue;
            };
            let expr_ty = normalize_ty(db, self.body.expr_ty(db, expr_id), scope, assumptions);
            let is_denied = expr_ty.contains_denied_primitive(db, Some(scope))
                || self
                    .body
                    .expr_const_ref(expr_id)
                    .is_some_and(|reference| reference.receiver_denied(db, scope, assumptions))
                || self
                    .body
                    .associated_receiver_denied(db, expr_id, scope, assumptions)
                || match expr {
                    Expr::Cast(inner, _) | Expr::Un(inner, _) => {
                        normalize_ty(db, self.body.expr_ty(db, *inner), scope, assumptions)
                            .contains_denied_primitive(db, Some(scope))
                    }
                    Expr::Bin(lhs, rhs, _) | Expr::AugAssign(lhs, rhs, _) => {
                        normalize_ty(db, self.body.expr_ty(db, *lhs), scope, assumptions)
                            .contains_denied_primitive(db, Some(scope))
                            || normalize_ty(db, self.body.expr_ty(db, *rhs), scope, assumptions)
                                .contains_denied_primitive(db, Some(scope))
                    }
                    _ => false,
                };
            if is_denied {
                self.diags.push(
                    BodyDiag::GpuU64RequiresCapability {
                        primary: expr_id.span(body).into(),
                    }
                    .into(),
                );
            }
        }
        for (pat_id, pat_partial) in body.pats(db).iter() {
            if !pat_partial.is_present() {
                continue;
            }
            let pat_ty = normalize_ty(db, self.body.pat_ty(db, pat_id), scope, assumptions);
            if pat_ty.contains_denied_primitive(db, Some(scope)) {
                self.diags.push(
                    BodyDiag::GpuU64RequiresCapability {
                        primary: pat_id.span(body).into(),
                    }
                    .into(),
                );
            }
        }
    }

    /// Checks the well-formedness of each type written in the body where it is
    /// written (`written_type_sites`); its errors were reported when it was
    /// lowered.
    fn check_written_tys(&mut self) {
        let Some(body) = self.body.body() else {
            return;
        };
        let (db, assumptions) = (self.db, self.assumptions);
        let entries = const_requirements::written_type_sites(db, body);
        let failures = const_requirements::written_bound_failures(db, entries, |scope| {
            (
                assumptions,
                TraitSolveCx::new(db, scope).with_assumptions(assumptions),
            )
        });
        for (entry, failure) in entries.iter().zip(failures) {
            if let (const_requirements::WrittenEntry::Type(written), Some((wf, diag))) =
                (entry, failure)
            {
                if !written.in_untyped_const {
                    match wf {
                        WellFormedness::IllFormed { goal, .. } => {
                            self.written_goals.insert((written.stmt, goal));
                        }
                        WellFormedness::UnformableGoal(err) => {
                            self.written_unformable.insert((written.stmt, err));
                        }
                        WellFormedness::WellFormed | WellFormedness::Pending(_) => {}
                    }
                }
                self.diags.push(diag.into());
            }
        }
        // Check written type annotations and explicit generic type arguments
        // inside the body (e.g. `size_of<u64>()`, `Option::<u64>::None`,
        // `size_of<Host>()`, and const bodies). Entries nested inside an
        // enclosing projection (such as `NativeHost` in
        // `<NativeHost as WideningMul>::Provider`) are skipped so substitution
        // transparency holds on the normalized projection result.
        let mut enclosed_by_projection = vec![false; entries.len()];
        let mut raw_tys: Vec<Option<TyId<'db>>> = vec![None; entries.len()];
        for (idx, entry) in entries.iter().enumerate() {
            let const_requirements::WrittenEntry::Type(written) = entry else {
                continue;
            };
            if written.ty_span.is_none() {
                continue;
            }
            let raw = written.lower_in_position(db, assumptions);
            if matches!(raw.base_ty(db).data(db), TyData::AssocTy(_)) {
                for slot in &mut enclosed_by_projection[written.nested_from..idx] {
                    *slot = true;
                }
            }
            raw_tys[idx] = Some(raw);
        }
        for (idx, entry) in entries.iter().enumerate() {
            if enclosed_by_projection[idx] {
                continue;
            }
            let const_requirements::WrittenEntry::Type(written) = entry else {
                continue;
            };
            let Some(raw) = raw_tys[idx] else {
                continue;
            };
            let ty = normalize_ty(db, raw, written.scope, assumptions);
            if ty.has_invalid(db) {
                continue;
            }
            if ty.has_param(db) || ty.has_projection(db) {
                self.body
                    .tables_mut()
                    .written_target_types
                    .push((ty, written.span.clone()));
            }
            if ty.contains_denied_primitive(db, Some(written.scope)) {
                self.diags.push(
                    TyDiagCollection::from(TyLowerDiag::GpuU64RequiresCapability {
                        span: written.span.clone(),
                    })
                    .into(),
                );
            }
            if !crate::analysis::ty::is_builtin_ingot(written.scope.ingot(db).kind(db))
                && ty.contains_root_only_provider(db)
            {
                self.diags.push(
                    TyDiagCollection::from(TyLowerDiag::RootEffectTypeInValuePosition {
                        span: written.span.clone(),
                        ty,
                        position: "a type annotation or argument",
                    })
                    .into(),
                );
            }
        }
        // Normalization resolves a projection without proving its trait
        // reference, so an associated type a path names is checked where it
        // is written, as a written type is, unless the statement's written
        // types reported the bound.
        for projection in entries.iter().filter_map(|entry| match entry {
            const_requirements::WrittenEntry::Projection(projection) => Some(projection),
            _ => None,
        }) {
            let path = HirTyId::new(self.db, TypeKind::Path(Partial::Present(projection.path)));
            let ty = lower_hir_ty(self.db, path, projection.scope, self.assumptions);
            if let TyData::AssocTy(assoc) = ty.data(self.db)
                && assoc
                    .trait_
                    .def(self.db)
                    .assoc_ty(self.db, assoc.name)
                    .is_some()
                && !ty.has_invalid(self.db)
                && let wf = check_ty_wf(
                    self.db,
                    TraitSolveCx::new(self.db, projection.scope).with_assumptions(self.assumptions),
                    ty,
                )
                && match wf {
                    WellFormedness::IllFormed { goal, .. } => {
                        self.written_goals.insert((projection.stmt, goal))
                    }
                    WellFormedness::UnformableGoal(err) => {
                        self.written_unformable.insert((projection.stmt, err))
                    }
                    WellFormedness::WellFormed | WellFormedness::Pending(_) => false,
                }
            {
                self.diags.extend(
                    wf.diag(self.db, projection.span.clone(), true)
                        .map(Into::into),
                );
            }
        }
    }

    /// A path through an alias meets the bounds of the alias's parameters,
    /// once per site, as the type of an expression meets those of its
    /// structs and enums (`check_wf`). The arguments are inference's, so an
    /// argument it left unknown is reported as any unknown type is.
    fn check_path_bounds(&mut self) {
        let db = self.db;
        let Some(body) = self.body.body() else {
            return;
        };
        let solve_cx = TraitSolveCx::new(db, body.scope()).with_assumptions(self.assumptions);
        let mut checked = FxHashSet::default();
        for (site, goal) in std::mem::take(&mut self.path_bounds) {
            if collect_flags(db, goal).contains(TyFlags::HAS_INVALID)
                || !checked.insert((site.clone(), goal))
            {
                continue;
            }
            if let Some(&unknown) = goal
                .args(db)
                .iter()
                .chain(goal.assoc_type_bindings(db).values())
                .find(|ty| ty.has_var(db))
            {
                self.check_unknown(unknown, site, false);
            } else if let Some(diag) = check_goals_wf(db, solve_cx, &[goal]).diag(db, site, true) {
                self.diags.push(diag.into());
            }
        }
    }

    fn check_unknown_types(&mut self) {
        if let Some(body) = self.body.body() {
            let mut ctxt = VisitorCtxt::with_body(self.db, body);
            self.visit_body(&mut ctxt, body);
        }
    }

    /// A literal must fit its type on the compilation target.
    fn check_int_literal_range(
        &mut self,
        int: IntegerId<'db>,
        ty: TyId<'db>,
        span: DynLazySpan<'db>,
    ) {
        let value = int.data(self.db);
        if let Some(prim) = ty.as_prim(self.db)
            && prim.is_integral()
            && !int_literal_fits_prim(
                self.db.compilation_settings().target(self.db),
                prim,
                value,
                false,
            )
        {
            self.diags.push(
                BodyDiag::IntLiteralOutOfRange {
                    primary: span,
                    literal: value.to_string(),
                    ty,
                }
                .into(),
            );
        }
    }

    /// Reports `ty`, of the expression or pattern at `span`, if inference
    /// left it unknown; with `variadic`, of an extra argument of a variadic
    /// call.
    fn check_unknown(&mut self, ty: TyId<'db>, span: DynLazySpan<'db>, variadic: bool) {
        let flags = ty.flags(self.db);
        if flags.contains(TyFlags::HAS_INVALID) || !flags.contains(TyFlags::HAS_VAR) {
            return;
        }

        let keys = inference_keys(self.db, &ty);
        if !keys.is_empty()
            && keys
                .iter()
                .all(|key| self.effect_provider_keys.contains(key))
        {
            return;
        }

        let mut skip_diag = false;
        for key in keys {
            // If at least one of the inference keys are already seen, we will skip emitting
            // diagnostics.
            skip_diag |= !self.ty_vars.insert(key);
        }

        if !skip_diag {
            let diag = BodyDiag::TypeAnnotationNeeded { span, ty, variadic };
            self.diags.push(diag.into())
        }
    }

    /// Each extra argument of a variadic call is a C integer or a raw
    /// pointer. Its type comes from the argument alone, as no parameter
    /// gives it one.
    fn check_variadic_args(&mut self, callable: &Callable<'db>, args: &[CallArg<'db>]) {
        let (db, extras) = (self.db, callable.variadic_arg_tys());
        let Some(body) = self.body.body() else {
            return;
        };
        for (arg, &ty) in args[args.len() - extras.len()..].iter().zip(extras) {
            let span: DynLazySpan<'db> = arg.expr.span(body).into();
            if ty.has_var(db) {
                self.check_unknown(ty, span, true);
            } else if !ty.has_invalid(db) && !is_c_scalar(db, ty) {
                self.diags
                    .push(BodyDiag::InvalidVariadicArg { primary: span, ty }.into());
            }
        }
    }

    /// A `#[view]` value is built only in its type's module, by the
    /// projections that yield it.
    fn check_view_construction(&mut self, ty: TyId<'db>, span: DynLazySpan<'db>) {
        let db = self.db;
        if ty.is_view(db)
            && let Some(adt) = ty.base_ty(db).adt_ref(db)
            && let Some(module) = adt.scope().parent_module(db)
            && let Some(body) = self.body.body()
            && !body.scope().is_transitive_child_of(db, module)
        {
            let diag = TyLowerDiag::ViewTypeMode {
                span,
                ty,
                mode: "constructed outside its defining module",
            };
            self.diags.push(TyDiagCollection::from(diag).into());
        }
    }

    /// A call constructing a `#[view]` value, or instantiating its callee at
    /// a `#[view]` type in a position a view type cannot take.
    fn check_view_call(&mut self, callable: &Callable<'db>, expr: ExprId, span: DynLazySpan<'db>) {
        let db = self.db;
        if let CallableDef::VariantCtor(_) | CallableDef::StructCtor(_) = callable.callable_def {
            let ty = self.body.expr_prop(db, expr).ty;
            return self.check_view_construction(ty, span);
        }
        // A callee's declared signature is checked where it is declared.
        let def = callable.callable_def;
        if callable.generic_args().is_empty()
            || matches!(def, CallableDef::Func(func) if !func.diags_view_types(db).is_empty())
        {
            return;
        }
        let Some(body) = self.body.body() else {
            return;
        };
        let (scope, assumptions) = (body.scope(), self.assumptions);
        let misuse = callable
            .input_modes(db)
            .into_iter()
            .find_map(|(mode, ty)| {
                view_param_misuse(db, mode, normalize_ty(db, ty, scope, assumptions))
            })
            .or_else(|| {
                let ret = callable
                    .ret_shape(db)
                    .unwrap_or_else(|| Shape::Owned(callable.ret_ty(db)));
                normalize_ty(db, ret, scope, assumptions).view_misuse(db)
            });
        if let Some((ty, position)) = misuse {
            self.diags.push(
                BodyDiag::ViewInstantiation {
                    primary: span,
                    ty,
                    position,
                }
                .into(),
            );
        }
    }

    /// A state-only type is never a value: it lives at its storage place.
    fn check_state_only_value(
        &mut self,
        ty: TyId<'db>,
        span: DynLazySpan<'db>,
        position: &'static str,
    ) {
        if let Some(collection) = ty.pinned_part(self.db) {
            let diag = TyLowerDiag::StateOnlyValue {
                span,
                ty,
                collection,
                position,
            };
            self.diags.push(TyDiagCollection::from(diag).into());
        }
    }

    /// A call constructing a state-only value, or instantiating its callee
    /// so that a state-only value would pass through an `own` parameter or
    /// an owned return. A variant constructor at a projection's yield site
    /// builds the sum shape it yields, not a value.
    fn check_state_only_call(
        &mut self,
        callable: &Callable<'db>,
        expr: ExprId,
        span: DynLazySpan<'db>,
    ) {
        let db = self.db;
        if let CallableDef::VariantCtor(_) = callable.callable_def {
            if matches!(self.body.yield_shape(expr), Some(Shape::Sum { .. })) {
                return;
            }
            let ty = self.body.expr_prop(db, expr).ty;
            return self.check_state_only_value(ty, span, "constructed as a value");
        }
        if let CallableDef::StructCtor(_) = callable.callable_def {
            let ty = self.body.expr_prop(db, expr).ty;
            return self.check_state_only_value(ty, span, "constructed as a value");
        }
        // A callee's declared signature is checked where it is declared.
        let def = callable.callable_def;
        if callable.generic_args().is_empty()
            || matches!(def, CallableDef::Func(func) if !func.diags_state_only_types(db).is_empty())
        {
            return;
        }
        let Some(body) = self.body.body() else {
            return;
        };
        let (scope, assumptions) = (body.scope(), self.assumptions);
        let value = callable
            .input_modes(db)
            .into_iter()
            .find_map(|(mode, ty)| {
                let ty = normalize_ty(db, ty, scope, assumptions);
                (mode == FuncParamMode::Own)
                    .then(|| ty.pinned_part(db).map(|collection| (ty, collection)))?
            })
            .or_else(|| {
                let ret = callable
                    .ret_shape(db)
                    .unwrap_or_else(|| Shape::Owned(callable.ret_ty(db)));
                normalize_ty(db, ret, scope, assumptions).state_only_value(db)
            });
        if let Some((ty, collection)) = value {
            let diag = TyLowerDiag::StateOnlyValue {
                span,
                ty,
                collection,
                position: "passed or returned by value",
            };
            self.diags.push(TyDiagCollection::from(diag).into());
        }
    }

    fn check_wf(&mut self, site: BodyPathSite<'db>, ty: Option<TyId<'db>>, span: DynLazySpan<'db>) {
        let receivers = self.path_formed_types.remove(&site);
        let ty = ty.filter(|ty| {
            !ty.flags(self.db)
                .intersects(TyFlags::HAS_INVALID | TyFlags::HAS_VAR)
        });
        if ty.is_none() && receivers.is_none() {
            return;
        }

        let scope = receivers
            .as_ref()
            .map_or_else(|| self.body.body().unwrap().scope(), |entry| entry.scope);
        let solve_cx = TraitSolveCx::new(self.db, scope).with_assumptions(self.assumptions);
        // A bound reported where a type is written in a statement
        // (`check_written_tys`), as in `let x: Foo<Bad> = make()`, is not
        // reported again for the statement's expressions whose types have it,
        // nor is the trait of a projection, checked wherever the projection is
        // written.
        let reported_where_written = |goal| {
            if self.stmts.is_empty() {
                self.written_goals.contains(&(None, goal))
            } else {
                self.stmts
                    .iter()
                    .any(|&stmt| self.written_goals.contains(&(Some(stmt), goal)))
            }
        };
        let reported_unformable_where_written = |err| {
            if self.stmts.is_empty() {
                self.written_unformable.contains(&(None, err))
            } else {
                self.stmts
                    .iter()
                    .any(|&stmt| self.written_unformable.contains(&(Some(stmt), err)))
            }
        };
        let wf = match receivers {
            Some(entry) => {
                check_written_type_wf(self.db, solve_cx, ty, &entry.types, scope, self.assumptions)
            }
            None => check_ty_wf(self.db, solve_cx, ty.unwrap()),
        };
        match wf {
            WellFormedness::IllFormed { goal, .. }
                if !reported_where_written(goal)
                    && !ty
                        .is_some_and(|ty| projection_trait_insts(self.db, ty).contains(&goal)) =>
            {
                self.diags
                    .extend(wf.diag(self.db, span, true).map(Into::into));
            }
            WellFormedness::UnformableGoal(err) if !reported_unformable_where_written(err) => {
                self.diags
                    .extend(wf.diag(self.db, span, true).map(Into::into));
            }
            _ => {}
        }
    }
}

/// The trait references of the projections in `ty`.
fn projection_trait_insts<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Vec<TraitInstId<'db>> {
    struct Projections<'db> {
        db: &'db dyn HirAnalysisDb,
        insts: Vec<TraitInstId<'db>>,
    }
    impl<'db> TyVisitor<'db> for Projections<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            match ty.data(self.db) {
                TyData::AssocTy(assoc) => self.insts.push(assoc.trait_.as_predicate(self.db)),
                TyData::QualifiedTy(inst) => self.insts.push(*inst),
                _ => {}
            }
            walk_ty(self, ty);
        }
    }
    let mut projections = Projections {
        db,
        insts: Vec::new(),
    };
    ty.visit_with(&mut projections);
    projections.insts
}

/// The provider two joined accesses share, if any. Accesses backed by
/// different providers join only at yield sites, where the access checker
/// requires one address space per instantiation.
pub(super) fn merged_borrow_provider(
    previous: Option<AddressSpace>,
    current: Option<AddressSpace>,
) -> Option<AddressSpace> {
    previous
        .zip(current)
        .and_then(|(previous, current)| (previous == current).then_some(previous))
}

#[cfg(test)]
mod smir_lowering_readiness_tests {
    use camino::Utf8PathBuf;

    use crate::{
        hir_def::{Expr, ItemKind, Partial},
        test_db::HirAnalysisTestDb,
    };

    use super::{SmirLoweringReadiness, check_func_body};

    #[test]
    fn unrelated_diagnostic_does_not_hide_an_incomplete_lowering_plan() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("smir_lowering_readiness.fe"),
            r#"
fn callee() -> u256 {
    1
}

fn target() -> u256 {
    let wrong: u256 = true
    callee()
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let target = top_mod
            .all_items(&db)
            .iter()
            .find_map(|item| match item {
                ItemKind::Func(func)
                    if func
                        .name(&db)
                        .to_opt()
                        .is_some_and(|name| name.data(&db) == "target") =>
                {
                    Some(*func)
                }
                _ => None,
            })
            .expect("target function");
        let (diags, checked) = check_func_body(&db, target);
        assert!(
            !diags.is_empty(),
            "fixture must have an unrelated type error"
        );
        // The error leaves `wrong` unchecked, which alone blocks lowering.
        assert_eq!(
            checked.smir_lowering_readiness(&db),
            SmirLoweringReadiness::BlockedByInvalidProgram
        );

        let mut incomplete = checked.clone();
        let body = incomplete.body().expect("target body");
        let call = body
            .exprs(&db)
            .iter()
            .find_map(|(expr, data)| {
                matches!(data, Partial::Present(Expr::Call(..))).then_some(expr)
            })
            .expect("target call");
        assert!(incomplete.semantic_expr_lowering(call).is_some());
        incomplete.tables_mut().semantic_expr_lowering.remove(&call);

        assert_eq!(
            incomplete.smir_lowering_readiness(&db),
            SmirLoweringReadiness::IncompletePlan
        );
    }
}

#[cfg(test)]
mod type_value_tests {
    use crate::test_db::{HirAnalysisTestDb, format_diagnostics};

    #[test]
    fn applied_self_is_not_a_type_constructor() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "self_kind.fe".into(),
            r#"struct Wrapper<T> { value: T }
impl Wrapper<u8> {
    fn concrete() -> Type { Self }
    fn constructor() -> Type<* -> *> { Wrapper }
    fn invalid() -> Type<* -> *> { Self }
}
impl<T> Wrapper<T> {
    fn generic() -> Type { Self }
    fn also_invalid() -> Type<* -> *> { Self }
}"#,
        );
        let (module, _) = db.top_mod(file);
        let diags = db.run_on_top_mod(module);
        let text = format_diagnostics(&db, &diags);
        assert_eq!(diags.len(), 2, "{text}");
        assert!(
            text.contains("fn invalid") && text.contains("fn also_invalid"),
            "{text}"
        );
    }

    #[test]
    fn deferred_while_equality_checks_condition_and_body() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "loops.fe".into(),
            r#"fn same<const B: bool>(_ x: own if B { while B { break }
    u8 } else { u16 })
    -> if B { while B { break }
    u8 } else { u16 } { x }
fn condition<const B: bool>(_ x: own if B { while B { break }
    u8 } else { u16 })
    -> if B { while !B { break }
    u8 } else { u16 } { x }
fn body<const B: bool>(_ x: own if B { while B { break }
    u8 } else { u16 })
    -> if B { while B { continue }
    u8 } else { u16 } { x }
"#,
        );
        let (module, _) = db.top_mod(file);
        let diags = db.run_on_top_mod(module);
        let text = format_diagnostics(&db, &diags);
        assert_eq!(diags.len(), 2, "{text}");
        assert!(
            text.contains("loops.fe:8:")
                && text.contains("loops.fe:12:")
                && text.matches("type mismatch").count() == 2,
            "{text}"
        );
    }

    #[test]
    fn const_root_rejects_unsupported_trait_before_evaluation() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "effects.fe".into(),
            r#"use core::reflect::Reflect
const GOOD: usize uses (Reflect) = 1
const N: usize uses (Copy) = 1
"#,
        );
        let (module, _) = db.top_mod(file);
        let diags = db.run_on_top_mod(module);
        let text = format_diagnostics(&db, &diags);
        assert_eq!(diags.len(), 1, "{text}");
        assert!(text.contains("does not provide `Copy`"), "{text}");
    }

    #[test]
    fn inline_alias_uses_caller_boolean_premises() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "premises.fe".into(),
            r#"trait Flag { const OK: bool }
struct Bounded<U: Flag> where U::OK { value: U }
fn make(_ t: Type) -> Type { Bounded<t> }
type Out<T: Flag, const B: bool> = if B { make(T) } else { u8 }
fn valid<T: Flag>(_ x: own Out<T, true>) -> T where T::OK { x.value }
fn skipped<T: Flag>(_ x: own Out<T, false>) -> u8 { x }
fn missing<T: Flag>(_ x: own Out<T, true>) -> T { x.value }
"#,
        );
        let (module, _) = db.top_mod(file);
        for (name, expected) in [("valid", "Bounded<T>"), ("skipped", "u8"), ("missing", "")] {
            let func = crate::test_db::find_func(&db, module, name);
            let ty = func.arg_tys(&db)[0].instantiate_identity();
            let result = super::normalize_ty(&db, ty, func.scope(), func.assumptions(&db));
            if name == "missing" {
                assert!(result.has_invalid(&db), "{}", result.pretty_print(&db));
            } else {
                assert_eq!(result.pretty_print(&db), expected, "{name}");
            }
        }
    }

    #[test]
    fn higher_kind_from_inferred_call_argument() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "inferred.fe".into(),
            r#"struct Wrapper<T> { value: T }
fn id<T>(_ x: own T) -> T { x }
fn ctor() -> Type<* -> *> { Wrapper }
type Applied = id(ctor())<u8>
type Inferred = id<_>(ctor())<u8>
fn placeholder(_ x: own Inferred) -> Wrapper<u8> { x }
fn valid(_ x: own Applied) -> Wrapper<u8> { x }
type Wrong = id(ctor())<Wrapper>
"#,
        );
        let (module, _) = db.top_mod(file);
        let diags = db.run_on_top_mod(module);
        let text = format_diagnostics(&db, &diags);
        assert_eq!(diags.len(), 1, "{text}");
        assert!(text.contains("type Wrong"), "{text}");
    }

    #[test]
    fn higher_kind_for_callable_constant_and_deferred_application() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "constructors.fe".into(),
            r#"use core::functional::Fn
struct Wrap<T> { value: T }
struct Maker {}
impl Fn() -> Type<* -> *> for Maker {
    fn call(self) -> Type<* -> *> { Wrap }
}
const MK: Maker = Maker {}
fn applied(_ x: own MK()<u8>) -> Wrap<u8> { x }
fn ctor() -> Type<* -> *> { Wrap }
trait Marker {}
impl Marker for ctor()<u8> {}
fn require<T: Marker>(_ x: own T) {}
fn check(_ x: own Wrap<u8>) { require(x) }
"#,
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
    }
}
