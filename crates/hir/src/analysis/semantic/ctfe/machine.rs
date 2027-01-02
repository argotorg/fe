// Diagnostics and CTFE stops are returned on the slow path; salsa's 8-byte ids
// put them just past clippy's 128-byte `Err` threshold.
#![allow(clippy::result_large_err)]

use common::ingot::Ingot;
use cranelift_entity::EntityRef;
use num_bigint::{BigInt, BigUint, Sign};
use num_traits::{One, ToPrimitive, Zero};
use ruint::aliases::U256;
use rustc_hash::FxHashMap;
use salsa::SalsaValue;
use std::rc::Rc;
use tiny_keccak::{Hasher, Keccak};

use crate::{
    analysis::{
        HirAnalysisDb,
        semantic::instance::{
            GenericSubst, ImplEnv, SemanticBodyAdmissionError, SemanticInstance,
            SemanticInstanceKey,
        },
        semantic::{
            BinaryOp, BlockedInfo, ConstDemandKind, ConstDependency, EvalFailure, EvalOutcome,
            FailReason, FieldIndex, Overflow, PrimitiveFault, RuntimeSizeError, SConst, SExpr,
            SLocalId, SOperand, SPlace, SStmt, SStmtId, SStmtKind, STerminatorKind, SemConstId,
            SemConstScalar, SemConstValue, SemOrigin, SemTypeValue, SemanticAccessCheckResult,
            SemanticBody, SemanticConstRef, SemanticDiagnosticId, UnaryOp, VariantIndex,
            access::{body_check, check_const_drops},
            array_const, bool_const, bytes_const,
            consts::instantiate_const_template,
            enum_const, execute_scalar_cast, execute_source_int_binary, execute_source_int_unary,
            int_const, int_in_range, int_ty_shape, normalize_int_to_shape, runtime_size_bytes,
            sem_const_eq, sem_const_from_ty, sem_const_ty, struct_const, tuple_const, unit_const,
            wrapping_pow,
        },
        ty::{
            const_check::{
                CalleeAdmission, EvalProfile, InstanceEffects, requested_eval_profile_for_owner,
            },
            const_ty::{ConstTyData, ConstTyId, reflection_ground, ty_is_fully_ground},
            corelib::{
                AbortIntrinsic, AssetIntrinsic, AttrTarget, CtfeExternIntrinsic,
                MetaExternIntrinsic, NumericExternIntrinsic, OverflowArithmetic, ReflectIntrinsic,
                concrete_usize, ctfe_extern_intrinsic_kind,
            },
            evidence::EvidenceList,
            normalize::normalize_ty,
            provider::AddressSpace,
            trait_resolution::PredicateListId,
            ty_check::{
                BodyOwner, EffectParamSite, LocalBinding, ParamSite, infer_body,
                inference_met_lowering_cycle,
            },
            ty_def::{ConstAbort, InvalidCause, TyBase, TyData, TyId},
            ty_error::first_invalid_ty_cause,
        },
    },
    core::{meta::ReflectedDeclaration, semantic::storage_slot_span},
    hir_def::{ArithBinOp, CompBinOp},
    projection::{IndexSource, Projection},
};

use super::{
    outcome::{
        BlockedFrame, EvalEvidence, EvalReport, EvalResult, EvalStop, FoldAttempt, FoldMissReason,
    },
    request::VerifiedConstValueId,
    service::force_const_term_value_with_steps,
};

#[salsa::tracked(returns(ref))]
fn normal_attr_indices<'db>(
    db: &'db dyn HirAnalysisDb,
    list: crate::hir_def::AttrListId<'db>,
) -> Vec<usize> {
    list.data(db)
        .iter()
        .enumerate()
        .filter_map(|(idx, attr)| matches!(attr, crate::hir_def::Attr::Normal(_)).then_some(idx))
        .collect()
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct CtfeConfig {
    pub step_limit: usize,
    pub const_ref_step_limit: usize,
    pub recursion_limit: usize,
    pub profile: EvalProfile,
}

impl Default for CtfeConfig {
    fn default() -> Self {
        let step_limit = 1_000_000;
        Self {
            step_limit,
            const_ref_step_limit: step_limit,
            recursion_limit: 64,
            profile: EvalProfile::PureType,
        }
    }
}

#[derive(Clone, Copy)]
enum ReflectedFieldSource<'db> {
    Declared(crate::core::semantic::FieldView<'db>),
    StructuralTuple,
    VariantTuple(crate::core::semantic::VariantView<'db>),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum CtfeError<'db> {
    NotConstEvaluable {
        origin: SemOrigin<'db>,
    },
    AssertionFailed {
        origin: SemOrigin<'db>,
        message: Option<String>,
    },
    /// An aborting call was reached.
    Aborted {
        origin: SemOrigin<'db>,
        abort: ConstAbort<'db>,
    },
    InvalidOperation {
        origin: SemOrigin<'db>,
        message: String,
    },
    PendingDependency {
        origin: SemOrigin<'db>,
        message: String,
    },
    /// Located compile-time provider diagnostic emitted via `core::meta::fail`.
    UserFail {
        origin: SemOrigin<'db>,
        report: std::sync::Arc<crate::analysis::diagnostics::UserReport<'db>>,
    },
    InvalidBorrow {
        origin: SemOrigin<'db>,
    },
    InvalidProviderUse {
        origin: SemOrigin<'db>,
    },
    NonConstCall {
        origin: SemOrigin<'db>,
    },
    CapabilityDenied {
        origin: SemOrigin<'db>,
        required: EvalProfile,
    },
    InvalidBody {
        origin: SemOrigin<'db>,
    },
    /// The body fails its semantic analysis, which every body that runs
    /// must pass.
    BodyCheckFailed {
        origin: SemOrigin<'db>,
        diagnostic: SemanticDiagnosticId<'db>,
    },
    DivisionByZero {
        origin: SemOrigin<'db>,
    },
    ArithmeticOverflow {
        origin: SemOrigin<'db>,
    },
    NegativeExponent {
        origin: SemOrigin<'db>,
    },
    OutOfBounds {
        origin: SemOrigin<'db>,
    },
    VariantMismatch {
        origin: SemOrigin<'db>,
    },
    UninitializedLocal {
        origin: SemOrigin<'db>,
    },
    StepLimitExceeded {
        origin: SemOrigin<'db>,
    },
    RecursionLimitExceeded {
        origin: SemOrigin<'db>,
    },
    /// Resource bound exceeded with explicit phase, metric, usage, limit, and
    /// innermost producing quotation span when available.
    LimitExceeded(Box<super::limits::ExhaustionCause<'db>>),
    /// Evaluating the const required its own value (directly or through a
    /// cycle of const items). Produced as the fixpoint-initial value of the
    /// eval queries below, so a recursive definition converges to this error
    /// instead of panicking on the salsa dependency cycle.
    RecursiveConst {
        origin: SemOrigin<'db>,
    },
    CalleeError {
        origin: SemOrigin<'db>,
        callee: SemanticInstance<'db>,
        source: Box<CtfeError<'db>>,
    },
}

impl<'db> CtfeError<'db> {
    pub(super) fn check_pending(
        db: &'db dyn HirAnalysisDb,
        origin: SemOrigin<'db>,
        ty: TyId<'db>,
    ) -> Result<(), Self> {
        if let Some(reason) = crate::analysis::ty::visitor::pending_reason(db, ty) {
            return Err(Self::PendingDependency {
                origin,
                message: reason.message().into(),
            });
        }
        Ok(())
    }

    fn from_invalid_type(
        db: &'db dyn HirAnalysisDb,
        origin: SemOrigin<'db>,
        cause: InvalidCause<'db>,
    ) -> Self {
        match cause {
            InvalidCause::PendingDependency(reason, _) => Self::PendingDependency {
                origin,
                message: reason.message().into(),
            },
            InvalidCause::ConstEvalUserFail { report, .. } => Self::UserFail { origin, report },
            InvalidCause::ConstEvalAssertionFailed { message, .. } => Self::AssertionFailed {
                origin,
                message: message.clone(),
            },
            InvalidCause::ConstEvalDivisionByZero { .. } => Self::DivisionByZero { origin },
            InvalidCause::ConstEvalArithmeticOverflow { .. } => Self::ArithmeticOverflow { origin },
            InvalidCause::ConstEvalNegativeExponent { .. } => Self::NegativeExponent { origin },
            cause => Self::InvalidOperation {
                origin,
                message: cause.pretty_print(db),
            },
        }
    }

    /// Whether the root error (through any `CalleeError` chain) is a
    /// recursive-const error.
    pub fn root_is_recursive_const(&self) -> bool {
        match self {
            CtfeError::RecursiveConst { .. } => true,
            CtfeError::CalleeError { source, .. } => source.root_is_recursive_const(),
            _ => false,
        }
    }
}

#[derive(Clone, Copy)]
enum EvmModularArithmetic {
    Add,
    Mul,
}

// Const-item references are evaluated through these salsa queries (the
// machine calls `eval_const_ref` when it hits an `SConst::Ref`), so a
// recursive const definition is a salsa dependency cycle, not a deep machine
// stack. Each query recovers with `Err(RecursiveConst)` as the fixpoint
// initial value; the machine's ref site keeps that error shape stable across
// iterations (see `SExpr::Const(SConst::Ref(..))` in `eval_expr`), so the
// cycle converges to a recursion error instead of panicking.
#[salsa::tracked(returns(clone), cycle_initial=eval_const_instance_with_evidence_cycle_initial)]
pub fn eval_const_instance_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    profile: EvalProfile,
) -> EvalReport<'db, SemConstId<'db>> {
    let config = CtfeConfig {
        profile,
        ..CtfeConfig::default()
    };
    let mut machine = CtfeMachine::new(db, config);
    let outcome = machine
        .eval_root(
            instance,
            Vec::new(),
            SemOrigin::Body(instance.key(db).owner(db)),
        )
        .into();
    EvalReport {
        outcome,
        evidence: EvalEvidence {
            reflected_ingots: machine.reflected_ingots,
        },
    }
}

fn eval_const_instance_with_evidence_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    instance: SemanticInstance<'db>,
    _profile: EvalProfile,
) -> EvalReport<'db, SemConstId<'db>> {
    EvalReport {
        outcome: EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::RecursiveConst {
            origin: SemOrigin::Body(instance.key(db).owner(db)),
        })),
        evidence: EvalEvidence::default(),
    }
}

pub fn eval_const_instance_with_profile<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    profile: EvalProfile,
) -> EvalOutcome<'db, SemConstId<'db>> {
    eval_const_instance_with_evidence(db, instance, profile).outcome
}

pub fn eval_const_instance<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    let profile = requested_eval_profile_for_owner(db, instance.key(db).owner(db));
    eval_const_instance_with_profile(db, instance, profile)
}

pub(crate) fn eval_const_instance_with_trust_root<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    profile: EvalProfile,
    trust_root: common::ingot::Ingot<'db>,
) -> (EvalReport<'db, SemConstId<'db>>, usize) {
    let config = CtfeConfig {
        profile,
        ..CtfeConfig::default()
    };
    let mut machine = CtfeMachine::new(db, config);
    machine.trust_root = Some(trust_root);
    let outcome = machine
        .eval_root(
            instance,
            Vec::new(),
            SemOrigin::Body(instance.key(db).owner(db)),
        )
        .into();
    (
        EvalReport {
            outcome,
            evidence: EvalEvidence {
                reflected_ingots: machine.reflected_ingots,
            },
        },
        machine.steps,
    )
}

#[salsa::tracked(returns(clone), cycle_initial=eval_const_ref_cycle_initial)]
pub fn eval_const_ref<'db>(
    db: &'db dyn HirAnalysisDb,
    cref: SemanticConstRef<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    let profile = requested_eval_profile_for_owner(db, cref.instance(db).owner(db));
    let config = CtfeConfig {
        profile,
        ..CtfeConfig::default()
    };
    let mut machine = CtfeMachine::new(db, config);
    machine
        .eval_root(
            SemanticInstance::new(db, cref.instance(db)),
            Vec::new(),
            cref.origin(db),
        )
        .into()
}

fn eval_const_ref_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    cref: SemanticConstRef<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::RecursiveConst {
        origin: cref.origin(db),
    }))
}

pub fn eval_body_owner_const_with_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
    profile: EvalProfile,
) -> EvalReport<'db, SemConstId<'db>> {
    let key = SemanticInstanceKey::of(
        db,
        owner,
        subst,
        crate::analysis::semantic::EffectProviderSubst::empty(db),
        ImplEnv::empty(db, owner.scope()),
        EvidenceList::none(db),
    );
    eval_const_instance_with_evidence(db, SemanticInstance::new(db, key), profile)
}

pub fn eval_body_owner_const_with_profile<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
    profile: EvalProfile,
) -> EvalOutcome<'db, SemConstId<'db>> {
    eval_body_owner_const_with_evidence(db, owner, subst, profile).outcome
}

pub fn eval_body_owner_const<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    let profile = requested_eval_profile_for_owner(db, owner);
    eval_body_owner_const_with_profile(db, owner, subst, profile)
}

#[salsa::tracked(returns(clone), cycle_initial=eval_body_owner_const_with_args_cycle_initial)]
pub fn eval_body_owner_const_with_args<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
    args: Vec<SemConstId<'db>>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    let key = SemanticInstanceKey::of(
        db,
        owner,
        subst,
        crate::analysis::semantic::EffectProviderSubst::empty(db),
        ImplEnv::empty(db, owner.scope()),
        EvidenceList::none(db),
    );
    execute_resolved_const_computation(db, key, args, CtfeConfig::default(), SemOrigin::Body(owner))
}

/// Evaluates a `core::derive::Derive` hook (`requires`, `interface`, or
/// `derive`) under `EvalProfile::Reflect` with cross-package subject
/// visibility delegation, returning both the outcome and reflection evidence.
pub(crate) fn eval_derive_hook<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
    grants: crate::core::meta::HookEffects<'db>,
    subject_ty: TyId<'db>,
    request_scope: crate::hir_def::scope_graph::ScopeId<'db>,
) -> EvalReport<'db, SemConstId<'db>> {
    eval_meta_hook(
        db,
        key,
        grants,
        request_scope.ingot(db),
        Some((subject_ty, request_scope)),
    )
}

/// Evaluates a `core::meta::Generate::generate` hook under `EvalProfile::Reflect`
/// (with no subject visibility delegation), returning both the outcome and
/// reflection evidence.
pub(crate) fn eval_generate_hook<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
    grants: crate::core::meta::HookEffects<'db>,
    root: common::ingot::Ingot<'db>,
) -> EvalReport<'db, SemConstId<'db>> {
    eval_meta_hook(db, key, grants, root, None)
}

fn compile_time_root_value<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> CtfeValue<'db> {
    let fields = ty
        .field_types(db)
        .into_iter()
        .map(|field_ty| {
            if field_ty.is_struct(db) {
                CtfeConstValue::struct_(field_ty, Vec::new())
            } else {
                CtfeConstValue::unit()
            }
        })
        .collect();
    CtfeValue::Value(CtfeConstValue::struct_(ty, fields))
}

fn eval_meta_hook<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
    grants: crate::core::meta::HookEffects<'db>,
    root: common::ingot::Ingot<'db>,
    subject_delegation: Option<(TyId<'db>, crate::hir_def::scope_graph::ScopeId<'db>)>,
) -> EvalReport<'db, SemConstId<'db>> {
    let owner = key.owner(db);
    if let Err(message) =
        crate::analysis::ty::core_contract::validate_core_reflect_meta_contract(db, owner.scope())
    {
        return EvalReport {
            outcome: EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::InvalidOperation {
                origin: SemOrigin::Body(owner),
                message,
            })),
            evidence: EvalEvidence::default(),
        };
    }

    let mut effects = Vec::new();
    if let Some(compile_time_ty) = grants.root {
        let root_val = compile_time_root_value(db, compile_time_ty);
        for binding in key.effect_providers(db).providers(db) {
            effects.push((binding.provider_idx, root_val.clone()));
        }
    }

    let config = CtfeConfig {
        profile: EvalProfile::from_caps(grants.caps),
        ..CtfeConfig::default()
    };
    let origin = SemOrigin::Body(owner);
    let mut machine = CtfeMachine::new(db, config);
    machine.trust_root = Some(root);
    machine.derive_subject_delegation = subject_delegation;
    let outcome = match subject_delegation {
        Some((subject_ty, _)) => {
            let subject_arg = crate::analysis::semantic::consts::type_const(db, subject_ty);
            match machine.load_sem_const(subject_arg, origin) {
                Ok(arg) => machine
                    .eval_root_with_effects(
                        SemanticInstance::new(db, key),
                        vec![arg],
                        effects,
                        origin,
                    )
                    .into(),
                Err(stop) => EvalOutcome::from(Err(stop)),
            }
        }
        None => machine
            .eval_root_with_effects(SemanticInstance::new(db, key), Vec::new(), effects, origin)
            .into(),
    };
    EvalReport {
        outcome,
        evidence: EvalEvidence {
            reflected_ingots: machine.reflected_ingots,
        },
    }
}

pub(super) fn execute_resolved_const_computation<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
    args: Vec<SemConstId<'db>>,
    config: CtfeConfig,
    origin: SemOrigin<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    execute_resolved_const_computation_with_steps(db, key, args, config, origin, &mut 0)
}

pub(super) fn execute_resolved_const_computation_with_steps<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
    args: Vec<SemConstId<'db>>,
    config: CtfeConfig,
    origin: SemOrigin<'db>,
    steps: &mut usize,
) -> EvalOutcome<'db, SemConstId<'db>> {
    let mut machine = CtfeMachine::new(db, config);
    machine.steps = *steps;
    let args = args
        .into_iter()
        .map(|arg| machine.load_sem_const(arg, origin))
        .collect::<EvalResult<'db, Vec<_>>>();
    let outcome = match args {
        Ok(args) => machine
            .eval_root(SemanticInstance::new(db, key), args, origin)
            .into(),
        Err(stop) => EvalOutcome::from(Err(stop)),
    };
    *steps = machine.steps;
    outcome
}

fn eval_body_owner_const_with_args_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    owner: BodyOwner<'db>,
    _subst: GenericSubst<'db>,
    _args: Vec<SemConstId<'db>>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::RecursiveConst {
        origin: SemOrigin::Body(owner),
    }))
}

pub(super) struct OptionalFoldBudget<'db> {
    pub(super) remaining_steps: usize,
    const_results: FxHashMap<SemanticInstanceKey<'db>, EvalResult<'db, SemConstId<'db>>>,
}

impl<'db> OptionalFoldBudget<'db> {
    pub(super) fn new(step_limit: usize) -> Self {
        Self {
            remaining_steps: step_limit,
            const_results: FxHashMap::default(),
        }
    }
}

pub(super) fn attempt_optional_const_fold<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &SemanticBody<'db>,
    result_ty: TyId<'db>,
    expr: &SExpr<'db>,
    locals: &[Option<SemConstId<'db>>],
    origin: SemOrigin<'db>,
    budget: &mut OptionalFoldBudget<'db>,
) -> FoldAttempt<'db> {
    // Opportunistic expression folding evaluates a single expression in an
    // isolated throwaway frame and discards any mutations to caller places.
    // Never fold calls with mutable effects, and keep opportunistic call
    // folding restricted to explicit `const fn` callees so ordinary runtime
    // functions and closures stay executable (compile-time contexts enter
    // `CtfeMachine::eval_root` directly under the request's `EvalProfile`).
    if let SExpr::Call {
        callee,
        effect_args,
        ..
    } = expr
        && (effect_args.iter().any(|arg| arg.required_mut)
            || !matches!(callee.key.owner(db), BodyOwner::Func(func, _) if func.is_const(db)))
    {
        return FoldAttempt::NotFoldable(FoldMissReason::ReachedFailure(
            CtfeError::NotConstEvaluable { origin },
        ));
    }
    if budget.remaining_steps == 0 {
        return FoldAttempt::NotFoldable(FoldMissReason::ReachedFailure(
            CtfeError::StepLimitExceeded { origin },
        ));
    }
    let config = CtfeConfig {
        step_limit: budget.remaining_steps,
        const_ref_step_limit: budget.remaining_steps,
        ..CtfeConfig::default()
    };
    let mut machine = CtfeMachine::new(db, config);
    machine.isolate_const_ref_budget = false;
    machine.const_results = std::mem::take(&mut budget.const_results);
    let attempt = match machine.eval_expr_with_locals(body, result_ty, expr.clone(), locals, origin)
    {
        Ok(value) if sem_const_dependency(db, value).is_none() => {
            match VerifiedConstValueId::from_complete_execution(db, value) {
                Ok(value) => FoldAttempt::Folded(value),
                Err(message) => FoldAttempt::InvariantFailure(EvalFailure::Invariant {
                    origin,
                    message: message.into(),
                }),
            }
        }
        Ok(_) => FoldAttempt::InvariantFailure(EvalFailure::Invariant {
            origin,
            message: "optional CTFE fold completed with a dependent value".into(),
        }),
        Err(EvalStop::Blocked(info)) => FoldAttempt::NotFoldable(FoldMissReason::Dependent(info)),
        Err(EvalStop::Failed(EvalFailure::Ctfe(CtfeError::UninitializedLocal { .. }))) => {
            FoldAttempt::NotFoldable(FoldMissReason::UnknownRuntimeInput)
        }
        Err(EvalStop::Failed(EvalFailure::Ctfe(err))) => {
            FoldAttempt::NotFoldable(FoldMissReason::ReachedFailure(err))
        }
        Err(EvalStop::Failed(failure)) => FoldAttempt::InvariantFailure(failure),
    };
    budget.const_results = std::mem::take(&mut machine.const_results);
    budget.remaining_steps = budget.remaining_steps.saturating_sub(machine.steps);
    attempt
}

#[cfg(test)]
thread_local! {
    static REFLECTION_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static VISIBLE_FIELD_INDEX_BUILDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static VISIBLE_FIELD_DECL_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static FIELD_PAYLOAD_LOADS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static EVIDENCE_COLLECTION_RUNS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

macro_rules! reflected_kinds {
    ($($name:ident),+) => {
        #[derive(Clone, Copy)]
        enum ReflectedKind { $($name),+ }
        impl ReflectedKind {
            #[cfg(test)]
            const NAMES: &'static [&'static str] = &[$(stringify!($name)),+];
            const fn name(self) -> &'static str {
                match self {
                    $(Self::$name => stringify!($name)),+
                }
            }
        }
    };
}
reflected_kinds!(
    Unit, Bool, Int, String, Tuple, Array, Struct, Enum, Contract, Func, Never, Other
);

enum ReflectionRequirement<'db> {
    Identity,
    FieldType { owner: TyId<'db> },
    Shape,
    SizeOf,
    Describe,
}

/// Open a nominal constructor with exactly one remaining ordinary type formal.
/// The current type must have kind `* -> *`; applying its original final formal
/// produces the star-kind owner used for field inspection and dependency walks.
fn open_unary_constructor<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
    use crate::analysis::ty::ty_def::Kind;
    if let TyData::TyBase(TyBase::Adt(adt)) = ty.base_ty(db).data(db)
        && let Kind::Abs(pair) = ty.kind(db)
        && pair.0 == Kind::Star
        && pair.1 == Kind::Star
        && let Some([formal]) = adt.params(db).get(ty.generic_args(db).len()..)
        && matches!(formal.data(db), TyData::TyParam(_))
        && matches!(formal.kind(db), Kind::Star)
    {
        TyId::app(db, ty, *formal)
    } else {
        ty
    }
}

/// The nominal head is checked here. Its quoted argument is interpreted in
/// the generated method, where the method's parameters are in scope.
struct CheckedMetaOwner<'db> {
    ty: TyId<'db>,
    fields: usize,
    arg: Option<SemConstId<'db>>,
    arg_cost: usize,
    arg_scopes: &'db [u64],
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct VisibleFieldIndexKey<'db> {
    /// Normalized original queried owner (distinct from opened shape).
    owner: TyId<'db>,
    /// Evaluation stage / profile.
    profile: EvalProfile,
    /// Lexical caller scope governing field visibility.
    caller_scope: crate::hir_def::scope_graph::ScopeId<'db>,
    /// Exact delegated subject and request scope, when active.
    delegation: Option<(TyId<'db>, crate::hir_def::scope_graph::ScopeId<'db>)>,
    /// Enum variant declaration index, or `None` for structs and tuples.
    variant: Option<usize>,
}

#[derive(Clone)]
struct VisibleFieldIndex {
    total_arity: usize,
    visible: Rc<[usize]>,
}

struct CtfeMachine<'db, 'body> {
    db: &'db dyn HirAnalysisDb,
    config: CtfeConfig,
    steps: usize,
    isolate_const_ref_budget: bool,
    instance_cache: FxHashMap<SemanticInstanceKey<'db>, SemanticInstance<'db>>,
    frames: Vec<CtfeFrame<'db, 'body>>,
    /// Memoized results of const-item references evaluated by this machine.
    const_results: FxHashMap<SemanticInstanceKey<'db>, EvalResult<'db, SemConstId<'db>>>,
    /// Const items currently being evaluated, outermost first. A reference to
    /// a const already on this stack is a recursive definition; the machine
    /// owns this check so const recursion never becomes a salsa query cycle.
    const_stack: Vec<SemanticInstanceKey<'db>>,
    /// The projection frame the last call suspended, for its caller to
    /// register as a session.
    opened_session: Option<usize>,
    /// Defining ingots of types inspected by reflection queries during this
    /// evaluation, deduplicated in encounter order.
    reflected_ingots: Vec<Ingot<'db>>,
    /// Per-evaluation cache of successful transitive reflected-package evidence
    /// collections keyed by normalized type. Never stores failures or pending results.
    reflected_evidence_memo: rustc_hash::FxHashSet<TyId<'db>>,
    /// Per-evaluation cache of visible field declaration indices.
    visible_field_indices: FxHashMap<VisibleFieldIndexKey<'db>, VisibleFieldIndex>,
    /// Monotonic counter for lexically closed compile-time bindings and pattern scopes.
    next_scope_id: u64,
    /// Active cross-package `Derive` subject visibility delegation:
    /// `(subject_ty, request_site_scope)`. Strictly scoped to `subject_ty`.
    derive_subject_delegation: Option<(TyId<'db>, crate::hir_def::scope_graph::ScopeId<'db>)>,
    trust_root: Option<common::ingot::Ingot<'db>>,
    /// Per-machine slice cache for opened Salsa `AssetFile` handles, populated
    /// after registering the Salsa dependency via `file.bytes(self.db)`.
    asset_cache: FxHashMap<common::file::AssetFile, std::sync::Arc<[u8]>>,
    /// Cumulative bytes allocated into compile-time string literals from assets.
    code_string_bytes: usize,
}

struct CtfeFrame<'db, 'body> {
    body: &'body SemanticBody<'db>,
    locals: Vec<CtfeSlot<'db>>,
    current: usize,
    statement: usize,
    /// Origin in the caller's body. An isolated expression has no caller.
    call_origin: Option<SemOrigin<'db>>,
    /// A projection frame that yielded and waits for its caller to end the
    /// session; `current` is the slide's first block.
    suspended: bool,
    /// A finished projection frame that later sessions still sit above.
    finished: bool,
    /// The suspended projection frames this frame's calls opened, by call
    /// statement.
    sessions: FxHashMap<SStmtId, usize>,
}

impl<'db, 'body> CtfeFrame<'db, 'body> {
    fn new(body: &'body SemanticBody<'db>, locals: Vec<CtfeSlot<'db>>) -> Self {
        Self {
            body,
            locals,
            current: 0,
            statement: 0,
            call_origin: None,
            suspended: false,
            finished: false,
            sessions: FxHashMap::default(),
        }
    }
}

#[derive(Clone)]
enum CtfeSlot<'db> {
    Uninit,
    Init(CtfeValue<'db>),
}

#[derive(Clone)]
enum CtfeValue<'db> {
    Value(CtfeConstValue<'db>),
    Ref(CtfeRef),
}

#[derive(Clone)]
struct CtfeConstValue<'db> {
    kind: CtfeConstKind<'db>,
}

#[derive(Clone)]
enum CtfeConstKind<'db> {
    Interned(VerifiedConstValueId<'db>),
    Unit,
    Type(SemTypeValue<'db>),
    Bool(bool),
    Int {
        ty: TyId<'db>,
        value: CtfeInt,
    },
    Bytes {
        ty: TyId<'db>,
        bytes: Rc<[u8]>,
    },
    Tuple {
        ty: TyId<'db>,
        elems: Rc<[CtfeConstValue<'db>]>,
    },
    Struct {
        ty: TyId<'db>,
        fields: Rc<[CtfeConstValue<'db>]>,
    },
    Array {
        ty: TyId<'db>,
        elems: Rc<[CtfeConstValue<'db>]>,
    },
    Enum {
        ty: TyId<'db>,
        variant: VariantIndex,
        fields: Rc<[CtfeConstValue<'db>]>,
    },
    Meta {
        ty: TyId<'db>,
        value: crate::core::meta::MetaValue<'db>,
    },
    Asset {
        ty: TyId<'db>,
        file: common::file::AssetFile,
    },
}

#[derive(Clone)]
enum CtfeInt {
    Word { bits: u16, signed: bool, word: U256 },
    Big(BigInt),
}

impl<'db> CtfeConstValue<'db> {
    fn unit() -> Self {
        Self {
            kind: CtfeConstKind::Unit,
        }
    }

    fn bool(value: bool) -> Self {
        Self {
            kind: CtfeConstKind::Bool(value),
        }
    }

    fn int(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, value: BigInt) -> Self {
        Self {
            kind: CtfeConstKind::Int {
                ty,
                value: CtfeInt::from_bigint(db, ty, value),
            },
        }
    }

    fn int_word(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, word: U256) -> Self {
        let value = match int_ty_shape(db, ty) {
            Some((bits, signed)) => CtfeInt::from_word(bits, signed, word),
            None => CtfeInt::Big(bigint_from_u256(word)),
        };
        Self {
            kind: CtfeConstKind::Int { ty, value },
        }
    }

    fn tuple(ty: TyId<'db>, elems: Vec<CtfeConstValue<'db>>) -> Self {
        Self {
            kind: CtfeConstKind::Tuple {
                ty,
                elems: elems.into(),
            },
        }
    }

    fn struct_(ty: TyId<'db>, fields: Vec<CtfeConstValue<'db>>) -> Self {
        Self {
            kind: CtfeConstKind::Struct {
                ty,
                fields: fields.into(),
            },
        }
    }

    fn array(ty: TyId<'db>, elems: Vec<CtfeConstValue<'db>>) -> Self {
        Self {
            kind: CtfeConstKind::Array {
                ty,
                elems: elems.into(),
            },
        }
    }

    fn enum_(ty: TyId<'db>, variant: VariantIndex, fields: Vec<CtfeConstValue<'db>>) -> Self {
        Self {
            kind: CtfeConstKind::Enum {
                ty,
                variant,
                fields: fields.into(),
            },
        }
    }

    fn meta(ty: TyId<'db>, value: crate::core::meta::MetaValue<'db>) -> Self {
        Self {
            kind: CtfeConstKind::Meta { ty, value },
        }
    }

    fn asset(ty: TyId<'db>, file: common::file::AssetFile) -> Self {
        Self {
            kind: CtfeConstKind::Asset { ty, file },
        }
    }

    fn contains_asset(&self) -> bool {
        match &self.kind {
            CtfeConstKind::Asset { .. } => true,
            CtfeConstKind::Tuple { elems, .. } | CtfeConstKind::Array { elems, .. } => {
                elems.iter().any(Self::contains_asset)
            }
            CtfeConstKind::Struct { fields, .. } | CtfeConstKind::Enum { fields, .. } => {
                fields.iter().any(Self::contains_asset)
            }
            CtfeConstKind::Interned(_)
            | CtfeConstKind::Unit
            | CtfeConstKind::Type(_)
            | CtfeConstKind::Bool(_)
            | CtfeConstKind::Int { .. }
            | CtfeConstKind::Bytes { .. }
            | CtfeConstKind::Meta { .. } => false,
        }
    }

    fn concrete(db: &'db dyn HirAnalysisDb, value: VerifiedConstValueId<'db>) -> Self {
        let kind = match value.value().value(db) {
            SemConstValue::Unit => CtfeConstKind::Unit,
            SemConstValue::Type(ty) => CtfeConstKind::Type(*ty),
            SemConstValue::Meta { ty, value } => CtfeConstKind::Meta {
                ty: *ty,
                value: value.clone(),
            },
            SemConstValue::Scalar {
                value: SemConstScalar::Bool(value),
                ..
            } => CtfeConstKind::Bool(*value),
            SemConstValue::Scalar {
                ty,
                value: SemConstScalar::Int { value },
            } => CtfeConstKind::Int {
                ty: *ty,
                value: CtfeInt::from_bigint(db, *ty, value.clone()),
            },
            SemConstValue::Scalar {
                ty,
                value: SemConstScalar::Bytes(bytes),
            } => CtfeConstKind::Bytes {
                ty: *ty,
                bytes: Rc::from(bytes.as_slice()),
            },
            SemConstValue::Tuple { .. }
            | SemConstValue::Struct { .. }
            | SemConstValue::Array { .. }
            | SemConstValue::Enum { .. } => CtfeConstKind::Interned(value),
            SemConstValue::Description(..) => unreachable!("verified CTFE value is dependent"),
        };
        Self { kind }
    }

    fn expand_sem_const_shallow(
        db: &'db dyn HirAnalysisDb,
        value: VerifiedConstValueId<'db>,
    ) -> Self {
        let kind = match value.value().value(db) {
            SemConstValue::Unit => CtfeConstKind::Unit,
            SemConstValue::Type(ty) => CtfeConstKind::Type(*ty),
            SemConstValue::Meta { ty, value } => CtfeConstKind::Meta {
                ty: *ty,
                value: value.clone(),
            },
            SemConstValue::Scalar {
                value: SemConstScalar::Bool(value),
                ..
            } => CtfeConstKind::Bool(*value),
            SemConstValue::Scalar {
                ty,
                value: SemConstScalar::Int { value },
            } => CtfeConstKind::Int {
                ty: *ty,
                value: CtfeInt::from_bigint(db, *ty, value.clone()),
            },
            SemConstValue::Scalar {
                ty,
                value: SemConstScalar::Bytes(bytes),
            } => CtfeConstKind::Bytes {
                ty: *ty,
                bytes: Rc::from(bytes.as_slice()),
            },
            SemConstValue::Description(..) => unreachable!("verified CTFE value is dependent"),
            SemConstValue::Tuple { ty, .. } => CtfeConstKind::Tuple {
                ty: *ty,
                elems: value
                    .aggregate_children(db)
                    .into_iter()
                    .map(|child| Self::concrete(db, child))
                    .collect::<Vec<_>>()
                    .into(),
            },
            SemConstValue::Struct { ty, .. } => CtfeConstKind::Struct {
                ty: *ty,
                fields: value
                    .aggregate_children(db)
                    .into_iter()
                    .map(|child| Self::concrete(db, child))
                    .collect::<Vec<_>>()
                    .into(),
            },
            SemConstValue::Array { ty, .. } => CtfeConstKind::Array {
                ty: *ty,
                elems: value
                    .aggregate_children(db)
                    .into_iter()
                    .map(|child| Self::concrete(db, child))
                    .collect::<Vec<_>>()
                    .into(),
            },
            SemConstValue::Enum { ty, variant, .. } => CtfeConstKind::Enum {
                ty: *ty,
                variant: *variant,
                fields: value
                    .aggregate_children(db)
                    .into_iter()
                    .map(|child| Self::concrete(db, child))
                    .collect::<Vec<_>>()
                    .into(),
            },
        };
        Self { kind }
    }

    fn materialize(&self, db: &'db dyn HirAnalysisDb) -> SemConstId<'db> {
        match &self.kind {
            CtfeConstKind::Interned(value) => value.value(),
            CtfeConstKind::Unit => unit_const(db),
            CtfeConstKind::Type(ty) => SemConstId::new(db, SemConstValue::Type(*ty)),
            CtfeConstKind::Bool(value) => bool_const(db, *value),
            CtfeConstKind::Int { ty, value } => int_const(db, *ty, value.to_bigint()),
            CtfeConstKind::Bytes { ty, bytes } => bytes_const(db, *ty, bytes.to_vec()),
            CtfeConstKind::Tuple { ty, elems } => tuple_const(
                db,
                *ty,
                elems
                    .iter()
                    .map(|elem| elem.materialize(db))
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
            ),
            CtfeConstKind::Struct { ty, fields } => struct_const(
                db,
                *ty,
                fields
                    .iter()
                    .map(|field| field.materialize(db))
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
            ),
            CtfeConstKind::Array { ty, elems } => array_const(
                db,
                *ty,
                elems
                    .iter()
                    .map(|elem| elem.materialize(db))
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
            ),
            CtfeConstKind::Enum {
                ty,
                variant,
                fields,
            } => enum_const(
                db,
                *ty,
                *variant,
                fields
                    .iter()
                    .map(|field| field.materialize(db))
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
            ),
            CtfeConstKind::Meta { ty, value } => SemConstId::new(
                db,
                SemConstValue::Meta {
                    ty: *ty,
                    value: value.clone(),
                },
            ),
            CtfeConstKind::Asset { ty, .. } => struct_const(db, *ty, Box::new([])),
        }
    }

    fn ty(&self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        match &self.kind {
            CtfeConstKind::Interned(value) => sem_const_ty(db, value.value()),
            CtfeConstKind::Unit => TyId::unit(db),
            CtfeConstKind::Type(ty) => ty.value_ty(db),
            CtfeConstKind::Meta { ty, .. } | CtfeConstKind::Asset { ty, .. } => *ty,
            CtfeConstKind::Bool(_) => TyId::bool(db),
            CtfeConstKind::Int { ty, .. }
            | CtfeConstKind::Bytes { ty, .. }
            | CtfeConstKind::Tuple { ty, .. }
            | CtfeConstKind::Struct { ty, .. }
            | CtfeConstKind::Array { ty, .. }
            | CtfeConstKind::Enum { ty, .. } => *ty,
        }
    }
}

impl CtfeInt {
    fn from_bigint<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, value: BigInt) -> Self {
        let Some((bits, signed)) = int_ty_shape(db, ty) else {
            return Self::Big(value);
        };
        let value = normalize_int_to_shape(value, bits, false);
        Self::Word {
            bits,
            signed,
            word: u256_from_bigint(&value),
        }
    }

    fn from_word(bits: u16, signed: bool, word: U256) -> Self {
        let word = if bits == 0 {
            U256::ZERO
        } else if bits < 256 {
            word & ((U256::from(1u8) << usize::from(bits)) - U256::from(1u8))
        } else {
            word
        };
        Self::Word { bits, signed, word }
    }

    fn to_bigint(&self) -> BigInt {
        match self {
            CtfeInt::Word { bits, signed, word } => {
                let unsigned = bigint_from_u256(*word);
                if *signed && *bits > 0 {
                    let sign_bit = BigInt::one() << usize::from(bits - 1);
                    if unsigned >= sign_bit {
                        return unsigned - (BigInt::one() << usize::from(*bits));
                    }
                }
                unsigned
            }
            CtfeInt::Big(value) => value.clone(),
        }
    }

    fn to_u256(&self) -> U256 {
        match self {
            CtfeInt::Word { word, .. } => *word,
            CtfeInt::Big(value) => {
                u256_from_bigint(&normalize_int_to_shape(value.clone(), 256, false))
            }
        }
    }
}

fn u256_from_bigint(value: &BigInt) -> U256 {
    let (_, bytes) = value.to_bytes_be();
    let mut out = [0u8; 32];
    let bytes = if bytes.len() > out.len() {
        &bytes[bytes.len() - out.len()..]
    } else {
        &bytes
    };
    let offset = out.len() - bytes.len();
    out[offset..].copy_from_slice(bytes);
    U256::from_be_bytes(out)
}

fn bigint_from_u256(value: U256) -> BigInt {
    BigInt::from_bytes_be(Sign::Plus, &value.to_be_bytes::<32>())
}

fn signed_word_is_negative(bits: u16, word: U256) -> bool {
    bits > 0 && word.bit(usize::from(bits - 1))
}

fn sign_extend_word(bits: u16, word: U256) -> U256 {
    if bits == 0 || bits == 256 || !signed_word_is_negative(bits, word) {
        word
    } else {
        word | (U256::MAX << usize::from(bits))
    }
}

fn wrapping_shift_word(bits: u16, signed: bool, lhs: U256, rhs: U256, left: bool) -> U256 {
    if rhs >= U256::from(256u16) {
        if left || !signed || !signed_word_is_negative(bits, lhs) {
            U256::ZERO
        } else {
            U256::MAX
        }
    } else if left {
        lhs.wrapping_shl(rhs.wrapping_to::<usize>())
    } else if signed {
        sign_extend_word(bits, lhs).arithmetic_shr(rhs.wrapping_to::<usize>())
    } else {
        lhs.wrapping_shr(rhs.wrapping_to::<usize>())
    }
}

fn expect_binary_args<'a, 'db>(
    args: &'a [CtfeConstValue<'db>],
    origin: SemOrigin<'db>,
) -> Result<(&'a CtfeConstValue<'db>, &'a CtfeConstValue<'db>), CtfeError<'db>> {
    let [lhs, rhs] = args else {
        return Err(CtfeError::NotConstEvaluable { origin });
    };
    Ok((lhs, rhs))
}

fn checked_result<'db>(
    value: BigInt,
    machine: &CtfeMachine<'db, '_>,
    result_ty: TyId<'db>,
    origin: SemOrigin<'db>,
) -> Result<BigInt, CtfeError<'db>> {
    if !machine.int_in_range(result_ty, &value) {
        return Err(CtfeError::ArithmeticOverflow { origin });
    }
    Ok(value)
}

pub(super) fn primitive_error<'db>(
    origin: SemOrigin<'db>,
    fault: PrimitiveFault,
) -> CtfeError<'db> {
    match fault {
        PrimitiveFault::ArithmeticOverflow => CtfeError::ArithmeticOverflow { origin },
        PrimitiveFault::DivisionByZero => CtfeError::DivisionByZero { origin },
        PrimitiveFault::NegativeExponent => CtfeError::NegativeExponent { origin },
        PrimitiveFault::UnsupportedCast => CtfeError::NotConstEvaluable { origin },
        PrimitiveFault::InvalidCast => CtfeError::InvalidOperation {
            origin,
            message: "unsupported cast in CTFE".into(),
        },
        PrimitiveFault::OutsideSupportedSubset => CtfeError::InvalidOperation {
            origin,
            message: "unsupported primitive operation in CTFE".into(),
        },
    }
}

fn int_bounds(bits: u16, signed: bool) -> (BigInt, BigInt) {
    if signed {
        let half = BigInt::one() << (usize::from(bits) - 1);
        (-half.clone(), half - BigInt::one())
    } else {
        (
            BigInt::zero(),
            (BigInt::one() << usize::from(bits)) - BigInt::one(),
        )
    }
}

pub(super) fn sem_const_dependency<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
) -> Option<ConstDependency<'db>> {
    match value.value(db) {
        SemConstValue::Description(term) => Some(ConstDependency::Value(TyId::const_ty(db, *term))),
        SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => elems
            .iter()
            .copied()
            .find_map(|elem| sem_const_dependency(db, elem)),
        SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => fields
            .iter()
            .copied()
            .find_map(|field| sem_const_dependency(db, field)),
        SemConstValue::Unit
        | SemConstValue::Type(_)
        | SemConstValue::Meta { .. }
        | SemConstValue::Scalar { .. } => None,
    }
}

impl<'db> CtfeValue<'db> {
    fn concrete(db: &'db dyn HirAnalysisDb, value: VerifiedConstValueId<'db>) -> Self {
        Self::Value(CtfeConstValue::concrete(db, value))
    }
}

#[derive(Clone)]
struct CtfeRef {
    frame: usize,
    root: SLocalId,
    path: Box<[CtfePathElem]>,
}

#[derive(Clone)]
enum CtfePathElem {
    Field(FieldIndex),
    VariantField {
        variant: VariantIndex,
        field: FieldIndex,
    },
    Index(usize),
}

/// A value reached by projection, still borrowed from where it lives: a
/// frame's value or an interned constant. Projecting copies nothing, not
/// even the siblings of an interned child, so only a load pays for a value.
#[derive(Clone, Copy)]
enum CtfeProjected<'a, 'db> {
    Local(&'a CtfeConstValue<'db>),
    Interned(VerifiedConstValueId<'db>),
    Byte(u8),
}

impl<'a, 'db> CtfeProjected<'a, 'db> {
    fn project(
        self,
        db: &'db dyn HirAnalysisDb,
        elem: &CtfePathElem,
        origin: SemOrigin<'db>,
    ) -> Result<Self, CtfeError<'db>> {
        let invalid = || CtfeError::InvalidOperation {
            origin,
            message: "invalid const projection".into(),
        };
        match self {
            Self::Local(value) => {
                let (children, idx) = match (&value.kind, elem) {
                    (CtfeConstKind::Interned(value), _) => {
                        return Self::Interned(*value).project(db, elem, origin);
                    }
                    (
                        CtfeConstKind::Tuple { elems, .. }
                        | CtfeConstKind::Struct { fields: elems, .. },
                        CtfePathElem::Field(field),
                    ) => (elems, field.0 as usize),
                    (
                        CtfeConstKind::Enum {
                            variant: actual,
                            fields,
                            ..
                        },
                        CtfePathElem::VariantField { variant, field },
                    ) if actual == variant => (fields, field.0 as usize),
                    (CtfeConstKind::Array { elems, .. }, CtfePathElem::Index(index)) => {
                        (elems, *index)
                    }
                    (CtfeConstKind::Bytes { bytes, .. }, CtfePathElem::Index(index)) => {
                        return bytes
                            .get(*index)
                            .map(|byte| Self::Byte(*byte))
                            .ok_or(CtfeError::OutOfBounds { origin });
                    }
                    _ => return Err(invalid()),
                };
                children
                    .get(idx)
                    .map(Self::Local)
                    .ok_or(CtfeError::OutOfBounds { origin })
            }
            Self::Interned(value) => {
                let idx = match (value.value().value(db), elem) {
                    (
                        SemConstValue::Tuple { .. } | SemConstValue::Struct { .. },
                        CtfePathElem::Field(field),
                    ) => field.0 as usize,
                    (
                        SemConstValue::Enum {
                            variant: actual, ..
                        },
                        CtfePathElem::VariantField { variant, field },
                    ) if actual == variant => field.0 as usize,
                    (SemConstValue::Array { .. }, CtfePathElem::Index(index)) => *index,
                    (
                        SemConstValue::Scalar {
                            value: SemConstScalar::Bytes(bytes),
                            ..
                        },
                        CtfePathElem::Index(index),
                    ) => {
                        return bytes
                            .get(*index)
                            .map(|byte| Self::Byte(*byte))
                            .ok_or(CtfeError::OutOfBounds { origin });
                    }
                    _ => return Err(invalid()),
                };
                value
                    .aggregate_child(db, idx)
                    .map(Self::Interned)
                    .ok_or(CtfeError::OutOfBounds { origin })
            }
            Self::Byte(_) => Err(invalid()),
        }
    }

    fn load(self, db: &'db dyn HirAnalysisDb) -> CtfeConstValue<'db> {
        match self {
            Self::Local(value) => value.clone(),
            Self::Interned(value) => CtfeConstValue::concrete(db, value),
            Self::Byte(byte) => CtfeConstValue::int(db, TyId::u8(db), byte.into()),
        }
    }
}

impl<'db, 'body> CtfeMachine<'db, 'body> {
    fn new(db: &'db dyn HirAnalysisDb, config: CtfeConfig) -> Self {
        Self {
            db,
            config,
            steps: 0,
            isolate_const_ref_budget: true,
            instance_cache: FxHashMap::default(),
            frames: Vec::new(),
            opened_session: None,
            const_results: FxHashMap::default(),
            const_stack: Vec::new(),
            reflected_ingots: Vec::new(),
            reflected_evidence_memo: rustc_hash::FxHashSet::default(),
            visible_field_indices: FxHashMap::default(),
            next_scope_id: 1,
            derive_subject_delegation: None,
            trust_root: None,
            asset_cache: FxHashMap::default(),
            code_string_bytes: 0,
        }
    }

    fn instance_for_key(&mut self, key: SemanticInstanceKey<'db>) -> SemanticInstance<'db> {
        if let Some(instance) = self.instance_cache.get(&key).copied() {
            return instance;
        }
        let instance = SemanticInstance::new(self.db, key);
        self.instance_cache.insert(key, instance);
        instance
    }

    fn eval_root(
        &mut self,
        instance: SemanticInstance<'db>,
        args: Vec<CtfeValue<'db>>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, SemConstId<'db>> {
        self.eval_root_with_effects(instance, args, Vec::new(), origin)
    }

    fn ensure_core_contract(
        &self,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        crate::analysis::ty::core_contract::validate_core_reflect_meta_contract(self.db, scope)
            .map_err(|message| CtfeError::InvalidOperation { origin, message })
    }

    fn ensure_core_intrinsic_contract(
        &self,
        func: crate::hir_def::Func<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        crate::analysis::ty::core_contract::verify_authorized_core_intrinsic(self.db, func)
            .map_err(|message| CtfeError::InvalidOperation { origin, message })
    }

    fn eval_root_with_effects(
        &mut self,
        instance: SemanticInstance<'db>,
        args: Vec<CtfeValue<'db>>,
        effects: Vec<(u32, CtfeValue<'db>)>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, SemConstId<'db>> {
        if self.config.profile.allows_reflection() || self.config.profile.allows_assets() {
            self.ensure_core_contract(instance.key(self.db).owner(self.db).scope(), origin)?;
        }
        for arg in &args {
            match arg {
                CtfeValue::Value(value) => {
                    if let Some(dependency) =
                        sem_const_dependency(self.db, value.materialize(self.db))
                    {
                        return Err(EvalStop::Blocked(BlockedInfo::new(
                            ConstDemandKind::Value,
                            dependency,
                            origin,
                        )));
                    }
                }
                CtfeValue::Ref(_) => {
                    return Err(EvalStop::Failed(EvalFailure::Invariant {
                        origin,
                        message: "CTFE request input contains a machine reference".into(),
                    }));
                }
            }
        }
        let value = if let BodyOwner::Func(func, mode) = instance.key(self.db).owner(self.db)
            && func.is_extern(self.db)
        {
            self.admit_extern_call(func, mode, origin)?;
            let body = instance
                .admitted_body(self.db)
                .map_err(|_| CtfeError::InvalidBody { origin })?;
            self.frames.push(CtfeFrame::new(body, Vec::new()));
            let result = (|| -> EvalResult<'db, _> {
                let args = self.value_args(args, origin)?;
                self.eval_extern_const_fn(
                    instance,
                    func,
                    instance.key(self.db).typed_body(self.db).result_ty(),
                    &args,
                    origin,
                )
            })();
            self.frames.pop();
            CtfeValue::Value(result?)
        } else {
            self.eval_instance(instance, args, effects, origin)?
        };
        let CtfeValue::Value(value) = value else {
            return Err(CtfeError::InvalidBorrow { origin }.into());
        };
        if value.contains_asset() {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "`core::asset::Asset` handle cannot escape compile-time evaluation".into(),
            }
            .into());
        }
        let value = value.materialize(self.db);
        if sem_const_dependency(self.db, value).is_some() {
            return Err(EvalStop::Failed(EvalFailure::Invariant {
                origin,
                message: "CTFE completed with a symbolic machine value".into(),
            }));
        }
        Ok(value)
    }

    // A Type operand may name a caller's parameter. Suspended projection
    // sessions outlive their calls and cannot supply proofs to siblings.
    fn active_frames(&self) -> impl DoubleEndedIterator<Item = &CtfeFrame<'db, 'body>> {
        self.frames
            .iter()
            .filter(|frame| !frame.suspended && !frame.finished)
    }

    fn active_assumptions(&self) -> PredicateListId<'db> {
        self.active_frames()
            .map(|frame| {
                let key = frame.body.owner.key(self.db);
                key.instantiate_typed_body(self.db)
                    .assumptions()
                    .merge(self.db, key.impl_env(self.db).assumptions(self.db))
            })
            .reduce(|a, b| a.merge(self.db, b))
            .unwrap_or_else(|| PredicateListId::empty_list(self.db))
    }

    fn load_sem_const(
        &mut self,
        value: SemConstId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeValue<'db>> {
        if let SemConstValue::Type(SemTypeValue {
            represented: ty, ..
        }) = value.value(self.db)
        {
            CtfeError::check_pending(self.db, origin, *ty)?;
            if ty.has_invalid(self.db) {
                match ty.invalid_cause(self.db) {
                    Some(
                        crate::analysis::ty::ty_def::InvalidCause::AliasCycle(_)
                        | crate::analysis::ty::ty_def::InvalidCause::TypeLoweringCycle
                        | crate::analysis::ty::ty_def::InvalidCause::ConstEvalRecursiveConst {
                            ..
                        },
                    ) => {
                        return Err(CtfeError::RecursiveConst { origin }.into());
                    }
                    Some(
                        cause @ (InvalidCause::ConstEvalAssertionFailed { .. }
                        | InvalidCause::ConstEvalUserFail { .. }),
                    ) => {
                        return Err(CtfeError::from_invalid_type(self.db, origin, cause).into());
                    }
                    _ => {
                        return Err(CtfeError::InvalidBody { origin }.into());
                    }
                }
            }
            if ty.contains_type_eval(self.db) {
                return Err(EvalStop::Blocked(BlockedInfo::new(
                    ConstDemandKind::Value,
                    ConstDependency::Type(*ty),
                    origin,
                )));
            }
            self.check_type_value_shape(*ty, origin)?;
        }
        if sem_const_dependency(self.db, value).is_some() {
            let term = ConstTyId::new(self.db, ConstTyData::Description(value));
            let value = self.force_term(term, ConstDemandKind::Value, origin)?;
            return Ok(CtfeValue::concrete(self.db, value));
        }
        let value =
            VerifiedConstValueId::from_complete_execution(self.db, value).map_err(|message| {
                EvalStop::Failed(EvalFailure::Invariant {
                    origin,
                    message: message.into(),
                })
            })?;
        Ok(CtfeValue::concrete(self.db, value))
    }

    fn force_term(
        &mut self,
        term: ConstTyId<'db>,
        demand: ConstDemandKind,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, VerifiedConstValueId<'db>> {
        let config = CtfeConfig {
            recursion_limit: self
                .config
                .recursion_limit
                .saturating_sub(self.frames.len().saturating_sub(self.const_stack.len())),
            ..self.config
        };
        force_const_term_value_with_steps(self.db, term, config, origin, &mut self.steps)
            .into_result()
            .map_err(|stop| match stop {
                EvalStop::Blocked(mut info) => {
                    info.demand = demand;
                    EvalStop::Blocked(info)
                }
                stop => stop,
            })
    }

    fn eval_expr_with_locals(
        &mut self,
        body: &'body SemanticBody<'db>,
        result_ty: TyId<'db>,
        expr: SExpr<'db>,
        locals: &[Option<SemConstId<'db>>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, SemConstId<'db>> {
        let mut frame_locals = vec![CtfeSlot::Uninit; body.locals.len()];
        for (idx, value) in locals.iter().copied().enumerate() {
            if let Some(value) = value
                && let Some(slot) = frame_locals.get_mut(idx)
            {
                *slot = CtfeSlot::Init(self.load_sem_const(value, origin)?);
            }
        }
        let frame_idx = self.frames.len();
        self.frames.push(CtfeFrame::new(body, frame_locals));
        let result = match self.eval_expr(frame_idx, result_ty, expr, origin) {
            Ok(CtfeValue::Value(value)) => {
                Self::reject_asset_escape(&value, origin)?;
                Ok(value.materialize(self.db))
            }
            Ok(CtfeValue::Ref(_)) => Err(CtfeError::InvalidBorrow { origin }.into()),
            Err(stop) => Err(stop),
        };
        self.frames.pop();
        result
    }

    /// Evaluates a const-item reference under its own step budget, charging the
    /// caller one step to read the referenced constant value. The const stack
    /// makes recursive definitions a detected error (with the reference site as
    /// the origin) rather than a salsa dependency cycle, and results are
    /// memoized per machine so shared sub-consts are evaluated once.
    fn eval_const_ref_value(
        &mut self,
        cref: SemanticConstRef<'db>,
    ) -> EvalResult<'db, SemConstId<'db>> {
        let origin = cref.origin(self.db);
        self.bump(origin)?;
        let key = cref.instance(self.db);
        if let Some(result) = self.const_results.get(&key) {
            return result.clone();
        }
        if self.const_stack.contains(&key) {
            return Err(CtfeError::RecursiveConst { origin }.into());
        }

        self.const_stack.push(key);
        let saved_budget = self.isolate_const_ref_budget.then(|| {
            let saved = (self.steps, self.config.step_limit);
            self.steps = 0;
            self.config.step_limit = self.config.const_ref_step_limit;
            saved
        });
        let saved_profile = self.config.profile;
        self.config.profile = requested_eval_profile_for_owner(self.db, key.owner(self.db));
        let contract_check =
            if self.config.profile.allows_reflection() || self.config.profile.allows_assets() {
                self.ensure_core_contract(key.owner(self.db).scope(), origin)
            } else {
                Ok(())
            };
        let result = match contract_check {
            Err(err) => Err(err.into()),
            Ok(()) => self
                .eval_instance(
                    SemanticInstance::new(self.db, key),
                    Vec::new(),
                    Vec::new(),
                    origin,
                )
                .and_then(|value| match value {
                    CtfeValue::Value(value) => {
                        Self::reject_asset_escape(&value, origin)?;
                        let value = value.materialize(self.db);
                        if sem_const_dependency(self.db, value).is_some() {
                            Err(EvalStop::Failed(EvalFailure::Invariant {
                                origin,
                                message: "nested CTFE completed with a symbolic value".into(),
                            }))
                        } else {
                            Ok(value)
                        }
                    }
                    CtfeValue::Ref(_) => Err(CtfeError::InvalidBorrow { origin }.into()),
                }),
        };
        if let Some((saved_steps, saved_limit)) = saved_budget {
            self.steps = saved_steps;
            self.config.step_limit = saved_limit;
        }
        self.config.profile = saved_profile;
        self.const_stack.pop();
        self.const_results.insert(key, result.clone());
        result
    }

    fn eval_instance(
        &mut self,
        instance: SemanticInstance<'db>,
        args: Vec<CtfeValue<'db>>,
        effects: Vec<(u32, CtfeValue<'db>)>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeValue<'db>> {
        let owner = instance.key(self.db).owner(self.db);
        if let Err(message) = crate::analysis::semantic::access::trust::check_ctfe_owner_trust(
            self.db,
            *self
                .trust_root
                .get_or_insert_with(|| owner.scope().ingot(self.db)),
            owner,
        ) {
            return Err(CtfeError::InvalidOperation { origin, message }.into());
        }
        let body = self.const_evaluable_body(instance, origin)?;
        if let Some(root) = self.trust_root
            && root != owner.scope().ingot(self.db)
            && let Err(message) = crate::analysis::semantic::access::trust::check_inference_trust(
                self.db, root, owner,
            )
        {
            return Err(CtfeError::InvalidOperation { origin, message }.into());
        }
        // Const-item frames are exempt from the limit: the const stack's
        // cycle check already bounds them (each const is evaluated at most
        // once per path), and a long but finite chain of const definitions
        // is not call recursion.
        if self.frames.len().saturating_sub(self.const_stack.len()) >= self.config.recursion_limit {
            return Err(CtfeError::RecursionLimitExceeded { origin }.into());
        }

        let mut locals = vec![CtfeSlot::Uninit; body.locals.len()];
        let mut arg_locals = match instance.key(self.db).owner(self.db) {
            BodyOwner::Func(func, _) => body
                .entry_locals
                .iter()
                .filter_map(|local| match body.local(*local)?.source? {
                    binding @ (LocalBinding::Param {
                        site: ParamSite::Func(candidate),
                        ..
                    }
                    | LocalBinding::ParamPart {
                        site: ParamSite::Func(candidate),
                        ..
                    }) if candidate == func => Some((
                        instance
                            .key(self.db)
                            .typed_body(self.db)
                            .input_index(binding)?,
                        *local,
                    )),
                    LocalBinding::Local { .. }
                    | LocalBinding::EffectParam { .. }
                    | LocalBinding::Param { .. }
                    | LocalBinding::ParamPart { .. } => None,
                })
                .collect::<Vec<_>>(),
            // A closure's inputs are its environment, then its parameters.
            BodyOwner::Closure { def, .. } => body
                .entry_locals
                .iter()
                .filter_map(|local| match body.local(*local)?.source? {
                    binding @ (LocalBinding::Param {
                        site: ParamSite::Closure(candidate) | ParamSite::ClosureEnv(candidate),
                        ..
                    }
                    | LocalBinding::ParamPart {
                        site: ParamSite::Closure(candidate) | ParamSite::ClosureEnv(candidate),
                        ..
                    }) if candidate == def => Some((
                        instance
                            .key(self.db)
                            .typed_body(self.db)
                            .input_index(binding)?,
                        *local,
                    )),
                    _ => None,
                })
                .collect::<Vec<_>>(),
            BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::ContractInit { .. }
            | BodyOwner::ContractRecvArm { .. } => Vec::new(),
        };
        arg_locals.sort_unstable_by_key(|(idx, _)| *idx);
        if args.len() != arg_locals.len()
            || arg_locals
                .iter()
                .enumerate()
                .any(|(expected, (actual, _))| expected != *actual)
        {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "CTFE call arity mismatch".into(),
            }
            .into());
        }
        for ((_, local), arg) in arg_locals.into_iter().zip(args) {
            let Some(slot) = locals.get_mut(local.index()) else {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: "CTFE call arity mismatch".into(),
                }
                .into());
            };
            *slot = CtfeSlot::Init(arg);
        }
        // Supply the root `Reflect` capability for `const ... uses (Reflect)`
        // items evaluated under `EvalProfile::Reflect`.
        let owner_const = match instance.key(self.db).owner(self.db) {
            BodyOwner::Const(const_) => Some(const_),
            BodyOwner::AnonConstBody { body, .. } => match body.scope().parent_item(self.db) {
                Some(crate::hir_def::ItemKind::Const(const_))
                    if const_.body(self.db).to_opt() == Some(body) =>
                {
                    Some(const_)
                }
                _ => None,
            },
            _ => None,
        };
        if let Some(const_) = owner_const {
            for &local in &body.entry_locals {
                let Some(local_info) = body.local(local) else {
                    continue;
                };
                if let Some(LocalBinding::EffectParam {
                    site: EffectParamSite::Const(site_const),
                    is_mut,
                    ..
                }) = local_info.source
                    && site_const == const_
                {
                    let ty = local_info.ty;
                    let required =
                        requested_eval_profile_for_owner(self.db, BodyOwner::Const(const_));
                    let granted = (!required.allows_reflection()
                        || self.config.profile.allows_reflection())
                        && (!required.allows_assets() || self.config.profile.allows_assets());
                    if !granted || !self.config.profile.is_inspecting() {
                        return Err(CtfeError::CapabilityDenied {
                            origin,
                            required: if required.is_inspecting() {
                                required
                            } else {
                                EvalProfile::Reflect
                            },
                        }
                        .into());
                    }
                    if !is_mut && ty.is_core_compile_time_root(self.db) {
                        locals[local.index()] =
                            CtfeSlot::Init(compile_time_root_value(self.db, ty));
                    } else {
                        return Err(CtfeError::NotConstEvaluable { origin }.into());
                    }
                }
            }
        }
        // Supply the root `CompileTime` capability for expression-bodied
        // generated modules (`mod name = <expr>`).
        if let BodyOwner::ModGenerate { mod_, .. } = instance.key(self.db).owner(self.db) {
            for &local in &body.entry_locals {
                let Some(local_info) = body.local(local) else {
                    continue;
                };
                if let Some(LocalBinding::EffectParam {
                    site: EffectParamSite::ModGenerate(site_mod),
                    is_mut,
                    ..
                }) = local_info.source
                    && site_mod == mod_
                {
                    let ty = local_info.ty;
                    if !self.config.profile.allows_reflection()
                        || !self.config.profile.allows_assets()
                    {
                        return Err(CtfeError::CapabilityDenied {
                            origin,
                            required: EvalProfile::ReflectAndAssets,
                        }
                        .into());
                    }
                    if !is_mut && ty.is_core_compile_time_root(self.db) {
                        locals[local.index()] =
                            CtfeSlot::Init(compile_time_root_value(self.db, ty));
                    } else {
                        return Err(CtfeError::NotConstEvaluable { origin }.into());
                    }
                }
            }
        }
        // Effect positions use their declaration binding index, independently
        // of ordinary argument positions. Never silently drop or invent a slot.
        // A request that supplies no providers (a root evaluation of an
        // effectful function) is unsupported; any other mismatch is malformed.
        let mut effect_locals = body
            .entry_locals
            .iter()
            .filter_map(|local| match body.local(*local)?.source? {
                LocalBinding::EffectParam {
                    site: EffectParamSite::Func(func, mode),
                    idx,
                    is_mut,
                    ..
                } if matches!(
                    instance.key(self.db).owner(self.db),
                    BodyOwner::Func(owner, owner_mode) if owner == func && owner_mode == mode
                ) =>
                {
                    Some((idx as u32, (*local, is_mut)))
                }
                LocalBinding::EffectParam {
                    site: EffectParamSite::Closure(def),
                    idx,
                    is_mut: binding_is_mut,
                    ..
                } if matches!(
                    instance.key(self.db).owner(self.db),
                    BodyOwner::Closure { def: owner, .. } if owner == def
                ) =>
                {
                    // `LocalBinding::effect` marks declared closure effect bindings
                    // mutable while their body is checked, so read those from the
                    // finalized effect row; expanded row components already carry
                    // their exact `binding_is_mut`.
                    let is_mut =
                        crate::analysis::ty::closure::closure_effect_requirements(self.db, def)
                            .get(idx)
                            .map_or(binding_is_mut, |requirement| requirement.is_mut);
                    Some((idx as u32, (*local, is_mut)))
                }
                _ => None,
            })
            .collect::<FxHashMap<_, _>>();
        if effects.is_empty() && !effect_locals.is_empty() {
            return Err(CtfeError::NotConstEvaluable { origin }.into());
        }
        let effect_arity_mismatch = || -> EvalStop<'db> {
            CtfeError::InvalidOperation {
                origin,
                message: "CTFE effect arity mismatch".into(),
            }
            .into()
        };
        if effect_locals.len() != effects.len() {
            return Err(effect_arity_mismatch());
        }
        for (idx, value) in effects {
            let Some((local, is_mut)) = effect_locals.remove(&idx) else {
                return Err(effect_arity_mismatch());
            };
            let valid_kind = if is_mut {
                matches!(value, CtfeValue::Ref(_))
            } else {
                matches!(value, CtfeValue::Value(_))
            };
            if !valid_kind {
                return Err(CtfeError::InvalidBorrow { origin }.into());
            }
            locals[local.index()] = CtfeSlot::Init(value);
        }
        let frame_idx = self.frames.len();
        self.frames.push(CtfeFrame {
            call_origin: Some(origin),
            ..CtfeFrame::new(body, locals)
        });
        let mut result = self.run_frame(frame_idx).and_then(|value| {
            // A projection's frame outlives the call: its caller's `end`
            // runs the slide, and the yield may name the frame's locals.
            if self.frames[frame_idx].suspended {
                self.opened_session = Some(frame_idx);
                return Ok(value);
            }
            if !self.frames[frame_idx].sessions.is_empty() {
                return Err(EvalStop::Failed(EvalFailure::Invariant {
                    origin,
                    message: "CTFE frame returned with an open projection session".into(),
                }));
            }
            // Returning an ordinary value reads the referent before its frame
            // disappears. Returning a capability preserves the ref.
            if let CtfeValue::Ref(r#ref) = &value
                && instance
                    .normalized_result_ty(self.db)
                    .as_capability(self.db)
                    .is_none()
            {
                return self
                    .load_ref_value(r#ref, origin)
                    .map(CtfeValue::Value)
                    .map_err(Into::into);
            }
            // A callee may return a reference into a caller's frame, but never
            // into the frame that is about to be removed.
            if matches!(&value, CtfeValue::Ref(r#ref) if r#ref.frame >= frame_idx) {
                Err(CtfeError::InvalidBorrow { origin }.into())
            } else {
                Ok(value)
            }
        });
        if let Err(EvalStop::Blocked(info)) = &mut result {
            let frame = &self.frames[frame_idx];
            info.frontier.push(BlockedFrame {
                key: instance.key(self.db),
                block: frame.current,
                statement: frame.statement,
            });
        }
        if !(result.is_ok() && self.frames[frame_idx].suspended) {
            self.frames.truncate(frame_idx);
        }
        result
    }

    /// Finishes the session `frame_idx` suspended: runs its slide, then
    /// drops every finished frame on top of the stack.
    fn finish_session(&mut self, frame_idx: usize) -> EvalResult<'db, ()> {
        self.frames[frame_idx].suspended = false;
        self.run_frame(frame_idx)?;
        if self.frames[frame_idx].suspended || !self.frames[frame_idx].sessions.is_empty() {
            return Err(EvalStop::Failed(EvalFailure::Invariant {
                origin: SemOrigin::Synthetic,
                message: "CTFE projection slide left a session open".into(),
            }));
        }
        self.frames[frame_idx].finished = true;
        while self.frames.last().is_some_and(|frame| frame.finished) {
            self.frames.pop();
        }
        Ok(())
    }

    fn admit_instance_effects(
        &self,
        key: SemanticInstanceKey<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, ()> {
        if let Some(mapping) = key.subst(self.db).mapping(self.db) {
            for &arg_ty in mapping.values() {
                CtfeError::check_pending(self.db, origin, arg_ty)?;
                if arg_ty.has_invalid(self.db) {
                    match arg_ty.invalid_cause(self.db) {
                        Some(
                            crate::analysis::ty::ty_def::InvalidCause::AliasCycle(_)
                            | crate::analysis::ty::ty_def::InvalidCause::TypeLoweringCycle
                            | crate::analysis::ty::ty_def::InvalidCause::ConstEvalRecursiveConst {
                                ..
                            },
                        ) => return Err(CtfeError::RecursiveConst { origin }.into()),
                        Some(
                            cause @ (InvalidCause::ConstEvalAssertionFailed { .. }
                            | InvalidCause::ConstEvalUserFail { .. }),
                        ) => {
                            return Err(CtfeError::from_invalid_type(self.db, origin, cause).into());
                        }
                        _ => return Err(CtfeError::InvalidBody { origin }.into()),
                    }
                }
                if arg_ty.contains_type_eval(self.db) {
                    return Err(EvalStop::Blocked(BlockedInfo::new(
                        ConstDemandKind::Value,
                        ConstDependency::Type(arg_ty),
                        origin,
                    )));
                }
            }
        }
        match self.config.profile.admit_instance_effects(self.db, key) {
            InstanceEffects::Pure | InstanceEffects::MemoryProviders => Ok(()),
            InstanceEffects::Unsupported => Err(CtfeError::NotConstEvaluable { origin }.into()),
            InstanceEffects::Blocked(ty) => Err(EvalStop::Blocked(BlockedInfo::new(
                ConstDemandKind::CallableSelection,
                ConstDependency::Type(ty),
                origin,
            ))),
        }
    }

    fn const_evaluable_body(
        &self,
        instance: SemanticInstance<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, &'body SemanticBody<'db>> {
        match instance.key(self.db).owner(self.db) {
            BodyOwner::Func(func, mode)
                if !matches!(
                    self.config.profile.admit_func(self.db, func, mode),
                    CalleeAdmission::Executable
                ) =>
            {
                Err(CtfeError::NotConstEvaluable { origin }.into())
            }
            BodyOwner::ContractInit { .. } | BodyOwner::ContractRecvArm { .. } => {
                Err(CtfeError::NotConstEvaluable { origin }.into())
            }
            BodyOwner::Closure { def, .. } if BodyOwner::closure_parent(self.db, def).is_none() => {
                Err(CtfeError::NotConstEvaluable { origin }.into())
            }
            owner @ (BodyOwner::Func(_, _)
            | BodyOwner::Closure { .. }
            | BodyOwner::Const(_)
            | BodyOwner::ModGenerate { .. }
            | BodyOwner::AnonConstBody { .. }) => {
                if matches!(owner, BodyOwner::Func(..) | BodyOwner::Closure { .. }) {
                    self.admit_instance_effects(instance.key(self.db), origin)?;
                }
                let inferred = infer_body(self.db, owner);
                if let Some(message) = inferred.1.pending_dependency() {
                    return Err(CtfeError::PendingDependency {
                        origin,
                        message: message.to_owned(),
                    }
                    .into());
                }
                if inference_met_lowering_cycle(self.db, inferred) {
                    return Err(CtfeError::InvalidBody { origin }.into());
                }
                if let Some(message) = first_const_eval_invalid_op(self.db, owner, instance) {
                    return Err(CtfeError::InvalidOperation { origin, message }.into());
                }
                // An instance that reaches the instance limits recurses
                // without end, as evaluation past its own limit does.
                let body = instance
                    .admitted_body(self.db)
                    .map_err(|error| match error {
                        SemanticBodyAdmissionError::PendingDependency(message) => {
                            CtfeError::PendingDependency { origin, message }
                        }
                        SemanticBodyAdmissionError::InstanceLimit(_) => {
                            CtfeError::RecursionLimitExceeded { origin }
                        }
                        _ => CtfeError::InvalidBody { origin },
                    })?;
                // Evaluation runs a body as its runtime code would, so the
                // body must pass the analysis code generation requires, plus
                // compile-time trivial-destruction discharge for this instance.
                match body_check(self.db, instance) {
                    SemanticAccessCheckResult::Ok { drops, .. } => {
                        if let Some(ty) =
                            check_const_drops(self.db, instance, drops).map_err(|diagnostic| {
                                CtfeError::BodyCheckFailed {
                                    origin: SemOrigin::Body(owner),
                                    diagnostic,
                                }
                            })?
                        {
                            return Err(EvalStop::Blocked(BlockedInfo::new(
                                ConstDemandKind::Value,
                                ConstDependency::Type(ty),
                                origin,
                            )));
                        }
                        Ok(body)
                    }
                    // A blocked body's errors are reported upstream.
                    SemanticAccessCheckResult::Blocked(_) => {
                        Err(CtfeError::InvalidBody { origin }.into())
                    }
                    SemanticAccessCheckResult::Err(diagnostic) => Err(CtfeError::BodyCheckFailed {
                        origin: SemOrigin::Body(owner),
                        diagnostic: *diagnostic,
                    }
                    .into()),
                }
            }
        }
    }

    fn run_frame(&mut self, frame_idx: usize) -> EvalResult<'db, CtfeValue<'db>> {
        let body = self.frames[frame_idx].body;
        loop {
            let block = &body.blocks[self.frames[frame_idx].current];
            self.frames[frame_idx].statement = 0;
            for stmt in &block.stmts {
                self.bump(stmt.origin)?;
                self.exec_stmt(frame_idx, stmt.clone())?;
                self.frames[frame_idx].statement += 1;
            }
            let term_origin = block.terminator.origin;
            self.bump(term_origin)?;
            match &block.terminator.kind {
                STerminatorKind::Goto(bb) => self.frames[frame_idx].current = bb.index(),
                STerminatorKind::Branch {
                    cond,
                    then_bb,
                    else_bb,
                } => {
                    let cond = self.load_value(frame_idx, *cond, term_origin)?;
                    let cond = self.expect_bool(cond, term_origin)?;
                    self.frames[frame_idx].current = if cond {
                        then_bb.index()
                    } else {
                        else_bb.index()
                    };
                }
                STerminatorKind::MatchEnum {
                    value,
                    cases,
                    default,
                    ..
                } => {
                    let value = self.load_value(frame_idx, *value, term_origin)?;
                    let tag = self.load_enum_variant(&value, term_origin)?;
                    self.frames[frame_idx].current = cases
                        .iter()
                        .find(|(variant, _)| *variant == tag)
                        .map_or_else(|| default.map_or(0, |bb| bb.index()), |(_, bb)| bb.index());
                }
                STerminatorKind::SwitchInt {
                    value,
                    ty,
                    cases,
                    default,
                } => {
                    let value = self.load_value(frame_idx, *value, term_origin)?;
                    let mut value = self.expect_int(value, term_origin)?;
                    if let Some((bits, signed)) = int_ty_shape(self.db, *ty) {
                        value = normalize_int_to_shape(value, bits, signed);
                    }
                    let target = cases
                        .iter()
                        .find(|(key, _)| match key.value(self.db) {
                            SemConstValue::Scalar {
                                value: SemConstScalar::Int { value: key },
                                ..
                            } => *key == value,
                            _ => false,
                        })
                        .map_or(default, |(_, target)| target);
                    self.frames[frame_idx].current = target.index();
                }
                STerminatorKind::Fail(FailReason::Assert { message }) => {
                    return Err(CtfeError::AssertionFailed {
                        origin: term_origin,
                        message: message.map(|message| message.data(self.db).to_string()),
                    }
                    .into());
                }
                STerminatorKind::Unreachable => {
                    return Err(CtfeError::InvalidBody {
                        origin: term_origin,
                    }
                    .into());
                }
                STerminatorKind::Return(Some(value)) => {
                    return Ok(self.read_operand(frame_idx, *value, term_origin)?);
                }
                STerminatorKind::Return(None) => {
                    return Ok(CtfeValue::Value(CtfeConstValue::unit()));
                }
                STerminatorKind::Yield { value, resume } => {
                    let value = self.read_operand(frame_idx, *value, term_origin)?;
                    let frame = &mut self.frames[frame_idx];
                    frame.current = resume.index();
                    frame.suspended = true;
                    return Ok(value);
                }
            }
        }
    }

    fn exec_stmt(&mut self, frame_idx: usize, stmt: SStmt<'db>) -> EvalResult<'db, ()> {
        let origin = stmt.origin;
        match stmt.kind {
            SStmtKind::Assign { dst, expr } => {
                let ty = self.frames[frame_idx].body.locals[dst.index()].ty;
                let value = self.eval_expr(frame_idx, ty, expr, origin)?;
                if let Some(session) = self.opened_session.take() {
                    self.frames[frame_idx].sessions.insert(stmt.id, session);
                }
                self.frames[frame_idx].locals[dst.index()] = CtfeSlot::Init(value);
            }
            SStmtKind::Store { dst, src } => {
                let place = self.resolve_place(frame_idx, &dst, origin)?;
                let CtfeValue::Value(value) = self.read_operand(frame_idx, src, origin)? else {
                    return Err(CtfeError::InvalidBorrow { origin }.into());
                };
                self.store_place(place, value, origin)?;
            }
            SStmtKind::End { access } => {
                if let Some(session) = self.frames[frame_idx].sessions.remove(&access) {
                    self.finish_session(session)?;
                }
            }
            // Access checking rejects compile-time code whose drops may run a
            // `Drop` implementation, so what a drop here destroys needs none.
            SStmtKind::Drop { .. } => {}
        }
        Ok(())
    }

    fn eval_expr(
        &mut self,
        frame_idx: usize,
        result_ty: TyId<'db>,
        expr: SExpr<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeValue<'db>> {
        self.bump(origin)?;
        // Semantic bodies of generic instances are substituted but not
        // normalized, so a local may still be typed `(<u8 as Tr>::A, u16)`.
        // Values carry the normalized type, like the aggregates embedding them.
        let result_ty = self.frames[frame_idx]
            .body
            .owner
            .normalized_ty(self.db, result_ty);
        // Keep the large value-operation frame off recursive call paths.
        match expr {
            SExpr::Call {
                callee,
                args,
                effect_args,
                ..
            } => {
                let mut effects = Vec::with_capacity(effect_args.len());
                for arg in &effect_args {
                    if arg
                        .provider
                        .is_some_and(|space| space != AddressSpace::Memory)
                    {
                        return Err(CtfeError::NotConstEvaluable { origin }.into());
                    }
                    let place = self.resolve_place(frame_idx, &arg.place, origin)?;
                    let r#ref = CtfeRef {
                        frame: place.frame,
                        root: place.root,
                        path: place.path.into_boxed_slice(),
                    };
                    let value = if arg.required_mut {
                        self.ref_target(&r#ref, origin)?;
                        CtfeValue::Ref(r#ref)
                    } else {
                        CtfeValue::Value(self.load_ref_value(&r#ref, origin)?)
                    };
                    effects.push((arg.binding_idx, value));
                }
                let args = self
                    .eval_args(frame_idx, &args, origin)?
                    .into_iter()
                    .collect::<Vec<_>>();
                let instance = self.instance_for_key(callee.key);
                if let BodyOwner::Func(func, mode) = instance.key(self.db).owner(self.db)
                    && func.is_extern(self.db)
                {
                    self.admit_extern_call(func, mode, origin)?;
                    self.admit_instance_effects(instance.key(self.db), origin)?;
                    let value_args = self.value_args(args, origin)?;
                    return self
                        .eval_extern_const_fn(instance, func, result_ty, &value_args, origin)
                        .map(CtfeValue::Value);
                }
                match self.eval_instance(instance, args, effects, origin) {
                    Ok(value) => Ok(value),
                    Err(EvalStop::Blocked(mut info)) => {
                        info.trace.push(instance.key(self.db));
                        Err(EvalStop::Blocked(info))
                    }
                    Err(EvalStop::Failed(EvalFailure::Ctfe(err))) => Err(CtfeError::CalleeError {
                        origin,
                        callee: instance,
                        source: Box::new(err),
                    }
                    .into()),
                    Err(stop) => Err(stop),
                }
            }
            SExpr::Const(SConst::Ref(cref)) => {
                let value = self.eval_const_ref_value(cref).map_err(|stop| match stop {
                    // Re-originating recursion errors at the reference site
                    // keeps the origin an expression of the body being
                    // evaluated, so the eventual diagnostic anchors in the
                    // right body. (It also keeps the error shape stable if
                    // an outer salsa fixpoint iteration replays this site.)
                    EvalStop::Failed(EvalFailure::Ctfe(err)) if err.root_is_recursive_const() => {
                        CtfeError::RecursiveConst {
                            origin: cref.origin(self.db),
                        }
                        .into()
                    }
                    EvalStop::Failed(EvalFailure::Ctfe(err)) => CtfeError::CalleeError {
                        origin: cref.origin(self.db),
                        callee: SemanticInstance::new(self.db, cref.instance(self.db)),
                        source: Box::new(err),
                    }
                    .into(),
                    EvalStop::Blocked(mut info) => {
                        info.trace.push(cref.instance(self.db));
                        EvalStop::Blocked(info)
                    }
                    failure => failure,
                })?;
                self.load_sem_const(value, origin)
            }
            expr => self.eval_value_expr(frame_idx, result_ty, expr, origin),
        }
    }

    fn eval_value_expr(
        &mut self,
        frame_idx: usize,
        result_ty: TyId<'db>,
        expr: SExpr<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeValue<'db>> {
        self.bump(origin)?;
        match expr {
            SExpr::Call { .. } | SExpr::Const(SConst::Ref(..)) => {
                unreachable!("calls are dispatched separately")
            }
            SExpr::Forward(value) => Ok(self.read_operand(frame_idx, value, origin)?),
            SExpr::UseValue(value) => {
                let read = self.read_operand(frame_idx, value, origin)?;
                let body = self.frames[frame_idx].body;
                let source_ty = body
                    .owner
                    .normalized_ty(self.db, body.locals[value.value.index()].ty);
                if source_ty != result_ty
                    && result_ty.as_capability(self.db).is_none()
                    && let CtfeValue::Ref(r#ref) = &read
                {
                    Ok(CtfeValue::Value(self.load_ref_value(r#ref, origin)?))
                } else {
                    Ok(read)
                }
            }
            SExpr::CodeRegionRef { .. } => Err(CtfeError::NotConstEvaluable { origin }.into()),
            SExpr::Const(SConst::Value(value)) => Ok(CtfeValue::concrete(self.db, value)),
            SExpr::Const(SConst::Description(value)) => self.load_sem_const(value, origin),
            SExpr::Const(SConst::Evidence(value)) => {
                let SemConstValue::Description(template) = value.value(self.db) else {
                    return Err(EvalStop::Failed(EvalFailure::Invariant {
                        origin,
                        message: "formal evidence must name a constant template".into(),
                    }));
                };
                let term = instantiate_const_template(
                    self.db,
                    self.frames[frame_idx].body.owner,
                    *template,
                );
                let value = sem_const_from_ty(self.db, TyId::const_ty(self.db, term))
                    .ok_or(CtfeError::InvalidBody { origin })?;
                self.load_sem_const(value, origin)
            }
            SExpr::Const(SConst::Invalid(value)) => self.load_sem_const(value, origin),
            SExpr::Unary { op, value } => {
                let value = self.load_value(frame_idx, value, origin)?;
                Ok(self.eval_unary(result_ty, op, value, origin)?)
            }
            SExpr::Binary { op, lhs, rhs } => {
                let lhs = self.load_value(frame_idx, lhs, origin)?;
                let rhs = self.load_value(frame_idx, rhs, origin)?;
                Ok(self.eval_binary(result_ty, op, lhs, rhs, origin)?)
            }
            SExpr::Cast { value, .. } => {
                let value = self.load_value(frame_idx, value, origin)?;
                Ok(self.eval_cast(result_ty, value, origin)?)
            }
            SExpr::AggregateMake { fields, .. } => {
                let fields = self.eval_value_args(frame_idx, &fields, origin)?;
                Ok(self.make_aggregate_value(result_ty, fields))
            }
            SExpr::ConstructType { op, args } => {
                let args = self.eval_value_args(frame_idx, &args, origin)?;
                Ok(self.eval_construct_type(
                    self.frames[frame_idx].body.owner,
                    result_ty,
                    op,
                    args,
                    origin,
                )?)
            }
            SExpr::ItemQuote { expression, holes } => {
                use crate::core::meta::{
                    CodeData, ItemCode, MetaValue, code_kind_from_ty, merge_open_scopes,
                    sem_const_code_node_count, sem_const_open_scopes,
                };
                let args = self.eval_value_args(frame_idx, &holes, origin)?;
                let Some(kind) = code_kind_from_ty(self.db, result_ty) else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "quotation result type is not `core::meta::Code<K>`".into(),
                    }
                    .into());
                };
                let Some(body) = self.frames[frame_idx].body.template_owner.body(self.db) else {
                    return Err(CtfeError::InvalidBody { origin }.into());
                };
                super::limits::record_quote_construction();
                let budgets = super::limits::current_generation_budgets();
                let Some(mut total_nodes) = crate::core::meta::quote_syntax_cost(
                    self.db,
                    body,
                    expression,
                    budgets.max_code_nodes,
                ) else {
                    return Err(CtfeError::InvalidBody { origin }.into());
                };
                if total_nodes > budgets.max_code_nodes {
                    let quote_site =
                        crate::core::meta::quote_site_for_expr(self.db, body, expression);
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::QuoteConstruction,
                            super::limits::ExhaustionMetric::CodeNodes,
                            total_nodes,
                            budgets.max_code_nodes,
                            origin,
                        )
                        .with_quote_site(quote_site),
                    ))
                    .into());
                }
                let mut open_scopes: Box<[u64]> = Box::new([]);
                let mut materialized_holes = Vec::with_capacity(args.len());
                for arg in args {
                    if arg.contains_asset() {
                        return Err(CtfeError::InvalidOperation {
                            origin,
                            message: "`core::asset::Asset` handle cannot be spliced into `quote`"
                                .into(),
                        }
                        .into());
                    }
                    let hole = arg.materialize(self.db);
                    total_nodes = total_nodes.saturating_add(sem_const_code_node_count(
                        self.db,
                        hole,
                        budgets.max_code_nodes,
                    ));
                    if total_nodes > budgets.max_code_nodes {
                        let quote_site =
                            crate::core::meta::quote_site_for_expr(self.db, body, expression);
                        return Err(CtfeError::LimitExceeded(Box::new(
                            super::limits::ExhaustionCause::new(
                                super::limits::ExhaustionPhase::QuoteConstruction,
                                super::limits::ExhaustionMetric::ExpandedNodes,
                                total_nodes,
                                budgets.max_code_nodes,
                                origin,
                            )
                            .with_quote_site(quote_site),
                        ))
                        .into());
                    }
                    let hole_scopes = sem_const_open_scopes(self.db, hole);
                    if !hole_scopes.is_empty() {
                        open_scopes = merge_open_scopes(&[&open_scopes, &hole_scopes]);
                    }
                    materialized_holes.push(hole);
                }
                let mut captures = Vec::new();
                let mut target_owner = self.frames[frame_idx]
                    .body
                    .owner
                    .key(self.db)
                    .owner(self.db);
                while let BodyOwner::Closure { def, .. } = target_owner {
                    let Some(parent) = BodyOwner::closure_parent(self.db, def) else {
                        break;
                    };
                    target_owner = parent;
                }
                if let BodyOwner::Func(func, _) = target_owner {
                    let mapping = self.frames[..=frame_idx]
                        .iter()
                        .rev()
                        .find_map(|frame| {
                            let key = frame.body.owner.key(self.db);
                            (key.owner(self.db) == target_owner)
                                .then(|| key.subst(self.db).mapping(self.db).as_ref())
                                .flatten()
                        })
                        .or_else(|| {
                            self.frames[frame_idx]
                                .body
                                .owner
                                .key(self.db)
                                .subst(self.db)
                                .mapping(self.db)
                                .as_ref()
                        });
                    if let Some(mapping) = mapping {
                        let full_params = crate::analysis::ty::ty_lower::collect_generic_params(
                            self.db,
                            func.into(),
                        )
                        .params(self.db);
                        for (&param, &val) in full_params.iter().zip(mapping.values().iter()) {
                            match param.data(self.db) {
                                TyData::TyParam(tp) if !tp.is_effect_provider() => {
                                    captures.push((tp.name, val));
                                }
                                TyData::ConstTy(ct) => {
                                    if let crate::analysis::ty::const_ty::ConstTyData::TyParam(
                                        cp,
                                        _,
                                    ) = ct.data(self.db)
                                    {
                                        captures.push((cp.name, val));
                                    }
                                }
                                _ => {}
                            }
                        }
                    }
                }
                let code = ItemCode::with_metadata(
                    kind,
                    CodeData::Quote {
                        body,
                        expr: expression,
                        holes: materialized_holes.into_boxed_slice(),
                        captures: captures.into_boxed_slice(),
                    },
                    total_nodes,
                    open_scopes,
                );
                Ok(CtfeValue::Value(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(code),
                )))
            }
            SExpr::ArrayRepeat { ty, value } => {
                let CtfeValue::Value(value) = self.read_operand(frame_idx, value, origin)? else {
                    return Err(CtfeError::InvalidBorrow { origin }.into());
                };
                CtfeError::check_pending(self.db, origin, ty)?;
                if !ty.is_array(self.db) || ty.has_invalid(self.db) {
                    return Err(CtfeError::InvalidBody { origin }.into());
                }
                let Some(length) = ty.generic_args(self.db).get(1) else {
                    return Err(CtfeError::InvalidBody { origin }.into());
                };
                let TyData::ConstTy(length) = length.data(self.db) else {
                    return Err(CtfeError::InvalidBody { origin }.into());
                };
                let length = self.force_term(*length, ConstDemandKind::ArrayLength, origin)?;
                let SemConstValue::Scalar {
                    value: SemConstScalar::Int { value: length },
                    ..
                } = length.value().value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "array extent is not an integer".into(),
                    }
                    .into());
                };
                let len = length
                    .to_usize()
                    .ok_or(CtfeError::StepLimitExceeded { origin })?;
                self.steps = self
                    .steps
                    .checked_add(len)
                    .filter(|steps| *steps <= self.config.step_limit)
                    .ok_or(CtfeError::StepLimitExceeded { origin })?;
                super::limits::record_ctfe_steps(len);
                Ok(self.make_aggregate_value(result_ty, vec![value; len]))
            }
            SExpr::EnumMake {
                variant, fields, ..
            } => {
                let fields = self.eval_value_args(frame_idx, &fields, origin)?;
                Ok(CtfeValue::Value(CtfeConstValue::enum_(
                    result_ty, variant, fields,
                )))
            }
            SExpr::ReadPlace { place } | SExpr::InspectPlace { place } => {
                let place = self.resolve_place(frame_idx, &place, origin)?;
                let r#ref = CtfeRef {
                    frame: place.frame,
                    root: place.root,
                    path: place.path.into_boxed_slice(),
                };
                Ok(self.load_ref_value(&r#ref, origin).map(CtfeValue::Value)?)
            }
            SExpr::Field { base, field } => {
                let value = self.load_value(frame_idx, base, origin)?;
                Ok(self
                    .project_value(&value, CtfePathElem::Field(field), origin)
                    .map(CtfeValue::Value)?)
            }
            SExpr::Index { base, index } => {
                let value = self.load_value(frame_idx, base, origin)?;
                let index_value = self.load_value(frame_idx, index, origin)?;
                let index = self.index_from_value(index_value, origin)?;
                Ok(self
                    .project_value(&value, CtfePathElem::Index(index), origin)
                    .map(CtfeValue::Value)?)
            }
            SExpr::Borrow {
                place, provider, ..
            } => {
                // Ordinary explicit local borrows also carry Memory metadata.
                // Only frame-backed places are meaningful here: CTFE has no
                // memory outside its frames. Admitted providers are frame
                // locals too, since each effect slot owns a copy of its value.
                if let Some(provider) = provider
                    && (provider != AddressSpace::Memory
                        || place
                            .path
                            .iter()
                            .any(|elem| matches!(elem, Projection::Deref)))
                {
                    return Err(CtfeError::InvalidProviderUse { origin }.into());
                }
                let place = self.resolve_place(frame_idx, &place, origin)?;
                let r#ref = CtfeRef {
                    frame: place.frame,
                    root: place.root,
                    path: place.path.into_boxed_slice(),
                };
                // Forming a borrow checks its projections, as at runtime, even
                // when the borrow is never read or written. The check copies
                // nothing, so it costs no more than resolving the place did.
                self.ref_target(&r#ref, origin)?;
                Ok(CtfeValue::Ref(r#ref))
            }
            SExpr::GetEnumTag { value } => {
                let value = self.load_value(frame_idx, value, origin)?;
                let variant = self.load_enum_variant(&value, origin)?;
                Ok(CtfeValue::Value(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(variant.0),
                )))
            }
            SExpr::IsEnumVariant { value, variant } => {
                let value = self.load_value(frame_idx, value, origin)?;
                let actual = self.load_enum_variant(&value, origin)?;
                Ok(CtfeValue::Value(CtfeConstValue::bool(actual == variant)))
            }
            SExpr::ExtractEnumField {
                value,
                variant,
                field,
            } => {
                let value = self.load_value(frame_idx, value, origin)?;
                Ok(self
                    .enum_extract(&value, variant, field, origin)
                    .map(CtfeValue::Value)?)
            }
            SExpr::CodeRegionOffset { .. } | SExpr::CodeRegionLen { .. } => {
                Err(CtfeError::NotConstEvaluable { origin }.into())
            }
        }
    }

    fn admit_extern_call(
        &self,
        func: crate::hir_def::Func<'db>,
        mode: Option<crate::analysis::ty::ty_def::BorrowKind>,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        match self.config.profile.admit_func(self.db, func, mode) {
            CalleeAdmission::Executable | CalleeAdmission::SymbolicExtern => Ok(()),
            CalleeAdmission::DisallowedExtern => Err(CtfeError::NonConstCall { origin }),
            CalleeAdmission::CapabilityDenied { required } => {
                Err(CtfeError::CapabilityDenied { origin, required })
            }
            CalleeAdmission::UnsupportedEffects => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn value_args(
        &self,
        args: Vec<CtfeValue<'db>>,
        origin: SemOrigin<'db>,
    ) -> Result<Vec<CtfeConstValue<'db>>, CtfeError<'db>> {
        args.into_iter()
            .map(|arg| match arg {
                CtfeValue::Value(value) => Ok(value),
                CtfeValue::Ref(r#ref) => self.load_ref_value(&r#ref, origin),
            })
            .collect()
    }

    fn eval_extern_const_fn(
        &mut self,
        instance: SemanticInstance<'db>,
        func: crate::hir_def::Func<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        let value = match ctfe_extern_intrinsic_kind(self.db, func) {
            Some(CtfeExternIntrinsic::AddMod) => {
                self.eval_evm_modular_arithmetic(result_ty, args, EvmModularArithmetic::Add, origin)
            }
            Some(CtfeExternIntrinsic::MulMod) => {
                self.eval_evm_modular_arithmetic(result_ty, args, EvmModularArithmetic::Mul, origin)
            }
            Some(CtfeExternIntrinsic::LeadingZeros) => {
                self.eval_bit_count(true, result_ty, args, origin)
            }
            Some(CtfeExternIntrinsic::TrailingZeros) => {
                self.eval_bit_count(false, result_ty, args, origin)
            }
            Some(CtfeExternIntrinsic::Abort(kind)) => {
                let abort = match (kind, args) {
                    (AbortIntrinsic::Panic, []) => ConstAbort::Panic,
                    (AbortIntrinsic::PanicCode, [code]) => {
                        ConstAbort::PanicCode(self.expect_u256_const(code, origin)?)
                    }
                    (AbortIntrinsic::PanicWithValue, [value]) => {
                        ConstAbort::PanicWithValue(value.ty(self.db))
                    }
                    (AbortIntrinsic::Todo, []) => ConstAbort::Todo,
                    (AbortIntrinsic::RevertEmpty, []) => ConstAbort::RevertEmpty,
                    _ => return Err(CtfeError::NotConstEvaluable { origin }.into()),
                };
                Err(CtfeError::Aborted { origin, abort })
            }
            Some(CtfeExternIntrinsic::SizeOf) => {
                return self.eval_intrinsic_size_of(instance, result_ty, args, origin);
            }
            Some(CtfeExternIntrinsic::StorageSlots) => {
                return self.eval_intrinsic_storage_slots(instance, result_ty, args, origin);
            }
            Some(CtfeExternIntrinsic::Keccak256) => {
                self.eval_intrinsic_keccak(instance, result_ty, args, origin)
            }
            Some(CtfeExternIntrinsic::KeccakWords) => {
                self.eval_intrinsic_keccak_words(instance, result_ty, args, origin)
            }
            Some(CtfeExternIntrinsic::Bitcast) => {
                self.eval_intrinsic_bitcast(result_ty, args, origin)
            }
            Some(CtfeExternIntrinsic::Numeric(kind)) => {
                self.eval_numeric_extern_intrinsic(kind, result_ty, args, origin)
            }
            Some(CtfeExternIntrinsic::Reflect(kind)) => {
                self.ensure_core_intrinsic_contract(func, origin)?;
                return self.eval_reflect_intrinsic(kind, instance, result_ty, args, origin);
            }
            Some(CtfeExternIntrinsic::Asset(kind)) => {
                self.ensure_core_intrinsic_contract(func, origin)?;
                return self.eval_asset_intrinsic(
                    kind,
                    instance.key(self.db).owner(self.db).scope(),
                    result_ty,
                    args,
                    origin,
                );
            }
            Some(CtfeExternIntrinsic::Meta(kind)) => {
                self.ensure_core_intrinsic_contract(func, origin)?;
                return self.eval_meta_extern_intrinsic(kind, instance, result_ty, args, origin);
            }
            None => Err(CtfeError::NotConstEvaluable { origin }),
        };
        Ok(value?)
    }

    fn eval_numeric_extern_intrinsic(
        &self,
        kind: NumericExternIntrinsic,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        match kind {
            NumericExternIntrinsic::CheckedBinary(op) => {
                let (lhs, rhs) = expect_binary_args(args, origin)?;
                self.eval_checked_numeric_binary(result_ty, op, lhs.clone(), rhs.clone(), origin)
            }
            NumericExternIntrinsic::WrappingBinary(op) => {
                let (lhs, rhs) = expect_binary_args(args, origin)?;
                self.eval_wrapping_numeric_binary(result_ty, op, lhs.clone(), rhs.clone(), origin)
            }
            NumericExternIntrinsic::SaturatingBinary(op) => {
                let Some((bits, signed)) = int_ty_shape(self.db, result_ty) else {
                    return Err(CtfeError::NotConstEvaluable { origin });
                };
                let (min, max) = int_bounds(bits, signed);
                let value = self.eval_overflow_arithmetic(op, args, origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    value.clamp(min, max),
                ))
            }
            NumericExternIntrinsic::OverflowingBinary(op) => {
                let Some(&value_ty) = result_ty.field_types(self.db).first() else {
                    return Err(CtfeError::NotConstEvaluable { origin });
                };
                let value = self.eval_overflow_arithmetic(op, args, origin)?;
                let overflow = !self.int_in_range(value_ty, &value);
                Ok(CtfeConstValue::tuple(
                    result_ty,
                    vec![
                        CtfeConstValue::int(self.db, value_ty, value),
                        CtfeConstValue::bool(overflow),
                    ],
                ))
            }
            NumericExternIntrinsic::Comparison(op) => {
                let (lhs, rhs) = expect_binary_args(args, origin)?;
                let CtfeValue::Value(value) =
                    self.eval_compare(op, lhs.clone(), rhs.clone(), origin)?
                else {
                    return Err(CtfeError::InvalidBorrow { origin });
                };
                Ok(value)
            }
            NumericExternIntrinsic::BoolBinary(op) => {
                let (lhs, rhs) = expect_binary_args(args, origin)?;
                let lhs = self.expect_bool(lhs.clone(), origin)?;
                let rhs = self.expect_bool(rhs.clone(), origin)?;
                let value = match op {
                    ArithBinOp::BitAnd => lhs & rhs,
                    ArithBinOp::BitOr => lhs | rhs,
                    ArithBinOp::BitXor => lhs ^ rhs,
                    _ => return Err(CtfeError::NotConstEvaluable { origin }),
                };
                Ok(CtfeConstValue::bool(value))
            }
            NumericExternIntrinsic::CheckedNeg => {
                let [value] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin });
                };
                let value = -self.expect_int(value.clone(), origin)?;
                if !self.int_in_range(result_ty, &value) {
                    return Err(CtfeError::ArithmeticOverflow { origin });
                }
                Ok(CtfeConstValue::int(self.db, result_ty, value))
            }
            NumericExternIntrinsic::BitNot => {
                let [value] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin });
                };
                if let Some(word) = self.expect_matching_int_word(value, result_ty, origin)? {
                    return Ok(CtfeConstValue::int_word(self.db, result_ty, word.not()));
                }
                let value = self.expect_int(value.clone(), origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    -value - BigInt::one(),
                ))
            }
            NumericExternIntrinsic::BoolNot => {
                let [value] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin });
                };
                Ok(CtfeConstValue::bool(
                    !self.expect_bool(value.clone(), origin)?,
                ))
            }
        }
    }

    fn eval_checked_numeric_binary(
        &self,
        result_ty: TyId<'db>,
        op: ArithBinOp,
        lhs: CtfeConstValue<'db>,
        rhs: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let lhs = self.expect_int(lhs, origin)?;
        let rhs = self.expect_int(rhs, origin)?;
        let value = match op {
            ArithBinOp::Add => checked_result(lhs + rhs, self, result_ty, origin)?,
            ArithBinOp::Sub => checked_result(lhs - rhs, self, result_ty, origin)?,
            ArithBinOp::Mul => checked_result(lhs * rhs, self, result_ty, origin)?,
            ArithBinOp::Div => {
                if rhs.is_zero() {
                    return Err(CtfeError::DivisionByZero { origin });
                }
                if self.signed_div_overflows(result_ty, &lhs, &rhs) {
                    return Err(CtfeError::ArithmeticOverflow { origin });
                }
                lhs / rhs
            }
            ArithBinOp::Rem => {
                if rhs.is_zero() {
                    return Err(CtfeError::DivisionByZero { origin });
                }
                lhs % rhs
            }
            ArithBinOp::Pow => self.checked_pow(result_ty, lhs, rhs, origin)?,
            ArithBinOp::Range
            | ArithBinOp::LShift
            | ArithBinOp::RShift
            | ArithBinOp::BitAnd
            | ArithBinOp::BitOr
            | ArithBinOp::BitXor => {
                return Err(CtfeError::NotConstEvaluable { origin });
            }
        };
        Ok(CtfeConstValue::int(self.db, result_ty, value))
    }

    fn eval_wrapping_numeric_binary(
        &self,
        result_ty: TyId<'db>,
        op: ArithBinOp,
        lhs: CtfeConstValue<'db>,
        rhs: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        if let Some(value) =
            self.eval_wrapping_numeric_binary_word(result_ty, op, &lhs, &rhs, origin)?
        {
            return Ok(value);
        }
        let lhs = self.expect_int(lhs, origin)?;
        let rhs = self.expect_int(rhs, origin)?;
        let value = match op {
            ArithBinOp::Add => lhs + rhs,
            ArithBinOp::Sub => lhs - rhs,
            ArithBinOp::Mul => lhs * rhs,
            ArithBinOp::Div | ArithBinOp::Rem if rhs.is_zero() => {
                return Err(CtfeError::DivisionByZero { origin });
            }
            ArithBinOp::Div => lhs / rhs,
            ArithBinOp::Rem => lhs % rhs,
            ArithBinOp::Pow => wrapping_pow(self.db, result_ty, &lhs, &rhs)
                .map_err(|fault| primitive_error(origin, fault))?,
            ArithBinOp::LShift => self.wrapping_shift(result_ty, lhs, rhs, true, origin)?,
            ArithBinOp::RShift => self.wrapping_shift(result_ty, lhs, rhs, false, origin)?,
            ArithBinOp::BitAnd => self.bitwise(result_ty, lhs, rhs, |lhs, rhs| lhs & rhs)?,
            ArithBinOp::BitOr => self.bitwise(result_ty, lhs, rhs, |lhs, rhs| lhs | rhs)?,
            ArithBinOp::BitXor => self.bitwise(result_ty, lhs, rhs, |lhs, rhs| lhs ^ rhs)?,
            ArithBinOp::Range => return Err(CtfeError::NotConstEvaluable { origin }),
        };
        Ok(CtfeConstValue::int(self.db, result_ty, value))
    }

    fn eval_wrapping_numeric_binary_word(
        &self,
        result_ty: TyId<'db>,
        op: ArithBinOp,
        lhs: &CtfeConstValue<'db>,
        rhs: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<Option<CtfeConstValue<'db>>, CtfeError<'db>> {
        let Some((bits, signed)) = int_ty_shape(self.db, result_ty) else {
            return Ok(None);
        };
        let Some(lhs) = self.expect_matching_int_word(lhs, result_ty, origin)? else {
            return Ok(None);
        };
        let Some(rhs) = self.expect_matching_int_word(rhs, result_ty, origin)? else {
            return Ok(None);
        };
        let value = match op {
            ArithBinOp::Add => lhs.wrapping_add(rhs),
            ArithBinOp::Sub => lhs.wrapping_sub(rhs),
            ArithBinOp::Mul => lhs.wrapping_mul(rhs),
            ArithBinOp::Div | ArithBinOp::Rem if rhs.is_zero() => {
                return Err(CtfeError::DivisionByZero { origin });
            }
            ArithBinOp::Div if !signed => lhs.wrapping_div(rhs),
            ArithBinOp::Rem if !signed => lhs.wrapping_rem(rhs),
            ArithBinOp::Pow => lhs.wrapping_pow(rhs),
            ArithBinOp::LShift => wrapping_shift_word(bits, signed, lhs, rhs, true),
            ArithBinOp::RShift => wrapping_shift_word(bits, signed, lhs, rhs, false),
            ArithBinOp::BitAnd => lhs & rhs,
            ArithBinOp::BitOr => lhs | rhs,
            ArithBinOp::BitXor => lhs ^ rhs,
            ArithBinOp::Div | ArithBinOp::Rem => return Ok(None),
            ArithBinOp::Range => return Err(CtfeError::NotConstEvaluable { origin }),
        };
        Ok(Some(CtfeConstValue::int_word(self.db, result_ty, value)))
    }

    /// The exact result of `op` on a saturating or overflowing intrinsic's
    /// operands, before it is clamped or wrapped to their type's range.
    fn eval_overflow_arithmetic(
        &self,
        op: OverflowArithmetic,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> Result<BigInt, CtfeError<'db>> {
        let (lhs, rhs) = expect_binary_args(args, origin)?;
        let lhs = self.expect_int(lhs.clone(), origin)?;
        let rhs = self.expect_int(rhs.clone(), origin)?;
        Ok(match op {
            OverflowArithmetic::Add => lhs + rhs,
            OverflowArithmetic::Sub => lhs - rhs,
            OverflowArithmetic::Mul => lhs * rhs,
        })
    }

    fn eval_evm_modular_arithmetic(
        &self,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        op: EvmModularArithmetic,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        if result_ty != TyId::u256(self.db) {
            return Err(CtfeError::NotConstEvaluable { origin });
        }
        let [lhs, rhs, modulus] = args else {
            return Err(CtfeError::NotConstEvaluable { origin });
        };
        let lhs = self.expect_u256_const(lhs, origin)?;
        let rhs = self.expect_u256_const(rhs, origin)?;
        let modulus = self.expect_u256_const(modulus, origin)?;
        if modulus.is_zero() {
            return Ok(CtfeConstValue::int_word(self.db, result_ty, U256::ZERO));
        }
        let value = match op {
            EvmModularArithmetic::Add => lhs.add_mod(rhs, modulus),
            EvmModularArithmetic::Mul => lhs.mul_mod(rhs, modulus),
        };
        Ok(CtfeConstValue::int_word(self.db, result_ty, value))
    }

    /// `leading_zeros` or `trailing_zeros`: the zero bits of `x` above its
    /// highest set bit or below its lowest, within the width of its type.
    fn eval_bit_count(
        &self,
        leading: bool,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let ([value], Some((bits, _))) = (args, int_ty_shape(self.db, result_ty)) else {
            return Err(CtfeError::NotConstEvaluable { origin });
        };
        let value = self.expect_int(value.clone(), origin)?;
        let word = u256_from_bigint(&normalize_int_to_shape(value, bits, false));
        let bits = usize::from(bits);
        let zeros = if leading {
            word.leading_zeros() - (256 - bits)
        } else {
            word.trailing_zeros().min(bits)
        };
        Ok(CtfeConstValue::int_word(
            self.db,
            result_ty,
            U256::from(zeros),
        ))
    }

    fn expect_u256_const(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<U256, CtfeError<'db>> {
        if value.ty(self.db) != TyId::u256(self.db) {
            return Err(CtfeError::NotConstEvaluable { origin });
        }
        match &value.kind {
            CtfeConstKind::Int { value, .. } => Ok(value.to_u256()),
            CtfeConstKind::Interned(value) => {
                let SemConstValue::Scalar {
                    value: SemConstScalar::Int { value },
                    ..
                } = value.value().value(self.db)
                else {
                    return Err(CtfeError::NotConstEvaluable { origin });
                };
                Ok(u256_from_bigint(&normalize_int_to_shape(
                    value.clone(),
                    256,
                    false,
                )))
            }
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn eval_intrinsic_bitcast(
        &self,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let [value] = args else {
            return Err(CtfeError::NotConstEvaluable { origin });
        };
        if int_ty_shape(self.db, result_ty).is_none() {
            return Err(CtfeError::NotConstEvaluable { origin });
        }
        let value = match &value.kind {
            CtfeConstKind::Int { value, .. } => value.to_bigint(),
            CtfeConstKind::Interned(value) => {
                let SemConstValue::Scalar {
                    value: SemConstScalar::Int { value },
                    ..
                } = value.value().value(self.db)
                else {
                    return Err(CtfeError::NotConstEvaluable { origin });
                };
                value.clone()
            }
            _ => return Err(CtfeError::NotConstEvaluable { origin }),
        };
        Ok(CtfeConstValue::int(self.db, result_ty, value))
    }

    fn eval_intrinsic_size_of(
        &self,
        instance: SemanticInstance<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        if !args.is_empty() {
            return Err(CtfeError::NotConstEvaluable { origin }.into());
        }
        let ty = *instance
            .key(self.db)
            .subst(self.db)
            .generic_args(self.db)
            .first()
            .ok_or(CtfeError::NotConstEvaluable { origin })?;
        let ty = normalize_ty(
            self.db,
            ty,
            instance.key(self.db).owner(self.db).scope(),
            instance
                .key(self.db)
                .instantiate_typed_body(self.db)
                .assumptions(),
        );
        let size = runtime_size_bytes(self.db, ty)
            .map_err(|error| match error {
                RuntimeSizeError::Overflow => CtfeError::ArithmeticOverflow { origin },
                RuntimeSizeError::UnavailableConcrete => CtfeError::InvalidOperation {
                    origin,
                    message: "concrete type size could not be determined".to_string(),
                },
                RuntimeSizeError::InvalidType(cause) => {
                    CtfeError::from_invalid_type(self.db, origin, cause)
                }
            })?
            // Only a type that still names a parameter has no size yet.
            .ok_or_else(|| {
                EvalStop::Blocked(BlockedInfo::new(
                    ConstDemandKind::Layout,
                    ConstDependency::Type(ty),
                    origin,
                ))
            })?;
        Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(size)))
    }

    fn expect_type_const(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<TyId<'db>, CtfeError<'db>> {
        match &value.kind {
            CtfeConstKind::Type(ty) => Ok(ty.represented),
            CtfeConstKind::Interned(verified) => match verified.value().value(self.db) {
                SemConstValue::Type(ty) => Ok(ty.represented),
                _ => Err(CtfeError::NotConstEvaluable { origin }),
            },
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn record_reflected_ty(
        &mut self,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, ()> {
        use crate::analysis::ty::trait_resolution::PredicateListId;
        use crate::analysis::ty::visitor::{TyVisitor, walk_ty};
        use rustc_hash::FxHashSet;

        use crate::analysis::ty::adt_def::AdtDef;

        type EmbedMemo<'db> = FxHashMap<(TyId<'db>, TyId<'db>), bool>;

        fn ty_embeds<'db>(
            db: &'db dyn HirAnalysisDb,
            small: TyId<'db>,
            large: TyId<'db>,
            memo: &mut EmbedMemo<'db>,
        ) -> bool {
            // Revisit each pair once the next required subproblem is cached.
            if small == large {
                return true;
            }
            if let Some(&result) = memo.get(&(small, large)) {
                return result;
            }
            let mut pending = vec![(small, large)];
            while let Some(&(s, l)) = pending.last() {
                let result = if s == l {
                    true
                } else if let TyData::TyApp(head, arg) = *l.data(db) {
                    macro_rules! embedded {
                        ($left:expr, $right:expr) => {{
                            let pair = ($left, $right);
                            let Some(&value) = memo.get(&pair) else {
                                pending.push(pair);
                                continue;
                            };
                            value
                        }};
                    }
                    embedded!(s, head)
                        || embedded!(s, arg)
                        || matches!(*s.data(db), TyData::TyApp(h, a) if embedded!(h, head) && embedded!(a, arg))
                } else {
                    false
                };
                memo.insert((s, l), result);
                pending.pop();
            }
            memo[&(small, large)]
        }

        fn args_embed<'db>(
            db: &'db dyn HirAnalysisDb,
            small: &[TyId<'db>],
            large: &[TyId<'db>],
            memo: &mut EmbedMemo<'db>,
        ) -> bool {
            small.len() == large.len()
                && small
                    .iter()
                    .zip(large)
                    .all(|(&s, &l)| ty_embeds(db, s, l, memo))
        }

        type ProjectionKey<'db> = (AdtDef<'db>, Vec<Option<TyId<'db>>>);

        fn adt_may_project<'db>(
            db: &'db dyn HirAnalysisDb,
            root: AdtDef<'db>,
            args: &'db [TyId<'db>],
            steps: &mut usize,
            limit: usize,
            memo: &mut FxHashMap<ProjectionKey<'db>, bool>,
        ) -> bool {
            use crate::analysis::ty::ty_def::Kind;

            // Only constructor arguments can change which ADT a field applies.
            // Ordinary arguments can grow indefinitely along a recursive edge.
            fn key<'db>(
                db: &'db dyn HirAnalysisDb,
                adt: AdtDef<'db>,
                args: &[TyId<'db>],
            ) -> ProjectionKey<'db> {
                let constructors = adt
                    .params(db)
                    .iter()
                    .enumerate()
                    .filter(|(_, param)| !matches!(param.kind(db), Kind::Star))
                    .map(|(i, _)| args.get(i).copied())
                    .collect();
                (adt, constructors)
            }

            struct References<'db, 'a> {
                steps: &'a mut usize,
                limit: usize,
                db: &'db dyn HirAnalysisDb,
                may_project: bool,
                pending: Vec<(AdtDef<'db>, &'db [TyId<'db>], usize)>,
                depth: usize,
                seen: FxHashSet<TyId<'db>>,
            }
            impl<'db> TyVisitor<'db> for References<'db, '_> {
                fn db(&self) -> &'db dyn HirAnalysisDb {
                    self.db
                }

                fn visit_ty(&mut self, ty: TyId<'db>) {
                    if *self.steps >= self.limit {
                        self.may_project = true;
                        return;
                    }
                    *self.steps += 1;
                    super::limits::record_ctfe_steps(1);
                    if self.seen.insert(ty) {
                        // An applied parameter can hide an ADT with projected fields.
                        if matches!(ty.data(self.db), TyData::TyApp(..))
                            && matches!(
                                ty.base_ty(self.db).data(self.db),
                                TyData::TyParam(_) | TyData::TypeEval(_) | TyData::AssocTy(_)
                            )
                        {
                            self.may_project = true;
                            return;
                        }
                        let (head, args) = ty.decompose_ty_app(self.db);
                        if let TyData::TyBase(TyBase::Adt(adt)) = head.data(self.db) {
                            // Visit the application once, without its partial prefixes.
                            self.pending.push((*adt, args, self.depth + 1));
                            for &arg in args {
                                self.visit_ty(arg);
                            }
                            return;
                        }
                        walk_ty(self, ty);
                    }
                }
            }

            let mut refs = References {
                steps,
                limit,
                db,
                may_project: false,
                pending: vec![(root, args, 0)],
                depth: 0,
                seen: FxHashSet::default(),
            };
            let mut visited = FxHashSet::default();
            let root = key(db, root, args);
            while let Some((adt, cur_args, depth)) = refs.pending.pop() {
                if *refs.steps >= limit {
                    return true;
                }
                *refs.steps += 1;
                super::limits::record_ctfe_steps(1);
                if cur_args.len() > adt.params(db).len() {
                    return true;
                }
                let current = key(db, adt, cur_args);
                if visited.contains(&current) {
                    continue;
                }
                if let Some(&projects) = memo.get(&current) {
                    if projects {
                        memo.insert(root, true);
                        return true;
                    }
                    continue;
                }
                // Partially applied constructors can themselves grow recursively.
                if depth >= MAX_REFLECT_EVIDENCE_DEPTH {
                    return true;
                }
                // Keep supplied constructors bound and leave missing parameters generic.
                let mut subst = cur_args.to_vec();
                subst.extend_from_slice(&adt.params(db)[cur_args.len()..]);
                visited.insert(current);
                refs.depth = depth;
                for fields in adt.fields(db) {
                    for field in fields.iter_types(db) {
                        let ty = field.instantiate(db, &subst);
                        refs.visit_ty(ty);
                        if refs.may_project || ty.has_projection(db) {
                            memo.insert(root, true);
                            return true;
                        }
                    }
                }
            }
            // A cycle is only known to be projection-free after the whole search.
            memo.extend(visited.into_iter().map(|adt| (adt, false)));
            false
        }

        // Active ADT depth, projection epoch, and type arguments.
        type ActiveAdtInst<'db> = (usize, usize, &'db [TyId<'db>]);

        // Projections can grow forever across epochs. Bound the path independently
        // of CTFE fuel because normalization still recursively folds field types.
        const MAX_REFLECT_EVIDENCE_DEPTH: usize = 256;
        // Follow type structure only, never the fields of referenced definitions.
        // Use an explicit stack so the check itself handles deeply nested inputs.
        fn ty_nesting_exceeds<'db>(
            db: &'db dyn HirAnalysisDb,
            ty: TyId<'db>,
            max_depth: usize,
        ) -> Option<usize> {
            struct Nesting<'db> {
                db: &'db dyn HirAnalysisDb,
                pending: Vec<(TyId<'db>, usize)>,
                depth: usize,
            }
            impl<'db> TyVisitor<'db> for Nesting<'db> {
                fn db(&self) -> &'db dyn HirAnalysisDb {
                    self.db
                }
                fn visit_ty(&mut self, ty: TyId<'db>) {
                    self.pending.push((ty, self.depth + 1));
                }
            }
            let mut nesting = Nesting {
                db,
                pending: vec![(ty, 1)],
                depth: 0,
            };
            let mut deepest = FxHashMap::default();
            while let Some((ty, depth)) = nesting.pending.pop() {
                if depth > max_depth {
                    return Some(depth);
                }
                let seen = deepest.entry(ty).or_insert(0);
                if depth > *seen {
                    *seen = depth;
                    nesting.depth = depth;
                    walk_ty(&mut nesting, ty);
                }
            }
            None
        }

        enum CollectorAction<'db> {
            EnterTy(TyId<'db>, usize),
            ExpandAdt(TyId<'db>, usize),
            Field(
                AdtDef<'db>,
                &'db [TyId<'db>],
                crate::analysis::ty::binder::Binder<'db, TyId<'db>>,
                usize,
            ),
            PopAdt(AdtDef<'db>),
            FinishTy {
                ty: TyId<'db>,
                depth: usize,
                previous: usize,
            },
        }
        use CollectorAction::*;
        struct IngotCollector<'db, 'a> {
            work: Vec<CollectorAction<'db>>,
            db: &'db dyn HirAnalysisDb,
            ingots: &'a mut Vec<Ingot<'db>>,
            expanded_tys: FxHashSet<TyId<'db>>,
            active_ty_depths: FxHashMap<TyId<'db>, usize>,
            active_adt_reentries: usize,
            active_adt_insts: FxHashMap<AdtDef<'db>, Vec<ActiveAdtInst<'db>>>,
            project_memo: FxHashMap<ProjectionKey<'db>, bool>,
            embed_memo: EmbedMemo<'db>,
            min_blocked_depth: usize,
            projection_epoch: usize,
            steps: &'a mut usize,
            step_limit: usize,
            origin: SemOrigin<'db>,
            step_error: Option<CtfeError<'db>>,
        }
        impl IngotCollector<'_, '_> {
            fn charge_step(&mut self) -> bool {
                *self.steps += 1;
                super::limits::record_ctfe_steps(1);
                if *self.steps > self.step_limit {
                    self.step_error = Some(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::ReflectionEvidence,
                            super::limits::ExhaustionMetric::CtfeSteps,
                            *self.steps,
                            self.step_limit,
                            self.origin,
                        ),
                    )));
                    return false;
                }
                true
            }
        }
        impl<'db> TyVisitor<'db> for IngotCollector<'db, '_> {
            fn db(&self) -> &'db dyn HirAnalysisDb {
                self.db
            }

            fn visit_ty(&mut self, ty: TyId<'db>) {
                self.work.push(EnterTy(ty, self.projection_epoch));
            }
        }
        impl<'db> IngotCollector<'db, '_> {
            fn check_nesting(&mut self, ty: TyId<'db>) -> bool {
                let allowed = MAX_REFLECT_EVIDENCE_DEPTH * 4;
                if let Some(used) = ty_nesting_exceeds(self.db, ty, allowed) {
                    self.step_error = Some(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::ReflectionEvidence,
                            super::limits::ExhaustionMetric::TypeNesting,
                            used,
                            allowed,
                            self.origin,
                        ),
                    )));
                    return false;
                }
                true
            }

            fn run(&mut self) {
                while let Some(action) = self.work.pop() {
                    match action {
                        EnterTy(ty, epoch) => self.enter(ty, epoch),
                        ExpandAdt(ty, epoch) => self.expand_adt(ty, epoch),
                        Field(adt, args, field, epoch) => {
                            let inst = field.instantiate(self.db, args);
                            if !self.check_nesting(inst) {
                                break;
                            }
                            let inst = normalize_ty(
                                self.db,
                                inst,
                                adt.scope(self.db),
                                PredicateListId::empty_list(self.db),
                            );
                            let projected = field.skip_binder().has_projection(self.db);
                            self.work
                                .push(EnterTy(inst, epoch + usize::from(projected)));
                        }
                        PopAdt(adt) => {
                            let path = self.active_adt_insts.get_mut(&adt).unwrap();
                            path.pop();
                            if !path.is_empty() {
                                self.active_adt_reentries -= 1;
                            }
                        }
                        FinishTy {
                            ty,
                            depth,
                            previous,
                        } => {
                            self.active_ty_depths.remove(&ty);
                            // Only a guard outside this subtree can disappear on a sibling path.
                            let blocked = self.min_blocked_depth;
                            self.min_blocked_depth = previous.min(blocked);
                            if blocked >= depth {
                                self.expanded_tys.insert(ty);
                            }
                        }
                    }
                    if self.step_error.is_some() {
                        break;
                    }
                }
            }
            fn enter(&mut self, ty: TyId<'db>, epoch: usize) {
                #[cfg(test)]
                REFLECTION_VISITS.set(REFLECTION_VISITS.get() + 1);
                if self.expanded_tys.contains(&ty) {
                    return;
                }
                if let Some(&depth) = self.active_ty_depths.get(&ty) {
                    self.min_blocked_depth = self.min_blocked_depth.min(depth);
                    return;
                }
                if !self.charge_step() || !self.check_nesting(ty) {
                    return;
                }
                let depth = self.active_ty_depths.len();
                self.active_ty_depths.insert(ty, depth);
                let previous = std::mem::replace(&mut self.min_blocked_depth, usize::MAX);
                self.work.push(FinishTy {
                    ty,
                    depth,
                    previous,
                });
                if let Some(ingot) = ty.ingot(self.db)
                    && !self.ingots.contains(&ingot)
                {
                    self.ingots.push(ingot);
                }
                // Walk arguments before pushing this ADT, including on incomplete retries.
                self.work.push(ExpandAdt(ty, epoch));
                self.projection_epoch = epoch;
                let start = self.work.len();
                // Pair<A, B> supplies A and B. Its intermediate application
                // Pair<A> should only open as a constructor when supplied itself.
                let (head, args) = ty.decompose_ty_app(self.db);
                if matches!(head.data(self.db), TyData::TyBase(TyBase::Adt(_))) {
                    for &arg in args {
                        self.visit_ty(arg);
                    }
                } else {
                    walk_ty(self, ty);
                }
                self.work[start..].reverse();
            }
            fn expand_adt(&mut self, ty: TyId<'db>, projection_epoch: usize) {
                let TyData::TyBase(TyBase::Adt(adt)) = ty.base_ty(self.db).data(self.db) else {
                    return;
                };
                let args = open_unary_constructor(self.db, ty).generic_args(self.db);
                if args.len() != adt.params(self.db).len() {
                    return;
                }
                // A projection can grow arguments and still terminate, even through
                // intervening ADTs. Only compare ancestors since the last projection.
                if let Some(active) = self.active_adt_insts.get(adt)
                    // Even within one epoch, a sibling field can project differently
                    // for the larger arguments and introduce another ingot.
                    && !active.is_empty()
                    && !adt_may_project(self.db, *adt, args, self.steps, self.step_limit, &mut self.project_memo)
                    && let Some(&(depth, _, _)) = active.iter().find(|(_, epoch, ancestor)| {
                        *epoch == projection_epoch
                            && args_embed(self.db, ancestor, args, &mut self.embed_memo)
                    })
                {
                    self.min_blocked_depth = self.min_blocked_depth.min(depth);
                    return;
                }
                if !self.charge_step() {
                    return;
                }
                // Share one budget across a mutual cycle. First visits are free
                // so long chains of distinct definitions can still finish.
                let path = self.active_adt_insts.entry(*adt).or_default();
                if !path.is_empty() {
                    self.active_adt_reentries += 1;
                    if self.active_adt_reentries >= MAX_REFLECT_EVIDENCE_DEPTH {
                        self.step_error = Some(CtfeError::LimitExceeded(Box::new(
                            super::limits::ExhaustionCause::new(
                                super::limits::ExhaustionPhase::ReflectionEvidence,
                                super::limits::ExhaustionMetric::ReflectionDepth,
                                self.active_adt_reentries,
                                MAX_REFLECT_EVIDENCE_DEPTH - 1,
                                self.origin,
                            ),
                        )));
                        return;
                    }
                }
                path.push((self.active_ty_depths.len() - 1, projection_epoch, args));
                self.work.push(PopAdt(*adt));
                let start = self.work.len();
                for fields in adt.fields(self.db) {
                    for field in fields.iter_types(self.db) {
                        // Charge before queuing even when the field type is already cached.
                        if !self.charge_step() {
                            return;
                        }
                        self.work.push(Field(*adt, args, field, projection_epoch));
                    }
                }
                self.work[start..].reverse();
            }
        }
        // Successful evidence collections are idempotent within one evaluation
        // because `reflected_ingots` is append-only. Charge one logical step on
        // a memo hit, matching `const_results`, so loops stay linear in fuel.
        if self.reflected_evidence_memo.contains(&ty) {
            self.bump(origin)?;
            return Ok(());
        }
        #[cfg(test)]
        EVIDENCE_COLLECTION_RUNS.set(EVIDENCE_COLLECTION_RUNS.get() + 1);
        let mut discovered = Vec::new();
        let mut collector = IngotCollector {
            work: vec![EnterTy(ty, 0)],
            db: self.db,
            ingots: &mut discovered,
            expanded_tys: FxHashSet::default(),
            active_ty_depths: FxHashMap::default(),
            active_adt_reentries: 0,
            active_adt_insts: FxHashMap::default(),
            project_memo: FxHashMap::default(),
            embed_memo: FxHashMap::default(),
            min_blocked_depth: usize::MAX,
            projection_epoch: 0,
            steps: &mut self.steps,
            step_limit: self.config.step_limit,
            origin,
            step_error: None,
        };
        collector.run();
        if let Some(error) = collector.step_error {
            return Err(error.into());
        }
        for ingot in discovered {
            if !self.reflected_ingots.contains(&ingot) {
                self.reflected_ingots.push(ingot);
            }
        }
        self.reflected_evidence_memo.insert(ty);
        Ok(())
    }

    fn is_delegated_generic_derive_subject(&self, ty: TyId<'db>) -> bool {
        self.derive_subject_delegation
            .is_some_and(|(subject_ty, _)| {
                let unwrapped_ty = ty.as_view(self.db).unwrap_or(ty);
                let unwrapped_subject = subject_ty.as_view(self.db).unwrap_or(subject_ty);
                !unwrapped_ty.has_var(self.db)
                    && !unwrapped_ty.contains_type_eval(self.db)
                    && !unwrapped_ty.has_projection(self.db)
                    && !matches!(
                        unwrapped_ty.base_ty(self.db).data(self.db),
                        TyData::TyParam(_)
                    )
                    && crate::analysis::semantic::consts::const_identity_ty(self.db, unwrapped_ty)
                        == crate::analysis::semantic::consts::const_identity_ty(
                            self.db,
                            unwrapped_subject,
                        )
            })
    }

    /// Returns whether `ty` contains only ground types, nominal struct/enum
    /// formals, and type/const parameter leaves drawn directly from the
    /// delegated generic derive `subject_ty` (never inference vars, projections,
    /// deferred computations, or unrelated impl-header params).
    fn ty_is_delegated_derive_field_ground(&self, ty: TyId<'db>, subject_ty: TyId<'db>) -> bool {
        use crate::analysis::ty::const_ty::{ConstCaptureEnv, ConstTyData};
        use crate::analysis::ty::visitor::{TyVisitor, walk_const_ty, walk_ty};
        use crate::hir_def::{ItemKind, scope_graph::ScopeId};
        use rustc_hash::FxHashSet;

        struct SubjectParams<'db> {
            db: &'db dyn HirAnalysisDb,
            seen: FxHashSet<TyId<'db>>,
            params: FxHashSet<TyId<'db>>,
        }
        impl<'db> TyVisitor<'db> for SubjectParams<'db> {
            fn db(&self) -> &'db dyn HirAnalysisDb {
                self.db
            }
            fn visit_ty(&mut self, ty: TyId<'db>) {
                if !self.seen.insert(ty) {
                    return;
                }
                match ty.data(self.db) {
                    TyData::TyParam(_) => {
                        self.params.insert(ty);
                    }
                    TyData::ConstTy(c) if matches!(c.data(self.db), ConstTyData::TyParam(..)) => {
                        self.params.insert(ty);
                    }
                    _ => walk_ty(self, ty),
                }
            }
        }

        let mut collector = SubjectParams {
            db: self.db,
            seen: FxHashSet::default(),
            params: FxHashSet::default(),
        };
        collector.visit_ty(subject_ty);
        let subject_params = collector.params;

        struct GroundCheck<'db, 'a> {
            db: &'db dyn HirAnalysisDb,
            subject_params: &'a FxHashSet<TyId<'db>>,
            seen: FxHashSet<TyId<'db>>,
            ok: bool,
        }
        impl<'db> GroundCheck<'db, '_> {
            fn check(&mut self, ty: TyId<'db>) {
                if !self.ok || !self.seen.insert(ty) {
                    return;
                }
                match ty.data(self.db) {
                    TyData::TyParam(param) => {
                        if !matches!(
                            param.owner,
                            ScopeId::Item(ItemKind::Struct(_) | ItemKind::Enum(_))
                        ) && !self.subject_params.contains(&ty)
                        {
                            self.ok = false;
                        }
                    }
                    TyData::ConstTy(const_ty) => match const_ty.data(self.db) {
                        ConstTyData::TyParam(..) => {
                            if !self.subject_params.contains(&ty) {
                                self.ok = false;
                            }
                        }
                        ConstTyData::TyVar(..) | ConstTyData::Invalid(..) => {
                            self.ok = false;
                        }
                        ConstTyData::Computation { description, .. } => match description.repr() {
                            super::request::ConstRepr::Value(value) => {
                                let v = value.value();
                                self.check(sem_const_ty(self.db, v));
                                walk_const_ty(
                                    self,
                                    &ConstTyId::new(self.db, ConstTyData::Description(v)),
                                );
                            }
                            super::request::ConstRepr::Term(term) => {
                                self.check(TyId::const_ty(self.db, *term));
                            }
                            super::request::ConstRepr::Deferred(_) => {
                                self.ok = false;
                            }
                        },
                        ConstTyData::UnEvaluated {
                            ty: cty, capture, ..
                        } => {
                            let Some(cty) = *cty else {
                                self.ok = false;
                                return;
                            };
                            self.check(cty);
                            match capture {
                                ConstCaptureEnv::Empty => {}
                                ConstCaptureEnv::Identity(_) => {
                                    self.ok = false;
                                }
                                ConstCaptureEnv::Bound(subst) => {
                                    for &arg in subst.values() {
                                        self.check(arg);
                                    }
                                }
                            }
                        }
                        ConstTyData::Abstract(_, _)
                        | ConstTyData::Value(_)
                        | ConstTyData::Description(_) => {
                            walk_const_ty(self, const_ty);
                        }
                    },
                    TyData::TyVar(_)
                    | TyData::AssocTy(_)
                    | TyData::TypeEval(_)
                    | TyData::QualifiedTy(_)
                    | TyData::Invalid(_) => {
                        self.ok = false;
                    }
                    TyData::TyApp(abs, arg) => {
                        self.check(*abs);
                        self.check(*arg);
                    }
                    TyData::TyBase(_) | TyData::Never => {}
                }
            }
        }
        impl<'db> TyVisitor<'db> for GroundCheck<'db, '_> {
            fn db(&self) -> &'db dyn HirAnalysisDb {
                self.db
            }
            fn visit_ty(&mut self, ty: TyId<'db>) {
                self.check(ty);
            }
        }

        let mut check = GroundCheck {
            db: self.db,
            subject_params: &subject_params,
            seen: FxHashSet::default(),
            ok: true,
        };
        check.check(ty);
        check.ok
    }

    fn require_reflection_type(
        &mut self,
        requirement: ReflectionRequirement<'db>,
        instance: SemanticInstance<'db>,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, TyId<'db>> {
        let ty = normalize_ty(
            self.db,
            ty,
            instance.key(self.db).owner(self.db).scope(),
            instance
                .key(self.db)
                .instantiate_typed_body(self.db)
                .assumptions(),
        );
        CtfeError::check_pending(self.db, origin, ty)?;
        if ty.has_invalid(self.db) {
            if let Some(cause) = first_invalid_ty_cause(self.db, ty) {
                if matches!(
                    cause,
                    InvalidCause::ConstEvalRecursiveConst { .. }
                        | InvalidCause::AliasCycle(_)
                        | InvalidCause::TypeLoweringCycle
                ) {
                    return Err(CtfeError::RecursiveConst { origin }.into());
                }
                return Err(CtfeError::from_invalid_type(self.db, origin, cause).into());
            }
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "invalid type in reflection query".to_string(),
            }
            .into());
        }
        // Strictness law (Fire Triangle soundness): block on any open or
        // neutral type so reflection never returns an eager approximation.
        // Exception: during a `Derive` expansion on a generic nominal subject
        // (e.g. `impl<T> Tr for Wrap<T> with (P)`), the subject's own outer
        // struct/enum/tuple head is finished even when its type arguments
        // contain impl-header `TyParam`s, and extracted fields of that subject
        // may carry those same parameters into generated predicates without
        // relaxing `ReflectionRequirement::Identity`.
        let is_generic_derive_subject = matches!(
            requirement,
            ReflectionRequirement::Shape | ReflectionRequirement::Describe
        ) && self.is_delegated_generic_derive_subject(ty);
        let is_delegated_derive_field = matches!(
            requirement,
            ReflectionRequirement::FieldType { owner }
                if self.is_delegated_generic_derive_subject(owner)
        ) && self.derive_subject_delegation.is_some_and(
            |(subject_ty, _)| self.ty_is_delegated_derive_field_ground(ty, subject_ty),
        );
        // Nominal formals have identity. A structure can contain one without
        // exposing that parameter's own shape or giving it a known size.
        let layout = matches!(
            requirement,
            ReflectionRequirement::SizeOf | ReflectionRequirement::Describe
        );
        let opaque = ty.has_param(self.db) && reflection_ground(self.db, ty);
        if opaque
            && (layout
                || (matches!(requirement, ReflectionRequirement::Shape)
                    && matches!(ty.base_ty(self.db).data(self.db), TyData::TyParam(_))))
        {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "cannot inspect opaque type parameter".into(),
            }
            .into());
        }
        if layout && !ty.is_star_kind(self.db) {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "cannot compute size of non-star type constructor".into(),
            }
            .into());
        }
        if !is_generic_derive_subject
            && !is_delegated_derive_field
            && (ty.has_var(self.db)
                || ty.contains_type_eval(self.db)
                || ty.has_projection(self.db)
                || (!opaque && (ty.has_param(self.db) || !ty_is_fully_ground(self.db, ty))))
        {
            return Err(EvalStop::Blocked(BlockedInfo::new(
                ConstDemandKind::Reflection,
                ConstDependency::Type(ty),
                origin,
            )));
        }
        self.record_reflected_ty(ty, origin)?;
        Ok(ty)
    }

    fn reflection_owner(&self, ty: TyId<'db>) -> TyId<'db> {
        open_unary_constructor(self.db, ty.as_view(self.db).unwrap_or(ty))
    }

    fn require_field_owner(
        &self,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<TyId<'db>, CtfeError<'db>> {
        let owner = self.reflection_owner(ty);
        if owner.kind(self.db) == &crate::analysis::ty::ty_def::Kind::Star {
            Ok(owner)
        } else {
            Err(CtfeError::InvalidOperation {
                origin,
                message: "expected a type or unary type constructor".into(),
            })
        }
    }

    fn reflect_type_size_bytes(
        &self,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, u64> {
        runtime_size_bytes(self.db, ty)
            .map_err(|error| match error {
                RuntimeSizeError::Overflow => CtfeError::ArithmeticOverflow { origin },
                RuntimeSizeError::UnavailableConcrete => CtfeError::InvalidOperation {
                    origin,
                    message: "concrete type size could not be determined".to_string(),
                },
                RuntimeSizeError::InvalidType(InvalidCause::ConstEvalDivisionByZero { .. }) => {
                    CtfeError::DivisionByZero { origin }
                }
                RuntimeSizeError::InvalidType(InvalidCause::ConstEvalArithmeticOverflow {
                    ..
                }) => CtfeError::ArithmeticOverflow { origin },
                RuntimeSizeError::InvalidType(InvalidCause::ConstEvalNegativeExponent {
                    ..
                }) => CtfeError::NegativeExponent { origin },
                RuntimeSizeError::InvalidType(
                    InvalidCause::ConstEvalRecursiveConst { .. }
                    | InvalidCause::AliasCycle(_)
                    | InvalidCause::TypeLoweringCycle,
                ) => CtfeError::RecursiveConst { origin },
                RuntimeSizeError::InvalidType(
                    cause @ (InvalidCause::ConstEvalUserFail { .. }
                    | InvalidCause::PendingDependency(..)),
                ) => CtfeError::from_invalid_type(self.db, origin, cause),
                RuntimeSizeError::InvalidType(cause) => CtfeError::InvalidOperation {
                    origin,
                    message: cause.pretty_print(self.db),
                },
            })?
            .ok_or_else(|| {
                EvalStop::Blocked(BlockedInfo::new(
                    ConstDemandKind::Reflection,
                    ConstDependency::Type(ty),
                    origin,
                ))
            })
    }

    fn reflect_shape_arg(
        &mut self,
        instance: SemanticInstance<'db>,
        arg: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, TyId<'db>> {
        let ty = self.expect_type_const(arg, origin)?;
        self.require_reflection_type(ReflectionRequirement::Shape, instance, ty, origin)
    }

    fn eval_reflect_intrinsic(
        &mut self,
        kind: ReflectIntrinsic,
        instance: SemanticInstance<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        if !self.config.profile.allows_reflection() {
            return Err(CtfeError::CapabilityDenied {
                origin,
                required: EvalProfile::Reflect,
            }
            .into());
        }
        self.ensure_core_contract(instance.key(self.db).owner(self.db).scope(), origin)?;
        match kind {
            ReflectIntrinsic::TypeEq => {
                let [lhs, rhs] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let lhs_ty = self.expect_type_const(lhs, origin)?;
                let rhs_ty = self.expect_type_const(rhs, origin)?;
                let lhs_ty = self.require_reflection_type(
                    ReflectionRequirement::Identity,
                    instance,
                    lhs_ty,
                    origin,
                )?;
                let rhs_ty = self.require_reflection_type(
                    ReflectionRequirement::Identity,
                    instance,
                    rhs_ty,
                    origin,
                )?;
                Ok(CtfeConstValue::bool(
                    crate::analysis::semantic::consts::const_identity_ty(self.db, lhs_ty)
                        == crate::analysis::semantic::consts::const_identity_ty(self.db, rhs_ty),
                ))
            }
            ReflectIntrinsic::SizeOf => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.expect_type_const(arg, origin)?;
                let ty = self.require_reflection_type(
                    ReflectionRequirement::SizeOf,
                    instance,
                    ty,
                    origin,
                )?;
                let size = self.reflect_type_size_bytes(ty, origin)?;
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(size)))
            }
            ReflectIntrinsic::KindOf => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, arg, origin)?;
                let kind_contract = self.resolve_type_kind_contract(
                    instance.key(self.db).owner(self.db).scope(),
                    result_ty,
                    origin,
                )?;
                let kind = self.classify_type_kind(ty);
                let variant = self.contract_variant_index(&kind_contract, kind.name(), origin)?;
                Ok(CtfeConstValue::enum_(result_ty, variant, Vec::new()))
            }
            ReflectIntrinsic::Describe => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.expect_type_const(arg, origin)?;
                let ty = self.require_reflection_type(
                    ReflectionRequirement::Describe,
                    instance,
                    ty,
                    origin,
                )?;
                self.eval_reflect_describe(instance, ty, result_ty, origin)
            }
            ReflectIntrinsic::FieldType => {
                let [ty_arg, idx_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let index = self.expect_usize_const(idx_arg, origin)?;
                self.eval_reflect_field_type(instance, ty, index, origin)
            }
            ReflectIntrinsic::FieldCount => {
                let [ty_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let caller_scope = self.reflection_caller_scope(instance);
                let fields = self.visible_field_index(ty, None, caller_scope, origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(fields.visible.len()),
                ))
            }
            ReflectIntrinsic::Field => {
                use crate::analysis::ty::adt_def::AdtRef;
                use crate::core::meta::{FieldHandle, FieldOwner};

                let [ty_arg, idx_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let index = self.expect_usize_const(idx_arg, origin)?;
                let caller_scope = self.reflection_caller_scope(instance);
                let fields = self.visible_field_index(ty, None, caller_scope, origin)?;
                let Some(&written_index) = fields.visible.get(index) else {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                };
                let unwrapped = self.require_field_owner(ty, origin)?;
                let owner = if matches!(unwrapped.adt_ref(self.db), Some(AdtRef::Struct(_))) {
                    FieldOwner::Struct(ty)
                } else {
                    FieldOwner::Tuple(ty)
                };
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Field(FieldHandle {
                        owner,
                        index: written_index,
                    }),
                ))
            }
            ReflectIntrinsic::FieldIndex => {
                let [field_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let field = self.expect_field_handle(field_arg, origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(field.index),
                ))
            }
            ReflectIntrinsic::FieldName => {
                let [field_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let field = self.expect_field_handle(field_arg, origin)?;
                let Some(name) = self.field_handle_name(&field, origin)? else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "unnamed field has no identifier name".into(),
                    }
                    .into());
                };
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Ident(crate::core::meta::IdentHandle {
                        text: name,
                    }),
                ))
            }
            ReflectIntrinsic::FieldTy => {
                use crate::core::meta::FieldOwner;

                let [field_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let field = self.expect_field_handle(field_arg, origin)?;
                let owner_ty = match &field.owner {
                    FieldOwner::Struct(ty) | FieldOwner::Tuple(ty) => *ty,
                    FieldOwner::Variant(variant) => variant.enum_ty,
                };
                let field_ty = self.field_handle_ty(&field, origin)?;
                self.validate_reflected_field_ty(instance, owner_ty, field_ty, origin)
            }
            ReflectIntrinsic::VariantCount => {
                let [ty_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let enum_ = self.require_enum_ty(ty, origin)?;
                let count = enum_.variants(self.db).count();
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(count)))
            }
            ReflectIntrinsic::Variant => {
                let [ty_arg, idx_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let index = self.expect_usize_const(idx_arg, origin)?;
                let enum_ = self.require_enum_ty(ty, origin)?;
                if index >= enum_.variants(self.db).count() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Variant(crate::core::meta::VariantHandle {
                        enum_ty: ty,
                        index,
                    }),
                ))
            }
            ReflectIntrinsic::VariantIndex => {
                let [var_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let variant = self.expect_variant_handle(var_arg, origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(variant.index),
                ))
            }
            ReflectIntrinsic::VariantName => {
                let [var_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let variant = self.expect_variant_handle(var_arg, origin)?;
                let Some(name) = self
                    .variant_view(&variant, origin)?
                    .name(self.db)
                    .map(|n| n.data(self.db).to_string())
                else {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                };
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Ident(crate::core::meta::IdentHandle {
                        text: name,
                    }),
                ))
            }
            ReflectIntrinsic::IsUnitVariant
            | ReflectIntrinsic::IsTupleVariant
            | ReflectIntrinsic::IsRecordVariant => {
                let [var_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let variant = self.expect_variant_handle(var_arg, origin)?;
                let view = self.variant_view(&variant, origin)?;
                let matched = matches!(
                    (kind, view.kind(self.db)),
                    (
                        ReflectIntrinsic::IsUnitVariant,
                        crate::hir_def::VariantKind::Unit
                    ) | (
                        ReflectIntrinsic::IsTupleVariant,
                        crate::hir_def::VariantKind::Tuple(_)
                    ) | (
                        ReflectIntrinsic::IsRecordVariant,
                        crate::hir_def::VariantKind::Record(_)
                    )
                );
                Ok(CtfeConstValue::bool(matched))
            }
            ReflectIntrinsic::VariantFieldCount => {
                let [var_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let variant = self.expect_variant_handle(var_arg, origin)?;
                let caller_scope = self.reflection_caller_scope(instance);
                let fields = self.visible_field_index(
                    variant.enum_ty,
                    Some(variant.index),
                    caller_scope,
                    origin,
                )?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(fields.visible.len()),
                ))
            }
            ReflectIntrinsic::VariantField => {
                let [var_arg, idx_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let variant = self.expect_variant_handle(var_arg, origin)?;
                let index = self.expect_usize_const(idx_arg, origin)?;
                let caller_scope = self.reflection_caller_scope(instance);
                let fields = self.visible_field_index(
                    variant.enum_ty,
                    Some(variant.index),
                    caller_scope,
                    origin,
                )?;
                let Some(&written_index) = fields.visible.get(index) else {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                };
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Field(crate::core::meta::FieldHandle {
                        owner: crate::core::meta::FieldOwner::Variant(variant),
                        index: written_index,
                    }),
                ))
            }
            ReflectIntrinsic::AttrCount(target) => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let owner = self.reflect_attr_owner(target, arg, instance, origin)?;
                let attrs = self.normal_attrs_for_owner(&owner, origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(attrs.len()),
                ))
            }
            ReflectIntrinsic::Attr(target) => {
                let [arg, index_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let owner = self.reflect_attr_owner(target, arg, instance, origin)?;
                let index = self.expect_usize_const(index_arg, origin)?;
                let attrs = self.normal_attrs_for_owner(&owner, origin)?;
                if index >= attrs.len() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Attr(crate::core::meta::AttrHandle {
                        owner,
                        index,
                    }),
                ))
            }
            ReflectIntrinsic::AttrName => {
                let [attr_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let attr = self.normal_attr_operand(attr_arg, origin)?;
                let Some(ident) = attr
                    .path
                    .to_opt()
                    .and_then(|path| path.ident(self.db).to_opt())
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "attribute has no valid identifier name".into(),
                    }
                    .into());
                };
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Ident(crate::core::meta::IdentHandle {
                        text: ident.data(self.db).to_string(),
                    }),
                ))
            }
            ReflectIntrinsic::AttrValueKind => {
                let [attr_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let attr = self.normal_attr_operand(attr_arg, origin)?;
                let attr_kind_contract = self.resolve_attr_value_kind_contract(
                    instance.key(self.db).owner(self.db).scope(),
                    result_ty,
                    origin,
                )?;
                let kind_name = Self::classify_attr_value(attr.has_value, attr.value.as_ref());
                let variant =
                    self.contract_variant_index(&attr_kind_contract, kind_name, origin)?;
                Ok(CtfeConstValue::enum_(result_ty, variant, Vec::new()))
            }
            ReflectIntrinsic::AttrArgCount => {
                let [attr_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let attr = self.normal_attr_operand(attr_arg, origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(attr.args.len()),
                ))
            }
            ReflectIntrinsic::AllFieldsVisible => {
                use crate::analysis::ty::adt_def::AdtRef;

                let [ty_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let caller_scope = self.reflection_caller_scope(instance);
                let opened = self.require_field_owner(ty, origin)?;
                let all_visible = if matches!(opened.adt_ref(self.db), Some(AdtRef::Struct(_)))
                    || opened.is_tuple(self.db)
                {
                    let fields = self.visible_field_index(ty, None, caller_scope, origin)?;
                    fields.visible.len() == fields.total_arity
                } else {
                    false
                };
                Ok(CtfeConstValue::bool(all_visible))
            }
            ReflectIntrinsic::TypeName => {
                let [ty_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let ident = match ReflectedDeclaration::for_type(self.db, ty) {
                    Some(ReflectedDeclaration::Struct(s)) => s.name(self.db).to_opt(),
                    Some(ReflectedDeclaration::Enum(e)) => e.name(self.db).to_opt(),
                    Some(ReflectedDeclaration::Contract(c)) => c.name(self.db).to_opt(),
                    _ => None,
                }
                .ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: "non-nominal type has no identifier name".into(),
                })?;
                Ok(CtfeConstValue::meta(
                    result_ty,
                    crate::core::meta::MetaValue::Ident(crate::core::meta::IdentHandle {
                        text: ident.data(self.db).to_string(),
                    }),
                ))
            }
            ReflectIntrinsic::Arity => {
                let [ty_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let mut arity = 0usize;
                let mut cur = ty.kind(self.db);
                loop {
                    match cur {
                        crate::analysis::ty::ty_def::Kind::Abs(inner) => {
                            arity += 1;
                            cur = &inner.1;
                        }
                        crate::analysis::ty::ty_def::Kind::ConstAbs(inner) => {
                            arity += 1;
                            cur = &inner.1;
                        }
                        _ => break,
                    }
                }
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(arity)))
            }
            ReflectIntrinsic::Parameter => {
                let [ty_arg, idx_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let index = self.expect_usize_const(idx_arg, origin)?;
                let (base, applied_args) = ty.decompose_ty_app(self.db);
                if !applied_args.is_empty() {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`parameter` requires an unapplied nominal type constructor"
                            .into(),
                    }
                    .into());
                }
                let TyData::TyBase(TyBase::Adt(adt)) = base.data(self.db) else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`parameter` requires a nominal type constructor".into(),
                    }
                    .into());
                };
                let params = adt.params(self.db);
                let Some(&param_ty) = params.get(index) else {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                };
                if matches!(param_ty.data(self.db), TyData::ConstTy(_)) {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`parameter` cannot return a const generic parameter as `Type`"
                            .into(),
                    }
                    .into());
                }
                Ok(CtfeConstValue {
                    kind: CtfeConstKind::Type(SemTypeValue::reflected(self.db, param_ty)),
                })
            }
            ReflectIntrinsic::AppHead => {
                let [ty_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let (head, _) = ty.decompose_ty_app(self.db);
                Ok(CtfeConstValue {
                    kind: CtfeConstKind::Type(SemTypeValue::reflected(self.db, head)),
                })
            }
            ReflectIntrinsic::AppArgCount => {
                let [ty_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let (_, applied_args) = ty.decompose_ty_app(self.db);
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(applied_args.len()),
                ))
            }
            ReflectIntrinsic::AppArg => {
                let [ty_arg, idx_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ty = self.reflect_shape_arg(instance, ty_arg, origin)?;
                let index = self.expect_usize_const(idx_arg, origin)?;
                let (_, applied_args) = ty.decompose_ty_app(self.db);
                let Some(&arg_ty) = applied_args.get(index) else {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                };
                if matches!(arg_ty.data(self.db), TyData::ConstTy(_)) {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`app_arg` cannot return a const generic argument as `Type`"
                            .into(),
                    }
                    .into());
                }
                // A phantom argument need not share the enclosing type's runtime shape.
                self.check_type_value_shape(arg_ty, origin)?;
                Ok(CtfeConstValue {
                    kind: CtfeConstKind::Type(SemTypeValue::reflected(self.db, arg_ty)),
                })
            }
        }
    }

    fn reject_asset_escape(
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        if value.contains_asset() {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "`core::asset::Asset` handle cannot escape compile-time evaluation".into(),
            });
        }
        Ok(())
    }

    fn charge_scan_bytes(
        &mut self,
        bytes_touched: usize,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, ()> {
        let extra_steps = bytes_touched / 64;
        if extra_steps > 0 {
            self.steps = self.steps.saturating_add(extra_steps);
            super::limits::record_ctfe_steps(extra_steps);
            if self.steps > self.config.step_limit {
                return Err(CtfeError::StepLimitExceeded { origin }.into());
            }
        }
        Ok(())
    }

    fn caller_asset_owner(&self) -> Option<BodyOwner<'db>> {
        self.active_frames().rev().find_map(|frame| {
            let owner = frame.body.template_owner;
            (owner.scope().ingot(self.db).kind(self.db) != common::ingot::IngotKind::Core)
                .then_some(owner)
        })
    }

    fn has_foreign_quote_contributor(
        &self,
        owner: BodyOwner<'db>,
        caller_ingot: Ingot<'db>,
    ) -> bool {
        let mut cur = owner.scope().parent(self.db);
        while let Some(scope) = cur {
            if let crate::hir_def::scope_graph::ScopeId::Item(item) = scope {
                match item {
                    crate::hir_def::ItemKind::ImplTrait(impl_trait)
                        if impl_trait.derive_request_key(self.db).is_some() =>
                    {
                        if impl_trait.is_pending_derive(self.db) {
                            return true;
                        }
                        let Some(contributors) =
                            crate::core::generation::derive_contributors(self.db, impl_trait)
                        else {
                            return true;
                        };
                        for contributor in &contributors {
                            if self
                                .db
                                .workspace()
                                .containing_ingot(self.db, contributor.quote_file.clone())
                                != Some(caller_ingot)
                            {
                                return true;
                            }
                        }
                    }
                    crate::hir_def::ItemKind::Mod(m)
                        if m.generate_request_key(self.db).is_some() =>
                    {
                        if m.is_pending_mod(self.db) {
                            return true;
                        }
                        let Some(contributors) =
                            crate::core::generation::module_contributors(self.db, m)
                        else {
                            return true;
                        };
                        for contributor in &contributors {
                            if self
                                .db
                                .workspace()
                                .containing_ingot(self.db, contributor.quote_file.clone())
                                != Some(caller_ingot)
                            {
                                return true;
                            }
                        }
                    }
                    _ => {}
                }
            }
            cur = scope.parent(self.db);
        }
        false
    }

    fn verify_asset_call_stack(
        &self,
        caller_ingot: Ingot<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, ()> {
        for frame in self.active_frames() {
            let owner = frame.body.template_owner;
            let frame_ingot = owner.scope().ingot(self.db);
            if frame_ingot.kind(self.db) == common::ingot::IngotKind::Core {
                continue;
            }
            if frame_ingot != caller_ingot {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: "asset access denied: foreign ingot frame on call stack cannot open the calling ingot's assets".into(),
                }
                .into());
            }
            if self.has_foreign_quote_contributor(owner, caller_ingot) {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: "asset access denied: generated code contributed by a foreign ingot cannot open the consumer ingot's assets".into(),
                }
                .into());
            }
        }
        Ok(())
    }

    fn open_asset_for_ingot(
        &mut self,
        caller_ingot: Ingot<'db>,
        path_bytes: &[u8],
        result_ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        let path_str =
            std::str::from_utf8(path_bytes).map_err(|_| CtfeError::InvalidOperation {
                origin,
                message: "asset path is not valid UTF-8".into(),
            })?;
        if common::config::parse_asset_path(path_str).is_none() {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!("invalid asset path `{path_str}`"),
            }
            .into());
        }
        let Some(config) = caller_ingot.config(self.db) else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!(
                    "asset `{path_str}` cannot be opened because the calling ingot has no valid `fe.toml`"
                ),
            }
            .into());
        };
        if !config.assets.iter().any(|entry| entry.as_str() == path_str) {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!(
                    "asset `{path_str}` is not declared in the calling ingot's `fe.toml` `assets` list"
                ),
            }
            .into());
        }
        let Some(asset_url) = common::config::join_asset_url(caller_ingot.base(self.db), path_str)
        else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!("failed to resolve URL for asset `{path_str}`"),
            }
            .into());
        };
        let Some(file) = self.db.workspace().get_asset(self.db, &asset_url) else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!("declared asset `{path_str}` is not loaded in workspace"),
            }
            .into());
        };
        let bytes = file.bytes(self.db).clone();
        if bytes.len() > common::file::MAX_ASSET_BYTES {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!(
                    "asset `{path_str}` exceeds maximum permitted size ({} bytes)",
                    common::file::MAX_ASSET_BYTES
                ),
            }
            .into());
        }
        self.asset_cache.insert(file, bytes);
        Ok(CtfeConstValue::asset(result_ty, file))
    }

    fn expect_asset_file(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<common::file::AssetFile, CtfeError<'db>> {
        match &value.kind {
            CtfeConstKind::Asset { file, .. } => Ok(*file),
            _ => Err(CtfeError::InvalidOperation {
                origin,
                message: "expected a `core::asset::Asset` handle".into(),
            }),
        }
    }

    fn asset_bytes(&mut self, file: common::file::AssetFile) -> std::sync::Arc<[u8]> {
        if let Some(bytes) = self.asset_cache.get(&file) {
            return bytes.clone();
        }
        let bytes = file.bytes(self.db).clone();
        self.asset_cache.insert(file, bytes.clone());
        bytes
    }

    fn eval_asset_intrinsic(
        &mut self,
        kind: AssetIntrinsic,
        owner_scope: crate::hir_def::scope_graph::ScopeId<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        use crate::core::meta::{CodeData, CodeKind, IdentHandle, ItemCode, MetaValue};

        self.ensure_core_contract(owner_scope, origin)?;

        match kind {
            AssetIntrinsic::Open => {
                if !self.config.profile.allows_assets() {
                    return Err(CtfeError::CapabilityDenied {
                        origin,
                        required: EvalProfile::Assets,
                    }
                    .into());
                }
                let [path] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let path_bytes = self.expect_byte_array_const(path, origin)?;
                let Some(caller_owner) = self.caller_asset_owner() else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "asset access requires a non-core calling ingot".into(),
                    }
                    .into());
                };
                let caller_ingot = caller_owner.scope().ingot(self.db);
                self.verify_asset_call_stack(caller_ingot, origin)?;
                self.open_asset_for_ingot(caller_ingot, &path_bytes, result_ty, origin)
            }
            AssetIntrinsic::Len => {
                let [asset] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let file = self.expect_asset_file(asset, origin)?;
                let bytes = self.asset_bytes(file);
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(bytes.len()),
                ))
            }
            AssetIntrinsic::ByteAt => {
                let [asset, index] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let file = self.expect_asset_file(asset, origin)?;
                let index = self.expect_usize_const(index, origin)?;
                let bytes = self.asset_bytes(file);
                let Some(&byte) = bytes.get(index) else {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                };
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(byte)))
            }
            AssetIntrinsic::EqBytes => {
                let [asset, start, end, needle] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let file = self.expect_asset_file(asset, origin)?;
                let start = self.expect_usize_const(start, origin)?;
                let end = self.expect_usize_const(end, origin)?;
                let bytes = self.asset_bytes(file);
                if start > end || end > bytes.len() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                let slice = &bytes[start..end];
                // Converting the needle walks every byte, even if the
                // subsequent comparison short-circuits on length.
                let needle = self.expect_byte_array_const(needle, origin)?;
                self.charge_scan_bytes(needle.len(), origin)?;
                Ok(CtfeConstValue::bool(slice == needle.as_slice()))
            }
            AssetIntrinsic::EqRange | AssetIntrinsic::CmpRange => {
                let [a, a_start, a_end, b, b_start, b_end] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let a_file = self.expect_asset_file(a, origin)?;
                let a_start = self.expect_usize_const(a_start, origin)?;
                let a_end = self.expect_usize_const(a_end, origin)?;
                let b_file = self.expect_asset_file(b, origin)?;
                let b_start = self.expect_usize_const(b_start, origin)?;
                let b_end = self.expect_usize_const(b_end, origin)?;
                let a_bytes = self.asset_bytes(a_file);
                let b_bytes = self.asset_bytes(b_file);
                if a_start > a_end
                    || a_end > a_bytes.len()
                    || b_start > b_end
                    || b_end > b_bytes.len()
                {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                let lhs = &a_bytes[a_start..a_end];
                let rhs = &b_bytes[b_start..b_end];
                self.charge_scan_bytes(lhs.len().min(rhs.len()), origin)?;
                if matches!(kind, AssetIntrinsic::EqRange) {
                    Ok(CtfeConstValue::bool(lhs == rhs))
                } else {
                    let ord: i8 = match lhs.cmp(rhs) {
                        std::cmp::Ordering::Less => -1,
                        std::cmp::Ordering::Equal => 0,
                        std::cmp::Ordering::Greater => 1,
                    };
                    Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(ord)))
                }
            }
            AssetIntrinsic::FindByte => {
                let [asset, start, end, needle] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let file = self.expect_asset_file(asset, origin)?;
                let start = self.expect_usize_const(start, origin)?;
                let end = self.expect_usize_const(end, origin)?;
                let needle = u8::try_from(self.expect_usize_const(needle, origin)?)
                    .map_err(|_| CtfeError::OutOfBounds { origin })?;
                let bytes = self.asset_bytes(file);
                if start > end || end > bytes.len() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                let offset = bytes[start..end].iter().position(|&b| b == needle);
                let touched = offset.map_or(end - start, |pos| pos + 1);
                self.charge_scan_bytes(touched, origin)?;
                let found = offset.map_or(end, |pos| start + pos);
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(found)))
            }
            AssetIntrinsic::SkipAsciiWs => {
                let [asset, start, end] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let file = self.expect_asset_file(asset, origin)?;
                let start = self.expect_usize_const(start, origin)?;
                let end = self.expect_usize_const(end, origin)?;
                let bytes = self.asset_bytes(file);
                if start > end || end > bytes.len() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                let offset = bytes[start..end]
                    .iter()
                    .position(|b| !matches!(b, b' ' | b'\t' | b'\n' | b'\r'));
                let touched = offset.map_or(end - start, |pos| pos + 1);
                self.charge_scan_bytes(touched, origin)?;
                let next = offset.map_or(end, |pos| start + pos);
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(next)))
            }
            AssetIntrinsic::IdentFrom => {
                let [asset, start, end] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let file = self.expect_asset_file(asset, origin)?;
                let start = self.expect_usize_const(start, origin)?;
                let end = self.expect_usize_const(end, origin)?;
                let bytes = self.asset_bytes(file);
                if start > end || end > bytes.len() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                self.charge_scan_bytes(end - start, origin)?;
                let text = std::str::from_utf8(&bytes[start..end]).map_err(|_| {
                    CtfeError::InvalidOperation {
                        origin,
                        message: "identifier bytes are not valid UTF-8".into(),
                    }
                })?;
                if !parser::lexer::is_identifier(text) {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: format!("`{text}` is not a valid Fe identifier"),
                    }
                    .into());
                }
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Ident(IdentHandle {
                        text: text.to_string(),
                    }),
                ))
            }
            AssetIntrinsic::StringLitFrom => {
                let budgets = super::limits::current_generation_budgets();
                let [asset, start, end] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let file = self.expect_asset_file(asset, origin)?;
                let start = self.expect_usize_const(start, origin)?;
                let end = self.expect_usize_const(end, origin)?;
                let bytes = self.asset_bytes(file);
                if start > end || end > bytes.len() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                let slice_len = end - start;
                self.charge_scan_bytes(slice_len, origin)?;
                let new_total = self.code_string_bytes.saturating_add(slice_len);
                if new_total > budgets.max_code_string_bytes {
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::QuoteConstruction,
                            super::limits::ExhaustionMetric::StringBytes,
                            new_total,
                            budgets.max_code_string_bytes,
                            origin,
                        ),
                    ))
                    .into());
                }
                self.code_string_bytes = new_total;
                let text = std::str::from_utf8(&bytes[start..end]).map_err(|_| {
                    CtfeError::InvalidOperation {
                        origin,
                        message: "string literal bytes are not valid UTF-8".into(),
                    }
                })?;
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::leaf(
                        CodeKind::Expr,
                        CodeData::StringLiteral(text.to_string()),
                    )),
                ))
            }
        }
    }

    fn eval_meta_extern_intrinsic(
        &mut self,
        kind: MetaExternIntrinsic,
        instance: SemanticInstance<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        use crate::core::meta::{
            CodeData, CodeKind, FieldOwner, IdentHandle, ItemCode, MetaValue, ScopedBindingKind,
            code_kind_from_ty, merge_open_scopes, remove_open_scope,
        };
        self.ensure_core_contract(instance.key(self.db).owner(self.db).scope(), origin)?;

        match kind {
            MetaExternIntrinsic::Ident | MetaExternIntrinsic::IdentOf => {
                let (bytes, slice) = match (kind, args) {
                    (MetaExternIntrinsic::Ident, [bytes, start, end]) => (
                        bytes,
                        Some((
                            self.expect_usize_const(start, origin)?,
                            self.expect_usize_const(end, origin)?,
                        )),
                    ),
                    (MetaExternIntrinsic::IdentOf, [bytes]) => (bytes, None),
                    _ => return Err(CtfeError::NotConstEvaluable { origin }.into()),
                };
                let raw = self.expect_byte_array_const(bytes, origin)?;
                let sub = match slice {
                    Some((start, end)) => {
                        if start > end || end > raw.len() {
                            return Err(CtfeError::OutOfBounds { origin }.into());
                        }
                        &raw[start..end]
                    }
                    None => raw.as_slice(),
                };
                let text = std::str::from_utf8(sub).map_err(|_| CtfeError::InvalidOperation {
                    origin,
                    message: "identifier bytes are not valid UTF-8".into(),
                })?;
                if !parser::lexer::is_identifier(text) {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: format!("`{text}` is not a valid Fe identifier"),
                    }
                    .into());
                }
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Ident(IdentHandle {
                        text: text.to_string(),
                    }),
                ))
            }
            MetaExternIntrinsic::IdentEq => {
                let [lhs_arg, rhs_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let lhs = self.expect_ident_handle(lhs_arg, origin)?;
                let rhs = self.expect_ident_handle(rhs_arg, origin)?;
                Ok(CtfeConstValue::bool(lhs.text == rhs.text))
            }
            MetaExternIntrinsic::IdentLen => {
                let [id_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ident = self.expect_ident_handle(id_arg, origin)?;
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(ident.text.len()),
                ))
            }
            MetaExternIntrinsic::IdentByteAt => {
                let [id_arg, idx_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let ident = self.expect_ident_handle(id_arg, origin)?;
                let index = self.expect_usize_const(idx_arg, origin)?;
                let Some(&byte) = ident.text.as_bytes().get(index) else {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                };
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(byte)))
            }
            MetaExternIntrinsic::Fail | MetaExternIntrinsic::FailRange => {
                let (site_arg, bytes) = match (kind, args) {
                    (MetaExternIntrinsic::Fail, [site_arg, message_arg]) => {
                        (site_arg, self.expect_byte_array_const(message_arg, origin)?)
                    }
                    (MetaExternIntrinsic::FailRange, [site_arg, message_arg, start, end]) => {
                        let raw = self.expect_byte_array_const(message_arg, origin)?;
                        let start = self.expect_usize_const(start, origin)?;
                        let end = self.expect_usize_const(end, origin)?;
                        if start > end || end > raw.len() {
                            return Err(CtfeError::OutOfBounds { origin }.into());
                        }
                        (site_arg, raw[start..end].to_vec())
                    }
                    _ => return Err(CtfeError::NotConstEvaluable { origin }.into()),
                };
                let message = std::str::from_utf8(&bytes)
                    .map_err(|_| CtfeError::InvalidOperation {
                        origin,
                        message: "`fail` message bytes are not valid UTF-8".into(),
                    })?
                    .to_string();
                let call_site = self.resolve_user_call_site(origin);
                let site = self.resolve_diag_site(
                    instance.key(self.db).owner(self.db).scope(),
                    site_arg,
                    call_site.clone(),
                    origin,
                )?;
                Err(CtfeError::UserFail {
                    origin,
                    report: std::sync::Arc::new(crate::analysis::diagnostics::UserReport {
                        message,
                        site,
                        call_site,
                    }),
                }
                .into())
            }
            MetaExternIntrinsic::StringLiteral => {
                let [bytes, start, end] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let raw = self.expect_byte_array_const(bytes, origin)?;
                let start = self.expect_usize_const(start, origin)?;
                let end = self.expect_usize_const(end, origin)?;
                if start > end || end > raw.len() {
                    return Err(CtfeError::OutOfBounds { origin }.into());
                }
                let text = std::str::from_utf8(&raw[start..end]).map_err(|_| {
                    CtfeError::InvalidOperation {
                        origin,
                        message: "string literal bytes are not valid UTF-8".into(),
                    }
                })?;
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::leaf(
                        CodeKind::Expr,
                        CodeData::StringLiteral(text.to_string()),
                    )),
                ))
            }
            MetaExternIntrinsic::Empty => {
                if !args.is_empty() {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                }
                let Some(code_kind) = code_kind_from_ty(self.db, result_ty) else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`empty` requires a `core::meta::Code<K>` result type".into(),
                    }
                    .into());
                };
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::empty(code_kind)),
                ))
            }
            MetaExternIntrinsic::Append => {
                let [lhs_arg, rhs_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let lhs = self.expect_code_value(lhs_arg, origin)?;
                let rhs = self.expect_code_value(rhs_arg, origin)?;
                if lhs.kind() != rhs.kind() {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "cannot append code fragments of different categories".into(),
                    }
                    .into());
                }
                if matches!(lhs.data(), CodeData::Empty) {
                    return Ok(CtfeConstValue::meta(result_ty, MetaValue::Code(rhs)));
                }
                if matches!(rhs.data(), CodeData::Empty) {
                    return Ok(CtfeConstValue::meta(result_ty, MetaValue::Code(lhs)));
                }
                let budgets = super::limits::current_generation_budgets();
                let node_count = lhs
                    .node_count()
                    .saturating_add(rhs.node_count())
                    .saturating_add(1);
                if node_count > budgets.max_code_nodes {
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::QuoteConstruction,
                            super::limits::ExhaustionMetric::CodeNodes,
                            node_count,
                            budgets.max_code_nodes,
                            origin,
                        )
                        .with_quote_site(
                            crate::core::meta::code_quote_site(self.db, &lhs)
                                .or_else(|| crate::core::meta::code_quote_site(self.db, &rhs)),
                        ),
                    ))
                    .into());
                }
                let open_scopes = merge_open_scopes(&[lhs.open_scopes(), rhs.open_scopes()]);
                let kind = lhs.kind();
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        kind,
                        CodeData::Append(lhs, rhs),
                        node_count,
                        open_scopes,
                    )),
                ))
            }
            MetaExternIntrinsic::Init => {
                let [expr_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let expr = self.expect_code_value(expr_arg, origin)?;
                if expr.kind() != CodeKind::Expr {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`init` expects `Code<Expr>`".into(),
                    }
                    .into());
                }
                let budgets = super::limits::current_generation_budgets();
                let elem_nodes = expr.node_count().saturating_add(1);
                if elem_nodes > budgets.max_code_nodes {
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::QuoteConstruction,
                            super::limits::ExhaustionMetric::CodeNodes,
                            elem_nodes,
                            budgets.max_code_nodes,
                            origin,
                        )
                        .with_quote_site(crate::core::meta::code_quote_site(self.db, &expr)),
                    ))
                    .into());
                }
                let elem_scopes = expr.open_scopes().to_vec().into_boxed_slice();
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Init,
                        CodeData::InitElem(expr),
                        elem_nodes,
                        elem_scopes,
                    )),
                ))
            }
            MetaExternIntrinsic::Construct | MetaExternIntrinsic::ConstructApplied => {
                if !self.config.profile.allows_reflection() {
                    return Err(CtfeError::CapabilityDenied {
                        origin,
                        required: EvalProfile::Reflect,
                    }
                    .into());
                }
                let (ty_arg, arg, inits_arg) = match args {
                    [head, last] => (head, None, last),
                    [head, arg, last] => (head, Some(arg), last),
                    _ => return Err(CtfeError::NotConstEvaluable { origin }.into()),
                };
                let CheckedMetaOwner {
                    ty,
                    fields: expected_len,
                    arg,
                    arg_cost,
                    arg_scopes,
                } = self.checked_meta_owner(instance, ty_arg, arg, origin)?;
                let inits_code = self.expect_code_value(inits_arg, origin)?;
                let Some(inits) = inits_code.collect_init_elems() else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`construct` expects a `Code<Init>` initializer list".into(),
                    }
                    .into());
                };
                if inits.len() != expected_len {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: format!(
                            "`construct` expected {expected_len} field initializer(s), got {}",
                            inits.len()
                        ),
                    }
                    .into());
                }
                let budgets = super::limits::current_generation_budgets();
                let node_count = inits_code
                    .node_count()
                    .saturating_add(1)
                    .saturating_add(arg_cost);
                if node_count > budgets.max_code_nodes {
                    let quote_site = arg
                        .and_then(|a| crate::core::meta::owner_arg_code(self.db, a).ok())
                        .and_then(|c| crate::core::meta::code_quote_site(self.db, c))
                        .or_else(|| crate::core::meta::code_quote_site(self.db, &inits_code));
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::QuoteConstruction,
                            super::limits::ExhaustionMetric::CodeNodes,
                            node_count,
                            budgets.max_code_nodes,
                            origin,
                        )
                        .with_quote_site(quote_site),
                    ))
                    .into());
                }
                let open_scopes = merge_open_scopes(&[inits_code.open_scopes(), arg_scopes]);
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Expr,
                        CodeData::Construct {
                            arg,
                            ty,
                            inits: inits.into_boxed_slice(),
                        },
                        node_count,
                        open_scopes,
                    )),
                ))
            }
            MetaExternIntrinsic::ConstructVariant => {
                if !self.config.profile.allows_reflection() {
                    return Err(CtfeError::CapabilityDenied {
                        origin,
                        required: EvalProfile::Reflect,
                    }
                    .into());
                }
                let [var_arg, inits_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let variant = self.expect_variant_handle(var_arg, origin)?;
                let inits_code = self.expect_code_value(inits_arg, origin)?;
                let Some(inits) = inits_code.collect_init_elems() else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`construct_variant` expects a `Code<Init>` list".into(),
                    }
                    .into());
                };
                let caller_scope = self.reflection_caller_scope(instance);
                let expected_len =
                    self.require_all_variant_fields_visible(&variant, caller_scope, origin)?;
                if inits.len() != expected_len {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: format!(
                            "`construct_variant` expected {expected_len} initializer(s), got {}",
                            inits.len()
                        ),
                    }
                    .into());
                }
                let budgets = super::limits::current_generation_budgets();
                let node_count = inits_code.node_count().saturating_add(1);
                if node_count > budgets.max_code_nodes {
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::QuoteConstruction,
                            super::limits::ExhaustionMetric::CodeNodes,
                            node_count,
                            budgets.max_code_nodes,
                            origin,
                        )
                        .with_quote_site(crate::core::meta::code_quote_site(self.db, &inits_code)),
                    ))
                    .into());
                }
                let open_scopes = inits_code.open_scopes().to_vec().into_boxed_slice();
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Expr,
                        CodeData::ConstructVariant {
                            variant,
                            inits: inits.into_boxed_slice(),
                        },
                        node_count,
                        open_scopes,
                    )),
                ))
            }
            MetaExternIntrinsic::OpenRecvBinding | MetaExternIntrinsic::OpenLocalBinding => {
                let [label_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let label = self.expect_ident_handle(label_arg, origin)?;
                let id = self.next_scope_id;
                self.next_scope_id = self.next_scope_id.saturating_add(1);
                let scope_kind = if matches!(kind, MetaExternIntrinsic::OpenLocalBinding) {
                    ScopedBindingKind::Local
                } else {
                    ScopedBindingKind::Receiver
                };
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Pat,
                        CodeData::ScopedBinding {
                            id,
                            kind: scope_kind,
                            label: label.text,
                            is_expr: false,
                        },
                        1,
                        Box::new([id]),
                    )),
                ))
            }
            MetaExternIntrinsic::ScopedBindingExpr => {
                let [pat_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let pat = self.expect_code_value(pat_arg, origin)?;
                let CodeData::ScopedBinding {
                    id,
                    kind: scope_kind,
                    label,
                    is_expr: false,
                } = pat.data()
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "expected an open scoped binding pattern".into(),
                    }
                    .into());
                };
                let id = *id;
                let scope_kind = *scope_kind;
                let label = label.clone();
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Expr,
                        CodeData::ScopedBinding {
                            id,
                            kind: scope_kind,
                            label,
                            is_expr: true,
                        },
                        1,
                        Box::new([id]),
                    )),
                ))
            }
            MetaExternIntrinsic::CloseScopedBinding => {
                let [pat_arg, inner_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let pat = self.expect_code_value(pat_arg, origin)?;
                let inner = self.expect_code_value(inner_arg, origin)?;
                let CodeData::ScopedBinding {
                    id,
                    kind: scope_kind,
                    is_expr: false,
                    ..
                } = pat.data()
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "expected an open scoped binding pattern to close".into(),
                    }
                    .into());
                };
                let id = *id;
                let scope_kind = *scope_kind;
                super::limits::record_scope_closure();
                let budgets = super::limits::current_generation_budgets();
                self.check_no_escaped_scope_in_outer_frames(id, origin)?;
                let node_count = inner.node_count().saturating_add(1);
                if node_count > budgets.max_code_nodes {
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::ScopeClosure,
                            super::limits::ExhaustionMetric::CodeNodes,
                            node_count,
                            budgets.max_code_nodes,
                            origin,
                        )
                        .with_quote_site(crate::core::meta::code_quote_site(self.db, &inner)),
                    ))
                    .into());
                }
                if scope_kind == crate::core::meta::ScopedBindingKind::Local {
                    crate::core::meta::check_code_tree(
                        self.db,
                        &inner,
                        Some(id),
                        origin,
                        super::limits::ExhaustionPhase::ScopeClosure,
                    )
                    .map_err(|err| match err {
                        crate::core::meta::CodeTreeError::Limit(cause) => {
                            CtfeError::LimitExceeded(cause)
                        }
                        crate::core::meta::CodeTreeError::Message(message) => {
                            CtfeError::InvalidOperation { origin, message }
                        }
                    })?;
                }
                let open_scopes = remove_open_scope(inner.open_scopes(), id);
                let kind = inner.kind();
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        kind,
                        CodeData::ClosedScope {
                            id,
                            kind: scope_kind,
                            inner,
                        },
                        node_count,
                        open_scopes,
                    )),
                ))
            }
            MetaExternIntrinsic::OpenTypePat | MetaExternIntrinsic::OpenAppliedTypePat => {
                if !self.config.profile.allows_reflection() {
                    return Err(CtfeError::CapabilityDenied {
                        origin,
                        required: EvalProfile::Reflect,
                    }
                    .into());
                }
                let (ty_arg, arg, mode_arg) = match args {
                    [head, last] => (head, None, last),
                    [head, arg, last] => (head, Some(arg), last),
                    _ => return Err(CtfeError::NotConstEvaluable { origin }.into()),
                };
                let bind_mode = self.expect_bind_mode(
                    instance.key(self.db).owner(self.db).scope(),
                    mode_arg,
                    origin,
                )?;
                let CheckedMetaOwner {
                    ty,
                    fields: _,
                    arg,
                    arg_cost,
                    arg_scopes,
                } = self.checked_meta_owner(instance, ty_arg, arg, origin)?;
                let id = self.next_scope_id;
                self.next_scope_id = self.next_scope_id.saturating_add(1);
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Pat,
                        CodeData::PatScope {
                            id,
                            kind: ScopedBindingKind::TypePat,
                            bind_mode,
                            target_ty: ty,
                            arg,
                            variant_index: None,
                        },
                        arg_cost.saturating_add(1),
                        merge_open_scopes(&[&[id], arg_scopes]),
                    )),
                ))
            }
            MetaExternIntrinsic::OpenVariantPat => {
                if !self.config.profile.allows_reflection() {
                    return Err(CtfeError::CapabilityDenied {
                        origin,
                        required: EvalProfile::Reflect,
                    }
                    .into());
                }
                let [var_arg, mode_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let variant = self.expect_variant_handle(var_arg, origin)?;
                let caller_scope = self.reflection_caller_scope(instance);
                self.require_all_variant_fields_visible(&variant, caller_scope, origin)?;
                let bind_mode = self.expect_bind_mode(
                    instance.key(self.db).owner(self.db).scope(),
                    mode_arg,
                    origin,
                )?;
                let id = self.next_scope_id;
                self.next_scope_id = self.next_scope_id.saturating_add(1);
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Pat,
                        CodeData::PatScope {
                            id,
                            kind: ScopedBindingKind::VariantPat,
                            arg: None,
                            bind_mode,
                            target_ty: variant.enum_ty,
                            variant_index: Some(variant.index),
                        },
                        1,
                        Box::new([id]),
                    )),
                ))
            }
            MetaExternIntrinsic::PatScopeField => {
                let [pat_arg, field_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let pat = self.expect_code_value(pat_arg, origin)?;
                let field = self.expect_field_handle(field_arg, origin)?;
                let CodeData::PatScope {
                    id,
                    target_ty,
                    variant_index,
                    ..
                } = pat.data()
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "expected an open pattern scope".into(),
                    }
                    .into());
                };
                let id = *id;
                let target_ty = *target_ty;
                let variant_index = *variant_index;
                let canonical = |ty: TyId<'db>| {
                    let unwrapped = ty.as_view(self.db).unwrap_or(ty);
                    crate::analysis::semantic::consts::const_identity_ty(self.db, unwrapped)
                };
                let owner_matches = match (&field.owner, variant_index) {
                    (FieldOwner::Struct(ty) | FieldOwner::Tuple(ty), None) => {
                        canonical(*ty) == canonical(target_ty)
                    }
                    (FieldOwner::Variant(v), Some(idx)) => {
                        v.index == idx && canonical(v.enum_ty) == canonical(target_ty)
                    }
                    _ => false,
                };
                if !owner_matches {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "field handle does not belong to this pattern scope".into(),
                    }
                    .into());
                }
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        CodeKind::Expr,
                        CodeData::PatScopeField {
                            scope_id: id,
                            field,
                        },
                        1,
                        Box::new([id]),
                    )),
                ))
            }
            MetaExternIntrinsic::ClosePatScope => {
                let [pat_arg, inner_arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let pat = self.expect_code_value(pat_arg, origin)?;
                let inner = self.expect_code_value(inner_arg, origin)?;
                let CodeData::PatScope {
                    id,
                    kind: scope_kind,
                    ..
                } = pat.data()
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "expected an open pattern scope to close".into(),
                    }
                    .into());
                };
                let id = *id;
                let scope_kind = *scope_kind;
                super::limits::record_scope_closure();
                let budgets = super::limits::current_generation_budgets();
                self.check_no_escaped_scope_in_outer_frames(id, origin)?;
                let node_count = inner.node_count().saturating_add(1);
                if node_count > budgets.max_code_nodes {
                    return Err(CtfeError::LimitExceeded(Box::new(
                        super::limits::ExhaustionCause::new(
                            super::limits::ExhaustionPhase::ScopeClosure,
                            super::limits::ExhaustionMetric::CodeNodes,
                            node_count,
                            budgets.max_code_nodes,
                            origin,
                        )
                        .with_quote_site(crate::core::meta::code_quote_site(self.db, &inner)),
                    ))
                    .into());
                }
                let open_scopes = remove_open_scope(inner.open_scopes(), id);
                let kind = inner.kind();
                Ok(CtfeConstValue::meta(
                    result_ty,
                    MetaValue::Code(ItemCode::with_metadata(
                        kind,
                        CodeData::ClosedScope {
                            id,
                            kind: scope_kind,
                            inner,
                        },
                        node_count,
                        open_scopes,
                    )),
                ))
            }
        }
    }

    fn expect_field_handle(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::core::meta::FieldHandle<'db>, CtfeError<'db>> {
        match value.materialize(self.db).value(self.db) {
            SemConstValue::Meta {
                value: crate::core::meta::MetaValue::Field(handle),
                ..
            } => Ok(handle.clone()),
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn reflect_attr_owner(
        &mut self,
        target: AttrTarget,
        arg: &CtfeConstValue<'db>,
        instance: SemanticInstance<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, crate::core::meta::AttrOwner<'db>> {
        use crate::core::meta::AttrOwner;

        Ok(match target {
            AttrTarget::Type => {
                let ty = self.expect_type_const(arg, origin)?;
                AttrOwner::Type(self.require_reflection_type(
                    ReflectionRequirement::Shape,
                    instance,
                    ty,
                    origin,
                )?)
            }
            AttrTarget::Field => AttrOwner::Field(self.expect_field_handle(arg, origin)?),
            AttrTarget::Variant => AttrOwner::Variant(self.expect_variant_handle(arg, origin)?),
        })
    }

    fn expect_attr_handle(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::core::meta::AttrHandle<'db>, CtfeError<'db>> {
        match value.materialize(self.db).value(self.db) {
            SemConstValue::Meta {
                value: crate::core::meta::MetaValue::Attr(handle),
                ..
            } => Ok(handle.clone()),
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn attr_declaration(
        &self,
        owner: &crate::core::meta::AttrOwner<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<Option<ReflectedDeclaration<'db>>, CtfeError<'db>> {
        use crate::core::meta::AttrOwner;
        Ok(match owner {
            AttrOwner::Type(ty) => ReflectedDeclaration::for_type(self.db, *ty),
            AttrOwner::Field(field) => match self.reflected_field_source(field, origin)? {
                Some(ReflectedFieldSource::Declared(view)) => {
                    Some(ReflectedDeclaration::Field(view))
                }
                _ => None,
            },
            AttrOwner::Variant(variant) => Some(ReflectedDeclaration::Variant(
                self.variant_view(variant, origin)?,
            )),
        })
    }

    fn normal_attrs_for_owner(
        &self,
        owner: &crate::core::meta::AttrOwner<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<&'db [usize], CtfeError<'db>> {
        Ok(self
            .attr_declaration(owner, origin)?
            .map_or(&[][..], |decl| {
                normal_attr_indices(self.db, decl.attrs(self.db)).as_slice()
            }))
    }

    fn resolve_normal_attr(
        &self,
        handle: &crate::core::meta::AttrHandle<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<
        (
            &'db crate::hir_def::NormalAttr<'db>,
            ReflectedDeclaration<'db>,
        ),
        CtfeError<'db>,
    > {
        let decl = self
            .attr_declaration(&handle.owner, origin)?
            .ok_or(CtfeError::OutOfBounds { origin })?;
        let list = decl.attrs(self.db);
        let &index = normal_attr_indices(self.db, list)
            .get(handle.index)
            .ok_or(CtfeError::OutOfBounds { origin })?;
        let crate::hir_def::Attr::Normal(attr) = &list.data(self.db)[index] else {
            unreachable!("normal attribute index")
        };
        Ok((attr, decl))
    }

    fn reflected_field_source(
        &self,
        field: &crate::core::meta::FieldHandle<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<Option<ReflectedFieldSource<'db>>, CtfeError<'db>> {
        use crate::analysis::ty::adt_def::AdtRef;
        use crate::core::meta::FieldOwner;
        use crate::hir_def::{FieldParent, VariantKind};

        match &field.owner {
            FieldOwner::Struct(ty) => {
                let ty = ty.as_view(self.db).unwrap_or(*ty);
                let parent = match ty.adt_ref(self.db) {
                    Some(AdtRef::Struct(struct_)) => FieldParent::Struct(struct_),
                    _ => return Ok(None),
                };
                Ok(parent
                    .fields(self.db)
                    .nth(field.index)
                    .map(ReflectedFieldSource::Declared))
            }
            FieldOwner::Tuple(_) => Ok(Some(ReflectedFieldSource::StructuralTuple)),
            FieldOwner::Variant(variant) => {
                let view = self.variant_view(variant, origin)?;
                Ok(match view.kind(self.db) {
                    VariantKind::Unit => None,
                    VariantKind::Tuple(fields) if field.index < fields.data(self.db).len() => {
                        Some(ReflectedFieldSource::VariantTuple(view))
                    }
                    VariantKind::Tuple(_) => None,
                    VariantKind::Record(_) => view
                        .fields(self.db)
                        .nth(field.index)
                        .map(ReflectedFieldSource::Declared),
                })
            }
        }
    }

    fn resolve_user_call_site(
        &self,
        origin: SemOrigin<'db>,
    ) -> Option<crate::span::DynLazySpan<'db>> {
        let is_core_meta = |scope: crate::hir_def::scope_graph::ScopeId<'db>| {
            let top_mod = scope.top_mod(self.db);
            top_mod.ingot(self.db).kind(self.db) == common::ingot::IngotKind::Core
                && top_mod.name(self.db).data(self.db).as_str() == "meta"
        };
        let span_in_body =
            |body: crate::hir_def::Body<'db>, site_origin: SemOrigin<'db>| match site_origin {
                SemOrigin::Expr(expr) => expr.span(body).into(),
                SemOrigin::Stmt(stmt) => stmt.span(body).into(),
                SemOrigin::Pat(pat) => pat.span(body).into(),
                _ => body.span().into(),
            };
        // Each expression ID belongs to exactly one body. Step past the core
        // wrapper with its caller's origin, skipping inactive projection frames.
        let mut call_origin = origin;
        for frame in self.active_frames().rev() {
            let owner = frame.body.template_owner;
            if !is_core_meta(owner.scope()) {
                return owner
                    .body(self.db)
                    .map(|body| span_in_body(body, call_origin));
            }
            call_origin = frame.call_origin?;
        }
        if let SemOrigin::Body(owner) = origin
            && let Some(body) = owner.body(self.db)
        {
            return Some(body.span().into());
        }
        None
    }

    fn resolve_diag_site(
        &self,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        site_arg: &CtfeConstValue<'db>,
        call_site: Option<crate::span::DynLazySpan<'db>>,
        origin: SemOrigin<'db>,
    ) -> Result<Option<crate::span::DynLazySpan<'db>>, CtfeError<'db>> {
        let materialized = site_arg.materialize(self.db);
        let SemConstValue::Enum {
            ty,
            variant,
            fields,
        } = materialized.value(self.db)
        else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "expected `core::meta::DiagSite` value".into(),
            });
        };
        let name = crate::analysis::ty::core_contract::decode_core_enum_variant_name(
            self.db,
            scope,
            &crate::analysis::ty::core_contract::DIAG_SITE_ENUM_SPEC,
            *ty,
            *variant,
            fields.len(),
        )
        .map_err(|message| CtfeError::InvalidOperation { origin, message })?;
        let invalid = || CtfeError::InvalidOperation {
            origin,
            message: "invalid `core::meta::DiagSite` variant or payload".into(),
        };
        let payload = match fields.as_ref() {
            [] if name == "Call" => return Ok(call_site),
            [payload] => payload.value(self.db),
            _ => return Err(invalid()),
        };
        use crate::core::meta::MetaValue;
        let declaration = match (name, payload) {
            ("Type", SemConstValue::Type(ty)) => {
                ReflectedDeclaration::for_type(self.db, ty.represented)
            }
            (
                "Field",
                SemConstValue::Meta {
                    value: MetaValue::Field(field),
                    ..
                },
            ) => {
                match self.reflected_field_source(field, origin)? {
                    Some(ReflectedFieldSource::Declared(view)) => {
                        Some(ReflectedDeclaration::Field(view))
                    }
                    // Structural tuple fields have no declaration. Enum tuple
                    // payloads have a written type at the declaration index.
                    Some(ReflectedFieldSource::StructuralTuple) => return Ok(call_site),
                    Some(ReflectedFieldSource::VariantTuple(view)) => {
                        return Ok(Some(view.span().tuple_type().elem_ty(field.index).into()));
                    }
                    None => return Err(invalid()),
                }
            }
            (
                "Variant",
                SemConstValue::Meta {
                    value: MetaValue::Variant(variant),
                    ..
                },
            ) => Some(ReflectedDeclaration::Variant(
                self.variant_view(variant, origin)?,
            )),
            (
                "Attr",
                SemConstValue::Meta {
                    value: MetaValue::Attr(handle),
                    ..
                },
            ) => {
                let (attr, owner) = self.resolve_normal_attr(handle, origin)?;
                let index = attr.source_idx.ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: "attribute has no source location".into(),
                })?;
                return Ok(Some(owner.attr_span(index)));
            }
            _ => return Err(invalid()),
        };
        Ok(declaration.map(ReflectedDeclaration::span))
    }

    fn normal_attr_operand(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<&'db crate::hir_def::NormalAttr<'db>, CtfeError<'db>> {
        let handle = self.expect_attr_handle(value, origin)?;
        self.resolve_normal_attr(&handle, origin)
            .map(|(attr, _)| attr)
    }

    fn classify_attr_value(
        has_value: bool,
        value: Option<&crate::hir_def::AttrArgValue<'db>>,
    ) -> &'static str {
        use crate::hir_def::{AttrArgValue, LitKind};

        match value {
            None if !has_value => "None",
            Some(AttrArgValue::Ident(_)) => "Ident",
            Some(AttrArgValue::Lit(LitKind::Int(_))) => "Int",
            Some(AttrArgValue::Lit(LitKind::Bool(_))) => "Bool",
            Some(AttrArgValue::Lit(LitKind::String(_))) => "Str",
            Some(AttrArgValue::Expr(_)) | Some(AttrArgValue::Lit(LitKind::Byte(_))) | None => {
                "Opaque"
            }
        }
    }

    fn resolve_attr_value_kind_contract(
        &self,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::analysis::ty::core_contract::ValidatedEnumContract<'db>, CtfeError<'db>>
    {
        let contract = crate::analysis::ty::core_contract::resolve_and_validate_enum(
            self.db,
            scope,
            &crate::analysis::ty::core_contract::ATTR_VALUE_KIND_ENUM_SPEC,
        )
        .map_err(|message| CtfeError::InvalidOperation { origin, message })?;
        if ty.as_enum(self.db) != Some(contract.enum_def) {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "core library contract mismatch: expected canonical `core::reflect::AttrValueKind`".into(),
            });
        }
        Ok(contract)
    }

    fn contract_variant_index(
        &self,
        contract: &crate::analysis::ty::core_contract::ValidatedEnumContract<'db>,
        name: &'static str,
        origin: SemOrigin<'db>,
    ) -> Result<VariantIndex, CtfeError<'db>> {
        contract
            .variant_index(name)
            .ok_or_else(|| CtfeError::InvalidOperation {
                origin,
                message: format!("core library contract mismatch: missing variant `{name}`"),
            })
    }

    fn expect_variant_handle(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::core::meta::VariantHandle<'db>, CtfeError<'db>> {
        match value.materialize(self.db).value(self.db) {
            SemConstValue::Meta {
                value: crate::core::meta::MetaValue::Variant(handle),
                ..
            } => Ok(handle.clone()),
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn expect_ident_handle(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::core::meta::IdentHandle, CtfeError<'db>> {
        match value.materialize(self.db).value(self.db) {
            SemConstValue::Meta {
                value: crate::core::meta::MetaValue::Ident(handle),
                ..
            } => Ok(handle.clone()),
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn expect_code_value(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::core::meta::ItemCode<'db>, CtfeError<'db>> {
        match value.materialize(self.db).value(self.db) {
            SemConstValue::Meta {
                value: crate::core::meta::MetaValue::Code(code),
                ..
            } => Ok(code.clone()),
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn expect_byte_array_const(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<Vec<u8>, CtfeError<'db>> {
        match value.materialize(self.db).value(self.db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Bytes(bytes),
                ..
            } => Ok(bytes.clone()),
            SemConstValue::Array { elems, .. } => {
                let mut out = Vec::with_capacity(elems.len());
                for &elem in elems {
                    match elem.value(self.db) {
                        SemConstValue::Scalar {
                            value: SemConstScalar::Int { value },
                            ..
                        } => {
                            let byte = value.to_u8().ok_or(CtfeError::OutOfBounds { origin })?;
                            out.push(byte);
                        }
                        _ => return Err(CtfeError::NotConstEvaluable { origin }),
                    }
                }
                Ok(out)
            }
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn variant_view(
        &self,
        variant: &crate::core::meta::VariantHandle<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::core::semantic::VariantView<'db>, CtfeError<'db>> {
        self.require_enum_ty(variant.enum_ty, origin)?
            .variants(self.db)
            .nth(variant.index)
            .ok_or(CtfeError::OutOfBounds { origin })
    }

    fn require_enum_ty(
        &self,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::hir_def::Enum<'db>, CtfeError<'db>> {
        let ty = self.require_field_owner(ty, origin)?;
        match ty.adt_ref(self.db) {
            Some(crate::analysis::ty::adt_def::AdtRef::Enum(enum_)) => Ok(enum_),
            _ => Err(CtfeError::InvalidOperation {
                origin,
                message: "expected an enum type".into(),
            }),
        }
    }

    fn is_field_visible_for_ty(
        &self,
        queried_ty: TyId<'db>,
        field_scope: crate::hir_def::scope_graph::ScopeId<'db>,
        caller_scope: crate::hir_def::scope_graph::ScopeId<'db>,
    ) -> bool {
        use crate::analysis::name_resolution::is_scope_visible_from;
        if is_scope_visible_from(self.db, field_scope, caller_scope) {
            return true;
        }
        if let Some((subject_ty, request_scope)) = self.derive_subject_delegation {
            let queried = queried_ty.as_view(self.db).unwrap_or(queried_ty);
            let subject = subject_ty.as_view(self.db).unwrap_or(subject_ty);
            if crate::analysis::semantic::consts::const_identity_ty(self.db, queried)
                == crate::analysis::semantic::consts::const_identity_ty(self.db, subject)
            {
                return is_scope_visible_from(self.db, field_scope, request_scope);
            }
        }
        false
    }

    fn checked_meta_owner(
        &mut self,
        instance: SemanticInstance<'db>,
        head: &CtfeConstValue<'db>,
        arg: Option<&CtfeConstValue<'db>>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CheckedMetaOwner<'db>> {
        use crate::analysis::ty::adt_def::AdtRef;

        let ty = self.reflect_shape_arg(instance, head, origin)?;
        let arg = arg.map(|a| a.materialize(self.db));
        let (owner, arg_cost, arg_scopes) = if let Some(arg) = arg {
            let opened = open_unary_constructor(self.db, ty);
            if opened == ty {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: "expected a unary struct constructor".into(),
                }
                .into());
            }
            let code = crate::core::meta::owner_arg_code(self.db, arg)
                .map_err(|message| CtfeError::InvalidOperation { origin, message })?;
            let budgets = super::limits::current_generation_budgets();
            if code.node_count() >= budgets.max_code_nodes {
                return Err(CtfeError::LimitExceeded(Box::new(
                    super::limits::ExhaustionCause::new(
                        super::limits::ExhaustionPhase::QuoteConstruction,
                        super::limits::ExhaustionMetric::CodeNodes,
                        code.node_count().saturating_add(1),
                        budgets.max_code_nodes,
                        origin,
                    )
                    .with_quote_site(crate::core::meta::code_quote_site(self.db, code)),
                ))
                .into());
            }
            (opened, code.node_count(), code.open_scopes())
        } else {
            let owner = crate::core::meta::applied_owner(self.db, ty)
                .map_err(|message| CtfeError::InvalidOperation { origin, message })?;
            (owner, 0, &[][..])
        };
        // Check visibility on the original subject before substituting field types.
        let fields = if matches!(owner.adt_ref(self.db), Some(AdtRef::Struct(_)))
            || owner.is_tuple(self.db)
        {
            let index =
                self.visible_field_index(ty, None, self.reflection_caller_scope(instance), origin)?;
            if index.visible.len() != index.total_arity {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: "cannot construct or destructure a struct with inaccessible fields"
                        .into(),
                }
                .into());
            }
            index.total_arity
        } else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "expected a struct or tuple type".into(),
            }
            .into());
        };
        Ok(CheckedMetaOwner {
            ty,
            fields,
            arg,
            arg_cost,
            arg_scopes,
        })
    }

    fn require_all_variant_fields_visible(
        &mut self,
        variant: &crate::core::meta::VariantHandle<'db>,
        caller_scope: crate::hir_def::scope_graph::ScopeId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<usize, CtfeError<'db>> {
        crate::core::meta::applied_owner(self.db, variant.enum_ty)
            .map_err(|message| CtfeError::InvalidOperation { origin, message })?;
        let fields =
            self.visible_field_index(variant.enum_ty, Some(variant.index), caller_scope, origin)?;
        if fields.visible.len() != fields.total_arity {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "cannot construct or destructure an enum variant with inaccessible fields"
                    .into(),
            });
        }
        Ok(fields.total_arity)
    }

    fn is_core_meta_scope(&self, scope: crate::hir_def::scope_graph::ScopeId<'db>) -> bool {
        let top_mod = scope.top_mod(self.db);
        top_mod.ingot(self.db).kind(self.db) == common::ingot::IngotKind::Core
            && top_mod.name(self.db).data(self.db) == "meta"
    }

    fn check_no_escaped_scope_in_outer_frames(
        &self,
        scope_id: u64,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        // Walk past the contiguous `core::meta` wrapper frames on top of the stack
        // (which legitimately hold the closing scope's own `pat` local). Any frame
        // below them belongs to user code or an enclosing callback; if any local
        // slot there still holds `scope_id` (for instance via a mutable capture),
        // the scoped handle escaped its closing callback.
        let mut outer_end = self.frames.len();
        while outer_end > 0 {
            let scope = self.frames[outer_end - 1].body.template_owner.scope();
            if self.is_core_meta_scope(scope) {
                outer_end -= 1;
            } else {
                break;
            }
        }
        for frame in &self.frames[..outer_end] {
            for slot in &frame.locals {
                let CtfeSlot::Init(CtfeValue::Value(val)) = slot else {
                    continue;
                };
                if self.ctfe_const_contains_open_scope(val, scope_id) {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "scoped binding escaped its closing callback".into(),
                    });
                }
            }
        }
        Ok(())
    }

    fn ctfe_const_contains_open_scope(&self, root: &CtfeConstValue<'db>, scope_id: u64) -> bool {
        let mut visited_slices: rustc_hash::FxHashSet<*const CtfeConstValue<'db>> =
            rustc_hash::FxHashSet::default();
        let mut visited_interned: rustc_hash::FxHashSet<SemConstId<'db>> =
            rustc_hash::FxHashSet::default();
        let mut stack: Vec<&CtfeConstValue<'db>> = vec![root];
        while let Some(cur) = stack.pop() {
            match &cur.kind {
                CtfeConstKind::Meta { value, .. } => {
                    if let crate::core::meta::MetaValue::Code(code) = value
                        && code.contains_open_scope(scope_id)
                    {
                        return true;
                    }
                }
                CtfeConstKind::Interned(id) => {
                    let sem_id = id.value();
                    if visited_interned.insert(sem_id)
                        && crate::core::meta::sem_const_open_scopes(self.db, sem_id)
                            .binary_search(&scope_id)
                            .is_ok()
                    {
                        return true;
                    }
                }
                CtfeConstKind::Tuple { elems, .. } | CtfeConstKind::Array { elems, .. } => {
                    if !elems.is_empty() && visited_slices.insert(elems.as_ptr()) {
                        stack.extend(elems.iter());
                    }
                }
                CtfeConstKind::Struct { fields, .. } | CtfeConstKind::Enum { fields, .. } => {
                    if !fields.is_empty() && visited_slices.insert(fields.as_ptr()) {
                        stack.extend(fields.iter());
                    }
                }
                CtfeConstKind::Unit
                | CtfeConstKind::Type(_)
                | CtfeConstKind::Bool(_)
                | CtfeConstKind::Int { .. }
                | CtfeConstKind::Bytes { .. }
                | CtfeConstKind::Asset { .. } => {}
            }
        }
        false
    }

    /// Caches visible declaration ordinal indices per evaluation. Metadata
    /// operations (`field_count`, `field`, `field_index`) reuse these indices
    /// without materializing field names or field types; transitive package
    /// evidence collection still traverses field types once per memoized root.
    /// Name and variant type lookups may still scan declaration lists by
    /// position, so this removes repeated index builds rather than claiming
    /// universal linearity across arbitrary heterogeneous type graphs.
    fn visible_field_index(
        &mut self,
        ty: TyId<'db>,
        variant: Option<usize>,
        caller_scope: crate::hir_def::scope_graph::ScopeId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<VisibleFieldIndex, CtfeError<'db>> {
        let key = VisibleFieldIndexKey {
            owner: ty,
            profile: self.config.profile,
            caller_scope,
            delegation: self.derive_subject_delegation,
            variant,
        };
        if let Some(cached) = self.visible_field_indices.get(&key) {
            return Ok(cached.clone());
        }
        #[cfg(test)]
        VISIBLE_FIELD_INDEX_BUILDS.set(VISIBLE_FIELD_INDEX_BUILDS.get() + 1);
        let built = match variant {
            None => self.build_struct_or_tuple_field_index(ty, caller_scope, origin)?,
            Some(variant_idx) => {
                self.build_variant_field_index(ty, variant_idx, caller_scope, origin)?
            }
        };
        self.visible_field_indices.insert(key, built.clone());
        Ok(built)
    }

    fn build_struct_or_tuple_field_index(
        &self,
        ty: TyId<'db>,
        caller_scope: crate::hir_def::scope_graph::ScopeId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<VisibleFieldIndex, CtfeError<'db>> {
        use crate::analysis::ty::adt_def::AdtRef;
        use crate::hir_def::{FieldParent, scope_graph::ScopeId};

        let unwrapped = self.require_field_owner(ty, origin)?;
        if let Some(AdtRef::Struct(struct_)) = unwrapped.adt_ref(self.db) {
            let parent = FieldParent::Struct(struct_);
            let mut total_arity = 0usize;
            let mut visible = Vec::new();
            for (idx, _) in parent.fields(self.db).enumerate() {
                #[cfg(test)]
                VISIBLE_FIELD_DECL_VISITS.set(VISIBLE_FIELD_DECL_VISITS.get() + 1);
                total_arity += 1;
                if self.is_field_visible_for_ty(
                    ty,
                    ScopeId::Field(parent, idx as u16),
                    caller_scope,
                ) {
                    visible.push(idx);
                }
            }
            Ok(VisibleFieldIndex {
                total_arity,
                visible: visible.into(),
            })
        } else if unwrapped.is_tuple(self.db) {
            let (_, elems) = unwrapped.decompose_ty_app(self.db);
            let total_arity = elems.len();
            #[cfg(test)]
            VISIBLE_FIELD_DECL_VISITS.set(VISIBLE_FIELD_DECL_VISITS.get() + total_arity);
            Ok(VisibleFieldIndex {
                total_arity,
                visible: (0..total_arity).collect::<Vec<_>>().into(),
            })
        } else {
            Err(CtfeError::InvalidOperation {
                origin,
                message: "expected a struct or tuple type".into(),
            })
        }
    }

    fn build_variant_field_index(
        &self,
        ty: TyId<'db>,
        variant_idx: usize,
        caller_scope: crate::hir_def::scope_graph::ScopeId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<VisibleFieldIndex, CtfeError<'db>> {
        use crate::core::meta::VariantHandle;
        use crate::hir_def::{EnumVariant, FieldParent, VariantKind, scope_graph::ScopeId};

        let handle = VariantHandle {
            enum_ty: ty,
            index: variant_idx,
        };
        let view = self.variant_view(&handle, origin)?;
        let (total_arity, record) = match view.kind(self.db) {
            VariantKind::Unit => (0, None),
            VariantKind::Tuple(fields) => (fields.data(self.db).len(), None),
            VariantKind::Record(fields) => {
                let parent = FieldParent::Variant(EnumVariant::new(view.owner, view.idx));
                (fields.data(self.db).len(), Some(parent))
            }
        };
        let mut visible = Vec::new();
        for index in 0..total_arity {
            #[cfg(test)]
            VISIBLE_FIELD_DECL_VISITS.set(VISIBLE_FIELD_DECL_VISITS.get() + 1);
            if record.is_none_or(|parent| {
                self.is_field_visible_for_ty(ty, ScopeId::Field(parent, index as u16), caller_scope)
            }) {
                visible.push(index);
            }
        }
        Ok(VisibleFieldIndex {
            total_arity,
            visible: visible.into(),
        })
    }

    fn struct_or_tuple_field_ty_at(
        &self,
        ty: TyId<'db>,
        written_index: usize,
        origin: SemOrigin<'db>,
    ) -> Result<TyId<'db>, CtfeError<'db>> {
        use crate::analysis::ty::adt_def::{AdtRef, instantiate_adt_field_shape};
        use crate::analysis::ty::trait_resolution::PredicateListId;

        #[cfg(test)]
        FIELD_PAYLOAD_LOADS.set(FIELD_PAYLOAD_LOADS.get() + 1);
        let unwrapped = self.require_field_owner(ty, origin)?;
        if let Some(adt_def) = unwrapped.adt_def(self.db)
            && matches!(adt_def.adt_ref(self.db), AdtRef::Struct(_))
        {
            if written_index >= adt_def.fields(self.db)[0].num_types() {
                return Err(CtfeError::OutOfBounds { origin });
            }
            let args = unwrapped.generic_args(self.db);
            return Ok(normalize_ty(
                self.db,
                instantiate_adt_field_shape(self.db, adt_def, 0, written_index, args),
                adt_def.scope(self.db),
                PredicateListId::empty_list(self.db),
            ));
        }
        if unwrapped.is_tuple(self.db) {
            let (_, elems) = unwrapped.decompose_ty_app(self.db);
            return elems
                .get(written_index)
                .copied()
                .ok_or(CtfeError::OutOfBounds { origin });
        }
        Err(CtfeError::InvalidOperation {
            origin,
            message: "expected a struct or tuple type".into(),
        })
    }

    fn struct_or_tuple_field_name_at(
        &self,
        ty: TyId<'db>,
        written_index: usize,
        origin: SemOrigin<'db>,
    ) -> Result<Option<String>, CtfeError<'db>> {
        use crate::analysis::ty::adt_def::AdtRef;
        use crate::hir_def::FieldParent;

        #[cfg(test)]
        FIELD_PAYLOAD_LOADS.set(FIELD_PAYLOAD_LOADS.get() + 1);
        let unwrapped = self.require_field_owner(ty, origin)?;
        if let Some(AdtRef::Struct(struct_)) = unwrapped.adt_ref(self.db) {
            let field_view = FieldParent::Struct(struct_)
                .fields(self.db)
                .nth(written_index)
                .ok_or(CtfeError::OutOfBounds { origin })?;
            Ok(field_view
                .name(self.db)
                .map(|ident| ident.data(self.db).to_string()))
        } else if unwrapped.is_tuple(self.db) {
            let (_, elems) = unwrapped.decompose_ty_app(self.db);
            if written_index >= elems.len() {
                return Err(CtfeError::OutOfBounds { origin });
            }
            Ok(None)
        } else {
            Err(CtfeError::InvalidOperation {
                origin,
                message: "expected a struct or tuple type".into(),
            })
        }
    }

    fn field_handle_ty(
        &self,
        field: &crate::core::meta::FieldHandle<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<TyId<'db>, CtfeError<'db>> {
        use crate::core::meta::FieldOwner;

        match &field.owner {
            FieldOwner::Struct(ty) | FieldOwner::Tuple(ty) => {
                self.struct_or_tuple_field_ty_at(*ty, field.index, origin)
            }
            FieldOwner::Variant(variant) => {
                #[cfg(test)]
                FIELD_PAYLOAD_LOADS.set(FIELD_PAYLOAD_LOADS.get() + 1);
                let view = self.variant_view(variant, origin)?;
                let unwrapped = self.require_field_owner(variant.enum_ty, origin)?;
                let Some(adt) = unwrapped.adt_def(self.db) else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "expected an enum type".into(),
                    });
                };
                let Some(field_list) = adt.fields(self.db).get(view.idx) else {
                    return Err(CtfeError::OutOfBounds { origin });
                };
                let Some(field_ty) = field_list.iter_types(self.db).nth(field.index) else {
                    return Err(CtfeError::OutOfBounds { origin });
                };
                let args = unwrapped.generic_args(self.db);
                let scope = adt.scope(self.db);
                let empty =
                    crate::analysis::ty::trait_resolution::PredicateListId::empty_list(self.db);
                Ok(normalize_ty(
                    self.db,
                    field_ty.instantiate(self.db, args),
                    scope,
                    empty,
                ))
            }
        }
    }

    fn field_handle_name(
        &self,
        field: &crate::core::meta::FieldHandle<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<Option<String>, CtfeError<'db>> {
        use crate::core::meta::FieldOwner;

        match &field.owner {
            FieldOwner::Struct(ty) | FieldOwner::Tuple(ty) => {
                self.struct_or_tuple_field_name_at(*ty, field.index, origin)
            }
            FieldOwner::Variant(variant) => {
                #[cfg(test)]
                FIELD_PAYLOAD_LOADS.set(FIELD_PAYLOAD_LOADS.get() + 1);
                let view = self.variant_view(variant, origin)?;
                Ok(view
                    .fields(self.db)
                    .nth(field.index)
                    .and_then(|field| field.name(self.db))
                    .map(|ident| ident.data(self.db).to_string()))
            }
        }
    }

    fn expect_usize_const(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<usize, CtfeError<'db>> {
        let materialized = value.materialize(self.db);
        match materialized.value(self.db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Int { value },
                ..
            } => value.to_usize().ok_or(CtfeError::OutOfBounds { origin }),
            _ => Err(CtfeError::NotConstEvaluable { origin }),
        }
    }

    fn reflection_caller_scope(
        &self,
        instance: SemanticInstance<'db>,
    ) -> crate::hir_def::scope_graph::ScopeId<'db> {
        let is_core_reflect_or_meta = |scope: crate::hir_def::scope_graph::ScopeId<'db>| {
            let top_mod = scope.top_mod(self.db);
            top_mod.ingot(self.db).kind(self.db) == common::ingot::IngotKind::Core
                && matches!(
                    top_mod.name(self.db).data(self.db).as_str(),
                    "reflect" | "meta"
                )
        };
        for frame in self.active_frames().rev() {
            let scope = frame.body.template_owner.scope();
            if !is_core_reflect_or_meta(scope) {
                return scope;
            }
        }
        instance.key(self.db).owner(self.db).scope()
    }

    fn expect_bind_mode(
        &self,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::core::meta::PatBindMode, CtfeError<'db>> {
        let materialized = value.materialize(self.db);
        let SemConstValue::Enum {
            ty,
            variant,
            fields,
        } = materialized.value(self.db)
        else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "expected `core::meta::BindMode` value".into(),
            });
        };
        let name = crate::analysis::ty::core_contract::decode_core_enum_variant_name(
            self.db,
            scope,
            &crate::analysis::ty::core_contract::BIND_MODE_ENUM_SPEC,
            *ty,
            *variant,
            fields.len(),
        )
        .map_err(|message| CtfeError::InvalidOperation { origin, message })?;
        match name {
            "Ref" => Ok(crate::core::meta::PatBindMode::Ref),
            "Own" => Ok(crate::core::meta::PatBindMode::Own),
            other => Err(CtfeError::InvalidOperation {
                origin,
                message: format!(
                    "core library contract mismatch: unexpected `core::meta::BindMode` variant `{other}`"
                ),
            }),
        }
    }

    fn fixed_string_const(
        &self,
        ty: TyId<'db>,
        text: &str,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let max_len = crate::analysis::semantic::consts::fixed_string_capacity_bytes(self.db, ty)
            .ok_or_else(|| CtfeError::InvalidOperation {
            origin,
            message: "expected fixed string for reflected name".into(),
        })?;
        let bytes = text.as_bytes();
        if bytes.len() > max_len {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!("reflected name `{text}` exceeds MAX_NAME_LEN ({max_len})"),
            });
        }
        let mut padded = vec![0u8; max_len - bytes.len()];
        padded.extend_from_slice(bytes);
        Ok(CtfeConstValue {
            kind: CtfeConstKind::Bytes {
                ty,
                bytes: Rc::from(padded.as_slice()),
            },
        })
    }

    fn validate_reflected_field_ty(
        &mut self,
        instance: SemanticInstance<'db>,
        owner_ty: TyId<'db>,
        field_ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        let field_ty = self.require_reflection_type(
            ReflectionRequirement::FieldType { owner: owner_ty },
            instance,
            field_ty,
            origin,
        )?;
        if let Some(cause) =
            crate::analysis::ty::ty_error::demanded_ground_const_cause(self.db, field_ty)
        {
            return Err(CtfeError::from_invalid_type(self.db, origin, cause).into());
        }
        Ok(CtfeConstValue {
            kind: CtfeConstKind::Type(SemTypeValue::reflected(self.db, field_ty)),
        })
    }

    fn eval_reflect_field_type(
        &mut self,
        instance: SemanticInstance<'db>,
        ty: TyId<'db>,
        index: usize,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        let caller_scope = self.reflection_caller_scope(instance);
        let fields = self.visible_field_index(ty, None, caller_scope, origin)?;
        let Some(&written_index) = fields.visible.get(index) else {
            return Err(CtfeError::OutOfBounds { origin }.into());
        };
        let field_ty = self.struct_or_tuple_field_ty_at(ty, written_index, origin)?;
        self.validate_reflected_field_ty(instance, ty, field_ty, origin)
    }

    fn eval_reflect_describe(
        &mut self,
        instance: SemanticInstance<'db>,
        ty: TyId<'db>,
        result_ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        use crate::analysis::ty::adt_def::AdtRef;

        let caller_scope = self.reflection_caller_scope(instance);
        let owner_scope = instance.key(self.db).owner(self.db).scope();
        let expect_desc = |ty: TyId<'db>, spec, label: &str| {
            let expected = crate::analysis::ty::core_contract::resolve_canonical_struct(
                self.db,
                owner_scope,
                spec,
            );
            matches!(ty.adt_ref(self.db), Some(AdtRef::Struct(actual)) if Some(actual) == expected)
                .then_some(())
                .ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: format!("core library contract mismatch: unexpected `{label}` layout"),
                })
        };
        expect_desc(
            result_ty,
            crate::analysis::ty::core_contract::TYPE_DESC_SPEC,
            "TypeDesc",
        )?;
        let desc_field_tys = result_ty.field_types(self.db);
        let [
            name_ty,
            kind_ty,
            usize_ty,
            _field_count_ty,
            fields_arr_ty,
            _variant_count_ty,
            variants_arr_ty,
        ] = desc_field_tys.as_slice()
        else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "unexpected `TypeDesc` layout".into(),
            }
            .into());
        };
        let max_fields =
            fields_arr_ty
                .array_len(self.db)
                .ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: "expected fixed array for TypeDesc.fields".into(),
                })?;
        let max_variants =
            variants_arr_ty
                .array_len(self.db)
                .ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: "expected fixed array for TypeDesc.variants".into(),
                })?;
        let (_, fields_arr_args) = fields_arr_ty.decompose_ty_app(self.db);
        let Some(&field_desc_ty) = fields_arr_args.first() else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "unexpected `TypeDesc.fields` layout".into(),
            }
            .into());
        };
        let (_, variants_arr_args) = variants_arr_ty.decompose_ty_app(self.db);
        let Some(&variant_desc_ty) = variants_arr_args.first() else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "unexpected `TypeDesc.variants` layout".into(),
            }
            .into());
        };

        expect_desc(
            field_desc_ty,
            crate::analysis::ty::core_contract::FIELD_DESC_SPEC,
            "FieldDesc",
        )?;
        expect_desc(
            variant_desc_ty,
            crate::analysis::ty::core_contract::VARIANT_DESC_SPEC,
            "VariantDesc",
        )?;
        let field_types = field_desc_ty.field_types(self.db);
        let variant_types = variant_desc_ty.field_types(self.db);
        if field_types.first() != Some(name_ty)
            || variant_types.first() != Some(name_ty)
            || field_types.get(3) != Some(kind_ty)
        {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "inconsistent reflection descriptor layout".into(),
            }
            .into());
        }
        let kind_contract = self.resolve_type_kind_contract(
            instance.key(self.db).owner(self.db).scope(),
            *kind_ty,
            origin,
        )?;
        let type_name = if let Some(name) = ty.adt_ref(self.db).and_then(|adt| adt.name(self.db)) {
            name.data(self.db).to_string()
        } else {
            let max_len =
                crate::analysis::semantic::consts::fixed_string_capacity_bytes(self.db, *name_ty)
                    .ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: "expected fixed string for reflected name".into(),
                })?;
            let mut out = String::new();
            if write_reflected_name(self.db, ty, max_len, &mut out).is_err() {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: format!("reflected name `{out}...` exceeds MAX_NAME_LEN ({max_len})"),
                }
                .into());
            }
            out
        };
        let kind_variant = self.contract_variant_index(
            &kind_contract,
            self.classify_type_kind(ty).name(),
            origin,
        )?;
        let size = self.reflect_type_size_bytes(ty, origin)?;

        let unwrapped = self.reflection_owner(ty);
        let mut field_elems = Vec::with_capacity(max_fields);
        let field_count = if matches!(unwrapped.adt_ref(self.db), Some(AdtRef::Struct(_)))
            || unwrapped.is_tuple(self.db)
        {
            let visible_fields = self.visible_field_index(ty, None, caller_scope, origin)?;
            if visible_fields.visible.len() > max_fields {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: format!("reflected type exceeds MAX_FIELDS ({max_fields})"),
                }
                .into());
            }
            let struct_parent = match unwrapped.adt_ref(self.db) {
                Some(AdtRef::Struct(struct_)) => Some(crate::hir_def::FieldParent::Struct(struct_)),
                _ => None,
            };
            for (visible_idx, &written_idx) in visible_fields.visible.iter().enumerate() {
                let field_name = self
                    .struct_or_tuple_field_name_at(ty, written_idx, origin)?
                    .unwrap_or_default();
                let field_ty = self.struct_or_tuple_field_ty_at(ty, written_idx, origin)?;
                let is_public = struct_parent.is_none_or(|parent| {
                    parent
                        .fields(self.db)
                        .nth(written_idx)
                        .is_some_and(|f| f.vis(self.db) == crate::hir_def::Visibility::Public)
                });
                let field_size = self.reflect_type_size_bytes(field_ty, origin)?;
                let field_kind = self.contract_variant_index(
                    &kind_contract,
                    self.classify_type_kind(field_ty).name(),
                    origin,
                )?;
                field_elems.push(CtfeConstValue::struct_(
                    field_desc_ty,
                    vec![
                        self.fixed_string_const(*name_ty, &field_name, origin)?,
                        CtfeConstValue::int(self.db, *usize_ty, BigInt::from(visible_idx)),
                        CtfeConstValue::int(self.db, *usize_ty, BigInt::from(field_size)),
                        CtfeConstValue::enum_(*kind_ty, field_kind, Vec::new()),
                        CtfeConstValue::bool(is_public),
                    ],
                ));
            }
            visible_fields.visible.len()
        } else {
            0
        };
        let unit_kind =
            self.contract_variant_index(&kind_contract, ReflectedKind::Unit.name(), origin)?;
        let empty_field_desc = CtfeConstValue::struct_(
            field_desc_ty,
            vec![
                self.fixed_string_const(*name_ty, "", origin)?,
                CtfeConstValue::int(self.db, *usize_ty, BigInt::ZERO),
                CtfeConstValue::int(self.db, *usize_ty, BigInt::ZERO),
                CtfeConstValue::enum_(*kind_ty, unit_kind, Vec::new()),
                CtfeConstValue::bool(false),
            ],
        );
        while field_elems.len() < max_fields {
            field_elems.push(empty_field_desc.clone());
        }

        let mut variant_elems = Vec::with_capacity(max_variants);
        let mut variant_count = 0usize;
        if let Some(AdtRef::Enum(enum_)) = ty.adt_ref(self.db) {
            let variants: Vec<_> = enum_.variants(self.db).collect();
            if variants.len() > max_variants {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: format!("reflected enum exceeds MAX_VARIANTS ({max_variants})"),
                }
                .into());
            }
            variant_count = variants.len();
            for (v_idx, variant) in variants.into_iter().enumerate() {
                let v_name = variant
                    .name(self.db)
                    .map_or_else(String::new, |ident| ident.data(self.db).to_string());
                let visible = self.visible_field_index(ty, Some(v_idx), caller_scope, origin)?;
                variant_elems.push(CtfeConstValue::struct_(
                    variant_desc_ty,
                    vec![
                        self.fixed_string_const(*name_ty, &v_name, origin)?,
                        CtfeConstValue::int(self.db, *usize_ty, BigInt::from(v_idx)),
                        CtfeConstValue::int(
                            self.db,
                            *usize_ty,
                            BigInt::from(visible.visible.len()),
                        ),
                    ],
                ));
            }
        }
        let empty_variant_desc = CtfeConstValue::struct_(
            variant_desc_ty,
            vec![
                self.fixed_string_const(*name_ty, "", origin)?,
                CtfeConstValue::int(self.db, *usize_ty, BigInt::ZERO),
                CtfeConstValue::int(self.db, *usize_ty, BigInt::ZERO),
            ],
        );
        while variant_elems.len() < max_variants {
            variant_elems.push(empty_variant_desc.clone());
        }

        Ok(CtfeConstValue::struct_(
            result_ty,
            vec![
                self.fixed_string_const(*name_ty, &type_name, origin)?,
                CtfeConstValue::enum_(*kind_ty, kind_variant, Vec::new()),
                CtfeConstValue::int(self.db, *usize_ty, BigInt::from(size)),
                CtfeConstValue::int(self.db, *usize_ty, BigInt::from(field_count)),
                CtfeConstValue::array(*fields_arr_ty, field_elems),
                CtfeConstValue::int(self.db, *usize_ty, BigInt::from(variant_count)),
                CtfeConstValue::array(*variants_arr_ty, variant_elems),
            ],
        ))
    }

    fn resolve_type_kind_contract(
        &self,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<crate::analysis::ty::core_contract::ValidatedEnumContract<'db>, CtfeError<'db>>
    {
        let contract = crate::analysis::ty::core_contract::resolve_and_validate_enum(
            self.db,
            scope,
            &crate::analysis::ty::core_contract::TYPE_KIND_ENUM_SPEC,
        )
        .map_err(|message| CtfeError::InvalidOperation { origin, message })?;
        if ty.as_enum(self.db) != Some(contract.enum_def) {
            return Err(CtfeError::InvalidOperation {
                origin,
                message:
                    "core library contract mismatch: expected canonical `core::reflect::TypeKind`"
                        .into(),
            });
        }
        Ok(contract)
    }

    fn classify_type_kind(&self, ty: TyId<'db>) -> ReflectedKind {
        let ty = self.reflection_owner(ty);
        if ty.kind(self.db) != &crate::analysis::ty::ty_def::Kind::Star {
            return ReflectedKind::Other;
        }
        if ty == TyId::unit(self.db) {
            ReflectedKind::Unit
        } else if ty.is_bool(self.db) {
            ReflectedKind::Bool
        } else if int_ty_shape(self.db, ty).is_some() {
            ReflectedKind::Int
        } else if ty.is_string(self.db) {
            ReflectedKind::String
        } else if ty.is_tuple(self.db) {
            ReflectedKind::Tuple
        } else if ty.is_array(self.db) {
            ReflectedKind::Array
        } else if ty.is_struct(self.db) {
            ReflectedKind::Struct
        } else if ty.as_enum(self.db).is_some() {
            ReflectedKind::Enum
        } else if matches!(
            ty.base_ty(self.db).data(self.db),
            TyData::TyBase(TyBase::Contract(_))
        ) {
            ReflectedKind::Contract
        } else if matches!(
            ty.base_ty(self.db).data(self.db),
            TyData::TyBase(TyBase::Func(_) | TyBase::Closure(_))
        ) {
            ReflectedKind::Func
        } else if matches!(ty.data(self.db), TyData::Never) {
            ReflectedKind::Never
        } else {
            ReflectedKind::Other
        }
    }

    fn eval_intrinsic_storage_slots(
        &self,
        instance: SemanticInstance<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        if !args.is_empty() {
            return Err(CtfeError::NotConstEvaluable { origin }.into());
        }
        let key = instance.key(self.db);
        let ty = *key
            .subst(self.db)
            .generic_args(self.db)
            .first()
            .ok_or(CtfeError::NotConstEvaluable { origin })?;
        let ty = normalize_ty(
            self.db,
            ty,
            key.owner(self.db).scope(),
            key.instantiate_typed_body(self.db).assumptions(),
        );
        let slots = storage_slot_span(self.db, ty)
            .map_err(|_| CtfeError::InvalidOperation {
                origin,
                message: format!("`{}` has no storage layout", ty.pretty_print(self.db)),
            })?
            // Only a type that still names a parameter has no slots yet.
            .ok_or_else(|| {
                EvalStop::Blocked(BlockedInfo::new(
                    ConstDemandKind::Layout,
                    ConstDependency::Type(ty),
                    origin,
                ))
            })?;
        Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(slots)))
    }

    /// The concrete `N` of a packed-hash intrinsic instance.
    fn intrinsic_len(&self, instance: SemanticInstance<'db>) -> Option<usize> {
        let key = instance.key(self.db);
        let n = *key.subst(self.db).generic_args(self.db).first()?;
        concrete_usize(
            self.db,
            normalize_ty(
                self.db,
                n,
                key.owner(self.db).scope(),
                key.instantiate_typed_body(self.db).assumptions(),
            ),
        )
    }

    fn eval_intrinsic_keccak(
        &self,
        instance: SemanticInstance<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let invalid = || CtfeError::InvalidOperation {
            origin,
            message: "keccak input must be canonical PackedBytes<N> with a zero tail".into(),
        };
        let (Some(n), [value]) = (self.intrinsic_len(instance), args) else {
            return Err(invalid());
        };
        let value = self.expand_interned(value.clone());
        let CtfeConstKind::Struct { fields, .. } = &value.kind else {
            return Err(invalid());
        };
        let [words] = fields.as_ref() else {
            return Err(invalid());
        };
        self.eval_keccak_word_array(result_ty, words, n, origin)
    }

    fn eval_intrinsic_keccak_words(
        &self,
        instance: SemanticInstance<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let (Some(count), [words]) = (self.intrinsic_len(instance), args) else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: "keccak_words input must be a canonical u256 array matching N".into(),
            });
        };
        let n = count
            .checked_mul(32)
            .ok_or(CtfeError::ArithmeticOverflow { origin })?;
        self.eval_keccak_word_array(result_ty, words, n, origin)
    }

    /// Hash numeric u256 elements only, with no recursive aggregate serialization.
    fn eval_keccak_word_array(
        &self,
        result_ty: TyId<'db>,
        words: &CtfeConstValue<'db>,
        n: usize,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let invalid = || CtfeError::InvalidOperation {
            origin,
            message: "keccak input must contain canonical u256 words with a zero tail".into(),
        };
        let words = self.expand_interned(words.clone());
        let CtfeConstKind::Array { elems, .. } = &words.kind else {
            return Err(invalid());
        };
        if elems.len() != n.div_ceil(32) {
            return Err(invalid());
        }
        let mut hasher = Keccak::v256();
        for (i, word) in elems.iter().enumerate() {
            let word = self.expand_interned(word.clone());
            let CtfeConstKind::Int { ty, value } = &word.kind else {
                return Err(invalid());
            };
            if *ty != TyId::u256(self.db) || !self.int_in_range(*ty, &value.to_bigint()) {
                return Err(invalid());
            }
            let bytes = value.to_u256().to_be_bytes::<32>();
            let width = (n - i * 32).min(32);
            if bytes[width..].iter().any(|byte| *byte != 0) {
                return Err(invalid());
            }
            hasher.update(&bytes[..width]);
        }
        let mut out = [0u8; 32];
        hasher.finalize(&mut out);
        Ok(CtfeConstValue::int_word(
            self.db,
            result_ty,
            U256::from_be_bytes(out),
        ))
    }

    fn eval_args(
        &mut self,
        frame_idx: usize,
        args: &[SOperand],
        origin: SemOrigin<'db>,
    ) -> Result<Vec<CtfeValue<'db>>, CtfeError<'db>> {
        args.iter()
            .map(|arg| self.read_operand(frame_idx, *arg, origin))
            .collect()
    }

    fn eval_value_args(
        &mut self,
        frame_idx: usize,
        args: &[SOperand],
        origin: SemOrigin<'db>,
    ) -> Result<Vec<CtfeConstValue<'db>>, CtfeError<'db>> {
        args.iter()
            .map(|arg| {
                let CtfeValue::Value(value) = self.read_operand(frame_idx, *arg, origin)? else {
                    return Err(CtfeError::InvalidBorrow { origin });
                };
                Ok(value)
            })
            .collect()
    }

    fn read_slot(
        &self,
        frame_idx: usize,
        local: SLocalId,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeValue<'db>, CtfeError<'db>> {
        match self.frames[frame_idx].locals.get(local.index()) {
            Some(CtfeSlot::Init(value)) => Ok(value.clone()),
            Some(CtfeSlot::Uninit) | None => Err(CtfeError::UninitializedLocal { origin }),
        }
    }

    fn read_operand(
        &self,
        frame_idx: usize,
        operand: SOperand,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeValue<'db>, CtfeError<'db>> {
        let origin = operand.sem_origin(origin);
        let value = self.read_slot(frame_idx, operand.value, origin)?;
        if matches!(
            self.frames[frame_idx]
                .body
                .local(operand.value)
                .and_then(|local| local.source),
            Some(LocalBinding::EffectParam { is_mut: true, .. })
        ) && let CtfeValue::Ref(r#ref) = value
        {
            return self.load_ref_value(&r#ref, origin).map(CtfeValue::Value);
        }
        Ok(value)
    }

    fn load_value(
        &mut self,
        frame_idx: usize,
        operand: SOperand,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        let origin = operand.sem_origin(origin);
        match self.read_slot(frame_idx, operand.value, origin)? {
            CtfeValue::Value(value) => Ok(value),
            CtfeValue::Ref(r#ref) => self.load_ref_value(&r#ref, origin),
        }
    }

    fn resolve_place(
        &mut self,
        frame_idx: usize,
        place: &SPlace<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<ResolvedPlace, CtfeError<'db>> {
        let mut resolved = match self.read_slot(frame_idx, place.local, origin)? {
            CtfeValue::Ref(r#ref) => ResolvedPlace {
                frame: r#ref.frame,
                root: r#ref.root,
                path: r#ref.path.into_vec(),
            },
            CtfeValue::Value(_) => ResolvedPlace {
                frame: frame_idx,
                root: place.local,
                path: Vec::new(),
            },
        };
        for elem in place.path.iter() {
            resolved.path.push(match elem {
                Projection::Field(field) => {
                    CtfePathElem::Field(FieldIndex((*field).try_into().map_err(|_| {
                        CtfeError::InvalidOperation {
                            origin,
                            message: "field index does not fit in semantic field index".into(),
                        }
                    })?))
                }
                Projection::VariantField {
                    variant, field_idx, ..
                } => CtfePathElem::VariantField {
                    variant: *variant,
                    field: FieldIndex((*field_idx).try_into().map_err(|_| {
                        CtfeError::InvalidOperation {
                            origin,
                            message: "variant field index does not fit in semantic field index"
                                .into(),
                        }
                    })?),
                },
                Projection::Index(IndexSource::Dynamic(index)) => {
                    let index = self.load_value(frame_idx, SOperand::synthetic(*index), origin)?;
                    CtfePathElem::Index(self.index_from_value(index, origin)?)
                }
                Projection::Index(IndexSource::Constant(index)) => CtfePathElem::Index(*index),
                Projection::Index(IndexSource::Any) => {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "analysis wildcard index is not valid in CTFE".into(),
                    });
                }
                Projection::Entry(_) => {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "an entry of a storage collection is not available in CTFE".into(),
                    });
                }
                Projection::Deref | Projection::Discriminant => {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "invalid CTFE place projection".into(),
                    });
                }
            });
        }
        Ok(resolved)
    }

    fn load_ref_value(
        &self,
        r#ref: &CtfeRef,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        Ok(self.ref_target(r#ref, origin)?.load(self.db))
    }

    /// Follows a reference's projections from its root, checking each one,
    /// without copying the root, the target, or anything in between.
    fn ref_target(
        &self,
        r#ref: &CtfeRef,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeProjected<'_, 'db>, CtfeError<'db>> {
        let Some(CtfeSlot::Init(CtfeValue::Value(root))) =
            self.frames[r#ref.frame].locals.get(r#ref.root.index())
        else {
            return Err(CtfeError::InvalidBorrow { origin });
        };
        r#ref
            .path
            .iter()
            .try_fold(CtfeProjected::Local(root), |value, elem| {
                value.project(self.db, elem, origin)
            })
    }

    fn store_place(
        &mut self,
        place: ResolvedPlace,
        value: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        let mut root = {
            let slot = self
                .frames
                .get_mut(place.frame)
                .and_then(|frame| frame.locals.get_mut(place.root.index()))
                .ok_or(CtfeError::InvalidBorrow { origin })?;
            match std::mem::replace(slot, CtfeSlot::Uninit) {
                CtfeSlot::Init(CtfeValue::Value(value)) => value,
                other => {
                    *slot = other;
                    return Err(CtfeError::InvalidBorrow { origin });
                }
            }
        };
        let result = self.store_const_value_in_place(&mut root, &place.path, value, origin);
        self.frames[place.frame].locals[place.root.index()] =
            CtfeSlot::Init(CtfeValue::Value(root));
        result
    }

    fn project_value(
        &self,
        value: &CtfeConstValue<'db>,
        elem: CtfePathElem,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        Ok(CtfeProjected::Local(value)
            .project(self.db, &elem, origin)?
            .load(self.db))
    }

    fn enum_extract(
        &self,
        value: &CtfeConstValue<'db>,
        variant: VariantIndex,
        field: FieldIndex,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeConstValue<'db>, CtfeError<'db>> {
        if self.load_enum_variant(value, origin)? != variant {
            return Err(CtfeError::VariantMismatch { origin });
        }
        self.project_value(value, CtfePathElem::VariantField { variant, field }, origin)
    }

    fn load_enum_variant(
        &self,
        value: &CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<VariantIndex, CtfeError<'db>> {
        match &value.kind {
            CtfeConstKind::Enum { variant, .. } => Ok(*variant),
            CtfeConstKind::Interned(value) => match value.value().value(self.db) {
                SemConstValue::Enum { variant, .. } => Ok(*variant),
                _ => Err(CtfeError::VariantMismatch { origin }),
            },
            _ => Err(CtfeError::VariantMismatch { origin }),
        }
    }

    fn expect_bool(
        &self,
        value: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<bool, CtfeError<'db>> {
        match &value.kind {
            CtfeConstKind::Bool(value) => Ok(*value),
            CtfeConstKind::Interned(interned) => match interned.value().value(self.db) {
                SemConstValue::Scalar {
                    value: SemConstScalar::Bool(value),
                    ..
                } => Ok(*value),
                _ => Err(CtfeError::InvalidOperation {
                    origin,
                    message: "expected bool".into(),
                }),
            },
            _ => Err(CtfeError::InvalidOperation {
                origin,
                message: "expected bool".into(),
            }),
        }
    }

    fn is_bool_like(&self, value: &CtfeConstValue<'db>) -> bool {
        match &value.kind {
            CtfeConstKind::Bool(_) => true,
            CtfeConstKind::Interned(value) => matches!(
                value.value().value(self.db),
                SemConstValue::Scalar {
                    value: SemConstScalar::Bool(_),
                    ..
                }
            ),
            _ => false,
        }
    }

    fn is_int_like(&self, value: &CtfeConstValue<'db>) -> bool {
        match &value.kind {
            CtfeConstKind::Int { .. } => true,
            CtfeConstKind::Interned(value) => matches!(
                value.value().value(self.db),
                SemConstValue::Scalar {
                    value: SemConstScalar::Int { .. },
                    ..
                }
            ),
            _ => false,
        }
    }

    fn expect_int(
        &self,
        value: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<BigInt, CtfeError<'db>> {
        match &value.kind {
            CtfeConstKind::Int { value, .. } => Ok(value.to_bigint()),
            CtfeConstKind::Interned(interned) => match interned.value().value(self.db) {
                SemConstValue::Scalar {
                    value: SemConstScalar::Int { value },
                    ..
                } => Ok(value.clone()),
                _ => Err(CtfeError::InvalidOperation {
                    origin,
                    message: "expected int".into(),
                }),
            },
            _ => Err(CtfeError::InvalidOperation {
                origin,
                message: "expected int".into(),
            }),
        }
    }

    fn expect_matching_int_word(
        &self,
        value: &CtfeConstValue<'db>,
        result_ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<Option<U256>, CtfeError<'db>> {
        let Some((bits, signed)) = int_ty_shape(self.db, result_ty) else {
            return Ok(None);
        };
        match &value.kind {
            CtfeConstKind::Int {
                value:
                    CtfeInt::Word {
                        bits: value_bits,
                        signed: value_signed,
                        word,
                    },
                ..
            } if (*value_bits, *value_signed) == (bits, signed) => Ok(Some(*word)),
            CtfeConstKind::Int { .. } => Ok(None),
            CtfeConstKind::Interned(interned) => match interned.value().value(self.db) {
                SemConstValue::Scalar {
                    ty,
                    value: SemConstScalar::Int { value },
                } if int_ty_shape(self.db, *ty) == Some((bits, signed)) => Ok(Some(
                    u256_from_bigint(&normalize_int_to_shape(value.clone(), bits, false)),
                )),
                SemConstValue::Scalar {
                    value: SemConstScalar::Int { .. },
                    ..
                } => Ok(None),
                _ => Err(CtfeError::InvalidOperation {
                    origin,
                    message: "expected int".into(),
                }),
            },
            _ => Err(CtfeError::InvalidOperation {
                origin,
                message: "expected int".into(),
            }),
        }
    }

    fn index_from_value(
        &self,
        value: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<usize, CtfeError<'db>> {
        let index = self.expect_int(value, origin)?;
        index.to_usize().ok_or(CtfeError::OutOfBounds { origin })
    }

    fn eval_unary(
        &self,
        result_ty: TyId<'db>,
        op: UnaryOp,
        value: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeValue<'db>, CtfeError<'db>> {
        match op {
            UnaryOp::Neg(Overflow::Wrapping)
                if let Some(word) = self.expect_matching_int_word(&value, result_ty, origin)? =>
            {
                Ok(CtfeValue::Value(CtfeConstValue::int_word(
                    self.db,
                    result_ty,
                    word.wrapping_neg(),
                )))
            }
            UnaryOp::Neg(_) => {
                let value = self.expect_int(value, origin)?;
                let value = execute_source_int_unary(self.db, result_ty, op, value)
                    .map_err(|fault| primitive_error(origin, fault))?;
                Ok(CtfeValue::Value(CtfeConstValue::int(
                    self.db, result_ty, value,
                )))
            }
            UnaryOp::Not => Ok(CtfeValue::Value(CtfeConstValue::bool(
                !self.expect_bool(value, origin)?,
            ))),
            UnaryOp::BitNot => {
                if let Some(word) = self.expect_matching_int_word(&value, result_ty, origin)? {
                    return Ok(CtfeValue::Value(CtfeConstValue::int_word(
                        self.db,
                        result_ty,
                        word.not(),
                    )));
                }
                let int = self.expect_int(value, origin)?;
                Ok(CtfeValue::Value(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    -int - BigInt::one(),
                )))
            }
        }
    }

    fn eval_binary(
        &self,
        result_ty: TyId<'db>,
        op: BinaryOp,
        lhs: CtfeConstValue<'db>,
        rhs: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeValue<'db>, CtfeError<'db>> {
        if let BinaryOp::Comp(comp) = op {
            return self.eval_compare(comp, lhs, rhs, origin);
        }
        if self.is_bool_like(&lhs) && self.is_bool_like(&rhs) {
            let (lhs, rhs) = (
                self.expect_bool(lhs, origin)?,
                self.expect_bool(rhs, origin)?,
            );
            let value = match op {
                BinaryOp::BitAnd => lhs & rhs,
                BinaryOp::BitOr => lhs | rhs,
                BinaryOp::BitXor => lhs ^ rhs,
                _ => {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "expected int".into(),
                    });
                }
            };
            return Ok(CtfeValue::Value(CtfeConstValue::bool(value)));
        }
        let lhs = self.expect_int(lhs, origin)?;
        let rhs = self.expect_int(rhs, origin)?;
        let value = match op {
            BinaryOp::Shl => self.wrapping_shift(result_ty, lhs, rhs, true, origin)?,
            BinaryOp::Shr => self.wrapping_shift(result_ty, lhs, rhs, false, origin)?,
            BinaryOp::BitAnd => self.bitwise(result_ty, lhs, rhs, |lhs, rhs| lhs & rhs)?,
            BinaryOp::BitOr => self.bitwise(result_ty, lhs, rhs, |lhs, rhs| lhs | rhs)?,
            BinaryOp::BitXor => self.bitwise(result_ty, lhs, rhs, |lhs, rhs| lhs ^ rhs)?,
            op => execute_source_int_binary(self.db, result_ty, op, lhs, rhs)
                .map_err(|fault| primitive_error(origin, fault))?,
        };
        Ok(CtfeValue::Value(CtfeConstValue::int(
            self.db, result_ty, value,
        )))
    }

    fn eval_compare(
        &self,
        op: CompBinOp,
        lhs: CtfeConstValue<'db>,
        rhs: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeValue<'db>, CtfeError<'db>> {
        let result = if self.is_bool_like(&lhs) && self.is_bool_like(&rhs) {
            let lhs = self.expect_bool(lhs, origin)?;
            let rhs = self.expect_bool(rhs, origin)?;
            match op {
                CompBinOp::Eq => lhs == rhs,
                CompBinOp::NotEq => lhs != rhs,
                CompBinOp::Lt => !lhs && rhs,
                CompBinOp::LtEq => !lhs || rhs,
                CompBinOp::Gt => lhs && !rhs,
                CompBinOp::GtEq => lhs || !rhs,
            }
        } else if self.is_int_like(&lhs) && self.is_int_like(&rhs) {
            let lhs = self.expect_int(lhs, origin)?;
            let rhs = self.expect_int(rhs, origin)?;
            match op {
                CompBinOp::Eq => lhs == rhs,
                CompBinOp::NotEq => lhs != rhs,
                CompBinOp::Lt => lhs < rhs,
                CompBinOp::LtEq => lhs <= rhs,
                CompBinOp::Gt => lhs > rhs,
                CompBinOp::GtEq => lhs >= rhs,
            }
        } else {
            if lhs.contains_asset() || rhs.contains_asset() {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: "cannot compare `core::asset::Asset` handles".into(),
                });
            }
            match op {
                CompBinOp::Eq => {
                    sem_const_eq(self.db, lhs.materialize(self.db), rhs.materialize(self.db))
                }
                CompBinOp::NotEq => {
                    !sem_const_eq(self.db, lhs.materialize(self.db), rhs.materialize(self.db))
                }
                CompBinOp::Lt => self.expect_int(lhs, origin)? < self.expect_int(rhs, origin)?,
                CompBinOp::LtEq => self.expect_int(lhs, origin)? <= self.expect_int(rhs, origin)?,
                CompBinOp::Gt => self.expect_int(lhs, origin)? > self.expect_int(rhs, origin)?,
                CompBinOp::GtEq => self.expect_int(lhs, origin)? >= self.expect_int(rhs, origin)?,
            }
        };
        Ok(CtfeValue::Value(CtfeConstValue::bool(result)))
    }

    fn signed_div_overflows(&self, result_ty: TyId<'db>, lhs: &BigInt, rhs: &BigInt) -> bool {
        if let Some((bits, true)) = int_ty_shape(self.db, result_ty) {
            lhs == &-(BigInt::one() << (usize::from(bits) - 1)) && rhs == &-BigInt::one()
        } else {
            false
        }
    }

    fn checked_pow(
        &self,
        result_ty: TyId<'db>,
        lhs: BigInt,
        rhs: BigInt,
        origin: SemOrigin<'db>,
    ) -> Result<BigInt, CtfeError<'db>> {
        if rhs.sign() == num_bigint::Sign::Minus {
            return Err(CtfeError::NegativeExponent { origin });
        }
        let Some(mut exp) = rhs.to_biguint() else {
            return Err(CtfeError::NegativeExponent { origin });
        };
        let mut acc = BigInt::one();
        let mut base = lhs;
        while !exp.is_zero() {
            if (&exp & BigUint::one()) == BigUint::one() {
                acc *= base.clone();
                if !self.int_in_range(result_ty, &acc) {
                    return Err(CtfeError::ArithmeticOverflow { origin });
                }
            }
            exp >>= 1usize;
            if exp.is_zero() {
                break;
            }
            base = base.clone() * base;
            if !self.int_in_range(result_ty, &base) {
                return Err(CtfeError::ArithmeticOverflow { origin });
            }
        }
        Ok(acc)
    }

    fn wrapping_shift(
        &self,
        result_ty: TyId<'db>,
        lhs: BigInt,
        rhs: BigInt,
        left: bool,
        origin: SemOrigin<'db>,
    ) -> Result<BigInt, CtfeError<'db>> {
        let Some((bits, signed)) = int_ty_shape(self.db, result_ty) else {
            let Some(shift) = rhs.to_usize() else {
                return Err(CtfeError::InvalidOperation {
                    origin,
                    message: "invalid shift amount".into(),
                });
            };
            return Ok(if left { lhs << shift } else { lhs >> shift });
        };
        let shift_word = u256_from_bigint(&normalize_int_to_shape(rhs, bits, false));
        if shift_word >= U256::from(256u16) {
            return Ok(if left || !signed || lhs.sign() != Sign::Minus {
                BigInt::zero()
            } else {
                -BigInt::one()
            });
        }
        let shift = bigint_from_u256(shift_word)
            .to_usize()
            .expect("shift amount below 256 fits usize");
        Ok(if left { lhs << shift } else { lhs >> shift })
    }

    fn bitwise(
        &self,
        result_ty: TyId<'db>,
        lhs: BigInt,
        rhs: BigInt,
        op: impl Fn(BigInt, BigInt) -> BigInt,
    ) -> Result<BigInt, CtfeError<'db>> {
        let Some((bits, signed)) = int_ty_shape(self.db, result_ty) else {
            return Ok(op(lhs, rhs));
        };
        let lhs = normalize_int_to_shape(lhs, bits, false);
        let rhs = normalize_int_to_shape(rhs, bits, false);
        Ok(normalize_int_to_shape(op(lhs, rhs), bits, signed))
    }

    fn int_in_range(&self, result_ty: TyId<'db>, value: &BigInt) -> bool {
        int_in_range(self.db, result_ty, value)
    }

    fn eval_cast(
        &mut self,
        result_ty: TyId<'db>,
        value: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeValue<'db>> {
        let value = execute_scalar_cast(self.db, result_ty, value.materialize(self.db))
            .map_err(|fault| primitive_error(origin, fault))?;
        self.load_sem_const(value, origin)
    }

    fn eval_construct_type(
        &self,
        instance: SemanticInstance<'db>,
        expected_ty: TyId<'db>,
        op: crate::analysis::semantic::TypeConstructOp<'db>,
        args: Vec<CtfeConstValue<'db>>,
        origin: SemOrigin<'db>,
    ) -> Result<CtfeValue<'db>, CtfeError<'db>> {
        use crate::analysis::semantic::TypeConstructOp;
        use crate::analysis::ty::ty_def::{Kind, PrimTy, TyBase, TyData};

        let ty = match op {
            TypeConstructOp::Apply {
                base,
                formed_types: static_formed_types,
                formed_alias_apps: static_formed_alias_apps,
            } => {
                use crate::analysis::ty::ty_check::{
                    ConstructedAliasInstantiation, ConstructedTypeValidity, TypeConstructor,
                    check_formed_alias_apps_validity, constructed_type_validity,
                    instantiate_constructed_alias,
                };
                let mut operands = Vec::with_capacity(args.len());
                for arg in args {
                    let arg_ty = match arg.kind {
                        CtfeConstKind::Type(ty) => ty.represented,
                        _ => {
                            Self::reject_asset_escape(&arg, origin)?;
                            let sem_const = arg.materialize(self.db);
                            let verified =
                                VerifiedConstValueId::from_complete_execution(self.db, sem_const)
                                    .map_err(|message| CtfeError::InvalidOperation {
                                    origin,
                                    message: message.into(),
                                })?;
                            let const_ty = ConstTyId::new(self.db, ConstTyData::Value(verified));
                            TyId::const_ty(self.db, const_ty)
                        }
                    };
                    operands.push(arg_ty);
                }
                let key = instance.key(self.db);
                let scope = key.owner(self.db).scope();
                let assumptions = self.active_assumptions();
                // Generic operands are expressed in the outer caller's parameter space.
                let premise_scope = self.active_frames().next().map_or(scope, |frame| {
                    frame
                        .body
                        .owner
                        .key(self.db)
                        .impl_env(self.db)
                        .normalization_scope(self.db)
                });
                let is_alias = matches!(base, TypeConstructor::Alias(_));
                let mut pending: Option<crate::analysis::ty::trait_resolution::PendingReason> =
                    None;
                let mut base_alias_apps = Vec::new();
                let enclosing = key.subst(self.db).mapping(self.db).as_ref();
                let application = match base {
                    TypeConstructor::Base(ty) => {
                        use crate::analysis::ty::{
                            const_ty::LoweringContext,
                            generic_defaults::{
                                DefaultApplication, GenericDefault, generic_default,
                            },
                            subst::substitute_complete,
                            ty_lower::{CompleteSubst, ParamDomainId, param_schema},
                        };
                        let lowering = LoweringContext::new().recording_formed_types();
                        let (adt_base, prefix_args) = ty.decompose_ty_app(self.db);
                        operands.splice(..0, prefix_args.iter().copied());
                        let provided_len = operands.len();
                        let mut forms = Vec::new();
                        if let TyData::TyBase(TyBase::Adt(adt)) = adt_base.data(self.db) {
                            let param_set = adt.param_set(self.db);
                            let default_app = match enclosing {
                                Some(enclosing) => DefaultApplication::ConstructedAlias(enclosing),
                                None => DefaultApplication::StructuralMetadata(&lowering),
                            };
                            operands = param_set
                                .complete_args(self.db, &[], &operands, default_app)
                                .map_err(|_| CtfeError::InvalidOperation {
                                    origin,
                                    message: "invalid compile-time ADT arguments".into(),
                                })?;
                            if let Some(enclosing) = enclosing
                                && provided_len < operands.len()
                            {
                                let owner = adt.as_generic_param_owner(self.db);
                                let domain = ParamDomainId::prefix(
                                    self.db,
                                    param_schema(self.db, owner, param_set.basis(self.db)),
                                    operands.len(),
                                );
                                let adt_subst =
                                    CompleteSubst::new(domain, self.db, operands.clone()).map_err(
                                        |_| CtfeError::InvalidOperation {
                                            origin,
                                            message: "invalid compile-time ADT arguments".into(),
                                        },
                                    )?;
                                for index in provided_len..operands.len() {
                                    if let Ok(Some(GenericDefault::Type {
                                        formed_types: default_forms,
                                        formed_alias_apps: default_alias_apps,
                                        ..
                                    })) = generic_default(self.db, owner, index)
                                    {
                                        let default_forms = substitute_complete(
                                            self.db,
                                            default_forms.clone().instantiate_identity(),
                                            enclosing,
                                        )
                                        .and_then(|tys| {
                                            substitute_complete(self.db, tys, &adt_subst)
                                        })
                                        .map_err(|_| CtfeError::InvalidOperation {
                                            origin,
                                            message: "invalid compile-time ADT arguments".into(),
                                        })?;
                                        let default_alias_apps = substitute_complete(
                                            self.db,
                                            default_alias_apps.clone().instantiate_identity(),
                                            enclosing,
                                        )
                                        .and_then(|apps| {
                                            substitute_complete(self.db, apps, &adt_subst)
                                        })
                                        .map_err(|_| CtfeError::InvalidOperation {
                                            origin,
                                            message: "invalid compile-time ADT arguments".into(),
                                        })?;
                                        forms.extend(default_forms);
                                        base_alias_apps.extend(default_alias_apps);
                                    }
                                }
                            }
                        }
                        if enclosing.is_none() {
                            forms = lowering.take_formed_types();
                            base_alias_apps = lowering.take_formed_alias_apps();
                        }
                        forms.extend_from_slice(&operands);
                        Some((
                            operands
                                .into_iter()
                                .fold(adt_base, |ty, arg| TyId::app(self.db, ty, arg)),
                            forms,
                        ))
                    }
                    TypeConstructor::Alias(alias) => match instantiate_constructed_alias(
                        self.db,
                        &alias,
                        enclosing,
                        &operands,
                        scope,
                        premise_scope,
                        assumptions,
                    ) {
                        ConstructedAliasInstantiation::Ready {
                            ty,
                            forms,
                            pending: alias_pending,
                        } => {
                            if let Some(reason) = alias_pending {
                                reason.record(&mut pending);
                            }
                            Some((ty, forms))
                        }
                        ConstructedAliasInstantiation::Invalid => None,
                    },
                };
                let Some((acc, mut forms)) = application else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "invalid compile-time type application".into(),
                    });
                };
                forms.extend(static_formed_types.iter().copied());
                base_alias_apps.extend(static_formed_alias_apps.iter().cloned());
                if !base_alias_apps.is_empty() {
                    use crate::analysis::ty::trait_resolution::TraitSolveCx;
                    let solve_cx = TraitSolveCx::new(self.db, scope).with_assumptions(assumptions);
                    match check_formed_alias_apps_validity(
                        self.db,
                        &base_alias_apps,
                        enclosing,
                        solve_cx,
                    ) {
                        ConstructedTypeValidity::Valid => {}
                        ConstructedTypeValidity::Pending(reason) => reason.record(&mut pending),
                        ConstructedTypeValidity::Invalid => {
                            return Err(CtfeError::InvalidOperation {
                                origin,
                                message: "invalid compile-time type application".into(),
                            });
                        }
                    }
                }
                let mut validate_ty = |ty: TyId<'db>,
                                       normalize_it: bool,
                                       invalid_msg: &str|
                 -> Result<TyId<'db>, CtfeError<'db>> {
                    use crate::analysis::ty::ty_error::{
                        demanded_ground_const_cause, first_invalid_ty_cause,
                    };
                    let ty = if normalize_it {
                        normalize_ty(self.db, ty, scope, assumptions)
                    } else {
                        ty
                    };
                    if let Some(cause) = first_invalid_ty_cause(self.db, ty) {
                        match cause {
                            InvalidCause::PendingDependency(reason, _) => {
                                reason.record(&mut pending);
                            }
                            cause => {
                                return Err(CtfeError::from_invalid_type(self.db, origin, cause));
                            }
                        }
                    }
                    if let Some(cause) = demanded_ground_const_cause(self.db, ty) {
                        match cause {
                            InvalidCause::PendingDependency(reason, _) => {
                                reason.record(&mut pending);
                            }
                            cause => {
                                return Err(CtfeError::from_invalid_type(self.db, origin, cause));
                            }
                        }
                    }
                    if let Some(reason) = crate::analysis::ty::visitor::pending_reason(self.db, ty)
                    {
                        reason.record(&mut pending);
                    }
                    match constructed_type_validity(self.db, ty, scope, premise_scope, assumptions)
                    {
                        ConstructedTypeValidity::Valid => {}
                        ConstructedTypeValidity::Pending(reason) => {
                            reason.record(&mut pending);
                        }
                        ConstructedTypeValidity::Invalid => {
                            return Err(CtfeError::InvalidOperation {
                                origin,
                                message: invalid_msg.into(),
                            });
                        }
                    }
                    Ok(ty)
                };
                for form in forms {
                    validate_ty(
                        form,
                        true,
                        "invalid type formed during compile-time type application",
                    )?;
                }
                // The alias RHS can fault independently of its operands, even
                // when the constructed type value is never read.
                let acc = validate_ty(
                    acc,
                    is_alias,
                    "compile-time type application does not satisfy its declaration requirements",
                )?;
                if !matches!(acc.data(self.db), TyData::Invalid(_)) {
                    let expected_kind = expected_ty.is_type_val(self.db).unwrap_or(Kind::Star);
                    if !acc.kind(self.db).does_match(&expected_kind) {
                        return Err(CtfeError::InvalidOperation {
                            origin,
                            message: "incomplete compile-time type application".into(),
                        });
                    }
                }
                if let Some(reason) = pending {
                    return Err(CtfeError::PendingDependency {
                        origin,
                        message: reason.message().into(),
                    });
                }
                acc
            }
            TypeConstructOp::Tuple => {
                let mut elem_tys = Vec::with_capacity(args.len());
                for arg in args {
                    let CtfeConstKind::Type(SemTypeValue {
                        represented: ty, ..
                    }) = arg.kind
                    else {
                        return Err(CtfeError::InvalidOperation {
                            origin,
                            message: "tuple type construction expects `Type` operands".into(),
                        });
                    };
                    CtfeError::check_pending(self.db, origin, ty)?;
                    if !ty.is_star_kind(self.db)
                        || ty.is_const_ty(self.db)
                        || ty.has_invalid(self.db)
                    {
                        return Err(CtfeError::InvalidOperation {
                            origin,
                            message: "tuple type construction requires elements of kind `*`".into(),
                        });
                    }
                    elem_tys.push(ty);
                }
                TyId::tuple_with_elems(self.db, &elem_tys)
            }
            TypeConstructOp::Array => {
                if args.len() != 2 {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "array type construction expects element type and length".into(),
                    });
                }
                let CtfeConstKind::Type(SemTypeValue {
                    represented: elem_ty,
                    ..
                }) = args[0].kind
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "array type construction expects a `Type` element".into(),
                    });
                };
                let CtfeConstKind::Int { value: ref len, .. } = args[1].kind else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "array type construction expects an integer length".into(),
                    });
                };
                let len_bigint = len.to_bigint();
                if len_bigint.sign() == Sign::Minus {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "array type length cannot be negative".into(),
                    });
                }
                let len_const = ConstTyId::integer(self.db, TyId::usize(self.db), len_bigint);
                let array_base = TyId::new(self.db, TyData::TyBase(TyBase::Prim(PrimTy::Array)));
                let array_ty = TyId::app(
                    self.db,
                    TyId::app(self.db, array_base, elem_ty),
                    TyId::const_ty(self.db, len_const),
                );
                CtfeError::check_pending(self.db, origin, array_ty)?;
                if array_ty.has_invalid(self.db) {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "invalid compile-time array type".into(),
                    });
                }
                array_ty
            }
        };
        self.check_type_value_shape(ty, origin)?;
        Ok(CtfeValue::Value(CtfeConstValue {
            kind: CtfeConstKind::Type(SemTypeValue::precise(ty)),
        }))
    }

    fn check_type_value_shape(
        &self,
        ty: TyId<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        if let Some(message) = ty
            .runtime_shape(self.db, self.active_assumptions())
            .type_value_error()
        {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: message.into(),
            });
        }
        Ok(())
    }

    fn make_aggregate_value(
        &self,
        result_ty: TyId<'db>,
        fields: Vec<CtfeConstValue<'db>>,
    ) -> CtfeValue<'db> {
        let value = if result_ty.is_tuple(self.db) {
            CtfeConstValue::tuple(result_ty, fields)
        } else if result_ty.is_array(self.db) {
            CtfeConstValue::array(result_ty, fields)
        } else {
            CtfeConstValue::struct_(result_ty, fields)
        };
        CtfeValue::Value(value)
    }

    fn expand_interned(&self, value: CtfeConstValue<'db>) -> CtfeConstValue<'db> {
        match value.kind {
            CtfeConstKind::Interned(interned) => {
                CtfeConstValue::expand_sem_const_shallow(self.db, interned)
            }
            kind => CtfeConstValue { kind },
        }
    }

    fn expand_interned_in_place(&self, value: &mut CtfeConstValue<'db>) {
        let interned = match &value.kind {
            CtfeConstKind::Interned(interned) => *interned,
            _ => return,
        };
        *value = CtfeConstValue::expand_sem_const_shallow(self.db, interned);
    }

    fn store_const_value_in_place(
        &self,
        root: &mut CtfeConstValue<'db>,
        path: &[CtfePathElem],
        new_value: CtfeConstValue<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<(), CtfeError<'db>> {
        self.expand_interned_in_place(root);
        let Some((head, tail)) = path.split_first() else {
            *root = new_value;
            return Ok(());
        };
        let root_origin = origin;
        match &mut root.kind {
            CtfeConstKind::Tuple { elems, .. } => {
                let CtfePathElem::Field(field) = head else {
                    return Err(CtfeError::InvalidOperation {
                        origin: root_origin,
                        message: "tuple store requires field projection".into(),
                    });
                };
                let elems = Rc::make_mut(elems);
                let slot = elems
                    .get_mut(field.0 as usize)
                    .ok_or(CtfeError::OutOfBounds { origin })?;
                self.store_const_value_in_place(slot, tail, new_value, origin)?;
            }
            CtfeConstKind::Struct { fields, .. } => {
                let CtfePathElem::Field(field) = head else {
                    return Err(CtfeError::InvalidOperation {
                        origin: root_origin,
                        message: "struct store requires field projection".into(),
                    });
                };
                let fields = Rc::make_mut(fields);
                let slot = fields
                    .get_mut(field.0 as usize)
                    .ok_or(CtfeError::OutOfBounds { origin })?;
                self.store_const_value_in_place(slot, tail, new_value, origin)?;
            }
            CtfeConstKind::Array { elems, .. } => {
                let CtfePathElem::Index(index) = head else {
                    return Err(CtfeError::InvalidOperation {
                        origin: root_origin,
                        message: "array store requires index projection".into(),
                    });
                };
                let elems = Rc::make_mut(elems);
                let slot = elems
                    .get_mut(*index)
                    .ok_or(CtfeError::OutOfBounds { origin })?;
                self.store_const_value_in_place(slot, tail, new_value, origin)?;
            }
            CtfeConstKind::Enum {
                variant, fields, ..
            } => {
                let CtfePathElem::VariantField {
                    variant: expected,
                    field,
                } = head
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin: root_origin,
                        message: "enum store requires variant field projection".into(),
                    });
                };
                if *variant != *expected {
                    return Err(CtfeError::VariantMismatch {
                        origin: root_origin,
                    });
                }
                let fields = Rc::make_mut(fields);
                let slot = fields
                    .get_mut(field.0 as usize)
                    .ok_or(CtfeError::OutOfBounds { origin })?;
                self.store_const_value_in_place(slot, tail, new_value, origin)?;
            }
            _ => {
                return Err(CtfeError::InvalidOperation {
                    origin: root_origin,
                    message: "invalid CTFE store target".into(),
                });
            }
        }
        Ok(())
    }

    fn bump(&mut self, origin: SemOrigin<'db>) -> Result<(), CtfeError<'db>> {
        self.steps += 1;
        super::limits::record_ctfe_steps(1);
        if self.steps > self.config.step_limit {
            return Err(CtfeError::StepLimitExceeded { origin });
        }
        Ok(())
    }
}

#[derive(Clone)]
struct ResolvedPlace {
    frame: usize,
    root: SLocalId,
    path: Vec<CtfePathElem>,
}

/// Stream concrete type applications into the descriptor. Even a small
/// interned tuple graph can have an exponentially long spelling.
fn write_reflected_name<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    max_len: usize,
    out: &mut String,
) -> std::fmt::Result {
    use crate::analysis::ty::ty_def::{PrimTy, ShapeCon};
    let push = |out: &mut String, text: &str| {
        let remaining = max_len - out.len();
        if text.len() > remaining {
            out.push_str(&text[..text.floor_char_boundary(remaining)]);
            return Err(std::fmt::Error);
        }
        out.push_str(text);
        Ok(())
    };
    let (base, args) = ty.decompose_ty_app(db);
    let Some(&first) = args.first() else {
        return push(out, base.pretty_print(db));
    };
    let (open, separator, close) = match base.data(db) {
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_)) | TyBase::Shape(ShapeCon::Params(_))) => {
            ("(", ", ", ")")
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Array)) => ("[", "; ", "]"),
        TyData::TyBase(
            TyBase::Prim(PrimTy::View) | TyBase::Shape(ShapeCon::Value | ShapeCon::Carrier),
        ) => return write_reflected_name(db, first, max_len, out),
        TyData::TyBase(TyBase::Prim(PrimTy::BorrowMut)) => ("mut ", "", ""),
        TyData::TyBase(TyBase::Prim(PrimTy::BorrowRef)) => ("ref ", "", ""),
        TyData::TyBase(TyBase::Prim(PrimTy::Ptr(AddressSpace::Memory))) => ("*", "", ""),
        TyData::TyBase(TyBase::Shape(_)) => {
            push(out, base.pretty_print(db))?;
            (" ", "", "")
        }
        _ => {
            push(out, base.pretty_print(db))?;
            ("<", ", ", ">")
        }
    };
    push(out, open)?;
    for (i, &arg) in args.iter().enumerate() {
        if i > 0 {
            push(out, separator)?;
        }
        write_reflected_name(db, arg, max_len, out)?;
    }
    push(out, close)
}

fn first_const_eval_invalid_op<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    instance: SemanticInstance<'db>,
) -> Option<String> {
    use crate::analysis::ty::diagnostics::{FuncBodyDiag, TyDiagCollection, TyLowerDiag};
    use crate::analysis::ty::ty_def::InvalidCause;
    use crate::analysis::ty::ty_error::first_invalid_ty_cause;

    for diag in &infer_body(db, owner).0 {
        if let FuncBodyDiag::Ty(TyDiagCollection::Ty(TyLowerDiag::ConstEvalInvalidOperation {
            message,
            ..
        })) = diag
        {
            return Some(message.clone());
        }
    }
    let typed_body = instance.key(db).typed_body(db);
    if let Some(body) = typed_body.body() {
        for (expr_id, _) in body.exprs(db).iter() {
            if let Some(InvalidCause::ConstEvalInvalidOperation { message, .. }) =
                first_invalid_ty_cause(db, typed_body.expr_ty(db, expr_id))
            {
                return Some(message);
            }
        }
        for (pat_id, _) in body.pats(db).iter() {
            if let Some(InvalidCause::ConstEvalInvalidOperation { message, .. }) =
                first_invalid_ty_cause(db, typed_body.pat_ty(db, pat_id))
            {
                return Some(message);
            }
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        analysis::{
            semantic::identity_semantic_instance_key,
            ty::ty_def::{PrimTy, TyBase},
        },
        test_db::HirAnalysisTestDb,
    };

    #[test]
    fn asset_eq_bytes_charges_mismatched_needle() {
        let mut db = HirAnalysisTestDb::default();
        let file = common::file::AssetFile::builder(std::sync::Arc::from([])).new(&db);
        let dummy = db.new_stand_alone("eq_bytes.fe".into(), "const C: u8 = 0\n");
        let (dummy_mod, _) = db.top_mod(dummy);
        let mut machine = CtfeMachine::new(&db, CtfeConfig::default());
        let zero = CtfeConstValue::int(&db, TyId::usize(&db), 0.into());
        let byte = CtfeConstValue::int(&db, TyId::u8(&db), 1.into());
        let ty = TyId::array_with_len(&db, TyId::u8(&db), 128);
        let args = [
            CtfeConstValue::asset(ty, file),
            zero.clone(),
            zero,
            CtfeConstValue::array(ty, vec![byte; 128]),
        ];
        let result = machine.eval_asset_intrinsic(
            AssetIntrinsic::EqBytes,
            dummy_mod.scope(),
            TyId::bool(&db),
            &args,
            SemOrigin::Synthetic,
        );
        assert!(matches!(
            result,
            Ok(CtfeConstValue {
                kind: CtfeConstKind::Bool(false)
            })
        ));
        assert_eq!(machine.steps, 2);
    }

    #[test]
    fn asset_authorization_skips_inactive_frames() {
        let mut db = HirAnalysisTestDb::default();
        let a = db.new_stand_alone("consumer.fe".into(), "const fn consumer() -> u256 { 1 }");
        let b = db.new_stand_alone("project.fe".into(), "const fn project() -> u256 { 2 }");
        let owner = |file| BodyOwner::Func(db.top_mod(file).0.all_funcs(&db)[0], None);
        let consumer = owner(a);
        let root = consumer.scope().ingot(&db);
        let mut machine = CtfeMachine::new(&db, CtfeConfig::default());
        for caller in [consumer, owner(b)] {
            let instance = SemanticInstance::new(&db, identity_semantic_instance_key(&db, caller));
            machine
                .frames
                .push(CtfeFrame::new(instance.body(&db), Vec::new()));
        }
        assert!(
            machine
                .verify_asset_call_stack(root, SemOrigin::Synthetic)
                .is_err()
        );
        for suspended in [true, false] {
            machine.frames[1].suspended = suspended;
            machine.frames[1].finished = !suspended;
            assert_eq!(machine.caller_asset_owner(), Some(consumer));
            assert!(
                machine
                    .verify_asset_call_stack(root, SemOrigin::Synthetic)
                    .is_ok()
            );
        }
    }

    #[test]
    fn unverified_semantic_value_cannot_enter_machine_storage() {
        let db = HirAnalysisTestDb::default();
        let malformed = SemConstId::new(
            &db,
            SemConstValue::Scalar {
                ty: TyId::bool(&db),
                value: SemConstScalar::Int {
                    value: BigInt::from(1),
                },
            },
        );
        let mut machine = CtfeMachine::new(&db, CtfeConfig::default());
        assert!(matches!(
            machine.load_sem_const(malformed, SemOrigin::Synthetic),
            Err(EvalStop::Failed(EvalFailure::Invariant { .. }))
        ));
    }

    #[test]
    fn replay_root_rejects_live_reference_input_before_creating_a_frame() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "internal_ctfe_reference_input.fe".into(),
            "const fn anchor(_ value: u256) -> u256 { value }",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let instance = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(module.all_funcs(&db)[0], None)),
        );
        let mut machine = CtfeMachine::new(&db, CtfeConfig::default());
        let live_reference = CtfeValue::Ref(CtfeRef {
            frame: 0,
            root: SLocalId::new(0),
            path: Box::new([]),
        });
        assert!(matches!(
            machine.eval_root(instance, vec![live_reference], SemOrigin::Synthetic),
            Err(EvalStop::Failed(EvalFailure::Invariant { .. }))
        ));
        assert!(machine.frames.is_empty());
    }

    #[test]
    fn typed_use_value_reads_referent_and_forward_keeps_reference() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "internal_ctfe_read.fe".into(),
            "const fn read(_ value: ref u256) -> u256 { value }\nconst fn anchor() -> u256 { 7 }",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let funcs = module.all_funcs(&db);
        let read = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(funcs[0], None)),
        );
        let anchor = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(funcs[1], None)),
        );
        let read_body = read.body(&db);
        let anchor_body = anchor.body(&db);
        let (dst, src, origin) = read_body
            .blocks
            .iter()
            .flat_map(|block| &block.stmts)
            .find_map(|stmt| match &stmt.kind {
                SStmtKind::Assign {
                    dst,
                    expr: SExpr::UseValue(src),
                } => Some((*dst, *src, stmt.origin)),
                _ => None,
            })
            .expect("reference read must lower as UseValue");
        let u256_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U256)));
        let root = SLocalId::new(
            anchor_body
                .locals
                .iter()
                .position(|local| local.ty == u256_ty)
                .expect("anchor has a u256 local"),
        );
        let mut anchor_locals = vec![CtfeSlot::Uninit; anchor_body.locals.len()];
        anchor_locals[root.index()] = CtfeSlot::Init(CtfeValue::Value(CtfeConstValue::int(
            &db,
            u256_ty,
            BigInt::from(7),
        )));
        let mut read_locals = vec![CtfeSlot::Uninit; read_body.locals.len()];
        read_locals[src.value.index()] = CtfeSlot::Init(CtfeValue::Ref(CtfeRef {
            frame: 0,
            root,
            path: Box::new([]),
        }));
        let mut machine = CtfeMachine::new(&db, CtfeConfig::default());
        machine
            .frames
            .push(CtfeFrame::new(anchor_body, anchor_locals));
        machine.frames.push(CtfeFrame::new(read_body, read_locals));
        assert!(matches!(
            machine.eval_expr(1, u256_ty, SExpr::Forward(src), origin),
            Ok(CtfeValue::Ref(_))
        ));
        let CtfeValue::Value(value) = machine
            .eval_expr(
                1,
                read_body.locals[dst.index()].ty,
                SExpr::UseValue(src),
                origin,
            )
            .expect("admitted machine reference should be readable")
        else {
            panic!("typed value read must load the referent");
        };
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value },
            ..
        } = value.materialize(&db).value(&db)
        else {
            panic!("expected integer referent");
        };
        assert_eq!(*value, BigInt::from(7));
    }

    #[test]
    fn blocked_attempt_discards_nested_reference_writes() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "internal_ctfe_reference_retry.fe".into(),
            "const fn read(_ value: ref u256) -> u256 { value }\nconst fn anchor() -> u256 { 7 }\nconst fn dependent<const N: u256>() -> u256 { N }",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let funcs = module.all_funcs(&db);
        let read = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(funcs[0], None)),
        );
        let anchor = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(funcs[1], None)),
        );
        let dependent = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(funcs[2], None)),
        );
        let read_body = read.body(&db);
        let anchor_body = anchor.body(&db);
        let dependent_body = dependent.body(&db);
        let (src, origin) = read_body
            .blocks
            .iter()
            .flat_map(|block| &block.stmts)
            .find_map(|stmt| match &stmt.kind {
                SStmtKind::Assign {
                    expr: SExpr::UseValue(src),
                    ..
                } => Some((*src, stmt.origin)),
                _ => None,
            })
            .expect("reference read must lower as UseValue");
        let symbolic = dependent_body
            .blocks
            .iter()
            .flat_map(|block| &block.stmts)
            .find_map(|stmt| match &stmt.kind {
                SStmtKind::Assign {
                    expr: SExpr::Const(SConst::Evidence(value)),
                    ..
                } if sem_const_dependency(&db, *value).is_some() => Some(*value),
                _ => None,
            })
            .expect("generic parameter must remain a dependency");
        let u256_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U256)));
        let root = SLocalId::new(
            anchor_body
                .locals
                .iter()
                .position(|local| local.ty == u256_ty)
                .expect("anchor has a u256 local"),
        );
        let mut anchor_locals = vec![CtfeSlot::Uninit; anchor_body.locals.len()];
        anchor_locals[root.index()] = CtfeSlot::Init(CtfeValue::Value(CtfeConstValue::int(
            &db,
            u256_ty,
            BigInt::from(7),
        )));
        let mut read_locals = vec![CtfeSlot::Uninit; read_body.locals.len()];
        read_locals[src.value.index()] = CtfeSlot::Init(CtfeValue::Ref(CtfeRef {
            frame: 0,
            root,
            path: Box::new([]),
        }));

        let mut attempt = CtfeMachine::new(&db, CtfeConfig::default());
        attempt
            .frames
            .push(CtfeFrame::new(anchor_body, anchor_locals.clone()));
        attempt
            .frames
            .push(CtfeFrame::new(read_body, read_locals.clone()));
        let place = attempt
            .resolve_place(1, &SPlace::new(src.value), origin)
            .expect("nested reference resolves into the caller frame");
        assert_eq!(place.frame, 0);
        attempt
            .store_place(
                place,
                CtfeConstValue::int(&db, u256_ty, BigInt::from(9)),
                origin,
            )
            .expect("nested reference store succeeds inside the attempt");
        assert!(matches!(
            attempt.load_sem_const(symbolic, origin),
            Err(EvalStop::Blocked(_))
        ));
        let CtfeValue::Value(changed) = attempt.read_slot(0, root, origin).unwrap() else {
            panic!("anchor root must remain a value");
        };
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value: changed },
            ..
        } = changed.materialize(&db).value(&db)
        else {
            panic!("anchor root must remain an integer");
        };
        assert_eq!(*changed, BigInt::from(9));
        drop(attempt);

        let mut retry = CtfeMachine::new(&db, CtfeConfig::default());
        retry
            .frames
            .push(CtfeFrame::new(anchor_body, anchor_locals));
        retry.frames.push(CtfeFrame::new(read_body, read_locals));
        let CtfeValue::Value(original) = retry.read_slot(0, root, origin).unwrap() else {
            panic!("retry root must remain a value");
        };
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value: original },
            ..
        } = original.materialize(&db).value(&db)
        else {
            panic!("retry root must remain an integer");
        };
        assert_eq!(*original, BigInt::from(7));
    }

    #[test]
    fn borrow_through_pointer_is_rejected() {
        // A pointer argument cannot come from a verified request, so reach the
        // borrow directly: memory outside CTFE frames is not addressable.
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "internal_ctfe_pointer_borrow.fe".into(),
            "const fn external(p: *u8) -> mut u8 { unsafe { mut *p } }",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let instance = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(module.all_funcs(&db)[0], None)),
        );
        let body = instance.body(&db);
        let (dst, expr, origin) = body
            .blocks
            .iter()
            .flat_map(|block| &block.stmts)
            .find_map(|stmt| match &stmt.kind {
                SStmtKind::Assign {
                    dst,
                    expr:
                        expr @ SExpr::Borrow {
                            provider: Some(AddressSpace::Memory),
                            place,
                            ..
                        },
                } if place
                    .path
                    .iter()
                    .any(|elem| matches!(elem, Projection::Deref)) =>
                {
                    Some((*dst, expr.clone(), stmt.origin))
                }
                _ => None,
            })
            .expect("`mut *p` must lower as a memory borrow through a dereference");
        let mut machine = CtfeMachine::new(&db, CtfeConfig::default());
        machine.frames.push(CtfeFrame::new(
            body,
            vec![CtfeSlot::Uninit; body.locals.len()],
        ));
        assert!(matches!(
            machine.eval_expr(0, body.locals[dst.index()].ty, expr, origin),
            Err(EvalStop::Failed(EvalFailure::Ctfe(
                CtfeError::InvalidProviderUse { .. }
            )))
        ));
    }

    #[test]
    fn raw_core_numeric_edges_wrap_and_reject_zero_divisors() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "raw_numeric_edges.fe".into(),
            "const fn anchor() -> u8 { 0 }",
        );
        let (module, _) = db.top_mod(file);
        let origin = SemOrigin::Body(BodyOwner::Func(module.all_funcs(&db)[0], None));
        let u8_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U8)));
        let machine = CtfeMachine::new(&db, CtfeConfig::default());
        let eval = |op, lhs: u8, rhs: u8| {
            let args = [lhs, rhs].map(|value| CtfeConstValue::int(&db, u8_ty, value.into()));
            machine.eval_numeric_extern_intrinsic(
                NumericExternIntrinsic::WrappingBinary(op),
                u8_ty,
                &args,
                origin,
            )
        };

        for op in [ArithBinOp::Div, ArithBinOp::Rem] {
            assert!(
                matches!(eval(op, 9, 0), Err(CtfeError::DivisionByZero { .. })),
                "{op:?}"
            );
        }
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value },
            ..
        } = eval(ArithBinOp::Pow, 2, 8)
            .unwrap()
            .materialize(&db)
            .value(&db)
        else {
            panic!("expected numeric intrinsic result");
        };
        assert_eq!(*value, BigInt::ZERO);
    }

    #[test]
    fn reflect_core_descriptor_contract() {
        let mut source = String::from(
            r#"use core::reflect::{Reflect, TypeKind, AttrValueKind, FieldDesc, VariantDesc, describe, MAX_FIELDS, MAX_VARIANTS, MAX_NAME_LEN}
use core::meta::{BindMode, DiagSite}
struct Example { pub value: u8 }
const CHECK: bool uses (Reflect) = {
    let d = describe(Example)
    let fields: [FieldDesc; MAX_FIELDS] = d.fields
    let variants: [VariantDesc; MAX_VARIANTS] = d.variants
    let name: String<MAX_NAME_LEN> = d.name
    let _ref_mode: BindMode = BindMode::Ref
    let _own_mode: BindMode = BindMode::Own
    let _site: DiagSite = DiagSite::Call
    core::assert(d.kind == TypeKind::Struct)
    core::assert(fields[0].kind == TypeKind::Int)
"#,
        );
        for (index, name) in ReflectedKind::NAMES.iter().enumerate() {
            source.push_str(&format!(
                "    core::assert(TypeKind::{name}.tag() == {index})\n"
            ));
        }
        let attr_names = ["None", "Ident", "Int", "Bool", "Str", "Opaque"];
        for (index, name) in attr_names.iter().enumerate() {
            source.push_str(&format!(
                "    core::assert(AttrValueKind::{name}.tag() == {index})\n"
            ));
        }
        source.push_str("    true\n}\n");
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("descriptor_contract.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        assert_eq!(
            crate::analysis::ty::core_contract::validate_core_reflect_meta_contract(
                &db,
                module.scope()
            ),
            Ok(())
        );
        let type_kind_spec_names: Vec<_> = crate::analysis::ty::core_contract::TYPE_KIND_ENUM_SPEC
            .variants
            .iter()
            .map(|v| v.name)
            .collect();
        assert_eq!(type_kind_spec_names.as_slice(), ReflectedKind::NAMES);
    }

    #[test]
    fn reflect_core_contract_mutated_core_cases() {
        use crate::analysis::ty::core_contract::{
            ATTR_VALUE_KIND_ENUM_SPEC, BIND_MODE_ENUM_SPEC, TYPE_KIND_ENUM_SPEC,
            resolve_and_validate_enum, validate_core_reflect_meta_contract,
        };
        use common::stdlib::HasBuiltinCore;
        use salsa::Setter;

        fn mutate_core(db: &mut HirAnalysisTestDb, suffix: &str, from: &str, to: &str) {
            let (_, file) = db
                .builtin_core()
                .files(db)
                .iter()
                .find(|(url, _)| url.path().ends_with(suffix))
                .unwrap_or_else(|| panic!("missing core file {suffix}"));
            let text = file.text(db).to_string();
            let newline = if text.contains("\r\n") { "\r\n" } else { "\n" };
            let needle = from.replace("\r\n", "\n").replace('\n', newline);
            let replacement = to.replace("\r\n", "\n").replace('\n', newline);
            assert!(
                text.contains(&needle),
                "pattern not found in {suffix}: {from:?}"
            );
            let replaced = text.replacen(&needle, &replacement, 1);
            file.set_text(db).to(replaced);
        }

        fn first_const<'a>(
            db: &'a HirAnalysisTestDb,
            file: common::file::File,
        ) -> (crate::hir_def::TopLevelMod<'a>, crate::hir_def::Const<'a>) {
            let (module, _) = db.top_mod(file);
            let const_ = module
                .children_non_nested(db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Const(c) => Some(c),
                    _ => None,
                })
                .expect("expected const item");
            (module, const_)
        }

        // 1. Reordering BindMode, AttrValueKind, and TypeKind preserves named behavior.
        {
            let mut db = HirAnalysisTestDb::default();
            mutate_core(
                &mut db,
                "src/meta.fe",
                "pub enum BindMode {\n    Ref,\n    Own,\n}",
                "pub enum BindMode {\n    Own,\n    Ref,\n}",
            );
            mutate_core(
                &mut db,
                "src/reflect.fe",
                "pub enum AttrValueKind {\n    None,\n    Ident,\n    Int,\n    Bool,\n    Str,\n    Opaque,\n}",
                "pub enum AttrValueKind {\n    Opaque,\n    Ident,\n    Int,\n    Bool,\n    Str,\n    None,\n}",
            );
            mutate_core(
                &mut db,
                "src/reflect.fe",
                "pub enum TypeKind {\n    Unit,\n    Bool,\n    Int,\n    String,\n    Tuple,\n    Array,\n    Struct,",
                "pub enum TypeKind {\n    Struct,\n    Bool,\n    Int,\n    String,\n    Tuple,\n    Array,\n    Unit,",
            );
            let file = db.new_stand_alone(
                "contract_mut.fe".into(),
                "use core::reflect::{Reflect, TypeKind, kind_of}\n\
                 struct Example { pub x: u8 }\n\
                 const CHECK: bool uses (Reflect) = kind_of(Example) == TypeKind::Struct\n",
            );
            let (module, check_const) = first_const(&db, file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module.scope()),
                Ok(())
            );
            let bind_contract =
                resolve_and_validate_enum(&db, module.scope(), &BIND_MODE_ENUM_SPEC).unwrap();
            assert_eq!(bind_contract.variant_index("Own"), Some(VariantIndex(0)));
            assert_eq!(bind_contract.variant_index("Ref"), Some(VariantIndex(1)));
            let machine = CtfeMachine::new(&db, CtfeConfig::default());
            let own_val = CtfeConstValue::enum_(
                bind_contract.ty,
                bind_contract.variant_index("Own").unwrap(),
                Vec::new(),
            );
            let ref_val = CtfeConstValue::enum_(
                bind_contract.ty,
                bind_contract.variant_index("Ref").unwrap(),
                Vec::new(),
            );
            assert_eq!(
                machine
                    .expect_bind_mode(module.scope(), &own_val, SemOrigin::Synthetic)
                    .unwrap(),
                crate::core::meta::PatBindMode::Own
            );
            assert_eq!(
                machine
                    .expect_bind_mode(module.scope(), &ref_val, SemOrigin::Synthetic)
                    .unwrap(),
                crate::core::meta::PatBindMode::Ref
            );
            let attr_contract =
                resolve_and_validate_enum(&db, module.scope(), &ATTR_VALUE_KIND_ENUM_SPEC).unwrap();
            assert_eq!(attr_contract.variant_index("Opaque"), Some(VariantIndex(0)));
            assert_eq!(attr_contract.variant_index("None"), Some(VariantIndex(5)));
            let type_contract =
                resolve_and_validate_enum(&db, module.scope(), &TYPE_KIND_ENUM_SPEC).unwrap();
            assert_eq!(type_contract.variant_index("Struct"), Some(VariantIndex(0)));
            assert_eq!(type_contract.variant_index("Unit"), Some(VariantIndex(6)));
            let outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(check_const),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            assert!(
                matches!(
                    outcome,
                    EvalOutcome::Ready(val)
                        if matches!(
                            val.value(&db),
                            SemConstValue::Scalar {
                                value: SemConstScalar::Bool(true),
                                ..
                            }
                        )
                ),
                "{outcome:?}"
            );
        }

        // 2. Adding a variant yields a deterministic library-mismatch diagnostic before evaluation.
        for (file, from, to, needle) in [
            (
                "src/meta.fe",
                "pub enum BindMode {\n    Ref,\n    Own,\n}",
                "pub enum BindMode {\n    Ref,\n    Own,\n    Extra,\n}",
                "core::meta::BindMode` has unexpected variant `Extra`",
            ),
            (
                "src/reflect.fe",
                "pub enum AttrValueKind {\n    None,\n    Ident,\n    Int,\n    Bool,\n    Str,\n    Opaque,\n}",
                "pub enum AttrValueKind {\n    None,\n    Ident,\n    Int,\n    Bool,\n    Str,\n    Opaque,\n    Extra,\n}",
                "core::reflect::AttrValueKind` has unexpected variant `Extra`",
            ),
            (
                "src/reflect.fe",
                "    Other,\n}",
                "    Other,\n    Extra,\n}",
                "core::reflect::TypeKind` has unexpected variant `Extra`",
            ),
        ] {
            let mut db = HirAnalysisTestDb::default();
            mutate_core(&mut db, file, from, to);
            let file = db.new_stand_alone(
                "contract_mut.fe".into(),
                "use core::reflect::Reflect\nconst CHECK: usize uses (Reflect) = 1\n",
            );
            let (module, check_const) = first_const(&db, file);
            let err = validate_core_reflect_meta_contract(&db, module.scope()).unwrap_err();
            assert!(err.starts_with("core library contract mismatch:"), "{err}");
            assert!(err.contains(needle), "{err}");
            let outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(check_const),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            assert!(
                matches!(
                    outcome,
                    EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::InvalidOperation {
                        ref message,
                        ..
                    })) if message.contains(needle)
                ),
                "{outcome:?}"
            );
        }

        // 3. Changing a variant payload yields a deterministic mismatch diagnostic before evaluation.
        for (from, to, needle) in [
            (
                "pub enum BindMode {\n    Ref,\n    Own,\n}",
                "pub enum BindMode {\n    Ref(u8),\n    Own,\n}",
                "core::meta::BindMode::Ref` payload mismatch: expected unit variant",
            ),
            (
                "    Type(Type),",
                "    Type(u8),",
                "core::meta::DiagSite::Type` payload mismatch: expected `Type`",
            ),
        ] {
            let mut db = HirAnalysisTestDb::default();
            mutate_core(&mut db, "src/meta.fe", from, to);
            let file = db.new_stand_alone(
                "contract_mut.fe".into(),
                "use core::reflect::Reflect\nconst CHECK: usize uses (Reflect) = 1\n",
            );
            let (module, check_const) = first_const(&db, file);
            let err = validate_core_reflect_meta_contract(&db, module.scope()).unwrap_err();
            assert!(err.starts_with("core library contract mismatch:"), "{err}");
            assert!(err.contains(needle), "{err}");
            let outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(check_const),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            assert!(
                matches!(
                    outcome,
                    EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::InvalidOperation {
                        ref message,
                        ..
                    })) if message.contains(needle)
                ),
                "{outcome:?}"
            );
        }

        // 4. Shadowing `mod core` does not affect canonical resolution, and shadowed enum values are rejected.
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone(
                "shadow_core.fe".into(),
                "mod core {\n\
                     pub mod meta {\n\
                         pub enum BindMode { Own, Ref }\n\
                     }\n\
                     pub mod reflect {\n\
                         pub enum TypeKind { Other }\n\
                     }\n\
                 }\n\
                 const C: u8 = 0\n",
            );
            let (module, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module.scope()),
                Ok(())
            );
            let shadow_core = module
                .children_non_nested(&db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Mod(m) => Some(m),
                    _ => None,
                })
                .expect("expected shadowed core module");
            let shadow_meta = shadow_core
                .children_non_nested(&db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Mod(m)
                        if m.name(&db).to_opt().is_some_and(|n| n.data(&db) == "meta") =>
                    {
                        Some(m)
                    }
                    _ => None,
                })
                .expect("expected shadowed meta module");
            let shadow_bind_enum = shadow_meta
                .children_non_nested(&db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Enum(e) => Some(e),
                    _ => None,
                })
                .expect("expected shadowed BindMode");
            let shadow_bind_ty = TyId::adt(
                &db,
                crate::analysis::ty::adt_def::AdtRef::Enum(shadow_bind_enum).as_adt(&db),
            );
            let shadow_val = CtfeConstValue::enum_(shadow_bind_ty, VariantIndex(0), Vec::new());
            let machine = CtfeMachine::new(&db, CtfeConfig::default());
            let err = machine
                .expect_bind_mode(module.scope(), &shadow_val, SemOrigin::Synthetic)
                .unwrap_err();
            assert!(
                matches!(
                    err,
                    CtfeError::InvalidOperation { ref message, .. }
                        if message.contains("expected canonical `core::meta::BindMode`")
                ),
                "{err:?}"
            );
        }

        // CRLF checkout regression: LF multi-line pattern must match CRLF core text.
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("crlf_bind_mode.fe".into(), "const C: u8 = 0\n");
            let (_, meta_file) = db
                .builtin_core()
                .files(&db)
                .iter()
                .find(|(url, _)| url.path().ends_with("src/meta.fe"))
                .expect("missing core file src/meta.fe");
            let original = meta_file.text(&db).to_string();
            let crlf = original.replace("\r\n", "\n").replace('\n', "\r\n");
            meta_file.set_text(&mut db).to(crlf);
            mutate_core(
                &mut db,
                "src/meta.fe",
                "pub enum BindMode {\n    Ref,\n    Own,\n}",
                "pub enum BindMode {\n    Ref,\n    Own,\n    Extra,\n}",
            );
            let (module, _) = db.top_mod(file);
            assert!(
                validate_core_reflect_meta_contract(&db, module.scope())
                    .unwrap_err()
                    .contains("BindMode")
            );
            meta_file.set_text(&mut db).to(original.clone());
            assert_eq!(meta_file.text(&db), &original);
            let (module_restored, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module_restored.scope()),
                Ok(())
            );
        }
    }

    #[test]
    fn reflect_core_contract_enforces_intrinsics_hooks_markers_descriptors_and_assets() {
        use crate::analysis::ty::core_contract::{
            CODE_CATEGORY_SPECS, DIAG_SITE_ENUM_SPEC, code_kind_for_marker_name,
            resolve_and_validate_enum, validate_core_reflect_meta_contract,
        };
        use common::stdlib::HasBuiltinCore;
        use salsa::Setter;

        fn mutate_core(db: &mut HirAnalysisTestDb, suffix: &str, from: &str, to: &str) -> String {
            let (_, file) = db
                .builtin_core()
                .files(db)
                .iter()
                .find(|(url, _)| url.path().ends_with(suffix))
                .unwrap_or_else(|| panic!("missing core file {suffix}"));
            let original = file.text(db).to_string();
            let newline = if original.contains("\r\n") {
                "\r\n"
            } else {
                "\n"
            };
            let needle = from.replace("\r\n", "\n").replace('\n', newline);
            let replacement = to.replace("\r\n", "\n").replace('\n', newline);
            assert!(
                original.contains(&needle),
                "pattern not found in {suffix}: {from:?}"
            );
            let replaced = original.replacen(&needle, &replacement, 1);
            file.set_text(db).to(replaced);
            original
        }

        fn restore_core(db: &mut HirAnalysisTestDb, suffix: &str, original: String) {
            let (_, file) = db
                .builtin_core()
                .files(db)
                .iter()
                .find(|(url, _)| url.path().ends_with(suffix))
                .unwrap_or_else(|| panic!("missing core file {suffix}"));
            file.set_text(db).to(original);
        }

        fn check_mismatch(suffix: &str, from: &str, to: &str, needle: &str) {
            let mut db = HirAnalysisTestDb::default();
            mutate_core(&mut db, suffix, from, to);
            let file = db.new_stand_alone("contract_sig.fe".into(), "const C: u8 = 0\n");
            let (module, _) = db.top_mod(file);
            let err = validate_core_reflect_meta_contract(&db, module.scope())
                .expect_err(&format!("expected mismatch for {needle}"));
            assert!(err.starts_with("core library contract mismatch:"), "{err}");
            assert!(err.contains(needle), "expected {needle:?} in {err:?}");
        }

        // F1: intrinsic signatures (return type, param type, constness, generic kind).
        check_mismatch(
            "src/reflect.fe",
            "const fn __reflect_size_of(_ t: Type) -> usize",
            "const fn __reflect_size_of(_ t: Type) -> bool",
            "__reflect_size_of` return type",
        );
        check_mismatch(
            "src/reflect.fe",
            "const fn __reflect_size_of(_ t: Type) -> usize",
            "const fn __reflect_size_of(_ t: u8) -> usize",
            "__reflect_size_of` parameter 0",
        );
        check_mismatch(
            "src/reflect.fe",
            "const fn __reflect_size_of(_ t: Type) -> usize",
            "fn __reflect_size_of(_ t: Type) -> usize",
            "__reflect_size_of` must be `const fn`",
        );
        check_mismatch(
            "src/meta.fe",
            "const fn __meta_ident_of<const N: usize>(_ bytes: [u8; N]) -> Ident",
            "const fn __meta_ident_of<N>(_ bytes: [u8; 1]) -> Ident",
            "__meta_ident_of` generic parameter 0 must be `const usize`",
        );

        // F2: hook signatures, associated effect `E`, and capability trait shape.
        check_mismatch(
            "src/derive.fe",
            "fn requires(_ subject: Type) -> Code<Where> uses (Reflect)",
            "fn requires(_ subject: Type) -> Code<Item> uses (Reflect)",
            "Derive::requires` return type",
        );
        check_mismatch(
            "src/derive.fe",
            "fn derive(_ subject: Type) -> Code<Item> uses (Reflect)",
            "fn derive(_ subject: u8) -> Code<Item> uses (Reflect)",
            "Derive::derive` parameter 0",
        );
        check_mismatch(
            "src/meta.fe",
            "fn generate() -> Code<Item> uses (Reflect, E)",
            "fn generate() -> Code<Item> uses (Reflect)",
            "Generate::generate` effect count mismatch",
        );
        check_mismatch(
            "src/asset.fe",
            "fn open<const N: usize>(self, _ path: [u8; N]) -> Asset",
            "fn open<const N: usize>(self, _ path: [u8; N]) -> usize",
            "Assets::open` must return `core::asset::Asset`",
        );

        // F4: marker alias and generic marker rejection, plus round-trip identity.
        check_mismatch(
            "src/meta.fe",
            "pub struct Expr {}",
            "pub type Expr = Item",
            "code category marker `core::meta::Expr` must be a nominal struct declaration",
        );
        check_mismatch(
            "src/meta.fe",
            "pub struct Expr {}",
            "pub struct Expr<T> {}",
            "code category marker `core::meta::Expr` must not declare generic parameters",
        );
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("marker_rt.fe".into(), "const C: u8 = 0\n");
            let (module, _) = db.top_mod(file);
            for spec in CODE_CATEGORY_SPECS {
                assert_eq!(spec.kind.core_marker_name(), spec.item.item_name);
                assert_eq!(
                    code_kind_for_marker_name(spec.kind.core_marker_name()),
                    Some(spec.kind)
                );
                let code_ty =
                    crate::core::meta::code_ty_for_kind(&db, module.scope(), spec.kind).unwrap();
                assert_eq!(
                    crate::core::meta::code_kind_from_ty(&db, code_ty),
                    Some(spec.kind)
                );
            }
        }

        // F5: descriptor field reordering and capacity constant mismatch.
        check_mismatch(
            "src/reflect.fe",
            "    pub index: usize,\n    pub size: usize,",
            "    pub size: usize,\n    pub index: usize,",
            "FieldDesc` field 1 name mismatch",
        );
        check_mismatch(
            "src/reflect.fe",
            "    pub size: usize,\n    pub field_count: usize,",
            "    pub field_count: usize,\n    pub size: usize,",
            "TypeDesc` field 2 name mismatch",
        );
        check_mismatch(
            "src/reflect.fe",
            "    pub index: usize,\n    /// Number of payload fields visible to the caller describing the enum.\n    pub field_count: usize,",
            "    pub field_count: usize,\n    /// Number of payload fields visible to the caller describing the enum.\n    pub index: usize,",
            "VariantDesc` field 1 name mismatch",
        );
        check_mismatch(
            "src/reflect.fe",
            "pub const MAX_FIELDS: usize = 16",
            "pub const MAX_FIELDS: usize = 8",
            "TypeDesc.fields` type mismatch",
        );

        // F3: asset-only root and nested asset const ref both enforce contract before execution.
        {
            let mut db = HirAnalysisTestDb::default();
            mutate_core(
                &mut db,
                "src/asset.fe",
                "const fn __asset_len(_ asset: Asset) -> usize",
                "const fn __asset_len(_ asset: Asset) -> bool",
            );
            let file = db.new_stand_alone(
                "asset_contract.fe".into(),
                "use core::asset::Assets\n\
                 const ASSET_ONLY: usize uses (Assets) = 1\n\
                 const OUTER_PURE: usize = ASSET_ONLY\n",
            );
            let (module, _) = db.top_mod(file);
            let consts: Vec<_> = module
                .children_non_nested(&db)
                .filter_map(|item| match item {
                    crate::hir_def::ItemKind::Const(c) => Some(c),
                    _ => None,
                })
                .collect();
            let [asset_only, outer_pure] = consts.as_slice() else {
                panic!("expected two const items");
            };
            let asset_outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(*asset_only),
                GenericSubst::none(&db),
                EvalProfile::Assets,
            );
            assert!(
                matches!(
                    asset_outcome,
                    EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::InvalidOperation {
                        ref message,
                        ..
                    })) if message.contains("__asset_len` return type")
                ),
                "{asset_outcome:?}"
            );
            let nested_outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(*outer_pure),
                GenericSubst::none(&db),
                EvalProfile::PureType,
            );
            let EvalOutcome::Failed(EvalFailure::Ctfe(mut nested_err)) = nested_outcome else {
                panic!("expected mismatch for nested asset const ref, got {nested_outcome:?}");
            };
            while let CtfeError::CalleeError { source, .. } = nested_err {
                nested_err = *source;
            }
            assert!(
                matches!(
                    nested_err,
                    CtfeError::InvalidOperation { ref message, .. }
                        if message.contains("__asset_len` return type")
                ),
                "{nested_err:?}"
            );
        }

        // End-to-end reordered AttrValueKind and DiagSite.
        {
            let mut db = HirAnalysisTestDb::default();
            mutate_core(
                &mut db,
                "src/reflect.fe",
                "pub enum AttrValueKind {\n    None,\n    Ident,\n    Int,\n    Bool,\n    Str,\n    Opaque,\n}",
                "pub enum AttrValueKind {\n    Opaque,\n    Str,\n    Bool,\n    Int,\n    Ident,\n    None,\n}",
            );
            mutate_core(
                &mut db,
                "src/meta.fe",
                "pub enum DiagSite {\n    Call,\n    Type(Type),\n    Field(Field),\n    Variant(Variant),\n    Attr(Attr),\n}",
                "pub enum DiagSite {\n    Attr(Attr),\n    Variant(Variant),\n    Field(Field),\n    Type(Type),\n    Call,\n}",
            );
            let file = db.new_stand_alone(
                "reordered_e2e.fe".into(),
                "use core::reflect::{Reflect, AttrValueKind, attr_value_kind, type_attr}\n\
                 #[tag = 7]\n\
                 struct Tagged {}\n\
                 const CHECK: bool uses (Reflect) = attr_value_kind(type_attr(Tagged, 0)) == AttrValueKind::Int\n",
            );
            let (module, _) = db.top_mod(file);
            let check_const = module
                .children_non_nested(&db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Const(c) => Some(c),
                    _ => None,
                })
                .expect("expected CHECK");
            let outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(check_const),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            assert!(
                matches!(
                    outcome,
                    EvalOutcome::Ready(val)
                        if matches!(
                            val.value(&db),
                            SemConstValue::Scalar {
                                value: SemConstScalar::Bool(true),
                                ..
                            }
                        )
                ),
                "{outcome:?}"
            );
            let diag_contract =
                resolve_and_validate_enum(&db, module.scope(), &DIAG_SITE_ENUM_SPEC).unwrap();
            assert_eq!(diag_contract.variant_index("Call"), Some(VariantIndex(4)));
            assert_eq!(diag_contract.variant_index("Type"), Some(VariantIndex(3)));
            let machine = CtfeMachine::new(&db, CtfeConfig::default());
            let call_val = CtfeConstValue::enum_(
                diag_contract.ty,
                diag_contract.variant_index("Call").unwrap(),
                Vec::new(),
            );
            let sentinel_span = crate::span::DynLazySpan::from(check_const.span());
            assert_eq!(
                machine
                    .resolve_diag_site(
                        module.scope(),
                        &call_val,
                        Some(sentinel_span.clone()),
                        SemOrigin::Synthetic,
                    )
                    .unwrap(),
                Some(sentinel_span)
            );
            let tagged_struct = module
                .children_non_nested(&db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Struct(s) => Some(s),
                    _ => None,
                })
                .expect("expected Tagged");
            let tagged_ty = TyId::adt(
                &db,
                crate::analysis::ty::adt_def::AdtRef::Struct(tagged_struct).as_adt(&db),
            );
            let type_val = CtfeConstValue::enum_(
                diag_contract.ty,
                diag_contract.variant_index("Type").unwrap(),
                vec![CtfeConstValue {
                    kind: CtfeConstKind::Type(SemTypeValue::precise(tagged_ty)),
                }],
            );
            assert!(
                machine
                    .resolve_diag_site(module.scope(), &type_val, None, SemOrigin::Synthetic)
                    .unwrap()
                    .is_some()
            );
        }

        // F9: same-DB validation -> mutate -> failure -> restore -> success.
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("same_db.fe".into(), "const C: u8 = 0\n");
            let (module, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module.scope()),
                Ok(())
            );
            let orig_meta = mutate_core(&mut db, "src/meta.fe", "    Type(Type),", "    Type(u8),");
            let (module_after_edit, _) = db.top_mod(file);
            assert!(
                validate_core_reflect_meta_contract(&db, module_after_edit.scope())
                    .unwrap_err()
                    .contains("DiagSite::Type` payload mismatch")
            );
            restore_core(&mut db, "src/meta.fe", orig_meta);
            let (module_restored, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module_restored.scope()),
                Ok(())
            );
        }

        // F6 (registry/marker portion): workspace-source core resolves identically across
        // validate_core_reflect_meta_contract, resolve_and_validate_enum, and code_ty_for_kind.
        {
            use common::InputDb;
            use common::dependencies::{DependencyAlias, DependencyArguments};

            let repo_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
            let core_dir = repo_root.join("ingots/core");
            let mut db = HirAnalysisTestDb::default();
            let core_url = url::Url::parse("file:///workspace/source_core/").unwrap();
            let app_url = url::Url::parse("file:///workspace/source_app/").unwrap();
            fn load_dir(
                db: &mut HirAnalysisTestDb,
                base_dir: &std::path::Path,
                base_url: &url::Url,
                cur_dir: &std::path::Path,
            ) {
                for entry in std::fs::read_dir(cur_dir).unwrap() {
                    let entry = entry.unwrap();
                    let path = entry.path();
                    if path.is_dir() {
                        load_dir(db, base_dir, base_url, &path);
                    } else if matches!(
                        path.extension().and_then(|e| e.to_str()),
                        Some("fe") | Some("toml")
                    ) {
                        let rel = path.strip_prefix(base_dir).unwrap().to_string_lossy();
                        let url = base_url.join(&rel.replace('\\', "/")).unwrap();
                        let text = std::fs::read_to_string(&path).unwrap();
                        db.workspace().touch(db, url, Some(text));
                    }
                }
            }
            load_dir(&mut db, &core_dir, &core_url, &core_dir);
            db.workspace().touch(
                &mut db,
                app_url.join("fe.toml").unwrap(),
                Some("[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n".into()),
            );
            let app_lib = db.workspace().touch(
                &mut db,
                app_url.join("src/lib.fe").unwrap(),
                Some("pub const X: u8 = 0\n".into()),
            );
            db.dependency_graph().add_dependency(
                &mut db,
                &app_url,
                &core_url,
                DependencyAlias::new("core"),
                DependencyArguments::default(),
            );
            {
                let (app_mod, _) = db.top_mod(app_lib);
                // Unauthorized source_core must not satisfy core contract lookup
                // even when added under dependency alias `core`.
                assert!(
                    validate_core_reflect_meta_contract(&db, app_mod.scope()).is_err()
                        || resolve_and_validate_enum(&db, app_mod.scope(), &DIAG_SITE_ENUM_SPEC)
                            .is_ok_and(|c| c.ty.ingot(&db).unwrap().base(&db) != &core_url)
                );
                assert!(
                    crate::core::meta::code_ty_for_kind(
                        &db,
                        app_mod.scope(),
                        crate::core::meta::CodeKind::Item,
                    )
                    .is_none_or(|ty| ty.ingot(&db).unwrap().base(&db) != &core_url)
                );
            }

            // Once registered as the unique `core` member of a checked workspace,
            // source_core is authorized and resolves identically across all entry points.
            let ws_url = url::Url::parse("file:///workspace/").unwrap();
            let graph = db.dependency_graph();
            graph.register_root_ingot(&mut db, &ws_url);
            graph.register_workspace_member(
                &mut db,
                &ws_url,
                common::dependencies::WorkspaceMemberRecord {
                    name: "core".into(),
                    version: None,
                    path: "source_core".into(),
                    url: core_url.clone(),
                },
            );
            graph.register_workspace_member(
                &mut db,
                &ws_url,
                common::dependencies::WorkspaceMemberRecord {
                    name: "app".into(),
                    version: None,
                    path: "source_app".into(),
                    url: app_url.clone(),
                },
            );
            let (app_mod, _) = db.top_mod(app_lib);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, app_mod.scope()),
                Ok(())
            );
            let diag_contract =
                resolve_and_validate_enum(&db, app_mod.scope(), &DIAG_SITE_ENUM_SPEC).unwrap();
            assert_eq!(diag_contract.ty.ingot(&db).unwrap().base(&db), &core_url);
            let code_ty = crate::core::meta::code_ty_for_kind(
                &db,
                app_mod.scope(),
                crate::core::meta::CodeKind::Item,
            )
            .unwrap();
            assert_eq!(code_ty.ingot(&db).unwrap().base(&db), &core_url);
        }

        // R1: Assets::open rejects wrong receiver, extra generic parameter, and unexpected effect.
        for (from, to, expected) in [
            (
                "fn open<const N: usize>(self, _ path: [u8; N]) -> Asset",
                "fn open<const N: usize>(_ r: u256, _ path: [u8; N]) -> Asset",
                "receiver parameter must be `self`",
            ),
            (
                "fn open<const N: usize>(self, _ path: [u8; N]) -> Asset",
                "fn open<const N: usize>(_ r: Self, _ path: [u8; N]) -> Asset",
                "receiver parameter must be `self`",
            ),
            (
                "fn open<const N: usize>(self, _ path: [u8; N]) -> Asset",
                "fn open<const N: usize, T>(self, _ path: [u8; N]) -> Asset",
                "generic parameter count mismatch",
            ),
            (
                "fn open<const N: usize>(self, _ path: [u8; N]) -> Asset",
                "fn open<const N: usize>(self, _ path: [u8; N]) -> Asset uses (core::reflect::Reflect)",
                "must not declare effects",
            ),
        ] {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("r1_assets_open.fe".into(), "const C: u8 = 0\n");
            mutate_core(&mut db, "src/asset.fe", from, to);
            let (module, _) = db.top_mod(file);
            let err = validate_core_reflect_meta_contract(&db, module.scope()).unwrap_err();
            assert!(err.contains(expected), "expected {expected:?}, got {err}");
        }

        // R2: Reject extra intrinsic generic bound and extra hook method-level generic param.
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("r2_intrinsic_bound.fe".into(), "const C: u8 = 0\n");
            mutate_core(
                &mut db,
                "src/meta.fe",
                "const fn __meta_close_pat_scope<K>(",
                "const fn __meta_close_pat_scope<K: Seed>(",
            );
            let (module, _) = db.top_mod(file);
            let err = validate_core_reflect_meta_contract(&db, module.scope()).unwrap_err();
            assert!(
                err.contains("unexpected generic bound"),
                "expected unexpected generic bound error, got {err}"
            );
        }
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("r2_hook_generic.fe".into(), "const C: u8 = 0\n");
            mutate_core(
                &mut db,
                "src/meta.fe",
                "fn generate() -> Code<Item> uses (Reflect, E)",
                "fn generate<T>() -> Code<Item> uses (Reflect, E)",
            );
            let (module, _) = db.top_mod(file);
            let err = validate_core_reflect_meta_contract(&db, module.scope()).unwrap_err();
            assert!(
                err.contains("must not declare method-level generic parameters"),
                "expected hook generic error, got {err}"
            );
        }

        // R3: Marker validation rejects renamed imported struct declarations.
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("r3_renamed_marker.fe".into(), "const C: u8 = 0\n");
            mutate_core(
                &mut db,
                "src/meta.fe",
                "pub struct Expr {}",
                "pub struct OtherMarker {}\npub use OtherMarker as Expr",
            );
            let (module, _) = db.top_mod(file);
            let err = validate_core_reflect_meta_contract(&db, module.scope()).unwrap_err();
            assert!(
                err.contains("must be a nominal struct declaration"),
                "expected renamed marker rejection, got {err}"
            );
        }

        // R4: verify_authorized_core_intrinsic rejects an unauthorized `core`-named ingot's
        // intrinsic declaration even when it depends on the real embedded `core`.
        {
            use crate::analysis::ty::core_contract::verify_authorized_core_intrinsic;
            use common::InputDb;
            use common::dependencies::{DependencyAlias, DependencyArguments};

            let mut db = HirAnalysisTestDb::default();
            let fake_core_url = url::Url::parse("file:///workspace/fake_core/").unwrap();
            db.workspace().touch(
                &mut db,
                fake_core_url.join("fe.toml").unwrap(),
                Some("[ingot]\nname = \"core\"\nversion = \"0.1.0\"\n".into()),
            );
            let _fake_lib = db.workspace().touch(
                &mut db,
                fake_core_url.join("src/lib.fe").unwrap(),
                Some("pub use reflect\n".into()),
            );
            let fake_reflect = db.workspace().touch(
                &mut db,
                fake_core_url.join("src/reflect.fe").unwrap(),
                Some(
                    "extern {\n    const fn __reflect_size_of(_ t: Type) -> usize\n}\n\
                     pub const fn probe() -> usize { __reflect_size_of(u8) }\n\
                     pub const PROBE: usize = probe()\n"
                        .into(),
                ),
            );
            let builtin_core_url = db.builtin_core().base(&db).clone();
            db.dependency_graph().add_dependency(
                &mut db,
                &fake_core_url,
                &builtin_core_url,
                DependencyAlias::new("core"),
                DependencyArguments::default(),
            );
            let (fake_mod, _) = db.top_mod(fake_reflect);
            let fake_fn = fake_mod
                .all_funcs(&db)
                .iter()
                .copied()
                .find(|f| {
                    f.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "__reflect_size_of")
                })
                .expect("expected fake __reflect_size_of");
            let err = verify_authorized_core_intrinsic(&db, fake_fn).unwrap_err();
            assert!(
                err.contains("authorized `core` ingot"),
                "expected unauthorized core rejection, got {err}"
            );

            let real_reflect = db
                .builtin_core()
                .files(&db)
                .iter()
                .find(|(url, _)| url.path().ends_with("src/reflect.fe"))
                .map(|(_, f)| f)
                .expect("expected core reflect.fe");
            let (reflect_mod, _) = db.top_mod(real_reflect);
            let real_fn = reflect_mod
                .all_funcs(&db)
                .iter()
                .copied()
                .find(|f| {
                    f.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "__reflect_size_of")
                })
                .expect("expected real __reflect_size_of");
            assert_eq!(verify_authorized_core_intrinsic(&db, real_fn), Ok(()));

            let probe_const = fake_mod
                .children_non_nested(&db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Const(c)
                        if c.name(&db).to_opt().is_some_and(|n| n.data(&db) == "PROBE") =>
                    {
                        Some(c)
                    }
                    _ => None,
                })
                .expect("expected PROBE const item");
            let report = eval_body_owner_const_with_evidence(
                &db,
                BodyOwner::Const(probe_const),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            let EvalOutcome::Failed(EvalFailure::Ctfe(mut error)) = report.outcome else {
                panic!(
                    "expected unauthorized intrinsic dispatch failure, got {:?}",
                    report.outcome
                );
            };
            while let CtfeError::CalleeError { source, .. } = error {
                error = *source;
            }
            assert!(
                matches!(
                    error,
                    CtfeError::InvalidOperation { ref message, .. }
                        if message.contains("authorized `core` ingot")
                ),
                "expected unauthorized core intrinsic dispatch error, got {error:?}"
            );
        }

        // R6: Same-DB recursive capacity constant and hook-effect mutation/restoration.
        {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("r6_cycle_and_effect.fe".into(), "const C: u8 = 0\n");
            let (module, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module.scope()),
                Ok(())
            );
            let orig_reflect = mutate_core(
                &mut db,
                "src/reflect.fe",
                "pub const MAX_NAME_LEN: usize = 31",
                "pub const MAX_NAME_LEN: usize = MAX_NAME_LEN + 1",
            );
            let (module_cycle, _) = db.top_mod(file);
            assert!(
                validate_core_reflect_meta_contract(&db, module_cycle.scope()).is_err(),
                "recursive MAX_NAME_LEN must fail cleanly without panicking"
            );
            restore_core(&mut db, "src/reflect.fe", orig_reflect);
            let (module_restored, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module_restored.scope()),
                Ok(())
            );

            let orig_meta = mutate_core(
                &mut db,
                "src/meta.fe",
                "fn generate() -> Code<Item> uses (Reflect, E)",
                "fn generate() -> Code<Item> uses (Reflect)",
            );
            let (module_effect, _) = db.top_mod(file);
            assert!(
                validate_core_reflect_meta_contract(&db, module_effect.scope())
                    .unwrap_err()
                    .contains("effect count mismatch")
            );
            restore_core(&mut db, "src/meta.fe", orig_meta);
            let (module_restored_effect, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module_restored_effect.scope()),
                Ok(())
            );

            // CRLF checkout regression: LF multi-line descriptor pattern must match CRLF
            // core text and restore the exact prior bytes.
            let (_, reflect_file) = db
                .builtin_core()
                .files(&db)
                .iter()
                .find(|(url, _)| url.path().ends_with("src/reflect.fe"))
                .expect("missing core file src/reflect.fe");
            let original_reflect = reflect_file.text(&db).to_string();
            let crlf_reflect = original_reflect.replace("\r\n", "\n").replace('\n', "\r\n");
            reflect_file.set_text(&mut db).to(crlf_reflect.clone());
            let saved = mutate_core(
                &mut db,
                "src/reflect.fe",
                "    pub index: usize,\n    pub size: usize,",
                "    pub size: usize,\n    pub index: usize,",
            );
            assert_eq!(saved, crlf_reflect);
            let (module_crlf, _) = db.top_mod(file);
            assert!(
                validate_core_reflect_meta_contract(&db, module_crlf.scope())
                    .unwrap_err()
                    .contains("FieldDesc")
            );
            restore_core(&mut db, "src/reflect.fe", original_reflect.clone());
            assert_eq!(reflect_file.text(&db), &original_reflect);
            let (module_restored_crlf, _) = db.top_mod(file);
            assert_eq!(
                validate_core_reflect_meta_contract(&db, module_restored_crlf.scope()),
                Ok(())
            );
        }
    }

    #[test]
    fn reflect_field_type_validates_extracted_field() {
        let cases = [
            "field_type(S<ARG>, 0)",
            "field_ty(field(S<ARG>, 0))",
            "field_type(([u8; 1 / ARG], bool), 0)",
            "field_ty(field(([u8; 1 / ARG], bool), 0))",
            "field_ty(variant_field(variant(E<ARG>, 0), 0))",
            "field_ty(variant_field(variant(E<ARG>, 1), 0))",
        ];
        for expr in cases {
            for n in [0, 1] {
                let mut db = HirAnalysisTestDb::default();
                let source = format!(
                    "use core::reflect::{{Reflect, field, field_ty, field_type, variant, variant_field}}\n\
                     struct S<const N: usize> {{ pub a: [u8; 1 / N] }}\n\
                     enum E<const N: usize> {{\n\
                         Tuple([u8; 1 / N]),\n\
                         Record {{ pub a: [u8; 1 / N] }},\n\
                     }}\n\
                     fn ignore(_ t: Type) -> bool {{ true }}\n\
                     const CHECK: bool uses (Reflect) = ignore({})\n",
                    expr.replace("ARG", &n.to_string())
                );
                let file = db.new_stand_alone("field.fe".into(), &source);
                let (module, _) = db.top_mod(file);

                let const_ = module
                    .children_non_nested(&db)
                    .find_map(|item| match item {
                        crate::hir_def::ItemKind::Const(c) => Some(c),
                        _ => None,
                    })
                    .expect("expected CHECK const item");
                let report = eval_body_owner_const_with_evidence(
                    &db,
                    BodyOwner::Const(const_),
                    GenericSubst::none(&db),
                    EvalProfile::Reflect,
                );
                if n == 1 {
                    assert!(
                        matches!(report.outcome, EvalOutcome::Ready(_)),
                        "{expr} N={n}: {:?}",
                        report.outcome
                    );
                    continue;
                }
                let EvalOutcome::Failed(EvalFailure::Ctfe(mut error)) = report.outcome else {
                    panic!(
                        "expected division by zero for {expr} N={n}, got {:?}",
                        report.outcome
                    );
                };
                while let CtfeError::CalleeError { source, .. } = error {
                    error = *source;
                }
                assert!(
                    matches!(error, CtfeError::DivisionByZero { .. }),
                    "{expr} N={n}: {error:?}"
                );
            }
        }
    }

    #[test]
    fn reflect_field_metadata_is_lazy_and_keeps_symbolic_fields() {
        let mut db = HirAnalysisTestDb::default();
        let source = r#"use core::reflect::{Reflect, field, field_count, field_index, field_name, field_ty, field_type, type_eq}
struct S<const N: usize> { pub a: [u8; 1 / N] }
struct Generic<T> { pub item: T }
const COUNT: usize uses (Reflect) = field_count(S<0>)
const INDEX: usize uses (Reflect) = field_index(field(S<0>, 0))
const HAS_NAME: bool uses (Reflect) = {
    let _ = field_name(field(S<0>, 0))
    true
}
const SYM_EQ: bool uses (Reflect) = type_eq(field_ty(field(Generic, 0)), field_type(Generic, 0))
"#;
        let file = db.new_stand_alone("lazy_field.fe".into(), source);
        let (module, _) = db.top_mod(file);
        let consts: Vec<_> = module
            .children_non_nested(&db)
            .filter_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(c),
                _ => None,
            })
            .collect();
        let [count_c, index_c, name_c, sym_eq_c] = consts.as_slice() else {
            panic!("expected 4 const items");
        };

        for (const_, expected_loads, expected_val) in [
            (*count_c, 0, Some(BigInt::from(1u8))),
            (*index_c, 0, Some(BigInt::from(0u8))),
            (*name_c, 1, None),
            (*sym_eq_c, 2, None),
        ] {
            FIELD_PAYLOAD_LOADS.set(0);
            let outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(const_),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            let EvalOutcome::Ready(val) = outcome else {
                panic!("expected Ready outcome, got {outcome:?}");
            };
            assert_eq!(FIELD_PAYLOAD_LOADS.get(), expected_loads);
            match expected_val {
                Some(expected) => match val.value(&db) {
                    SemConstValue::Scalar {
                        value: SemConstScalar::Int { value },
                        ..
                    } => assert_eq!(*value, expected),
                    other => panic!("expected int {expected}, got {other:?}"),
                },
                None => assert!(matches!(
                    val.value(&db),
                    SemConstValue::Scalar {
                        value: SemConstScalar::Bool(true),
                        ..
                    }
                )),
            }
        }
    }

    #[test]
    fn reflect_visible_field_index_is_linear_across_widths() {
        use std::fmt::Write;
        for width in [1usize, 16, 64, 128] {
            let mut source = String::from(
                "use core::reflect::{Reflect, field, field_count, field_index, field_ty, type_eq}\n\
                 mod model {\n\
                     pub struct Wide {\n\
                         hidden: u8,\n",
            );
            for i in 0..width {
                writeln!(source, "        pub f{i}: u8,").unwrap();
            }
            source.push_str(
                "    }\n\
                 }\n\
                 const SUM: usize uses (Reflect) = {\n\
                     let n = field_count(model::Wide)\n\
                     var acc: usize = 0\n\
                     var i: usize = 0\n\
                     while i < n {\n\
                         let f = field(model::Wide, i)\n\
                         acc += field_index(f)\n\
                         i += 1\n\
                     }\n\
                     acc\n\
                 }\n\
                 const SUM_TY: usize uses (Reflect) = {\n\
                     let n = field_count(model::Wide)\n\
                     var acc: usize = 0\n\
                     var i: usize = 0\n\
                     while i < n {\n\
                         let f = field(model::Wide, i)\n\
                         if type_eq(field_ty(f), u8) {\n\
                             acc += 1\n\
                         }\n\
                         i += 1\n\
                     }\n\
                     acc\n\
                 }\n",
            );
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone("wide.fe".into(), &source);
            let (module, _) = db.top_mod(file);
            db.assert_no_diags(module);
            let consts: Vec<_> = module
                .children_non_nested(&db)
                .filter_map(|item| match item {
                    crate::hir_def::ItemKind::Const(c) => Some(c),
                    _ => None,
                })
                .collect();
            let [sum_c, sum_ty_c] = consts.as_slice() else {
                panic!("expected SUM and SUM_TY");
            };

            VISIBLE_FIELD_INDEX_BUILDS.set(0);
            VISIBLE_FIELD_DECL_VISITS.set(0);
            EVIDENCE_COLLECTION_RUNS.set(0);
            FIELD_PAYLOAD_LOADS.set(0);
            let outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(*sum_c),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            let EvalOutcome::Ready(val) = outcome else {
                panic!("width {width}: expected Ready, got {outcome:?}");
            };
            let expected_sum = BigInt::from(width * (width + 1) / 2);
            assert!(matches!(
                val.value(&db),
                SemConstValue::Scalar {
                    value: SemConstScalar::Int { value },
                    ..
                } if *value == expected_sum
            ));
            assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 1, "width {width}");
            assert_eq!(VISIBLE_FIELD_DECL_VISITS.get(), width + 1, "width {width}");
            assert_eq!(EVIDENCE_COLLECTION_RUNS.get(), 1, "width {width}");
            assert_eq!(FIELD_PAYLOAD_LOADS.get(), 0, "width {width}");

            VISIBLE_FIELD_INDEX_BUILDS.set(0);
            VISIBLE_FIELD_DECL_VISITS.set(0);
            EVIDENCE_COLLECTION_RUNS.set(0);
            FIELD_PAYLOAD_LOADS.set(0);
            let outcome_ty = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(*sum_ty_c),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            let EvalOutcome::Ready(val_ty) = outcome_ty else {
                panic!("width {width}: expected Ready, got {outcome_ty:?}");
            };
            assert!(matches!(
                val_ty.value(&db),
                SemConstValue::Scalar {
                    value: SemConstScalar::Int { value },
                    ..
                } if *value == BigInt::from(width)
            ));
            assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 1, "width {width}");
            assert_eq!(VISIBLE_FIELD_DECL_VISITS.get(), width + 1, "width {width}");
            // Once for model::Wide and once for u8.
            assert_eq!(EVIDENCE_COLLECTION_RUNS.get(), 2, "width {width}");
            assert_eq!(FIELD_PAYLOAD_LOADS.get(), width, "width {width}");
        }
    }

    #[test]
    fn reflect_visible_field_index_isolates_scopes_delegation_and_failures() {
        let source = r#"use core::reflect::{Reflect, all_fields_visible, field, field_count, field_index}
pub trait Proj { type Out }
impl Proj for u8 { type Out = owner::Pair }
pub struct Holder<T: Proj> { pub val: T::Out }
mod owner {
    use core::reflect::{Reflect, field_count}
    pub struct Pair { hidden: u8, pub shown: bool }
    pub struct Neighbor { secret: u8 }
    pub const fn count_here() -> usize uses (Reflect) {
        field_count(Pair)
    }
}
const CHECK: bool uses (Reflect) = {
    let c0 = field_count(owner::Pair)
    let c1 = owner::count_here()
    let c2 = field_count(owner::Pair)
    let c3 = field_count(<u8 as Proj>::Out)
    let c4 = owner::count_here()
    let ord = field_index(field(owner::Pair, 0))
    let neighbor_all = all_fields_visible(owner::Neighbor)
    c0 == 1 && c1 == 2 && c2 == 1 && c3 == 1 && c4 == 2 && ord == 1 && !neighbor_all
}
"#;
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("scopes.fe".into(), source);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let const_ = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(c),
                _ => None,
            })
            .expect("expected CHECK const item");

        VISIBLE_FIELD_INDEX_BUILDS.set(0);
        let outcome = eval_body_owner_const_with_profile(
            &db,
            BodyOwner::Const(const_),
            GenericSubst::none(&db),
            EvalProfile::Reflect,
        );
        assert!(
            matches!(
                outcome,
                EvalOutcome::Ready(val)
                    if matches!(
                        val.value(&db),
                        SemConstValue::Scalar {
                            value: SemConstScalar::Bool(true),
                            ..
                        }
                    )
            ),
            "{outcome:?}"
        );
        // Three distinct views: Pair (outer), Pair (owner), and Neighbor (outer).
        assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 3);

        // Verify delegation toggles cache keys independently and never leaks Neighbor.
        let owner_mod = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Mod(m) => Some(m),
                _ => None,
            })
            .expect("expected owner mod");
        let structs: Vec<_> = owner_mod
            .children_non_nested(&db)
            .filter_map(|item| match item {
                crate::hir_def::ItemKind::Struct(s) => Some(s),
                _ => None,
            })
            .collect();
        let pair_ty = TyId::adt(
            &db,
            crate::analysis::ty::adt_def::AdtRef::Struct(structs[0]).as_adt(&db),
        );
        let neighbor_ty = TyId::adt(
            &db,
            crate::analysis::ty::adt_def::AdtRef::Struct(structs[1]).as_adt(&db),
        );
        let outer_scope = module.scope();
        let owner_scope = owner_mod.scope();

        let mut machine = CtfeMachine::new(
            &db,
            CtfeConfig {
                profile: EvalProfile::Reflect,
                ..CtfeConfig::default()
            },
        );
        assert_eq!(
            machine
                .visible_field_index(pair_ty, None, outer_scope, SemOrigin::Synthetic)
                .unwrap()
                .visible
                .as_ref(),
            &[1]
        );
        machine.derive_subject_delegation = Some((pair_ty, owner_scope));
        assert_eq!(
            machine
                .visible_field_index(pair_ty, None, outer_scope, SemOrigin::Synthetic)
                .unwrap()
                .visible
                .as_ref(),
            &[0, 1]
        );
        assert_eq!(
            machine
                .visible_field_index(neighbor_ty, None, outer_scope, SemOrigin::Synthetic)
                .unwrap()
                .visible
                .as_ref(),
            &[] as &[usize]
        );
        machine.derive_subject_delegation = None;
        assert_eq!(
            machine
                .visible_field_index(pair_ty, None, outer_scope, SemOrigin::Synthetic)
                .unwrap()
                .visible
                .as_ref(),
            &[1]
        );

        // Verify extra isolation dimensions: distinct caller scopes, distinct
        // delegation request scopes, unapplied constructor vs explicitly applied
        // owner, distinct enum variants, and EvalProfile changes within one machine.
        let extra_src = r#"mod a {
    pub struct Wrap<T> { secret: u8, pub value: T }
    pub enum Choice {
        First { hidden: u8, pub shown: bool },
        Second { pub only: u8 },
    }
}
mod b {}
"#;
        {
            let mut extra_db = HirAnalysisTestDb::default();
            let extra_file = extra_db.new_stand_alone("extra_scopes.fe".into(), extra_src);
            let (extra_mod, _) = extra_db.top_mod(extra_file);
            extra_db.assert_no_diags(extra_mod);
            let extra_mods: Vec<_> = extra_mod
                .children_non_nested(&extra_db)
                .filter_map(|item| match item {
                    crate::hir_def::ItemKind::Mod(m) => Some(m),
                    _ => None,
                })
                .collect();
            let [mod_a, mod_b] = extra_mods.as_slice() else {
                panic!("expected mods a and b");
            };
            let wrap_s = mod_a
                .children_non_nested(&extra_db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Struct(s) => Some(s),
                    _ => None,
                })
                .expect("expected Wrap");
            let choice_e = mod_a
                .children_non_nested(&extra_db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Enum(e) => Some(e),
                    _ => None,
                })
                .expect("expected Choice");
            let wrap_unapp = TyId::adt(
                &extra_db,
                crate::analysis::ty::adt_def::AdtRef::Struct(wrap_s).as_adt(&extra_db),
            );
            let wrap_applied = open_unary_constructor(&extra_db, wrap_unapp);
            assert_ne!(wrap_unapp, wrap_applied);
            let choice_ty = TyId::adt(
                &extra_db,
                crate::analysis::ty::adt_def::AdtRef::Enum(choice_e).as_adt(&extra_db),
            );

            let mut iso = CtfeMachine::new(
                &extra_db,
                CtfeConfig {
                    profile: EvalProfile::Reflect,
                    ..CtfeConfig::default()
                },
            );
            VISIBLE_FIELD_INDEX_BUILDS.set(0);
            // (a) Two distinct caller scopes with identical owner and delegation.
            iso.derive_subject_delegation = Some((wrap_applied, mod_a.scope()));
            assert_eq!(
                iso.visible_field_index(wrap_applied, None, mod_a.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[0, 1]
            );
            assert_eq!(
                iso.visible_field_index(wrap_applied, None, mod_b.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[0, 1]
            );
            assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 2);

            // (b) Same delegated subject with two different request scopes.
            iso.derive_subject_delegation = Some((wrap_applied, mod_b.scope()));
            assert_eq!(
                iso.visible_field_index(wrap_applied, None, mod_b.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[1]
            );
            assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 3);

            // (c) Unapplied constructor vs explicitly applied owner.
            iso.derive_subject_delegation = None;
            assert_eq!(
                iso.visible_field_index(wrap_unapp, None, mod_b.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[1]
            );
            assert_eq!(
                iso.visible_field_index(wrap_applied, None, mod_b.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[1]
            );
            assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 5);

            // (d) Two variants of the same enum.
            assert_eq!(
                iso.visible_field_index(choice_ty, Some(0), mod_b.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[1]
            );
            assert_eq!(
                iso.visible_field_index(choice_ty, Some(1), mod_b.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[0]
            );
            assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 7);

            // (e) EvalProfile change within the same machine.
            iso.config.profile = EvalProfile::PureType;
            assert_eq!(
                iso.visible_field_index(choice_ty, Some(1), mod_b.scope(), SemOrigin::Synthetic)
                    .unwrap()
                    .visible
                    .as_ref(),
                &[0]
            );
            assert_eq!(VISIBLE_FIELD_INDEX_BUILDS.get(), 8);
        }

        // Verify failed evidence collections preserve prior ingots, never merge
        // partial new ingots, and never enter the memo.
        let mut failing_machine = CtfeMachine::new(
            &db,
            CtfeConfig {
                profile: EvalProfile::Reflect,
                step_limit: 1_000_000,
                ..CtfeConfig::default()
            },
        );
        assert!(
            failing_machine
                .record_reflected_ty(neighbor_ty, SemOrigin::Synthetic)
                .is_ok()
        );
        let prior_ingots = failing_machine.reflected_ingots.clone();
        assert!(!prior_ingots.is_empty());
        assert!(
            failing_machine
                .reflected_evidence_memo
                .contains(&neighbor_ty)
        );

        failing_machine.config.step_limit = failing_machine.steps;
        let err = failing_machine
            .record_reflected_ty(pair_ty, SemOrigin::Synthetic)
            .expect_err("expected reflection step exhaustion");
        match err {
            EvalStop::Failed(EvalFailure::Ctfe(CtfeError::LimitExceeded(cause))) => {
                assert_eq!(
                    cause.phase,
                    super::super::limits::ExhaustionPhase::ReflectionEvidence
                );
                assert_eq!(
                    cause.metric,
                    super::super::limits::ExhaustionMetric::CtfeSteps
                );
            }
            other => panic!("expected typed LimitExceeded, got {other:?}"),
        }
        assert_eq!(failing_machine.reflected_ingots, prior_ingots);
        assert!(!failing_machine.reflected_evidence_memo.contains(&pair_ty));

        failing_machine.config.step_limit = 1_000_000;
        EVIDENCE_COLLECTION_RUNS.set(0);
        assert!(
            failing_machine
                .record_reflected_ty(pair_ty, SemOrigin::Synthetic)
                .is_ok()
        );
        assert_eq!(EVIDENCE_COLLECTION_RUNS.get(), 1);
        assert!(failing_machine.reflected_evidence_memo.contains(&pair_ty));
        assert!(
            failing_machine
                .reflected_ingots
                .contains(&module.ingot(&db))
        );
        assert!(
            failing_machine
                .record_reflected_ty(pair_ty, SemOrigin::Synthetic)
                .is_ok()
        );
        assert_eq!(EVIDENCE_COLLECTION_RUNS.get(), 1);
    }

    #[test]
    fn reflect_shared_tree_has_linear_visits() {
        check_shared_tree(20);
    }

    #[test]
    fn reflect_shared_tree_depth_forty_stays_bounded() {
        check_shared_tree(40);
    }

    fn check_shared_tree(depth: usize) {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "shared.fe".into(),
            &r#"use core::reflect::{Reflect, TypeKind, TypeDesc, kind_of, type_eq, size_of, describe}
type Pair<T> = (T, T)
struct Node<L, R> {
    pub left: L,
    pub right: R,
}
fn tree(_ t: Type, _ depth: usize) -> Type {
    if depth == 0 { t } else {
        let sub = tree(t, depth - 1)
        Node<sub, sub>
    }
}
const WARM: TypeKind uses (Reflect) = kind_of(u8)
const K: TypeKind uses (Reflect) = kind_of(tree(u8, DEPTH))
const EQ: bool uses (Reflect) = type_eq(tree(u8, DEPTH), tree(u8, DEPTH))
const SIZE: usize uses (Reflect) = size_of(tree(u8, DEPTH))
fn tuple_tree(_ t: Type, _ depth: usize) -> Type {
    if depth == 0 { t } else {
        let sub = tuple_tree(t, depth - 1)
        Pair<sub>
    }
}
const DESC: TypeDesc uses (Reflect) = describe(tuple_tree(u8, DEPTH))
"#
            .replace("DEPTH", &depth.to_string()),
        );
        let (module, _) = db.top_mod(file);

        let mut constants = module
            .children_non_nested(&db)
            .filter_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(c),
                _ => None,
            });
        // Load core reflection before timing construction and reflection of the tree.
        let warm = constants.next().unwrap();
        let const_ = constants.next().unwrap();
        assert!(matches!(
            eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(warm),
                GenericSubst::none(&db),
                EvalProfile::Reflect
            ),
            EvalOutcome::Ready(_)
        ));
        REFLECTION_VISITS.set(0);
        let start = std::time::Instant::now();
        let report = eval_body_owner_const_with_evidence(
            &db,
            BodyOwner::Const(const_),
            GenericSubst::none(&db),
            EvalProfile::Reflect,
        );
        eprintln!(
            "tree depth {depth} construction and reflection took {:?}",
            start.elapsed()
        );
        let EvalOutcome::Ready(val) = report.outcome else {
            panic!("expected Ready outcome, got {:?}", report.outcome);
        };
        let type_kind_contract = crate::analysis::ty::core_contract::resolve_and_validate_enum(
            &db,
            module.scope(),
            &crate::analysis::ty::core_contract::TYPE_KIND_ENUM_SPEC,
        )
        .unwrap();
        let struct_variant = type_kind_contract.variant_index("Struct").unwrap();
        assert!(
            matches!(val.value(&db), SemConstValue::Enum {variant, ..} if *variant == struct_variant)
        );
        let visits = REFLECTION_VISITS.get();
        assert!((1..=1 + 6 * depth).contains(&visits), "{visits} visits");

        let mut evaluate = |label: &str| {
            let start = std::time::Instant::now();
            let outcome = eval_body_owner_const_with_profile(
                &db,
                BodyOwner::Const(constants.next().unwrap()),
                GenericSubst::none(&db),
                EvalProfile::Reflect,
            );
            eprintln!("{label} depth {depth} took {:?}", start.elapsed());
            outcome
        };
        for (label, expected) in [
            ("type_eq", SemConstScalar::Bool(true)),
            (
                "size_of",
                SemConstScalar::Int {
                    value: BigInt::from(1u8) << depth,
                },
            ),
        ] {
            let outcome = evaluate(label);
            let EvalOutcome::Ready(val) = outcome else {
                panic!("{label}: {outcome:?}")
            };
            assert!(
                matches!(val.value(&db), SemConstValue::Scalar { value, .. } if *value == expected)
            );
        }
        let outcome = evaluate("describe");
        let EvalOutcome::Failed(EvalFailure::Ctfe(mut error)) = outcome else {
            panic!("expected name overflow, got {outcome:?}");
        };
        while let CtfeError::CalleeError { source, .. } = error {
            error = *source;
        }
        assert!(
            matches!(error, CtfeError::InvalidOperation { ref message, .. } if message.contains("exceeds MAX_NAME_LEN (31)")),
            "{error:?}"
        );
    }

    #[test]
    fn reflect_records_defining_ingot_evidence() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "reflect_evidence.fe".into(),
            "use core::reflect::{Reflect, size_of}\n\
             struct Widget { pub x: u256 }\n\
             const W_SIZE: usize uses (Reflect) = size_of(Widget)\n",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let const_ = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(c),
                _ => None,
            })
            .expect("expected W_SIZE const item");
        let report = eval_body_owner_const_with_evidence(
            &db,
            BodyOwner::Const(const_),
            GenericSubst::none(&db),
            EvalProfile::Reflect,
        );
        let EvalOutcome::Ready(val) = report.outcome else {
            panic!("expected Ready outcome, got {:?}", report.outcome);
        };
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value },
            ..
        } = val.value(&db)
        else {
            panic!("expected integer size result");
        };
        assert_eq!(*value, BigInt::from(32));
        assert!(
            report
                .evidence
                .reflected_ingots
                .contains(&module.ingot(&db)),
            "expected defining ingot to be recorded in reflection evidence"
        );
    }

    #[test]
    fn reflect_records_sibling_projection_ingot_evidence() {
        assert_projection_ingot_evidence(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct LocalA {}
struct LocalB {}
impl Trait for LocalA { type Output = u256 }
impl Trait for LocalB { type Output = core::Option<u256> }
struct Wrapper<T: Trait> { value: T::Output }
struct Both { a: Wrapper<LocalA>, b: Wrapper<LocalB> }
const K: TypeKind uses (Reflect) = kind_of(Both)
"#,
        );
    }

    #[test]
    fn reflect_records_nested_same_adt_projection_ingot_evidence() {
        assert_projection_ingot_evidence(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct LocalB {}
impl Trait for LocalB { type Output = core::Option<u256> }
struct Wrapper<T: Trait> { pub inner: T, pub value: T::Output }
impl Trait for Wrapper<LocalB> { type Output = u256 }
const K: TypeKind uses (Reflect) = kind_of(Wrapper<Wrapper<LocalB>>)
"#,
        );
    }

    #[test]
    fn reflect_records_assoc_projection_reentrant_adt_ingot_evidence() {
        assert_projection_ingot_evidence(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct A {}
struct B {}
struct Wrapper<T: Trait> { pub value: T::Output }
impl Trait for A { type Output = Wrapper<B> }
impl Trait for B { type Output = core::Option<u256> }
const K: TypeKind uses (Reflect) = kind_of(Wrapper<A>)
"#,
        );
    }

    const PROJECTED_WRAPPERS: &str = r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct Wrapper<T: Trait> { pub value: T::Output }
struct A1 {}
struct A2 {}
struct A3 {}
struct A4 {}
struct A5 {}
struct A6 {}
struct A7 {}
struct A8 {}
struct A9 {}
impl Trait for A1 { type Output = Wrapper<A2> }
impl Trait for A2 { type Output = Wrapper<A3> }
impl Trait for A3 { type Output = Wrapper<A4> }
impl Trait for A4 { type Output = Wrapper<A5> }
impl Trait for A5 { type Output = Wrapper<A6> }
impl Trait for A6 { type Output = Wrapper<A7> }
impl Trait for A7 { type Output = Wrapper<A8> }
impl Trait for A8 { type Output = Wrapper<A9> }
impl Trait for A9 { type Output = core::Option<u256> }
"#;

    #[test]
    fn reflect_records_ninth_projected_wrapper() {
        assert_projection_ingot_evidence(&format!(
            "{PROJECTED_WRAPPERS}const K: TypeKind uses (Reflect) = kind_of(Wrapper<A1>)\n"
        ));
    }

    #[test]
    fn reflect_records_projected_wrappers_in_either_sibling_order() {
        for (first, second) in [("A1", "A5"), ("A5", "A1")] {
            assert_projection_ingot_evidence(&format!(
                "{PROJECTED_WRAPPERS}struct Outer {{ a: Wrapper<{first}>, b: Wrapper<{second}> }}\n\
                 const K: TypeKind uses (Reflect) = kind_of(Outer)\n"
            ));
        }
    }

    const GROWING_PROJECTION: &str = r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct A {}
struct B {}
struct Container<T> { pub inner: T }
struct Wrapper<T: Trait> { pub value: T::Output }
impl Trait for A { type Output = Wrapper<B> }
impl Trait for B { type Output = Wrapper<Container<A>> }
impl Trait for Container<A> { type Output = core::Option<u256> }
"#;

    #[test]
    fn reflect_records_growing_projection_through_intermediate_adt() {
        assert_projection_ingot_evidence(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct A {}
struct Container<T> { pub inner: T }
struct Wrapper<T: Trait> { pub value: T::Output }
struct Bridge<T: Trait> { pub inner: Wrapper<T> }
impl Trait for A { type Output = Bridge<Container<A>> }
impl Trait for Container<A> { type Output = core::Option<u256> }
const K: TypeKind uses (Reflect) = kind_of(Wrapper<A>)
"#,
        );
    }

    #[test]
    fn reflect_records_growing_projection_without_sibling() {
        assert_projection_ingot_evidence(&format!(
            "{GROWING_PROJECTION}const K: TypeKind uses (Reflect) = kind_of(Wrapper<A>)\n"
        ));
    }

    #[test]
    fn reflect_records_growing_projection_with_shallower_sibling() {
        assert_projection_ingot_evidence(&format!(
            "{GROWING_PROJECTION}struct Outer {{ a: Wrapper<A>, b: Wrapper<B> }}\n\
             const K: TypeKind uses (Reflect) = kind_of(Outer)\n"
        ));
    }

    #[test]
    fn discarded_computed_alias_preserves_assertion() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "discard.fe".into(),
            r#"fn checked(_ n: usize) -> Type {
    assert!(n > 0)
    u8
}
type A<const N: usize> = checked(N)
fn discard(_ n: usize) -> Type {
    let t: Type = A<n>
    u8
}
const K: Type = discard(0)
"#,
        );
        let (module, _) = db.top_mod(file);
        let owner = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(BodyOwner::Const(c)),
                _ => None,
            })
            .expect("expected K");
        let outcome = execute_resolved_const_computation(
            &db,
            identity_semantic_instance_key(&db, owner),
            vec![],
            CtfeConfig {
                profile: EvalProfile::PureType,
                ..CtfeConfig::default()
            },
            SemOrigin::Body(owner),
        );
        let EvalOutcome::Failed(EvalFailure::Ctfe(mut error)) = outcome else {
            panic!("expected assertion failure, got {outcome:?}");
        };
        while let CtfeError::CalleeError { source, .. } = error {
            error = *source;
        }
        assert!(
            matches!(error, CtfeError::AssertionFailed { .. }),
            "{error:?}"
        );
    }

    #[test]
    fn reflect_charges_repeated_fields() {
        let fields = (0..64)
            .map(|i| format!("f{i}: u8"))
            .collect::<Vec<_>>()
            .join(", ");
        let source = format!(
            "use core::reflect::{{Reflect, TypeKind, kind_of}}
             struct Wide {{ {fields} }}
             const K: TypeKind uses (Reflect) = kind_of(Wide)"
        );
        assert_reflection_budget(&source, 128, None);
        assert_reflection_budget(
            &source,
            32,
            Some(super::super::limits::ExhaustionMetric::CtfeSteps),
        );
    }

    #[test]
    fn reflect_expands_only_supplied_nominal_applications() {
        let fields = (0..64)
            .map(|i| format!("f{i}: bool"))
            .collect::<Vec<_>>()
            .join(", ");
        let source = |ty: &str| {
            format!(
                "use core::reflect::{{Reflect, TypeKind, kind_of}}
                 struct Wide<A, B> {{ {fields} }}
                 struct Hold<F: * -> *> {{}}
                 const K: TypeKind uses (Reflect) = kind_of({ty})"
            )
        };
        // One field walk fits. A second one for the prefix Wide<u8> would not.
        assert_reflection_budget(&source("Wide<u8, bool>"), 128, None);
        // A partial constructor passed as an argument still needs its own walk.
        assert_reflection_budget(
            &source("Hold<Wide<u8>>"),
            32,
            Some(super::super::limits::ExhaustionMetric::CtfeSteps),
        );
        assert_reflection_budget(&source("Hold<Wide<u8>>"), 128, None);
    }

    #[test]
    fn reflect_charges_ctfe_step_budget_on_exponential_adt_expansion() {
        assert_reflection_budget(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
struct Left<T> { pub value: T }
struct Right<T> { pub value: T }
struct D0<T> { pub a: D1<Left<T>>, pub b: D1<Right<T>> }
struct D1<T> { pub a: D2<Left<T>>, pub b: D2<Right<T>> }
struct D2<T> { pub a: D3<Left<T>>, pub b: D3<Right<T>> }
struct D3<T> { pub value: T }
const K: TypeKind uses (Reflect) = kind_of(D0<u8>)
"#,
            20,
            Some(super::super::limits::ExhaustionMetric::CtfeSteps),
        );
    }

    #[test]
    fn reflect_shared_tuples_cache_internally_guarded_leaf() {
        let tree = tuple_tree("R<u8>", 20);
        let source = format!(
            "use core::reflect::{{Reflect, TypeKind, kind_of}}
             type Pair<T> = (T, T)
             struct R<T> {{ next: R<[T; 1]> }}
             const K: TypeKind uses (Reflect) = kind_of({tree})"
        );
        assert_reflection_budget(&source, 200, None);
        assert!(REFLECTION_VISITS.get() <= 6 * 20);
    }

    #[test]
    fn reflect_charges_retries_of_externally_guarded_tuples() {
        let tree = tuple_tree("R<[T; 1]>", 8);
        let source = format!(
            "use core::reflect::{{Reflect, TypeKind, kind_of}}
             type Pair<T> = (T, T)
             struct R<T> {{ next: {tree} }}
             const K: TypeKind uses (Reflect) = kind_of(R<u8>)"
        );
        assert_reflection_budget(
            &source,
            100,
            Some(super::super::limits::ExhaustionMetric::CtfeSteps),
        );
    }

    fn tuple_tree(leaf: &str, depth: usize) -> String {
        (0..depth).fold(leaf.to_owned(), |sub, _| format!("Pair<{sub}>"))
    }

    fn assert_reflection_budget(
        source: &str,
        step_limit: usize,
        expected_metric: Option<super::super::limits::ExhaustionMetric>,
    ) {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("budget.fe".into(), source);
        let (module, _) = db.top_mod(file);
        let owner = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(BodyOwner::Const(c)),
                _ => None,
            })
            .expect("expected K");
        REFLECTION_VISITS.set(0);
        let outcome = execute_resolved_const_computation(
            &db,
            identity_semantic_instance_key(&db, owner),
            vec![],
            CtfeConfig {
                profile: EvalProfile::Reflect,
                step_limit,
                ..CtfeConfig::default()
            },
            SemOrigin::Body(owner),
        );
        assert!(
            REFLECTION_VISITS.get() > 0,
            "budget exhausted before reflection"
        );
        let Some(metric) = expected_metric else {
            assert!(matches!(outcome, EvalOutcome::Ready(_)), "{outcome:?}");
            return;
        };
        assert_reflection_limit(outcome, metric);
    }

    fn assert_reflection_limit(
        outcome: EvalOutcome<'_, impl std::fmt::Debug>,
        expected_metric: super::super::limits::ExhaustionMetric,
    ) {
        let EvalOutcome::Failed(EvalFailure::Ctfe(mut error)) = outcome else {
            panic!("expected CTFE failure, got {outcome:?}");
        };
        while let CtfeError::CalleeError { source, .. } = error {
            error = *source;
        }
        assert!(
            matches!(
                error,
                CtfeError::LimitExceeded(ref cause)
                    if cause.phase == super::super::limits::ExhaustionPhase::ReflectionEvidence
                        && cause.metric == expected_metric
                        && cause.used > cause.allowed
            ),
            "expected {expected_metric:?}, got {error:?}"
        );
    }

    #[test]
    fn reflect_records_nested_projection_after_finite_structural_growth() {
        assert_projection_ingot_evidence(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct A {}
struct Container<T> { pub inner: T }
struct Phantom<T> {}
impl Trait for A { type Output = u8 }
impl Trait for Container<A> { type Output = core::Option<u256> }
struct Wrapper<T: Trait> { value: T::Output }
struct R<T: Trait> {
    next: *Phantom<R<Container<A>>>,
    value: Wrapper<T>,
}
const K: TypeKind uses (Reflect) = kind_of(R<A>)
"#,
        );
    }

    #[test]
    fn reflect_allows_projection_free_hkt_growth() {
        assert_reflection_budget(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
struct Phantom<T> {}
struct Container<T> {}
struct R<F: * -> *, T> {
    next: *Phantom<R<F, Container<T>>>,
    value: F<T>,
}
const K: TypeKind uses (Reflect) = kind_of(R<Phantom, u8>)
"#,
            200,
            None,
        );
    }

    #[test]
    fn reflect_nested_relay_allows_projection_free_hkt_growth() {
        assert_reflection_budget(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
struct Phantom<T> {}
struct Container<T> {}
struct Relay<F: * -> *, T> { value: F<T> }
struct R<F: * -> *, T> {
    next: *Phantom<R<F, Container<T>>>,
    value: F<T>,
}
const K: TypeKind uses (Reflect) = kind_of(R<Relay<Phantom>, u8>)
"#,
            200,
            None,
        );
    }

    #[test]
    fn reflect_records_higher_kinded_projection_after_finite_structural_growth() {
        assert_projection_ingot_evidence(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct A {}
struct Container<T> { pub inner: T }
struct Phantom<T> {}
impl Trait for A { type Output = u8 }
impl Trait for Container<A> { type Output = core::Option<u256> }
struct Wrapper<T: Trait> { value: T::Output }
struct R<F: * -> *, T: Trait> {
    next: *Phantom<R<F, Container<A>>>,
    value: F<T>,
}
const K: TypeKind uses (Reflect) = kind_of(R<Wrapper, A>)
"#,
        );
    }

    #[test]
    fn reflect_nested_relay_records_higher_kinded_projection_after_finite_structural_growth() {
        assert_projection_ingot_evidence(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct A {}
struct Container<T> { pub inner: T }
struct Phantom<T> {}
impl Trait for A { type Output = u8 }
impl Trait for Container<A> { type Output = core::Option<u256> }
struct Wrapper<T: Trait> { value: T::Output }
struct Relay<F: * -> *, T> { value: F<T> }
struct R<F: * -> *, T: Trait> {
    next: *Phantom<R<F, Container<A>>>,
    value: F<T>,
}
const K: TypeKind uses (Reflect) = kind_of(R<Relay<Wrapper>, A>)
"#,
        );
    }

    #[test]
    fn reflect_limits_structural_growth_with_projected_sibling() {
        assert_reflection_budget(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct A {}
struct Container<T> { pub inner: T }
struct Phantom<T> {}
impl Trait for A { type Output = u8 }
impl<T> Trait for Container<T> { type Output = core::Option<u256> }
struct R<T: Trait> {
    next: *Phantom<R<Container<T>>>,
    value: T::Output,
}
const K: TypeKind uses (Reflect) = kind_of(R<A>)
"#,
            1_000_000,
            Some(super::super::limits::ExhaustionMetric::ReflectionDepth),
        );
    }

    #[test]
    fn reflect_limits_unbounded_projection_growth() {
        let source = r#"trait Trait { type Output }
struct Container<T> { pub inner: T }
struct Wrapper<T: Trait> { pub value: T::Output }
impl<T> Trait for Container<T> { type Output = Wrapper<Container<Container<T>>> }
"#;
        assert_projection_growth_limited(
            source,
            super::super::limits::ExhaustionMetric::ReflectionDepth,
        );
    }

    #[test]
    fn reflect_limits_mutually_recursive_projection_growth() {
        use std::fmt::Write;

        let mut source = String::from(
            r#"trait Trait { type Output }
struct Container<T> { pub inner: T }
struct Wrapper<T: Trait> { pub value: T::Output }
impl<T> Trait for Container<T> { type Output = A0<Container<Container<T>>> }
"#,
        );
        for i in 0..15 {
            writeln!(source, "struct A{i}<T: Trait> {{ next: A{}<T> }}", i + 1).unwrap();
        }
        source.push_str("struct A15<T: Trait> { next: Wrapper<T> }\n");
        REFLECTION_VISITS.set(0);
        assert_projection_growth_limited(
            &source,
            super::super::limits::ExhaustionMetric::ReflectionDepth,
        );
        // A per-definition limit would allow thousands of expansions.
        assert!(REFLECTION_VISITS.get() < 2000);
    }

    fn assert_projection_growth_limited(
        source: &str,
        expected_metric: super::super::limits::ExhaustionMetric,
    ) {
        use crate::analysis::ty::adt_def::AdtRef;

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("reflect_projection_evidence.fe".into(), source);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);

        // The compile-time-only scan exhausts its budget before this type
        // can reach kind_of as a Type value. Exercise the evidence walk directly.
        let structs = module.all_structs(&db);
        let [container, wrapper] =
            [structs[0], structs[1]].map(|item| TyId::adt(&db, AdtRef::Struct(item).as_adt(&db)));
        let ty = TyId::app(&db, wrapper, TyId::app(&db, container, TyId::u8(&db)));
        let mut machine = CtfeMachine::new(
            &db,
            CtfeConfig {
                profile: EvalProfile::Reflect,
                ..CtfeConfig::default()
            },
        );
        let (result, metrics) = super::super::limits::with_generation_metrics(|| {
            machine.record_reflected_ty(ty, SemOrigin::Synthetic)
        });
        assert!(metrics.ctfe_steps > 0, "expected charged reflection steps");
        assert!(
            matches!(
                result,
                Err(EvalStop::Failed(EvalFailure::Ctfe(
                    CtfeError::LimitExceeded(ref cause)
                ))) if cause.phase == super::super::limits::ExhaustionPhase::ReflectionEvidence
                    && cause.metric == expected_metric
                    && cause.used > cause.allowed
            ),
            "expected {expected_metric:?}, got {result:?}"
        );
    }

    #[test]
    fn reflect_long_finite_chain() {
        use std::fmt::Write;
        let mut source = String::from("use core::reflect::{Reflect, TypeKind, kind_of}\n");
        for i in 0..299 {
            writeln!(source, "struct W{i} {{ next: W{} }}", i + 1).unwrap();
        }
        source.push_str("struct W299 { value: core::Option<u8> }\nconst K: TypeKind uses (Reflect) = kind_of(W0)\n");
        assert_projection_ingot_evidence(&source);
    }

    #[test]
    fn reflect_records_fifty_projected_wrappers() {
        use std::fmt::Write;
        let mut source = String::from(
            r#"use core::reflect::{Reflect, TypeKind, kind_of}
trait Trait { type Output }
struct Wrapper<T: Trait> { pub value: T::Output }
struct A0 {}
"#,
        );
        for i in 0..49 {
            writeln!(
                source,
                "struct A{next} {{}}
impl Trait for A{i} {{ type Output = Wrapper<A{next}> }}",
                next = i + 1
            )
            .unwrap();
        }
        source.push_str(
            "impl Trait for A49 { type Output = core::Option<u256> }
const K: TypeKind uses (Reflect) = kind_of(Wrapper<A0>)
",
        );
        assert_projection_ingot_evidence(&source);
    }

    fn assert_projection_ingot_evidence(source: &str) {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("reflect_projection_evidence.fe".into(), source);
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let const_ = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(c),
                _ => None,
            })
            .expect("expected K const item");
        let report = eval_body_owner_const_with_evidence(
            &db,
            BodyOwner::Const(const_),
            GenericSubst::none(&db),
            EvalProfile::Reflect,
        );
        assert!(
            matches!(report.outcome, EvalOutcome::Ready(_)),
            "expected Ready outcome, got {:?}",
            report.outcome
        );
        assert!(
            report
                .evidence
                .reflected_ingots
                .contains(&module.ingot(&db)),
            "expected local defining ingot in reflection evidence"
        );
        assert!(
            report
                .evidence
                .reflected_ingots
                .iter()
                .any(|ingot| ingot.kind(&db) == common::ingot::IngotKind::Core),
            "expected projected type defining ingot (core) in reflection evidence"
        );
    }

    #[test]
    fn reflect_records_nested_adt_field_ingot_evidence() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "reflect_nested_evidence.fe".into(),
            "use core::reflect::{Reflect, size_of}\n\
             struct Outer { pub maybe: core::Option<u256> }\n\
             const OUTER_SIZE: usize uses (Reflect) = size_of(Outer)\n",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let const_ = module
            .children_non_nested(&db)
            .find_map(|item| match item {
                crate::hir_def::ItemKind::Const(c) => Some(c),
                _ => None,
            })
            .expect("expected OUTER_SIZE const item");
        let report = eval_body_owner_const_with_evidence(
            &db,
            BodyOwner::Const(const_),
            GenericSubst::none(&db),
            EvalProfile::Reflect,
        );
        assert!(
            matches!(report.outcome, EvalOutcome::Ready(_)),
            "expected Ready outcome, got {:?}",
            report.outcome
        );
        assert!(
            report
                .evidence
                .reflected_ingots
                .contains(&module.ingot(&db)),
            "expected Outer defining ingot in reflection evidence"
        );
        assert!(
            report
                .evidence
                .reflected_ingots
                .iter()
                .any(|ingot| ingot.kind(&db) == common::ingot::IngotKind::Core),
            "expected nested field defining ingot (core) in reflection evidence"
        );
    }

    #[test]
    fn reflect_blocks_on_open_type_param_and_pure_type_denies() {
        use crate::analysis::ty::ty_def::{Kind, TyVarSort};
        use crate::analysis::ty::unify::UnificationTable;
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "reflect_strictness.fe".into(),
            "fn anchor<T>() -> bool { true }\n",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let func = module.all_funcs(&db)[0];
        let owner = BodyOwner::Func(func, None);
        let instance = SemanticInstance::new(&db, identity_semantic_instance_key(&db, owner));
        let origin = SemOrigin::Body(owner);
        let u256_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U256)));
        let param_ty = crate::hir_def::CallableDef::Func(func).params(&db)[0];
        let mut table = UnificationTable::new(&db);
        let var_ty = table.new_var(TyVarSort::General, &Kind::Star);

        let mut reflect_machine = CtfeMachine::new(
            &db,
            CtfeConfig {
                profile: EvalProfile::Reflect,
                ..CtfeConfig::default()
            },
        );
        let param_args = [
            CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(param_ty)),
            },
            CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(u256_ty)),
            },
        ];
        assert!(matches!(
            reflect_machine.eval_reflect_intrinsic(
                ReflectIntrinsic::TypeEq,
                instance,
                TyId::bool(&db),
                &param_args,
                origin,
            ),
            Err(EvalStop::Blocked(info)) if info.demand == ConstDemandKind::Reflection
        ));
        // Delegation exposes a generic subject's shape, not its identity.
        let subject = TyId::tuple_with_elems(&db, &[param_ty, param_ty]);
        reflect_machine.derive_subject_delegation = Some((subject, func.scope()));
        let subject_args =
            [subject, TyId::tuple_with_elems(&db, &[u256_ty, u256_ty])].map(|ty| CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(ty)),
            });
        assert!(matches!(
            reflect_machine.eval_reflect_intrinsic(
                ReflectIntrinsic::TypeEq,
                instance,
                TyId::bool(&db),
                &subject_args,
                origin,
            ),
            Err(EvalStop::Blocked(info)) if info.demand == ConstDemandKind::Reflection
        ));
        reflect_machine.derive_subject_delegation = None;
        // Delegated generic derive field extraction allows impl-header params
        // occurring in the subject while keeping `type_eq` strict.
        {
            let mut wrap_db = HirAnalysisTestDb::default();
            let wrap_file = wrap_db.new_stand_alone(
                "delegated_field.fe".into(),
                "struct Wrap<T> { pub inner: T }\nfn anchor<T, U>() -> bool { true }\n",
            );
            let (wrap_mod, _) = wrap_db.top_mod(wrap_file);
            wrap_db.assert_no_diags(wrap_mod);
            let wrap_struct = wrap_mod
                .children_non_nested(&wrap_db)
                .find_map(|item| match item {
                    crate::hir_def::ItemKind::Struct(s) => Some(s),
                    _ => None,
                })
                .expect("expected Wrap");
            let wrap_fn = wrap_mod.all_funcs(&wrap_db)[0];
            let wrap_owner = BodyOwner::Func(wrap_fn, None);
            let wrap_instance = SemanticInstance::new(
                &wrap_db,
                identity_semantic_instance_key(&wrap_db, wrap_owner),
            );
            let wrap_origin = SemOrigin::Body(wrap_owner);
            let wrap_u256_ty = TyId::new(&wrap_db, TyData::TyBase(TyBase::Prim(PrimTy::U256)));
            let wrap_t_param = crate::hir_def::CallableDef::Func(wrap_fn).params(&wrap_db)[0];
            let wrap_u_param = crate::hir_def::CallableDef::Func(wrap_fn).params(&wrap_db)[1];
            let wrap_adt =
                crate::analysis::ty::adt_def::AdtRef::Struct(wrap_struct).as_adt(&wrap_db);
            let wrap_t = TyId::app(&wrap_db, TyId::adt(&wrap_db, wrap_adt), wrap_t_param);
            let wrap_u256 = TyId::app(&wrap_db, TyId::adt(&wrap_db, wrap_adt), wrap_u256_ty);
            let mut wrap_machine = CtfeMachine::new(
                &wrap_db,
                CtfeConfig {
                    profile: EvalProfile::Reflect,
                    ..CtfeConfig::default()
                },
            );
            wrap_machine.derive_subject_delegation = Some((wrap_t, wrap_fn.scope()));

            let field_handle = CtfeConstValue {
                kind: CtfeConstKind::Meta {
                    ty: TyId::u256(&wrap_db),
                    value: crate::core::meta::MetaValue::Field(crate::core::meta::FieldHandle {
                        owner: crate::core::meta::FieldOwner::Struct(wrap_t),
                        index: 0,
                    }),
                },
            };
            let extracted_by_handle = wrap_machine
                .eval_reflect_intrinsic(
                    ReflectIntrinsic::FieldTy,
                    wrap_instance,
                    TyId::u256(&wrap_db),
                    &[field_handle],
                    wrap_origin,
                )
                .expect("field_ty on delegated generic subject should succeed");
            let extracted_by_index = wrap_machine
                .eval_reflect_intrinsic(
                    ReflectIntrinsic::FieldType,
                    wrap_instance,
                    TyId::u256(&wrap_db),
                    &[
                        CtfeConstValue {
                            kind: CtfeConstKind::Type(SemTypeValue::precise(wrap_t)),
                        },
                        CtfeConstValue::int(&wrap_db, TyId::usize(&wrap_db), BigInt::from(0u8)),
                    ],
                    wrap_origin,
                )
                .expect("field_type on delegated generic subject should succeed");
            assert!(matches!(
                extracted_by_handle.kind,
                CtfeConstKind::Type(SemTypeValue { represented, .. })
                    if represented == wrap_t_param
            ));
            assert!(matches!(
                extracted_by_index.kind,
                CtfeConstKind::Type(SemTypeValue { represented, .. })
                    if represented == wrap_t_param
            ));
            // Unrelated impl-header parameter must still block.
            assert!(matches!(
                wrap_machine.validate_reflected_field_ty(
                    wrap_instance,
                    wrap_t,
                    wrap_u_param,
                    wrap_origin,
                ),
                Err(EvalStop::Blocked(info)) if info.demand == ConstDemandKind::Reflection
            ));
            // Identity comparison on the extracted param and subject must still block.
            let extracted_eq_args = [
                extracted_by_handle,
                CtfeConstValue {
                    kind: CtfeConstKind::Type(SemTypeValue::precise(wrap_u256_ty)),
                },
            ];
            assert!(matches!(
                wrap_machine.eval_reflect_intrinsic(
                    ReflectIntrinsic::TypeEq,
                    wrap_instance,
                    TyId::bool(&wrap_db),
                    &extracted_eq_args,
                    wrap_origin,
                ),
                Err(EvalStop::Blocked(info)) if info.demand == ConstDemandKind::Reflection
            ));
            let wrap_eq_args = [wrap_t, wrap_u256].map(|ty| CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(ty)),
            });
            assert!(matches!(
                wrap_machine.eval_reflect_intrinsic(
                    ReflectIntrinsic::TypeEq,
                    wrap_instance,
                    TyId::bool(&wrap_db),
                    &wrap_eq_args,
                    wrap_origin,
                ),
                Err(EvalStop::Blocked(info)) if info.demand == ConstDemandKind::Reflection
            ));
        }
        let var_args = [
            CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(var_ty)),
            },
            CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(u256_ty)),
            },
        ];
        assert!(matches!(
            reflect_machine.eval_reflect_intrinsic(
                ReflectIntrinsic::TypeEq,
                instance,
                TyId::bool(&db),
                &var_args,
                origin,
            ),
            Err(EvalStop::Blocked(info)) if info.demand == ConstDemandKind::Reflection
        ));

        let mut pure_machine = CtfeMachine::new(&db, CtfeConfig::default());
        let concrete_args = [
            CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(u256_ty)),
            },
            CtfeConstValue {
                kind: CtfeConstKind::Type(SemTypeValue::precise(u256_ty)),
            },
        ];
        assert!(matches!(
            pure_machine.eval_reflect_intrinsic(
                ReflectIntrinsic::TypeEq,
                instance,
                TyId::bool(&db),
                &concrete_args,
                origin,
            ),
            Err(EvalStop::Failed(EvalFailure::Ctfe(
                CtfeError::CapabilityDenied {
                    required: EvalProfile::Reflect,
                    ..
                }
            )))
        ));
    }

    #[test]
    fn eval_type_eval_reflect_defers_on_plain_ty_var() {
        use crate::analysis::ty::normalize::eval_type_eval;
        use crate::analysis::ty::ty_def::{Kind, TyVarSort, TypeEvalArg, TypeEvalData, TypeEvalId};
        use crate::analysis::ty::unify::UnificationTable;
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "reflect_tyvar_gate.fe".into(),
            "fn id_ty(_ t: Type) -> Type { t }\n",
        );
        let (module, _) = db.top_mod(file);
        db.assert_no_diags(module);
        let func = module.all_funcs(&db)[0];
        let mut table = UnificationTable::new(&db);
        let var_ty = table.new_var(TyVarSort::General, &Kind::Star);
        let data = TypeEvalData::Call {
            callee: crate::hir_def::CallableDef::Func(func),
            generic_args: Vec::new(),
            args: vec![TypeEvalArg::Type(var_ty)],
        };
        let assumptions = PredicateListId::empty_list(&db);
        let scope = func.scope();
        let pure_eval = TypeEvalId::new(&db, data.clone(), Kind::Star, EvalProfile::PureType);
        assert_eq!(
            eval_type_eval(&db, pure_eval, scope, assumptions),
            Some(var_ty)
        );
        let reflect_eval = TypeEvalId::new(&db, data, Kind::Star, EvalProfile::Reflect);
        assert_eq!(eval_type_eval(&db, reflect_eval, scope, assumptions), None);
    }
}
