// Diagnostics and CTFE stops are returned on the slow path; salsa's 8-byte ids
// put them just past clippy's 128-byte `Err` threshold.
#![allow(clippy::result_large_err)]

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
            SemConstScalar, SemConstValue, SemOrigin, SemanticBody, SemanticConstRef, UnaryOp,
            VariantIndex, array_const, bool_const, bytes_const, consts::instantiate_const_template,
            enum_const, execute_scalar_cast, execute_source_int_binary, execute_source_int_unary,
            int_const, int_in_range, int_ty_shape, normalize_int_to_shape, runtime_size_bytes,
            sem_const_eq, sem_const_from_ty, sem_const_ty, struct_const, tuple_const, unit_const,
            wrapping_pow,
        },
        ty::{
            const_check::const_effects_supported,
            const_ty::{ConstTyData, ConstTyId},
            corelib::{
                AbortIntrinsic, CtfeExternIntrinsic, NumericExternIntrinsic, OverflowArithmetic,
                concrete_usize, ctfe_extern_intrinsic_kind,
            },
            evidence::EvidenceList,
            normalize::normalize_ty,
            provider::AddressSpace,
            ty_check::{
                BodyOwner, EffectParamSite, LocalBinding, ParamSite, infer_body,
                inference_met_lowering_cycle,
            },
            ty_def::{ConstAbort, InvalidCause, TyData, TyId},
        },
    },
    core::semantic::storage_slot_span,
    hir_def::{ArithBinOp, CompBinOp},
    projection::{IndexSource, Projection},
};

use super::{
    outcome::{EvalResult, EvalStop, FoldAttempt, FoldMissReason},
    request::VerifiedConstValueId,
    service::force_const_term_value_with_steps,
};

/// The refusal of `core::meta::construct` when `FieldInit::init` gives no
/// expression for a field.
const EMPTY_FIELD_INITIALIZER: &str =
    "construct requires an expression for every field; FieldInit::init returned an empty fragment";

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct CtfeConfig {
    pub step_limit: usize,
    pub recursion_limit: usize,
}

impl Default for CtfeConfig {
    fn default() -> Self {
        Self {
            step_limit: 1_000_000,
            recursion_limit: 64,
        }
    }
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
    InvalidBorrow {
        origin: SemOrigin<'db>,
    },
    InvalidProviderUse {
        origin: SemOrigin<'db>,
    },
    NonConstCall {
        origin: SemOrigin<'db>,
    },
    InvalidBody {
        origin: SemOrigin<'db>,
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
#[salsa::tracked(returns(clone), cycle_initial=eval_const_instance_cycle_initial)]
pub fn eval_const_instance<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    let mut machine = CtfeMachine::new(db, CtfeConfig::default());
    machine
        .eval_root(
            instance,
            Vec::new(),
            SemOrigin::Body(instance.key(db).owner(db)),
        )
        .into()
}

fn eval_const_instance_cycle_initial<'db>(
    db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    instance: SemanticInstance<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::RecursiveConst {
        origin: SemOrigin::Body(instance.key(db).owner(db)),
    }))
}

#[salsa::tracked(returns(clone), cycle_initial=eval_const_ref_cycle_initial)]
pub fn eval_const_ref<'db>(
    db: &'db dyn HirAnalysisDb,
    cref: SemanticConstRef<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    let mut machine = CtfeMachine::new(db, CtfeConfig::default());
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

#[salsa::tracked(returns(clone), cycle_initial=eval_body_owner_const_cycle_initial)]
pub fn eval_body_owner_const<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    eval_const_instance(db, const_body_instance(db, owner, subst))
}

/// The instance that `eval_body_owner_const` evaluates for `owner` with
/// `subst`.
pub fn const_body_instance<'db>(
    db: &'db dyn HirAnalysisDb,
    owner: BodyOwner<'db>,
    subst: GenericSubst<'db>,
) -> SemanticInstance<'db> {
    let key = SemanticInstanceKey::of(
        db,
        owner,
        subst,
        crate::analysis::semantic::EffectProviderSubst::empty(db),
        ImplEnv::empty(db, owner.scope()),
        EvidenceList::none(db),
    );
    SemanticInstance::new(db, key)
}

fn eval_body_owner_const_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    owner: BodyOwner<'db>,
    _subst: GenericSubst<'db>,
) -> EvalOutcome<'db, SemConstId<'db>> {
    EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::RecursiveConst {
        origin: SemOrigin::Body(owner),
    }))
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

pub(super) fn attempt_optional_const_fold<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &SemanticBody<'db>,
    result_ty: TyId<'db>,
    expr: &SExpr<'db>,
    locals: &[Option<SemConstId<'db>>],
    origin: SemOrigin<'db>,
) -> FoldAttempt<'db> {
    let mut machine = CtfeMachine::new(db, CtfeConfig::default());
    match machine.eval_expr_with_locals(body, result_ty, expr.clone(), locals, origin) {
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
    }
}

struct CtfeMachine<'db, 'body> {
    db: &'db dyn HirAnalysisDb,
    config: CtfeConfig,
    steps: usize,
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
}

struct CtfeFrame<'db, 'body> {
    body: &'body SemanticBody<'db>,
    locals: Vec<CtfeSlot<'db>>,
    current: usize,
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

    fn concrete(db: &'db dyn HirAnalysisDb, value: VerifiedConstValueId<'db>) -> Self {
        let kind = match value.value().value(db) {
            SemConstValue::Unit => CtfeConstKind::Unit,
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
            | SemConstValue::ItemCode { .. }
            | SemConstValue::Meta { .. }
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
            SemConstValue::ItemCode { .. } | SemConstValue::Meta { .. } => {
                CtfeConstKind::Interned(value)
            }
            SemConstValue::Unit => CtfeConstKind::Unit,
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
        }
    }

    fn ty(&self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        match &self.kind {
            CtfeConstKind::Interned(value) => sem_const_ty(db, value.value()),
            CtfeConstKind::Unit => TyId::unit(db),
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
        | SemConstValue::Scalar { .. }
        | SemConstValue::ItemCode { .. }
        | SemConstValue::Meta { .. } => None,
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
    /// The refusal for a reflection that needs ground types when the field type
    /// is not one. A projection through an implementation that a written
    /// header only declares is not ground because the implementation's
    /// members, and so the projection's value, are produced by generation.
    fn ground_types_message(
        &self,
        reflection: &str,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        field_ty: TyId<'db>,
    ) -> String {
        let mut message = format!("{reflection} requires concrete ground types");
        if let Some(projection) =
            crate::analysis::ty::trait_def::declared_only_projection(self.db, scope, field_ty)
        {
            message.push_str(&format!(
                "; the field type contains `{}`, an associated type of an implementation that is only declared by a written header, so its value is produced by generation and unknown while a provider runs",
                projection.pretty_print(self.db)
            ));
        }
        message
    }

    fn new(db: &'db dyn HirAnalysisDb, config: CtfeConfig) -> Self {
        Self {
            db,
            config,
            steps: 0,
            instance_cache: FxHashMap::default(),
            frames: Vec::new(),
            opened_session: None,
            const_results: FxHashMap::default(),
            const_stack: Vec::new(),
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
        let value = if let BodyOwner::Func(func, _) = instance.key(self.db).owner(self.db)
            && func.is_extern(self.db)
        {
            if !func.is_const(self.db) {
                return Err(CtfeError::NonConstCall { origin }.into());
            }
            let body = instance
                .admitted_body(self.db)
                .map_err(|_| CtfeError::InvalidBody { origin })?;
            self.frames.push(CtfeFrame::new(body, Vec::new()));
            let frame_idx = self.frames.len() - 1;
            let result = (|| -> EvalResult<'db, _> {
                let args = self.value_args(args, origin)?;
                self.eval_extern_const_fn(
                    frame_idx,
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
            self.eval_instance(instance, args, Vec::new(), origin)?
        };
        let CtfeValue::Value(value) = value else {
            return Err(CtfeError::InvalidBorrow { origin }.into());
        };
        let value = value.materialize(self.db);
        if sem_const_dependency(self.db, value).is_some() {
            return Err(EvalStop::Failed(EvalFailure::Invariant {
                origin,
                message: "CTFE completed with a symbolic machine value".into(),
            }));
        }
        Ok(value)
    }

    fn load_sem_const(
        &mut self,
        value: SemConstId<'db>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeValue<'db>> {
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
            Ok(CtfeValue::Value(value)) => Ok(value.materialize(self.db)),
            Ok(CtfeValue::Ref(_)) => Err(CtfeError::InvalidBorrow { origin }.into()),
            Err(stop) => Err(stop),
        };
        self.frames.pop();
        result
    }

    /// Evaluates a const-item reference in this machine, pushing a frame for
    /// the referenced instance instead of re-entering the salsa eval
    /// queries. The const stack makes recursive definitions a detected
    /// error (with the reference site as the origin) rather than a salsa
    /// dependency cycle, and results are memoized per machine so shared
    /// sub-consts are evaluated once.
    fn eval_const_ref_value(
        &mut self,
        cref: SemanticConstRef<'db>,
    ) -> EvalResult<'db, SemConstId<'db>> {
        let key = cref.instance(self.db);
        if let Some(result) = self.const_results.get(&key) {
            return result.clone();
        }
        let origin = cref.origin(self.db);
        if self.const_stack.contains(&key) {
            return Err(CtfeError::RecursiveConst { origin }.into());
        }

        self.const_stack.push(key);
        let result = self
            .eval_instance(
                SemanticInstance::new(self.db, key),
                Vec::new(),
                Vec::new(),
                origin,
            )
            .and_then(|value| match value {
                CtfeValue::Value(value) => {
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
            });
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
        let body = self.const_evaluable_body(instance, origin)?;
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
            BodyOwner::Const(_)
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::InheritedConst { .. }
            | BodyOwner::ContractInit { .. }
            | BodyOwner::ContractRecvArm { .. }
            | BodyOwner::Closure { .. } => Vec::new(),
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
                    ..
                } if matches!(
                    instance.key(self.db).owner(self.db),
                    BodyOwner::Func(owner, owner_mode) if owner == func && owner_mode == mode
                ) =>
                {
                    Some((idx as u32, *local))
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
            let Some(local) = effect_locals.remove(&idx) else {
                return Err(effect_arity_mismatch());
            };
            if !matches!(value, CtfeValue::Value(_)) {
                return Err(CtfeError::InvalidBorrow { origin }.into());
            }
            locals[local.index()] = CtfeSlot::Init(value);
        }
        let frame_idx = self.frames.len();
        self.frames.push(CtfeFrame::new(body, locals));
        let result = self.run_frame(frame_idx).and_then(|value| {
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

    fn const_evaluable_body(
        &self,
        instance: SemanticInstance<'db>,
        origin: SemOrigin<'db>,
    ) -> Result<&'body SemanticBody<'db>, CtfeError<'db>> {
        match instance.key(self.db).owner(self.db) {
            BodyOwner::Func(func, _) if !func.is_const(self.db) => {
                Err(CtfeError::NonConstCall { origin })
            }
            BodyOwner::Func(func, mode) if !const_effects_supported(self.db, func, mode) => {
                Err(CtfeError::NotConstEvaluable { origin })
            }
            BodyOwner::ContractInit { .. }
            | BodyOwner::ContractRecvArm { .. }
            | BodyOwner::Closure { .. } => Err(CtfeError::NotConstEvaluable { origin }),
            owner @ (BodyOwner::Func(_, _)
            | BodyOwner::Const(_)
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::InheritedConst { .. }) => {
                if inference_met_lowering_cycle(self.db, infer_body(self.db, owner)) {
                    return Err(CtfeError::InvalidBody { origin });
                }
                // An instance that reaches the instance limits recurses
                // without end, as evaluation past its own limit does.
                instance
                    .admitted_body(self.db)
                    .map_err(|error| match error {
                        SemanticBodyAdmissionError::InstanceLimit(_) => {
                            CtfeError::RecursionLimitExceeded { origin }
                        }
                        _ => CtfeError::InvalidBody { origin },
                    })
            }
        }
    }

    fn run_frame(&mut self, frame_idx: usize) -> EvalResult<'db, CtfeValue<'db>> {
        loop {
            let block = self.frames[frame_idx].body.blocks[self.frames[frame_idx].current].clone();
            for stmt in block.stmts {
                self.bump(stmt.origin)?;
                self.exec_stmt(frame_idx, stmt)?;
            }
            let term_origin = block.terminator.origin;
            self.bump(term_origin)?;
            match block.terminator.kind {
                STerminatorKind::Goto(bb) => self.frames[frame_idx].current = bb.index(),
                STerminatorKind::Branch {
                    cond,
                    then_bb,
                    else_bb,
                } => {
                    let cond = self.load_value(frame_idx, cond, term_origin)?;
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
                    let value = self.load_value(frame_idx, value, term_origin)?;
                    let tag = self.load_enum_variant(&value, term_origin)?;
                    self.frames[frame_idx].current = cases
                        .iter()
                        .find(|(variant, _)| *variant == tag)
                        .map_or_else(|| default.map_or(0, |bb| bb.index()), |(_, bb)| bb.index());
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
                    return Ok(self.read_operand(frame_idx, value, term_origin)?);
                }
                STerminatorKind::Return(None) => {
                    return Ok(CtfeValue::Value(CtfeConstValue::unit()));
                }
                STerminatorKind::Yield { value, resume } => {
                    let value = self.read_operand(frame_idx, value, term_origin)?;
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
                    if arg.required_mut
                        || arg
                            .provider
                            .is_some_and(|space| space != AddressSpace::Memory)
                        || arg.provider_target_ty.is_some()
                    {
                        return Err(CtfeError::NotConstEvaluable { origin }.into());
                    }
                    // An immutable provider reads the same as a copy of the
                    // value in its place.
                    let place = self.resolve_place(frame_idx, &arg.place, origin)?;
                    let r#ref = CtfeRef {
                        frame: place.frame,
                        root: place.root,
                        path: place.path.into_boxed_slice(),
                    };
                    let value = CtfeValue::Value(self.load_ref_value(&r#ref, origin)?);
                    effects.push((arg.binding_idx, value));
                }
                let args = self
                    .eval_args(frame_idx, &args, origin)?
                    .into_iter()
                    .collect::<Vec<_>>();
                // The implementation of this trait call is selected by each
                // instance, and this evaluation runs over generic parameters:
                // it waits, and does not run the trait's declaration or
                // default body, which an implementation may replace.
                if let Some(self_ty) = callee.pending_selection {
                    return Err(EvalStop::Blocked(BlockedInfo::new(
                        ConstDemandKind::CallableSelection,
                        ConstDependency::Type(self_ty),
                        origin,
                    )));
                }
                let instance = self.instance_for_key(callee.key);
                if !effect_args.is_empty() {
                    let BodyOwner::Func(func, mode) = instance.key(self.db).owner(self.db) else {
                        return Err(CtfeError::NotConstEvaluable { origin }.into());
                    };
                    if !const_effects_supported(self.db, func, mode) {
                        return Err(CtfeError::NotConstEvaluable { origin }.into());
                    }
                }
                if let BodyOwner::Func(func, _) = instance.key(self.db).owner(self.db)
                    && func.is_extern(self.db)
                {
                    if !func.is_const(self.db) {
                        return Err(CtfeError::NonConstCall { origin }.into());
                    }
                    let value_args = self.value_args(args, origin)?;
                    return self
                        .eval_extern_const_fn(
                            frame_idx,
                            instance,
                            func,
                            result_ty,
                            &value_args,
                            origin,
                        )
                        .map(CtfeValue::Value);
                }
                if let BodyOwner::Func(func, _) = instance.key(self.db).owner(self.db)
                    && !func.is_const(self.db)
                {
                    return Err(CtfeError::NonConstCall { origin }.into());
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
            SExpr::ItemQuote { expression, holes } => {
                let values = self.eval_value_args(frame_idx, &holes, origin)?;
                let values = values
                    .iter()
                    .map(|value| value.materialize(self.db))
                    .collect();
                let key = self.frames[frame_idx].body.owner.key(self.db);
                let kind = crate::core::meta::code_kind_from_ty(self.db, result_ty)
                    .unwrap_or(common::generation::FrozenCodeKind::Item);
                let code = crate::core::meta::ItemCode::for_quote_with_kind(
                    self.db, kind, key, expression, values,
                )
                .map_err(|message| CtfeError::InvalidOperation {
                    origin,
                    message: message.into(),
                })?;
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::ItemCode {
                        ty: result_ty,
                        code,
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeValue::concrete(self.db, verified))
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
            SExpr::ArrayRepeat { ty, value } => {
                let CtfeValue::Value(value) = self.read_operand(frame_idx, value, origin)? else {
                    return Err(CtfeError::InvalidBorrow { origin }.into());
                };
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
        frame_idx: usize,
        instance: SemanticInstance<'db>,
        func: crate::hir_def::Func<'db>,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        let value = match ctfe_extern_intrinsic_kind(self.db, func) {
            Some(
                kind @ (CtfeExternIntrinsic::MetaFieldCount
                | CtfeExternIntrinsic::MetaVariantCount
                | CtfeExternIntrinsic::MetaVariant
                | CtfeExternIntrinsic::MetaTypeIs
                | CtfeExternIntrinsic::MetaField
                | CtfeExternIntrinsic::MetaFieldType
                | CtfeExternIntrinsic::MetaFieldTypes
                | CtfeExternIntrinsic::MetaTypeRef
                | CtfeExternIntrinsic::MetaFieldIsIndexed
                | CtfeExternIntrinsic::MetaBinders
                | CtfeExternIntrinsic::MetaBinderAt
                | CtfeExternIntrinsic::MetaConstruct
                | CtfeExternIntrinsic::MetaForEachField
                | CtfeExternIntrinsic::MetaQueryField
                | CtfeExternIntrinsic::MetaEmpty),
            ) => {
                return self.eval_meta_extern_intrinsic(
                    frame_idx, instance, kind, result_ty, args, origin,
                );
            }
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
            None => Err(CtfeError::NotConstEvaluable { origin }),
        };
        Ok(value?)
    }

    fn eval_meta_extern_intrinsic(
        &mut self,
        _frame_idx: usize,
        instance: SemanticInstance<'db>,
        kind: CtfeExternIntrinsic,
        result_ty: TyId<'db>,
        args: &[CtfeConstValue<'db>],
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        match kind {
            CtfeExternIntrinsic::MetaFieldCount => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Record(input),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "field_count requires a compiler-issued Record".into(),
                    }
                    .into());
                };
                Ok(CtfeConstValue::int(
                    self.db,
                    result_ty,
                    BigInt::from(input.field_count(self.db).map_err(|_| {
                        CtfeError::InvalidOperation {
                            origin,
                            message:
                                "field_count requires a struct; a whole enum has no selected payload"
                                    .into(),
                        }
                    })?),
                ))
            }
            CtfeExternIntrinsic::MetaVariantCount => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Record(input),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "variant_count requires a compiler-issued Record".into(),
                    }
                    .into());
                };
                let count =
                    input
                        .variant_count(self.db)
                        .map_err(|_| CtfeError::InvalidOperation {
                            origin,
                            message: "variant_count requires a whole authored enum".into(),
                        })?;
                Ok(CtfeConstValue::int(self.db, result_ty, BigInt::from(count)))
            }
            CtfeExternIntrinsic::MetaVariant => {
                let [arg, index] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Record(input),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "variant requires a compiler-issued Record".into(),
                    }
                    .into());
                };
                let index = self
                    .expect_int(index.clone(), origin)?
                    .to_usize()
                    .ok_or(CtfeError::OutOfBounds { origin })?;
                let selected = input
                    .variant(self.db, index)
                    .map_err(|_| CtfeError::OutOfBounds { origin })?;
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::Meta {
                        ty: result_ty,
                        value: crate::core::meta::MetaValue::Record(selected),
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaField => {
                let [arg, index] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Record(input),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "field requires a compiler-issued Record".into(),
                    }
                    .into());
                };
                let index = self
                    .expect_int(index.clone(), origin)?
                    .to_usize()
                    .ok_or(CtfeError::OutOfBounds { origin })?;
                let field = input.field(self.db, index).map_err(|cause| match cause {
                    crate::core::meta::RecordInputError::WholeEnumHasNoFields => {
                        CtfeError::InvalidOperation {
                            origin,
                            message:
                                "field requires a struct; a whole enum has no selected payload"
                                    .into(),
                        }
                    }
                    _ => CtfeError::OutOfBounds { origin },
                })?;
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::Meta {
                        ty: result_ty,
                        value: crate::core::meta::MetaValue::Field(field),
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaTypeRef => {
                let [ty] = instance.key(self.db).subst(self.db).generic_args(self.db) else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                if !args.is_empty() {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                }
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::Meta {
                        ty: result_ty,
                        value: crate::core::meta::MetaValue::TypeRef {
                            ty: *ty,
                            scope: instance.key(self.db).owner(self.db).scope(),
                        },
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaFieldType => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Field(field),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "field_type requires a compiler-issued Field".into(),
                    }
                    .into());
                };
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::Meta {
                        ty: result_ty,
                        value: crate::core::meta::MetaValue::FieldType(*field),
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaFieldTypes => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Record(record),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "field_types requires a compiler-issued Record".into(),
                    }
                    .into());
                };
                let ty =
                    record
                        .field_type_tree(self.db)
                        .map_err(|_| CtfeError::InvalidOperation {
                            origin,
                            message: "field_types requires a struct or a selected enum payload"
                                .into(),
                        })?;
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::Meta {
                        ty: result_ty,
                        value: crate::core::meta::MetaValue::FieldTypes {
                            ty,
                            record: *record,
                        },
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaFieldIsIndexed => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Field(field),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "field_is_indexed requires a compiler-issued Field".into(),
                    }
                    .into());
                };
                Ok(CtfeConstValue::bool(field.is_event_indexed(self.db)))
            }
            CtfeExternIntrinsic::MetaBinders => {
                let [arg, group] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Record(input),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "binders requires a compiler-issued Record".into(),
                    }
                    .into());
                };
                let group = self
                    .expect_int(group.clone(), origin)?
                    .to_usize()
                    .ok_or(CtfeError::OutOfBounds { origin })?;
                let code = crate::core::meta::ItemCode::variant_binders(*input, group);
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::ItemCode {
                        ty: result_ty,
                        code,
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaBinderAt => {
                let [pattern, field] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let pattern = pattern.materialize(self.db);
                let SemConstValue::ItemCode { code, .. } = pattern.value(self.db) else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "binder_at requires a compiler-issued binder pattern".into(),
                    }
                    .into());
                };
                let crate::core::meta::CodeData::VariantBinders { record, group } = code.data()
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "binder_at requires a compiler-issued binder pattern".into(),
                    }
                    .into());
                };
                let field_val = field.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Field(field_ref),
                    ..
                } = field_val.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "binder_at requires a compiler-issued Field".into(),
                    }
                    .into());
                };
                if field_ref.record() != *record {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "`.at` field belongs to another owner or variant".into(),
                    }
                    .into());
                }
                let code = crate::core::meta::ItemCode::variant_binder_field(
                    *record,
                    *group,
                    field_ref.index(),
                );
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::ItemCode {
                        ty: result_ty,
                        code,
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaTypeIs => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::FieldType(field),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "type_is requires a compiler-issued FieldType".into(),
                    }
                    .into());
                };
                let key = instance.key(self.db);
                let [target_ty] = key.subst(self.db).generic_args(self.db) else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                if !matches!(
                    target_ty.data(self.db),
                    crate::analysis::ty::ty_def::TyData::TyBase(
                        crate::analysis::ty::ty_def::TyBase::Prim(
                            crate::analysis::ty::ty_def::PrimTy::Bool
                                | crate::analysis::ty::ty_def::PrimTy::U64
                                | crate::analysis::ty::ty_def::PrimTy::U256
                        )
                    )
                ) {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "type_is supports only bool, u64, and u256 candidates".into(),
                    }
                    .into());
                }
                let field_ty = field.ty(self.db);
                if field_ty.has_invalid(self.db)
                    || target_ty.has_invalid(self.db)
                    || !crate::analysis::ty::const_ty::ty_is_fully_ground(self.db, field_ty)
                    || !crate::analysis::ty::const_ty::ty_is_fully_ground(self.db, *target_ty)
                {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: self.ground_types_message(
                            "type_is",
                            field.record().scope(),
                            field_ty,
                        ),
                    }
                    .into());
                }
                Ok(CtfeConstValue::bool(field_ty == *target_ty))
            }
            CtfeExternIntrinsic::MetaQueryField => {
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::FieldType(field),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "query_field requires a compiler-issued FieldType".into(),
                    }
                    .into());
                };
                let key = instance.key(self.db);
                let [family, query_result] = key.subst(self.db).generic_args(self.db) else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let field_ty = field.ty(self.db);
                if field_ty.has_invalid(self.db)
                    || family.has_invalid(self.db)
                    || query_result.has_invalid(self.db)
                    || !crate::analysis::ty::const_ty::ty_is_fully_ground(self.db, field_ty)
                    || !crate::analysis::ty::const_ty::ty_is_fully_ground(self.db, *family)
                    || !crate::analysis::ty::const_ty::ty_is_fully_ground(self.db, *query_result)
                {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: self.ground_types_message(
                            "query_field",
                            field.record().scope(),
                            field_ty,
                        ),
                    }
                    .into());
                }
                let applied = TyId::app(self.db, *family, field_ty);
                if applied.has_invalid(self.db)
                    || !crate::analysis::ty::const_ty::ty_is_fully_ground(self.db, applied)
                {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "query_field requires concrete ground types".into(),
                    }
                    .into());
                }
                let scope = field.record().scope();
                let field_query_trait = crate::analysis::ty::corelib::resolve_core_trait(
                    self.db,
                    scope,
                    &["meta", "FieldQuery"],
                )
                .ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: "missing core::meta::FieldQuery trait".into(),
                })?;
                let callee = self.checked_reflection_callee(
                    scope,
                    field_query_trait,
                    vec![applied, *query_result],
                    "evaluate",
                    "query_field",
                    origin,
                )?;
                self.eval_reflection_callee(callee, vec![], origin)
            }
            CtfeExternIntrinsic::MetaConstruct | CtfeExternIntrinsic::MetaForEachField => {
                use crate::core::meta::RecordFieldOutput;
                let output = match kind {
                    CtfeExternIntrinsic::MetaConstruct => RecordFieldOutput::Value,
                    _ => RecordFieldOutput::Statements,
                };
                let operation = output.operation();
                let empty_initializer = || {
                    if output == RecordFieldOutput::Value {
                        EMPTY_FIELD_INITIALIZER.into()
                    } else {
                        "for_each_field requires an expression for every field; FieldInit::init returned an empty fragment".into()
                    }
                };
                let [arg] = args else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                let value = arg.materialize(self.db);
                let SemConstValue::Meta {
                    value: crate::core::meta::MetaValue::Record(input),
                    ..
                } = value.value(self.db)
                else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: format!("{operation} requires a compiler-issued Record"),
                    }
                    .into());
                };
                let count = input
                    .field_count(self.db)
                    .map_err(|_| CtfeError::InvalidOperation {
                        origin,
                        message: format!(
                            "{operation} requires a struct or a selected variant; a whole enum has no fields"
                        ),
                    })?;
                let [step] = instance.key(self.db).subst(self.db).generic_args(self.db) else {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                };
                if step.has_invalid(self.db)
                    || !crate::analysis::ty::const_ty::ty_is_fully_ground(self.db, *step)
                {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: format!("{operation} requires a concrete ground FieldInit type"),
                    }
                    .into());
                }
                let scope = input.scope();
                let field_init_trait = crate::analysis::ty::corelib::resolve_core_trait(
                    self.db,
                    scope,
                    &["meta", "FieldInit"],
                )
                .ok_or_else(|| CtfeError::InvalidOperation {
                    origin,
                    message: "missing core::meta::FieldInit trait".into(),
                })?;
                let callee = self.checked_reflection_callee(
                    scope,
                    field_init_trait,
                    vec![*step],
                    "init",
                    operation,
                    origin,
                )?;
                let Some(field_ty) = crate::analysis::ty::corelib::resolve_lib_type_path(
                    self.db,
                    scope,
                    "core::meta::Field",
                ) else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "missing core::meta::Field type".into(),
                    }
                    .into());
                };
                let mut inits = Vec::with_capacity(count);
                for index in 0..count {
                    let field = input
                        .field(self.db, index)
                        .map_err(|_| CtfeError::OutOfBounds { origin })?;
                    let field_value = SemConstId::new(
                        self.db,
                        SemConstValue::Meta {
                            ty: field_ty,
                            value: crate::core::meta::MetaValue::Field(field),
                        },
                    );
                    let verified =
                        VerifiedConstValueId::from_complete_execution(self.db, field_value)
                            .map_err(|message| CtfeError::InvalidOperation {
                                origin,
                                message: message.into(),
                            })?;
                    let field_value = CtfeConstValue::concrete(self.db, verified);
                    let index_value =
                        CtfeConstValue::int(self.db, TyId::usize(self.db), BigInt::from(index));
                    let result = self
                        .eval_reflection_callee(
                            callee,
                            vec![CtfeValue::Value(field_value), CtfeValue::Value(index_value)],
                            origin,
                        )?
                        .materialize(self.db);
                    let SemConstValue::ItemCode { code, .. } = result.value(self.db) else {
                        return Err(CtfeError::InvalidOperation {
                            origin,
                            message: empty_initializer(),
                        }
                        .into());
                    };
                    // Defensive: no source program reaches this. `Code<Expr>` comes from
                    // `quote`, `construct` and `for_each_field`, and `empty` takes only `Seed` kinds.
                    if code.kind() != common::generation::FrozenCodeKind::Expr
                        || matches!(code.data(), crate::core::meta::CodeData::Empty { .. })
                    {
                        return Err(CtfeError::InvalidOperation {
                            origin,
                            message: empty_initializer(),
                        }
                        .into());
                    }
                    inits.push(result);
                }
                let code = crate::core::meta::ItemCode::record_fields(
                    *input,
                    inits.into_boxed_slice(),
                    output,
                );
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::ItemCode {
                        ty: result_ty,
                        code,
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            CtfeExternIntrinsic::MetaEmpty => {
                if !args.is_empty() {
                    return Err(CtfeError::NotConstEvaluable { origin }.into());
                }
                let Some(kind) = crate::core::meta::code_kind_from_ty(self.db, result_ty) else {
                    return Err(CtfeError::InvalidOperation {
                        origin,
                        message: "empty requires a valid Code<K> return type".into(),
                    }
                    .into());
                };
                let code = crate::core::meta::ItemCode::empty(kind);
                let value = SemConstId::new(
                    self.db,
                    SemConstValue::ItemCode {
                        ty: result_ty,
                        code,
                    },
                );
                let verified = VerifiedConstValueId::from_complete_execution(self.db, value)
                    .map_err(|message| CtfeError::InvalidOperation {
                        origin,
                        message: message.into(),
                    })?;
                Ok(CtfeConstValue::concrete(self.db, verified))
            }
            _ => unreachable!(),
        }
    }

    /// The instance of `method` of `reflection_trait`, applied to
    /// `trait_args`, that a reflection primitive calls. The primitive resolves
    /// the trait itself, with its path written out. The instance is resolved
    /// in `scope` among ordinary implementations only, as a `with` choice
    /// never reaches it. The callee must be a const function, and its body and
    /// the bodies of everything it reaches must check and pass the access
    /// analysis, so a primitive grants no authority its callee lacks.
    fn checked_reflection_callee(
        &mut self,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        reflection_trait: crate::hir_def::Trait<'db>,
        trait_args: Vec<TyId<'db>>,
        method: &str,
        primitive: &str,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, SemanticInstance<'db>> {
        let trait_name = reflection_trait
            .name(self.db)
            .to_opt()
            .map(|name| name.data(self.db).to_string())
            .unwrap_or_default();
        let assumptions =
            crate::analysis::ty::trait_resolution::PredicateListId::empty_list(self.db);
        let goal = crate::analysis::ty::trait_def::TraitInstId::new_simple(
            self.db,
            reflection_trait,
            trait_args,
        );
        let method_ident = crate::hir_def::IdentId::new(self.db, method.to_string());
        let method_func = reflection_trait
            .method_defs(self.db)
            .get(&method_ident)
            .copied()
            .ok_or_else(|| CtfeError::InvalidOperation {
                origin,
                message: format!("{primitive} requires a {trait_name}::{method} declaration"),
            })?;
        let callee_key = crate::analysis::semantic::generated_callee_key(
            self.db,
            scope,
            assumptions,
            None,
            method_func,
            Some(goal),
            &[],
        )
        .map_err(|_| CtfeError::InvalidOperation {
            origin,
            message: format!(
                "{primitive} requires a satisfied {trait_name}::{method} implementation"
            ),
        })?;
        let BodyOwner::Func(callee_func, _) = callee_key.owner(self.db) else {
            return Err(CtfeError::InvalidOperation {
                origin,
                message: format!("{primitive} requires a function body"),
            }
            .into());
        };
        if !callee_func.is_const(self.db) {
            return Err(CtfeError::NonConstCall { origin }.into());
        }
        let callee_instance = self.instance_for_key(callee_key);
        let mut pending_access = vec![callee_key];
        let mut seen_access = rustc_hash::FxHashSet::default();
        while let Some(check_key) = pending_access.pop() {
            if !seen_access.insert(check_key) {
                continue;
            }
            if let BodyOwner::Func(f, _) = check_key.owner(self.db)
                && crate::analysis::ty::ty_check::check_func_body(self.db, f)
                    .0
                    .iter()
                    .any(|diagnostic| diagnostic.severity() == common::diagnostics::Severity::Error)
            {
                return Err(CtfeError::InvalidBody { origin }.into());
            }
            let check_inst = self.instance_for_key(check_key);
            if !matches!(
                crate::analysis::semantic::access::semantic_access_check_query(self.db, check_inst),
                crate::analysis::semantic::access::SemanticAccessCheckResult::Ok { .. }
            ) {
                return Err(CtfeError::InvalidBody { origin }.into());
            }
            if let Ok(admitted) = check_inst.admitted_body(self.db) {
                for callee in admitted.callees() {
                    pending_access.push(callee.key);
                }
                // A constant that the body reads is not a callee, but
                // evaluating it runs its initializer, so it is checked
                // like a function that the body calls.
                pending_access.extend(check_inst.implicit_dependencies(self.db));
            }
        }
        Ok(callee_instance)
    }

    /// Run a callee that `checked_reflection_callee` returned, with its
    /// failures reported as the failure of the primitive that called it.
    fn eval_reflection_callee(
        &mut self,
        callee: SemanticInstance<'db>,
        args: Vec<CtfeValue<'db>>,
        origin: SemOrigin<'db>,
    ) -> EvalResult<'db, CtfeConstValue<'db>> {
        let eval_res = match self.eval_instance(callee, args, vec![], origin) {
            Ok(value) => value,
            Err(EvalStop::Blocked(mut info)) => {
                info.trace.push(callee.key(self.db));
                return Err(EvalStop::Blocked(info));
            }
            Err(EvalStop::Failed(EvalFailure::Ctfe(err))) => {
                return Err(CtfeError::CalleeError {
                    origin,
                    callee,
                    source: Box::new(err),
                }
                .into());
            }
            Err(stop) => return Err(stop),
        };
        let CtfeValue::Value(result) = eval_res else {
            return Err(CtfeError::InvalidBorrow { origin }.into());
        };
        Ok(result)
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
                RuntimeSizeError::InvalidType(InvalidCause::ConstEvalDivisionByZero { .. }) => {
                    CtfeError::DivisionByZero { origin }
                }
                RuntimeSizeError::InvalidType(InvalidCause::ConstEvalArithmeticOverflow {
                    ..
                }) => CtfeError::ArithmeticOverflow { origin },
                RuntimeSizeError::InvalidType(InvalidCause::ConstEvalNegativeExponent {
                    ..
                }) => CtfeError::NegativeExponent { origin },
                RuntimeSizeError::InvalidType(cause) => CtfeError::InvalidOperation {
                    origin,
                    message: cause.pretty_print(self.db),
                },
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
        self.read_slot(frame_idx, operand.value, operand.sem_origin(origin))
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
                Projection::Entry(..) => {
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
}
