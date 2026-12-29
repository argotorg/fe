mod canonicalize;
mod limits;
mod machine;
mod outcome;
mod primitive;
mod request;
mod service;

pub use crate::analysis::ty::const_check::EvalProfile;
pub use canonicalize::canonicalize_semantic_consts;
pub(crate) use canonicalize::{
    canonicalize_semantic_const_refs, canonicalize_semantic_consts_for_runtime,
};
#[cfg(any(test, feature = "testutils"))]
pub use limits::with_generation_budgets;
pub use limits::{
    DEFAULT_MAX_CODE_DEPTH, DEFAULT_MAX_CODE_NODES, DEFAULT_MAX_CODE_STRING_BYTES,
    DEFAULT_MAX_TYPE_DEPTH, ExhaustionCause, ExhaustionMetric, ExhaustionPhase, GenerationBudgets,
    GenerationMetrics, current_generation_budgets, with_generation_metrics,
};
pub(crate) use limits::{
    maybe_trace_request, record_code_check, record_frozen_lowering, record_type_visit,
};
pub use machine::{
    CtfeConfig, CtfeError, eval_body_owner_const, eval_body_owner_const_with_args,
    eval_body_owner_const_with_evidence, eval_body_owner_const_with_profile, eval_const_instance,
    eval_const_instance_with_evidence, eval_const_instance_with_profile, eval_const_ref,
};
pub(crate) use machine::{eval_const_ref_with_evidence, eval_derive_hook, eval_generate_hook};
pub use outcome::{
    BlockedInfo, ConstDemandKind, ConstDependency, EvalEvidence, EvalFailure, EvalOutcome,
    EvalReport, FoldAttempt, FoldMissReason,
};
pub(crate) use primitive::{
    PrimitiveFault, execute_scalar_cast, execute_source_int_binary, execute_source_int_unary,
    int_in_range, wrapping_pow,
};
pub use request::{
    ConstComputationId, ConstDesc, ConstEntry, ConstRepr, ConstUsePolicy, VerifiedConstValueId,
};
pub use service::{
    const_computation_for_instance, describe_const_computation, force_const_computation,
    force_const_description, specialize_const_computation, specialize_const_description,
};

pub(crate) use service::{
    describe_const_computation_with_observations, force_const_description_with_observations,
    force_const_term_value_with_observations,
};
