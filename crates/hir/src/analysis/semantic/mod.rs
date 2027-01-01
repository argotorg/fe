pub mod access;
pub mod artifact;
pub mod capability;
pub mod consts;
pub mod ctfe;
pub mod definite_assignment;
pub mod diagnostics;
pub mod instance;
pub mod ir;
pub mod lower;
pub mod normalized;
mod verify;

pub use crate::analysis::ty::const_ty::const_eval_failure_diagnostic;
pub use access::*;
pub use artifact::{ConstArtifact, ConstArtifactError, evaluate_const_artifact_root};
pub use consts::*;
pub use ctfe::*;
pub use definite_assignment::contract_init_assigned_fields;
pub use diagnostics::{
    BlockedSemanticBody, SemanticDiagnostic, SemanticDiagnosticId, SemanticDiagnosticKind,
    SemanticDiagnosticLabel, SemanticDiagnosticSpan, SemanticNormalizationFailure,
};
pub(crate) use instance::{CallSiteProviderRefinement, RefinedInput};
pub use instance::{
    EffectProviderSubst, GeneratedCallError, GenericSubst, ImplEnv, InstantiatedEffectEnv,
    RootSemanticInstanceError, SemanticEffectEnvInstantiationError, SemanticInstance,
    SemanticInstanceKey, TypedBodyTemplate, contract_init_decode_key, core_method_callee_key,
    generated_callee_key, identity_semantic_instance_key, instantiate_typed_body,
    instantiated_effect_env, panic_payload_revert_key, recv_arm_decode_args_key,
    recv_arm_field_decoders, recv_arm_host_ty, recv_arm_return_value_key,
    resolved_provider_binding_for_instance_effect, root_semantic_instance_key,
    trait_method_callee_key, typed_body_template, validate_instantiated_effect_env_key,
};
pub(crate) use instance::{
    provisional_provider_binding_for_instance_effect, provisional_provider_idx_for_requirement,
    semantic_instance_base_assumptions_for_key,
};
pub use ir::*;
pub use lower::{
    effect_param_site, effect_param_site_with_db, lower_to_smir, owner_effect_bindings,
    same_owner_effect_binding,
};
pub use normalized::*;
pub use verify::{SemanticVerifyError, verify_semantic_body};
