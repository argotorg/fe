pub mod access;
mod admission;
mod ir;
pub mod layout_plan;
mod normalize;
mod verify;

pub use admission::{
    AdmittedSemanticBodyId, RuntimeBodyCorrespondence, RuntimeNormalizedArtifacts,
    SemanticBodyAdmission, normalize_runtime_semantic_body, normalize_semantic_body,
    runtime_semantic_body_admission, semantic_body_admission,
};
pub(crate) use admission::{normalize_semantic_body_provisional, prune_to_executable_flow};
pub use ir::*;
pub use layout_plan::*;
pub use normalize::{NormalizeError, NormalizedArtifacts, normalize_raw_body};
pub use verify::{NormalizedBodyVerifyError, verify_normalized_body};
