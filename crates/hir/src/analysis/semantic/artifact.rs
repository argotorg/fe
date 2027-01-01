//! Evaluation and validation of public constant byte artifacts `(usize, [u8; N])`.

use common::diagnostics::CompleteDiagnostic;
use num_traits::ToPrimitive;

use crate::{
    analysis::{
        diagnostics::SpannedHirAnalysisDb,
        name_resolution::{PathRes, resolve_path},
        semantic::{
            SemConstId, SemConstScalar, SemConstValue, SemanticInstance,
            access::trust::{check_ctfe_owner_trust, check_inference_trust},
            ctfe::{EvalOutcome, eval_const_instance_with_trust_root},
            root_semantic_instance_key,
        },
        ty::{
            const_check::requested_eval_profile_for_owner,
            const_ty::const_eval_failure_diagnostic,
            normalize::normalize_ty,
            trait_resolution::PredicateListId,
            ty_check::BodyOwner,
            ty_def::{PrimTy, TyBase, TyData, TyId},
        },
    },
    hir_def::{IdentId, PathId, TopLevelMod, Visibility, scope_graph::ScopeId},
};

/// Immutable validated byte payload extracted from a public constant root,
/// paired with the root CTFE budget step count (nested `const` references use
/// isolated budgets by default and are not summed here).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ConstArtifact {
    pub bytes: Vec<u8>,
    pub eval_steps: usize,
}

/// Failure produced while resolving, trusting, evaluating, or decoding a
/// constant artifact root.
#[derive(Clone, Debug)]
pub enum ConstArtifactError {
    Diagnostic(Box<CompleteDiagnostic>),
    Message(String),
}

impl std::fmt::Display for ConstArtifactError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Diagnostic(diag) => f.write_str(&diag.message),
            Self::Message(msg) => f.write_str(msg),
        }
    }
}

/// Resolves a `pub const` root path in `top_mod`, evaluates it under its own
/// declared profile with `top_mod.ingot(db)` as trust root, and validates the
/// resulting `(usize, [u8; N])` prefix slice.
///
/// `root_path` uses `::`-separated identifier segments relative to `top_mod`
/// (path qualifiers such as `ingot` and `super` are not accepted). Every
/// intermediate module segment along a multi-segment path and the final
/// constant item must be `pub`.
pub fn evaluate_const_artifact_root<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    root_path: &str,
) -> Result<ConstArtifact, ConstArtifactError> {
    let (path, prefixes) = build_root_path(db, root_path)?;
    let scope = top_mod.scope();
    let assumptions = PredicateListId::empty_list(db);
    for (prefix_str, prefix_path) in &prefixes {
        let prefix_res =
            resolve_path(db, *prefix_path, scope, assumptions, false).map_err(|err| {
                ConstArtifactError::Message(format!(
                    "artifact root `{root_path}` module `{prefix_str}` could not be resolved: {:?}",
                    err.kind
                ))
            })?;
        match prefix_res {
            PathRes::Mod(ScopeId::Item(item)) if item.vis(db) == Visibility::Public => {}
            PathRes::Mod(ScopeId::Item(_)) => {
                return Err(ConstArtifactError::Message(format!(
                    "artifact root `{root_path}` traverses non-public module `{prefix_str}`"
                )));
            }
            PathRes::Mod(_) => {}
            _ => {
                return Err(ConstArtifactError::Message(format!(
                    "artifact root `{root_path}` prefix `{prefix_str}` does not name a module"
                )));
            }
        }
    }
    let resolved = resolve_path(db, path, scope, assumptions, true).map_err(|err| {
        ConstArtifactError::Message(format!(
            "artifact root `{root_path}` could not be resolved: {:?}",
            err.kind
        ))
    })?;
    let PathRes::Const(const_, _) = resolved else {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` does not name a `const` item"
        )));
    };
    if const_.vis(db) != Visibility::Public {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` must be `pub const`"
        )));
    }
    if const_.body(db).to_opt().is_none() {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` has no body"
        )));
    }

    let owner = BodyOwner::Const(const_);
    let trust_root = top_mod.ingot(db);
    check_ctfe_owner_trust(db, trust_root, owner).map_err(ConstArtifactError::Message)?;
    check_inference_trust(db, trust_root, owner).map_err(ConstArtifactError::Message)?;

    let key = root_semantic_instance_key(db, owner).map_err(|err| {
        ConstArtifactError::Message(format!(
            "artifact root `{root_path}` is not a valid closed constant root: {err:?}"
        ))
    })?;
    let profile = requested_eval_profile_for_owner(db, owner);
    let (report, eval_steps) = eval_const_instance_with_trust_root(
        db,
        SemanticInstance::new(db, key),
        profile,
        trust_root,
    );
    let value = match report.outcome {
        EvalOutcome::Ready(value) => value,
        EvalOutcome::Blocked(info) => {
            return Err(ConstArtifactError::Message(format!(
                "artifact root `{root_path}` depends on an unresolved compile-time value: {:?}",
                info.first_dependency
            )));
        }
        EvalOutcome::Failed(failure) => {
            if let Some(diag) = const_eval_failure_diagnostic(db, owner, failure, None) {
                return Err(ConstArtifactError::Diagnostic(Box::new(diag)));
            }
            return Err(ConstArtifactError::Message(format!(
                "artifact root `{root_path}` failed compile-time evaluation"
            )));
        }
    };
    decode_artifact_tuple(db, top_mod, root_path, value, eval_steps)
}

fn validate_root_segment(segment: &str, root_path: &str) -> Result<(), ConstArtifactError> {
    if matches!(segment, "ingot" | "super") {
        return Err(ConstArtifactError::Message(format!(
            "artifact root path `{root_path}` must be a root-relative identifier path without `{segment}`"
        )));
    }
    if !parser::lexer::is_identifier(segment) {
        return Err(ConstArtifactError::Message(format!(
            "invalid identifier `{segment}` in artifact root path `{root_path}`"
        )));
    }
    Ok(())
}

/// Parses `root_path` into a `PathId` and its intermediate module prefixes.
/// Accepts only `::`-separated Fe identifiers relative to the ingot root.
fn build_root_path<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    root_path: &str,
) -> Result<(PathId<'db>, Vec<(String, PathId<'db>)>), ConstArtifactError> {
    if root_path.is_empty() {
        return Err(ConstArtifactError::Message(
            "artifact root path must not be empty".to_string(),
        ));
    }
    let segments: Vec<&str> = root_path.split("::").collect();
    let Some((&first, rest)) = segments.split_first() else {
        return Err(ConstArtifactError::Message(
            "artifact root path must not be empty".to_string(),
        ));
    };
    validate_root_segment(first, root_path)?;
    let mut path = PathId::from_ident(db, IdentId::new(db, first.to_string()));
    let mut prefixes = Vec::with_capacity(rest.len());
    let mut prefix_str = first.to_string();
    for &segment in rest {
        validate_root_segment(segment, root_path)?;
        prefixes.push((prefix_str.clone(), path));
        prefix_str.push_str("::");
        prefix_str.push_str(segment);
        path = path.push_str(db, segment);
    }
    Ok((path, prefixes))
}

fn decode_artifact_tuple<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    root_path: &str,
    value: SemConstId<'db>,
    eval_steps: usize,
) -> Result<ConstArtifact, ConstArtifactError> {
    let SemConstValue::Tuple { elems, .. } = value.value(db) else {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` must evaluate to `(usize, [u8; N])`"
        )));
    };
    let [len_const, buf_const] = elems.as_ref() else {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` must evaluate to `(usize, [u8; N])`"
        )));
    };

    let scope = top_mod.scope();
    let assumptions = PredicateListId::empty_list(db);

    let (len_ty, len_bigint) = match len_const.value(db) {
        SemConstValue::Scalar {
            ty,
            value: SemConstScalar::Int { value },
        } => (*ty, value),
        _ => {
            return Err(ConstArtifactError::Message(format!(
                "artifact root `{root_path}` length element must be a `usize` integer"
            )));
        }
    };
    let norm_len_ty = normalize_ty(db, len_ty, scope, assumptions);
    if !matches!(
        norm_len_ty.data(db),
        TyData::TyBase(TyBase::Prim(PrimTy::Usize))
    ) {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` length element must have type `usize`, found `{}`",
            norm_len_ty.pretty_print(db)
        )));
    }
    let len = len_bigint.to_usize().ok_or_else(|| {
        ConstArtifactError::Message(format!(
            "artifact root `{root_path}` length `{len_bigint}` does not fit in `usize`"
        ))
    })?;

    let (buf_ty, raw) = match buf_const.value(db) {
        SemConstValue::Scalar {
            ty,
            value: SemConstScalar::Bytes(bytes),
        } => (*ty, bytes.clone()),
        SemConstValue::Array { ty, elems } => {
            let mut bytes = Vec::with_capacity(elems.len());
            for elem in elems.iter() {
                match elem.value(db) {
                    SemConstValue::Scalar {
                        value: SemConstScalar::Int { value },
                        ..
                    } => {
                        let byte = value.to_u8().ok_or_else(|| {
                            ConstArtifactError::Message(format!(
                                "artifact root `{root_path}` buffer element `{value}` is out of `u8` range"
                            ))
                        })?;
                        bytes.push(byte);
                    }
                    _ => {
                        return Err(ConstArtifactError::Message(format!(
                            "artifact root `{root_path}` buffer must contain `u8` elements"
                        )));
                    }
                }
            }
            (*ty, bytes)
        }
        _ => {
            return Err(ConstArtifactError::Message(format!(
                "artifact root `{root_path}` buffer element must be `[u8; N]`"
            )));
        }
    };

    let norm_buf_ty = normalize_ty(db, buf_ty, scope, assumptions);
    let Some(cap) = norm_buf_ty.array_len(db) else {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` buffer element must have type `[u8; N]`, found `{}`",
            norm_buf_ty.pretty_print(db)
        )));
    };
    let (_, args) = norm_buf_ty.decompose_ty_app(db);
    let Some(&elem_ty) = args.first() else {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` buffer element must have type `[u8; N]`"
        )));
    };
    let elem_ty = normalize_ty(db, elem_ty, scope, assumptions);
    if elem_ty != TyId::u8(db) {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` buffer element type must be `u8`, found `{}`",
            elem_ty.pretty_print(db)
        )));
    }
    if raw.len() != cap {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` buffer length mismatch: expected {cap} bytes, got {}",
            raw.len()
        )));
    }
    if len > cap {
        return Err(ConstArtifactError::Message(format!(
            "artifact root `{root_path}` length {len} exceeds buffer capacity {cap}"
        )));
    }

    Ok(ConstArtifact {
        bytes: raw[..len].to_vec(),
        eval_steps,
    })
}
