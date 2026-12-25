// Diagnostics and CTFE stops are returned on the slow path; salsa's 8-byte ids
// put them just past clippy's 128-byte `Err` threshold.
#![allow(clippy::result_large_err)]

use cranelift_entity::EntityRef;
use rustc_hash::FxHashMap;
use salsa::SalsaValue;

use crate::analysis::{
    HirAnalysisDb,
    semantic::{
        BlockedSemanticBody, ExecutableBlock, ExecutableControlFlow, SStmtKind, SemOrigin,
        SemanticBody, SemanticDiagnostic, SemanticDiagnosticId, SemanticInstance,
        SemanticLocalRole, SemanticNormalizationFailure,
        ctfe::{canonicalize_semantic_const_refs, canonicalize_semantic_consts_for_runtime},
        diagnostics::{
            SemanticDiagnosticKind, SemanticDiagnosticSpan, normalized_body_error_to_diag,
            normalized_body_verify_error_to_diag, normalized_layout_plan_verify_error_to_diag,
            smir_lowering_admission_diag,
        },
        instance::{LayoutDemandBody, SemanticBodyAdmissionError},
        semantic_executable_control_flow, semantic_instance_base_assumptions_for_key,
    },
    ty::trait_resolution::PredicateListId,
};

use super::{
    NBlock, NBlockId, NLayoutLocals, NLayoutPlan, NStatementId, NSuccessor, NTerminator,
    NTerminatorKind, NValueDefinition, NValueId, NormalizedArtifacts, NormalizedBody,
    normalize_raw_body, verify_normalized_body, verify_normalized_layout_plan,
};

#[salsa::interned]
#[derive(Debug)]
pub struct AdmittedSemanticBodyId<'db> {
    pub body: NormalizedBody<'db>,
    pub layout_plan: NLayoutPlan<'db>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum SemanticBodyAdmission<'db> {
    Ready(AdmittedSemanticBodyId<'db>),
    Blocked(BlockedSemanticBody<'db>),
    Rejected(SemanticDiagnosticId<'db>),
    InternalFailure(SemanticDiagnosticId<'db>),
}

impl<'db> SemanticBodyAdmission<'db> {
    /// The admitted body, or why there is none.
    fn ready(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> Result<AdmittedSemanticBodyId<'db>, SemanticNormalizationFailure<'db>> {
        match self {
            Self::Ready(admitted) => Ok(admitted),
            Self::Blocked(blocked) => Err(SemanticNormalizationFailure::Blocked(blocked)),
            Self::Rejected(diag) => Err(SemanticNormalizationFailure::Rejected(
                diag.diag(db).clone(),
            )),
            Self::InternalFailure(diag) => Err(SemanticNormalizationFailure::InternalFailure(
                diag.diag(db).clone(),
            )),
        }
    }
}

/// The body runtime lowering consumes: the checked body's raw statements
/// normalized with constant-evaluable operations folded, then cut to the
/// control flow the borrow check proved executable.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RuntimeNormalizedArtifacts<'db> {
    pub body: NormalizedBody<'db>,
    /// The folded body's plan, without the backings of the values whose
    /// statements the cut removes.
    pub layout_plan: NLayoutPlan<'db>,
    /// The homes of the folded body's values, assigned before the cut: the
    /// values of the statements it removes keep theirs.
    pub layout_locals: NLayoutLocals<'db>,
    /// What the cut keeps, by the checked body's blocks and raw statements.
    pub executable: &'db ExecutableControlFlow,
    pub correspondence: RuntimeBodyCorrespondence,
}

/// How a runtime body's blocks and statements correspond to the checked
/// body's. Both normalize the same raw body, which keeps its blocks; the
/// cut keeps each block at its index.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RuntimeBodyCorrespondence {
    /// The block the cut appends after the checked body's blocks, which the
    /// edges it removes enter. Every other block is the checked body's block
    /// of the same index.
    pub trap: Option<NBlockId>,
    /// Each runtime statement that names a raw statement, in body order,
    /// with the checked statement that names the same one. A statement
    /// normalization introduced names none and corresponds to none.
    pub statements: Vec<(NStatementId, NStatementId)>,
}

/// The verified operation-preserving body. Const references are resolved, but
/// no operation is folded: borrow checking and definite assignment see every
/// move, borrow, read, and call, whether or not its operands are constant.
pub fn semantic_body_admission<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> SemanticBodyAdmission<'db> {
    admitted_semantic_body_query(db, instance)
}

pub fn normalize_semantic_body<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Result<NormalizedArtifacts<'db>, SemanticNormalizationFailure<'db>> {
    artifacts_from_admission(db, semantic_body_admission(db, instance))
}

/// The admission of the folded body: the checked one's, with
/// constant-evaluable operations folded. The runtime body is this body cut
/// by [`normalize_runtime_semantic_body`], which keeps each statement's id.
pub fn runtime_semantic_body_admission<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> SemanticBodyAdmission<'db> {
    runtime_admitted_semantic_body_query(db, instance)
}

pub(crate) fn prune_to_executable_flow(
    body: &mut NormalizedBody<'_>,
    executable: &ExecutableControlFlow,
) -> Option<NBlockId> {
    assert_eq!(
        executable.0.len(),
        body.blocks.len(),
        "executable control flow must cover the normalized body"
    );
    let trap = NBlockId::new(body.blocks.len());
    let mut trapped = false;
    for (block, executable_block) in body.blocks.iter_mut().zip(&executable.0) {
        match executable_block {
            ExecutableBlock::Unreachable => {
                block.params = Box::default();
                block.statements.clear();
                block.terminator.kind = NTerminatorKind::Unreachable;
            }
            ExecutableBlock::Diverges(call) => {
                let end = block
                    .statements
                    .iter()
                    .position(|statement| statement.source == Some(*call))
                    .expect("a diverging call survives normalization");
                block.statements.truncate(end + 1);
                block.terminator.kind = NTerminatorKind::Unreachable;
            }
            ExecutableBlock::TrapsAfter(anchor) => {
                let keep = anchor.map_or(0, |anchor| {
                    block
                        .statements
                        .iter()
                        .position(|statement| statement.source == Some(anchor))
                        .expect("a trap's anchor survives normalization")
                        + 1
                });
                block.statements.truncate(keep);
                block.terminator.kind = NTerminatorKind::Unreachable;
            }
            ExecutableBlock::Continues(feasible) => {
                for (successor, feasible) in block
                    .terminator
                    .kind
                    .successors_mut()
                    .into_iter()
                    .zip(feasible)
                {
                    if !feasible
                        || matches!(
                            executable.0[successor.block.index()],
                            ExecutableBlock::Unreachable
                        )
                    {
                        *successor = NSuccessor {
                            block: trap,
                            args: Box::default(),
                        };
                        trapped = true;
                    }
                }
            }
        }
    }
    if trapped {
        body.blocks.push(NBlock {
            params: Box::default(),
            statements: Vec::new(),
            terminator: NTerminator {
                origin: SemOrigin::Synthetic,
                kind: NTerminatorKind::Unreachable,
            },
            unroll_hint: None,
        });
    }
    trapped.then_some(trap)
}

/// The body runtime lowering consumes, with what relates it to the checked
/// body; ownership is checked on [`normalize_semantic_body`] instead.
pub fn normalize_runtime_semantic_body<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Result<RuntimeNormalizedArtifacts<'db>, SemanticNormalizationFailure<'db>> {
    let NormalizedArtifacts {
        mut body,
        mut layout_plan,
    } = artifacts_from_admission(db, runtime_admitted_semantic_body_query(db, instance))?;
    let checked = semantic_body_admission(db, instance).ready(db)?;
    let layout_locals = NLayoutLocals::new(db, &body, &layout_plan, instance.body(db));

    // Runtime code is the control flow the borrow check proved executable,
    // so representation choices and the summary's return contract agree on
    // which paths run. Code after a diverging call, unreachable blocks, and
    // infeasible edges become unreachable.
    let executable = semantic_executable_control_flow(db, instance)
        .expect("an admitted body has executable control flow");
    let trap = prune_to_executable_flow(&mut body, executable);
    let defined = |value: NValueId| match body.values[value.index()].definition {
        NValueDefinition::EntryParam { .. } => true,
        NValueDefinition::BlockParam { block, index } => {
            (index as usize) < body.blocks[block.index()].params.len()
        }
        NValueDefinition::Statement { block, statement } => {
            (statement as usize) < body.blocks[block.index()].statements.len()
        }
    };
    layout_plan
        .use_backings
        .retain(|backing| defined(backing.value));

    // Admission verifies that each raw statement has exactly one statement
    // naming it in each normalization.
    let checked_statements: FxHashMap<_, _> = checked
        .body(db)
        .blocks
        .iter()
        .flat_map(|block| &block.statements)
        .filter_map(|statement| Some((statement.source?, statement.id)))
        .collect();
    let statements = body
        .blocks
        .iter()
        .flat_map(|block| &block.statements)
        .filter_map(|statement| Some((statement.id, checked_statements[&statement.source?])))
        .collect();
    Ok(RuntimeNormalizedArtifacts {
        body,
        layout_plan,
        layout_locals,
        executable,
        correspondence: RuntimeBodyCorrespondence { trap, statements },
    })
}

pub(crate) fn normalize_semantic_body_provisional<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Result<NormalizedArtifacts<'db>, SemanticNormalizationFailure<'db>> {
    artifacts_from_admission(db, provisional_admitted_semantic_body_query(db, instance))
}

fn artifacts_from_admission<'db>(
    db: &'db dyn HirAnalysisDb,
    admission: SemanticBodyAdmission<'db>,
) -> Result<NormalizedArtifacts<'db>, SemanticNormalizationFailure<'db>> {
    let admitted = admission.ready(db)?;
    Ok(NormalizedArtifacts {
        body: admitted.body(db).clone(),
        layout_plan: admitted.layout_plan(db).clone(),
    })
}

#[salsa::tracked(returns(clone), cycle_initial=admission_cycle_initial)]
fn admitted_semantic_body_query<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> SemanticBodyAdmission<'db> {
    let raw = match instance.admitted_body(db) {
        Ok(body) => body,
        Err(error) => return admission_failure(db, instance, error),
    };
    if let Some(diag) = instance.concrete_layout_diagnostic(db, LayoutDemandBody::Admitted) {
        return SemanticBodyAdmission::Rejected(diag);
    }
    let raw = canonicalize_semantic_const_refs(db, instance, raw);
    normalize_and_verify(db, instance, &raw, instance.assumptions(db))
}

// Canonicalization evaluates the constants a body names, and evaluating one
// can run the body being admitted, as a constant whose value calls a const fn
// that names the constant does. Evaluation fails on this blocked body until the
// fixpoint replaces it. A computed blocked admission always has causes, so no
// fixpoint converges to this value.
fn admission_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    instance: SemanticInstance<'db>,
) -> SemanticBodyAdmission<'db> {
    SemanticBodyAdmission::Blocked(BlockedSemanticBody {
        instance,
        causes: Box::new([]),
    })
}

#[salsa::tracked(returns(clone))]
fn runtime_admitted_semantic_body_query<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> SemanticBodyAdmission<'db> {
    let raw = match instance.admitted_body(db) {
        Ok(body) => body,
        Err(error) => return admission_failure(db, instance, error),
    };
    // Folding evaluates values of the body's types, so they must be valid.
    if let Some(diag) = instance.concrete_layout_diagnostic(db, LayoutDemandBody::Admitted) {
        return SemanticBodyAdmission::Rejected(diag);
    }
    let folded = canonicalize_semantic_consts_for_runtime(db, instance, raw);
    if folded == canonicalize_semantic_const_refs(db, instance, raw) {
        return admitted_semantic_body_query(db, instance);
    }
    normalize_and_verify(db, instance, &folded, instance.assumptions(db))
}

#[salsa::tracked(returns(clone))]
fn provisional_admitted_semantic_body_query<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> SemanticBodyAdmission<'db> {
    let raw = match instance.admitted_provisional_body(db) {
        Ok(body) => body,
        Err(error) => return admission_failure(db, instance, error),
    };
    if let Some(diag) = instance.concrete_layout_diagnostic(db, LayoutDemandBody::Provisional) {
        return SemanticBodyAdmission::Rejected(diag);
    }
    let raw = canonicalize_semantic_const_refs(db, instance, raw);
    normalize_and_verify(
        db,
        instance,
        &raw,
        semantic_instance_base_assumptions_for_key(db, instance.key(db)),
    )
}

fn normalize_and_verify<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    raw: &SemanticBody<'db>,
    assumptions: PredicateListId<'db>,
) -> SemanticBodyAdmission<'db> {
    if let Some(diag) = state_only_memory_value(db, instance, raw) {
        return SemanticBodyAdmission::Rejected(diag);
    }
    match normalize_raw_body(db, instance, raw, assumptions) {
        Ok(artifacts) => {
            if let Err(error) = verify_normalized_body(db, &artifacts.body) {
                return internal_failure(
                    db,
                    normalized_body_verify_error_to_diag(db, instance, error),
                );
            }
            if let Err(error) =
                verify_normalized_layout_plan(db, &artifacts.body, raw, &artifacts.layout_plan)
            {
                return internal_failure(
                    db,
                    normalized_layout_plan_verify_error_to_diag(db, instance, error),
                );
            }
            SemanticBodyAdmission::Ready(AdmittedSemanticBodyId::new(
                db,
                artifacts.body,
                artifacts.layout_plan,
            ))
        }
        Err(error) => internal_failure(db, normalized_body_error_to_diag(db, instance, error)),
    }
}

/// A memory value in `raw` whose type is state-only in `instance`. A state-only
/// type lives only at places in storage or transient storage: a template may
/// hold its type parameters as memory values, and an instance whose arguments
/// make one of those state-only would hold it in memory. The locals the
/// boundary initializes, parameters and effects, name the caller's values,
/// which the caller made and is checked for.
fn state_only_memory_value<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    raw: &SemanticBody<'db>,
) -> Option<SemanticDiagnosticId<'db>> {
    let (idx, ty, part) = raw.locals.iter().enumerate().find_map(|(idx, local)| {
        if !matches!(local.role, SemanticLocalRole::DirectValue { .. })
            || raw.entry_locals.iter().any(|entry| entry.index() == idx)
        {
            return None;
        }
        let ty = instance.normalized_ty(db, local.ty);
        Some((idx, ty, ty.pinned_part(db)?))
    })?;
    let origin = raw
        .blocks
        .iter()
        .flat_map(|block| &block.stmts)
        .find_map(|stmt| match stmt.kind {
            SStmtKind::Assign { dst, .. } if dst.index() == idx => Some(stmt.origin),
            _ => None,
        })
        .unwrap_or(SemOrigin::Body(raw.template_owner));
    Some(SemanticDiagnosticId::new(
        db,
        SemanticDiagnostic::new(
            instance,
            SemanticDiagnosticKind::InvalidConcreteType,
            format!(
                "here `{}` is a value in memory, but it holds `{}`, which is pinned to a state space",
                ty.pretty_print(db),
                part.pretty_print(db)
            ),
            SemanticDiagnosticSpan::Origin {
                owner: instance.key(db).owner(db),
                origin,
            },
        ),
    ))
}

fn admission_failure<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    error: SemanticBodyAdmissionError<'db>,
) -> SemanticBodyAdmission<'db> {
    match error {
        // Type checking leaves a faulting specialized extent to concrete
        // demand, so an expression it invalidates has no upstream report.
        SemanticBodyAdmissionError::PendingDependency(_) => {
            SemanticBodyAdmission::Blocked(BlockedSemanticBody {
                instance,
                causes: Box::new([]),
            })
        }
        SemanticBodyAdmissionError::BlockedByUpstreamDiagnostics(causes) => instance
            .concrete_layout_diagnostic(db, LayoutDemandBody::Expressions)
            .map_or(
                SemanticBodyAdmission::Blocked(BlockedSemanticBody { instance, causes }),
                SemanticBodyAdmission::Rejected,
            ),
        SemanticBodyAdmissionError::IncompleteLoweringPlan(causes) => {
            internal_failure(db, smir_lowering_admission_diag(db, instance, &causes))
        }
        SemanticBodyAdmissionError::CallSiteFinalization(diag) => {
            SemanticBodyAdmission::InternalFailure(diag)
        }
        SemanticBodyAdmissionError::InvalidConcreteType(diag)
        | SemanticBodyAdmissionError::InstanceLimit(diag) => SemanticBodyAdmission::Rejected(diag),
    }
}

fn internal_failure<'db>(
    db: &'db dyn HirAnalysisDb,
    diagnostic: SemanticDiagnostic<'db>,
) -> SemanticBodyAdmission<'db> {
    SemanticBodyAdmission::InternalFailure(SemanticDiagnosticId::new(db, diagnostic))
}
