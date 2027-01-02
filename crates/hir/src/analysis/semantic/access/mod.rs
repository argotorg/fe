//! Access checking of normalized semantic bodies.
//!
//! Mutable value semantics: references exist only as parameter modes, named
//! access bindings and projection results. The checker tracks the accesses a
//! body opens (borrows, views and projection sessions) between their opening
//! and the `end` that liveness elaboration placed after their last use, and
//! enforces one rule: overlapping accesses conflict unless both read. Calls
//! are checked against signatures only: a call's interference footprint is
//! its data arguments plus the footprints of its declared effects. See
//! `docs/architecture/access-checker.md`.
mod check;
mod control;
mod domain;
mod place;
mod refine;
mod space;
pub(crate) mod trust;

use std::{collections::VecDeque, fmt, iter};

use common::{
    compilation::Target,
    diagnostics::{CompleteDiagnostic, DiagnosticPass, GlobalErrorCode, Severity},
};
use cranelift_entity::EntityRef;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;

pub use self::control::{
    ExecutableBlock, ExecutableControlFlow, semantic_executable_control_flow, semantic_may_return,
};
pub(crate) use self::domain::keys_may_share;
pub(crate) use self::refine::{CallSiteRefinements, provisional_call_site_provider_refinements};
use crate::{
    analysis::{
        HirAnalysisDb,
        analysis_pass::ModuleAnalysisPass,
        diagnostics::{DiagnosticVoucher, SpannedHirAnalysisDb},
        semantic::{
            EvalFailure, EvalOutcome, SConst, SExpr, SStmtKind, SemOrigin, SemanticCodeRegionRef,
            SemanticCodeRegionTarget, SemanticConstRef, SemanticInstance, SemanticInstanceKey,
            VariantIndex, const_eval_failure_diagnostic, contract_init_decode_key,
            core_method_callee_key,
            diagnostics::{
                BlockedSemanticBody, SemanticDiagnostic, SemanticDiagnosticId,
                SemanticDiagnosticKind, SemanticDiagnosticSpan, SemanticNormalizationFailure,
            },
            eval_const_ref, generated_callee_key, identity_semantic_instance_key,
            normalized::{
                NBlockId, NDataProjection, NDropTarget, NExpr, NPlace, NPlaceBase, NRootKind,
                NStatement, NStatementId, NStatementKind, NTerminatorKind, NValueDefinition,
                NValueId, NormalizedBody, SemanticBodyAdmission, normalize_runtime_semantic_body,
                normalize_semantic_body, runtime_semantic_body_admission, semantic_body_admission,
            },
            panic_payload_revert_key, recv_arm_decode_args_key, recv_arm_field_decoders,
            recv_arm_return_value_key, root_semantic_instance_key,
        },
        ty::{
            adt_def::AdtRef,
            corelib::{RuntimeBuiltinFuncKind, resolve_lib_func_path, runtime_builtin_func_kind},
            drop_glue::{DestructorStatus, adt_drop_impl, implements_drop, ty_destructor_status},
            provider::AddressSpace,
            ty_check::{BodyOwner, ReturnProjectionStep},
            ty_def::{BorrowKind, TyId},
        },
    },
    hir_def::{Contract, ItemKind, StmtId, TopLevelMod},
};

use self::{
    check::{access_components, drop_components},
    place::Step,
    trust::{UnsafeTrust, UntrustedUnsafeUse},
};

#[derive(Clone, Debug, PartialEq, Eq, SalsaValue)]
pub enum SemanticAccessCheckResult<'db> {
    /// Checked, with the body's warnings, for a projection the address
    /// space each access component yields (its result spaces), and what its
    /// drops destroy.
    Ok {
        warnings: Vec<SemanticDiagnosticId<'db>>,
        spaces: Vec<Option<AddressSpace>>,
        drops: DropElaboration,
    },
    Blocked(BlockedSemanticBody<'db>),
    Err(SemanticDiagnosticId<'db>),
}

/// What a body's drops destroy, as the moves before each decide.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash, SalsaValue)]
pub struct DropElaboration {
    /// The parts each `Drop` statement destroys, by statement; a drop with
    /// nothing initialized destroys none.
    pub drops: Vec<(NStatementId, Vec<DropPart>)>,
    /// Each flag's value where the body begins: whether the path it tracks
    /// is initialized there.
    pub flags: Vec<bool>,
    /// Where the moves and initializations of a flagged path happen.
    pub flag_updates: Vec<DropFlagUpdate>,
}

impl DropElaboration {
    /// This elaboration of `checked`, keyed by the statements of `body`,
    /// another normalization of the same raw body, as constant folding makes
    /// for runtime lowering. Folding renumbers normalized statements, but
    /// each keeps the raw statement it comes from, and the blocks stay the
    /// same.
    fn rekeyed(&self, checked: &NormalizedBody<'_>, body: &NormalizedBody<'_>) -> Self {
        // Where each raw statement's normalized statements begin in `body`,
        // and its last one.
        let mut before = FxHashMap::default();
        let mut last = FxHashMap::default();
        for (block, data) in body.blocks.iter().enumerate() {
            let mut point = DropFlagPoint::BlockStart(NBlockId::new(block));
            for statement in &data.statements {
                if let Some(source) = statement.source {
                    before.entry(source).or_insert(point);
                    last.insert(source, statement.id);
                }
                point = DropFlagPoint::After(statement.id);
            }
        }
        // The point after each checked statement, in `body`: after its raw
        // statement, or, for one normalization introduced, before the next
        // raw statement of its block.
        let mut after = FxHashMap::default();
        for (block, data) in checked.blocks.iter().enumerate() {
            let mut next = DropFlagPoint::BeforeTerminator(NBlockId::new(block));
            for statement in data.statements.iter().rev() {
                match statement
                    .source
                    .and_then(|source| Some((before.get(&source)?, last[&source])))
                {
                    Some((&first, last)) => {
                        after.insert(statement.id, DropFlagPoint::After(last));
                        next = first;
                    }
                    None => {
                        after.insert(statement.id, next);
                    }
                }
            }
        }
        let mut drops: Vec<_> = self
            .drops
            .iter()
            .map(|(statement, parts)| {
                let DropFlagPoint::After(statement) = after[statement] else {
                    unreachable!("a drop is a raw statement that folding keeps")
                };
                (statement, parts.clone())
            })
            .collect();
        drops.sort_by_key(|(statement, _)| *statement);
        let flag_updates = self
            .flag_updates
            .iter()
            .map(|update| DropFlagUpdate {
                at: match update.at {
                    DropFlagPoint::After(statement) => after[&statement],
                    point => point,
                },
                ..*update
            })
            .collect();
        Self {
            drops,
            flags: self.flags.clone(),
            flag_updates,
        }
    }

    pub fn parts(&self, statement: NStatementId) -> &[DropPart] {
        self.drops
            .binary_search_by_key(&statement, |(id, _)| *id)
            .map_or(&[], |index| &self.drops[index].1)
    }
}

/// A part of a drop's target to destroy, by its path from the target. It is
/// destroyed where all its flags hold: one per path on its way that only
/// some paths through the body move.
#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct DropPart {
    pub path: Vec<DropStep>,
    pub flags: Vec<u32>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum DropStep {
    Field(u16),
    /// A variant's field, which the value holds only as that variant.
    Variant {
        variant: u16,
        field: u16,
    },
    Index(usize),
}

/// A flagged path becomes initialized, or is moved, at `at`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct DropFlagUpdate {
    pub at: DropFlagPoint,
    pub flag: u32,
    pub initialized: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum DropFlagPoint {
    After(NStatementId),
    /// The start of a block, whose parameters are defined there.
    BlockStart(NBlockId),
    /// The end of a block, whose terminator moves its operand or, on every
    /// edge, an argument.
    BeforeTerminator(NBlockId),
}

/// What `instance`'s drops destroy, keyed by the statements of the body
/// runtime lowering uses.
#[salsa::tracked]
pub fn runtime_drop_elaboration<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Option<DropElaboration> {
    let elaboration = drop_elaboration(db, instance)?;
    let (SemanticBodyAdmission::Ready(checked), SemanticBodyAdmission::Ready(runtime)) = (
        semantic_body_admission(db, instance),
        runtime_semantic_body_admission(db, instance),
    ) else {
        return None;
    };
    Some(if checked == runtime {
        elaboration.clone()
    } else {
        elaboration.rekeyed(checked.body(db), runtime.body(db))
    })
}

/// What `instance`'s drops destroy, once its body is checked.
pub fn drop_elaboration<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Option<&'db DropElaboration> {
    match body_check(db, instance) {
        SemanticAccessCheckResult::Ok { drops, .. } => Some(drops),
        SemanticAccessCheckResult::Blocked(_) | SemanticAccessCheckResult::Err(_) => None,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SemanticAnalysisError<'db> {
    Blocked(BlockedSemanticBody<'db>),
    Diagnostic(CompleteDiagnostic),
}

impl SemanticAnalysisError<'_> {
    pub fn diagnostic(&self) -> Option<&CompleteDiagnostic> {
        match self {
            Self::Blocked(_) => None,
            Self::Diagnostic(diag) => Some(diag),
        }
    }
}

impl fmt::Display for SemanticAnalysisError<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Blocked(blocked) => write!(
                formatter,
                "semantic body is blocked by upstream causes: {:?}",
                blocked.causes
            ),
            Self::Diagnostic(diag) => formatter.write_str(&diag.message),
        }
    }
}

/// A projection's result space, per access component, as its body infers
/// it: callers depend on this exported fact, never on the body.
pub(crate) fn projection_result_spaces<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> &'db [Option<AddressSpace>] {
    match body_check(db, instance) {
        SemanticAccessCheckResult::Ok { spaces, .. } => spaces,
        SemanticAccessCheckResult::Blocked(_) | SemanticAccessCheckResult::Err(_) => &[],
    }
}

/// A projection's result space per access component, with the steps from its
/// return to the component: `None` where no yield grants the component, as
/// for the payload of a variant the projection never returns, and for an
/// instance whose body is not checked.
pub fn projection_component_spaces<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Vec<(Vec<ReturnProjectionStep>, Option<AddressSpace>)> {
    let Some(shape) = instance.return_shape(db) else {
        return Vec::new();
    };
    let spaces = projection_result_spaces(db, instance);
    access_components(db, shape)
        .into_iter()
        .enumerate()
        .map(|(index, (path, _, _))| {
            let steps = path
                .iter()
                .map(|step| match *step {
                    Step::Field(field) => ReturnProjectionStep::Field(field),
                    Step::Variant { variant, field } => {
                        ReturnProjectionStep::VariantField { variant, field }
                    }
                    Step::Index(_) => {
                        unreachable!("an access component lies at fields and variant fields")
                    }
                })
                .collect();
            (steps, spaces.get(index).copied().flatten())
        })
        .collect()
}

// A projection's check reads its projection callees' result spaces, so
// recursion through projections, which the check rejects, is a cycle.
#[salsa::tracked(cycle_initial = body_check_cycle_initial)]
pub(crate) fn body_check<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> SemanticAccessCheckResult<'db> {
    let artifacts = match normalize_semantic_body(db, instance) {
        Ok(artifacts) => artifacts,
        Err(SemanticNormalizationFailure::Blocked(blocked)) => {
            return SemanticAccessCheckResult::Blocked(blocked);
        }
        Err(
            SemanticNormalizationFailure::Rejected(diag)
            | SemanticNormalizationFailure::InternalFailure(diag),
        ) => return SemanticAccessCheckResult::Err(SemanticDiagnosticId::new(db, diag)),
    };
    match check::check_body(db, instance, &artifacts.body) {
        Ok(check::CheckedBody {
            warnings,
            spaces,
            drops,
        }) => SemanticAccessCheckResult::Ok {
            warnings: warnings
                .into_iter()
                .map(|diag| SemanticDiagnosticId::new(db, diag))
                .collect(),
            spaces,
            drops,
        },
        Err(diag) => SemanticAccessCheckResult::Err(SemanticDiagnosticId::new(db, diag)),
    }
}

fn body_check_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: SemanticInstance<'db>,
) -> SemanticAccessCheckResult<'db> {
    SemanticAccessCheckResult::Ok {
        warnings: Vec::new(),
        spaces: Vec::new(),
        drops: DropElaboration::default(),
    }
}

pub fn check_semantic_accesses<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Result<(), SemanticAnalysisError<'db>> {
    match body_check(db, instance) {
        SemanticAccessCheckResult::Ok { .. } => Ok(()),
        SemanticAccessCheckResult::Blocked(body) => {
            Err(SemanticAnalysisError::Blocked(body.clone()))
        }
        SemanticAccessCheckResult::Err(diag) => {
            Err(SemanticAnalysisError::Diagnostic(diag.to_complete(db)))
        }
    }
}

pub struct SemanticAccessAnalysisPass;

impl ModuleAnalysisPass for SemanticAccessAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        collect_semantic_access_diagnostic_vouchers(db, top_mod)
    }
}

/// Checks each item's identity instance and, transitively, the concrete
/// instances it calls. From a trust root's module, the walk also reports
/// calls that reach an untrusted dependency's unsafe code (`trust`).
pub fn collect_semantic_access_diagnostic_vouchers<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
    let mut diags = collect_semantic_access_with_blocked(db, top_mod, &mut Vec::new());
    diags.extend(collect_runtime_const_eval_failures(db, top_mod));
    diags
}

/// Returns blocked bodies reached by the module's semantic access analysis.
/// Drivers use their owning modules to recover otherwise suppressed HIR errors.
pub fn collect_blocked_semantic_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> Vec<BlockedSemanticBody<'db>> {
    let mut blocked = Vec::new();
    collect_semantic_access_with_blocked(db, top_mod, &mut blocked);
    blocked
}

fn collect_semantic_access_with_blocked<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    blocked: &mut Vec<BlockedSemanticBody<'db>>,
) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
    let mut owners = Vec::new();
    for item in top_mod
        .all_items(db)
        .iter()
        .filter(|item| item.top_mod(db) == top_mod)
    {
        owners.extend(BodyOwner::const_predicates_of(db, *item));
        match item {
            ItemKind::Func(func) => owners.extend(BodyOwner::func_bodies(db, *func)),
            ItemKind::Const(const_) => owners.push(BodyOwner::Const(*const_)),
            ItemKind::Mod(mod_) => {
                if let Some(body) = mod_.generate_body_item(db) {
                    owners.push(BodyOwner::ModGenerate { mod_: *mod_, body });
                }
            }
            ItemKind::Contract(contract) => owners.extend(contract_bodies(db, *contract)),
            ItemKind::Struct(_)
            | ItemKind::Enum(_)
            | ItemKind::Trait(_)
            | ItemKind::Impl(_)
            | ItemKind::ImplTrait(_)
            | ItemKind::TypeAlias(_)
            | ItemKind::StaticAssert(_)
            | ItemKind::Use(_)
            | ItemKind::TopMod(_)
            | ItemKind::Body(_) => {}
        }
    }
    // Each instance carries the call in the module's own code that reached
    // it, `None` for the module's own bodies. A build enters an entry with
    // the target's root effect providing its effects, which may select other
    // implementations than its identity instance does.
    let mut pending: VecDeque<_> = owners
        .into_iter()
        .flat_map(|owner| {
            let entry = match owner {
                BodyOwner::Func(func, None) => {
                    func.is_main_entry(db)
                        || func.is_test(db)
                        || func.is_exported(db)
                        || func.is_manual_contract_root(db)
                }
                BodyOwner::ContractInit { .. } | BodyOwner::ContractRecvArm { .. } => true,
                BodyOwner::Func(..)
                | BodyOwner::Const(_)
                | BodyOwner::ModGenerate { .. }
                | BodyOwner::AnonConstBody { .. }
                | BodyOwner::Closure { .. } => false,
            };
            let root = entry
                .then(|| root_semantic_instance_key(db, owner).ok())
                .flatten();
            iter::once(identity_semantic_instance_key(db, owner))
                .chain(root)
                .map(move |key| {
                    (
                        SemanticInstance::new(db, key),
                        None::<SemanticDiagnosticSpan>,
                        entry,
                    )
                })
        })
        .collect();
    // Warnings are reported once, for the module's own bodies.
    let own: FxHashSet<_> = pending.iter().map(|(instance, _, _)| *instance).collect();
    let trust = UnsafeTrust::for_root(db, top_mod);
    let mut seen = FxHashSet::default();
    let mut seen_runtime = FxHashSet::default();
    let mut seen_diags = FxHashSet::default();
    let mut seen_untrusted = FxHashSet::default();
    let mut diags: Vec<Box<dyn DiagnosticVoucher + 'db>> = Vec::new();
    while let Some((instance, call, is_runtime)) = pending.pop_front() {
        let first_visit = seen.insert(instance);
        let first_runtime_visit = is_runtime && seen_runtime.insert(instance);
        if !first_visit && !first_runtime_visit {
            continue;
        }
        let owner = instance.key(db).owner(db);
        if first_visit {
            emit_target_type_diags(db, instance, &mut diags);
        }
        if first_runtime_visit {
            emit_runtime_type_diags(db, instance, &mut diags);
        }
        if first_visit
            && let Some(trust) = &trust
            && let Some((untrusted_ingot, site)) = trust.untrusted_site(db, owner)
        {
            let call_origin = call.clone().unwrap_or(SemanticDiagnosticSpan::Origin {
                owner,
                origin: site,
            });
            if seen_untrusted.insert((untrusted_ingot, call_origin.clone())) {
                diags.push(Box::new(UntrustedUnsafeUse {
                    root: top_mod.ingot(db),
                    untrusted_ingot,
                    call: call_origin,
                    user: owner,
                    site,
                }));
            }
        }
        match body_check(db, instance) {
            SemanticAccessCheckResult::Ok { warnings, .. } => {
                if first_visit && own.contains(&instance) {
                    diags.extend(
                        warnings
                            .iter()
                            .map(|diag| Box::new(*diag) as Box<dyn DiagnosticVoucher + 'db>),
                    );
                }
                let callees: Vec<_> = match call {
                    Some(call) => instance
                        .callees(db)
                        .iter()
                        .map(|callee| callee.key)
                        .chain(
                            generated_callees(db, instance)
                                .into_iter()
                                .map(|(key, _)| key),
                        )
                        .map(|key| (key, call.clone()))
                        .collect(),
                    None => {
                        let at = |origin| SemanticDiagnosticSpan::Origin { owner, origin };
                        let calls = instance.call_sites(db).iter().filter_map(|(&expr, site)| {
                            Some((site.callee?.key, at(SemOrigin::Expr(expr))))
                        });
                        let loops = instance
                            .for_loop_call_sites(db)
                            .iter()
                            .enumerate()
                            .flat_map(|(idx, sites)| {
                                sites.iter().flat_map(move |sites| {
                                    sites.sites.iter().filter_map(move |site| {
                                        Some((
                                            site.callee?.key,
                                            at(SemOrigin::Stmt(StmtId::new(idx))),
                                        ))
                                    })
                                })
                            });
                        let generated = generated_callees(db, instance)
                            .into_iter()
                            .map(|(key, origin)| (key, at(origin)));
                        calls.chain(loops).chain(generated).collect()
                    }
                };
                pending.extend(callees.into_iter().map(|(key, call)| {
                    let callee_runtime = is_runtime
                        && !matches!(
                            key.owner(db),
                            BodyOwner::Const(_) | BodyOwner::AnonConstBody { .. }
                        );
                    (SemanticInstance::new(db, key), Some(call), callee_runtime)
                }));
            }
            SemanticAccessCheckResult::Blocked(body) => {
                if first_visit {
                    blocked.push(body.clone());
                }
            }
            SemanticAccessCheckResult::Err(diag) => {
                if first_visit && seen_diags.insert(*diag) {
                    diags.push(Box::new(*diag));
                }
            }
        }
    }
    diags
}

fn is_concrete_runtime_instance<'db>(
    db: &'db dyn HirAnalysisDb,
    key: SemanticInstanceKey<'db>,
) -> bool {
    !key.subst(db)
        .generic_args(db)
        .iter()
        .any(|ty| ty.has_param(db))
}

type ConstEvalNode<'db> = (SemanticInstance<'db>, HaltPhase);

struct InstanceConstSummary<'db> {
    direct_failures: Vec<(SemanticInstanceKey<'db>, EvalFailure<'db>, SemOrigin<'db>)>,
    callees: Vec<(ConstEvalNode<'db>, SemOrigin<'db>)>,
}

struct ConstFailureComponent<'db> {
    direct: Vec<(SemanticInstanceKey<'db>, EvalFailure<'db>)>,
    children: Vec<usize>,
}

struct RuntimeConstEvalCollector<'db> {
    db: &'db dyn HirAnalysisDb,
    root_set: FxHashSet<ConstEvalNode<'db>>,
    const_evals: FxHashMap<SemanticInstanceKey<'db>, Option<EvalFailure<'db>>>,
    summaries: FxHashMap<ConstEvalNode<'db>, InstanceConstSummary<'db>>,
    next_index: u32,
    indices: FxHashMap<ConstEvalNode<'db>, u32>,
    lowlink: FxHashMap<ConstEvalNode<'db>, u32>,
    on_stack: FxHashSet<ConstEvalNode<'db>>,
    tarjan_stack: Vec<ConstEvalNode<'db>>,
    scc_of: FxHashMap<ConstEvalNode<'db>, usize>,
    components: Vec<ConstFailureComponent<'db>>,
}

impl<'db> RuntimeConstEvalCollector<'db> {
    fn eval_const(
        &mut self,
        cref: SemanticConstRef<'db>,
        const_key: SemanticInstanceKey<'db>,
    ) -> Option<EvalFailure<'db>> {
        self.const_evals
            .entry(const_key)
            .or_insert_with(|| match eval_const_ref(self.db, cref) {
                EvalOutcome::Failed(failure) => Some(failure),
                _ => None,
            })
            .clone()
    }

    fn summary(&mut self, instance: ConstEvalNode<'db>) -> &InstanceConstSummary<'db> {
        if !self.summaries.contains_key(&instance) {
            let summary = self.build_summary(instance);
            self.summaries.insert(instance, summary);
        }
        &self.summaries[&instance]
    }

    fn build_summary(
        &mut self,
        (instance, phase): ConstEvalNode<'db>,
    ) -> InstanceConstSummary<'db> {
        let mut summary = InstanceConstSummary {
            direct_failures: Vec::new(),
            callees: Vec::new(),
        };
        if !matches!(
            body_check(self.db, instance),
            SemanticAccessCheckResult::Ok { .. }
        ) {
            return summary;
        }
        let owner = instance.key(self.db).owner(self.db);
        if let Some((_, contract)) = instance.contract_metadata(self.db) {
            for body_owner in contract_bodies(self.db, contract) {
                if let Ok(key) = root_semantic_instance_key(self.db, body_owner)
                    && is_concrete_runtime_instance(self.db, key)
                {
                    summary.callees.push((
                        (SemanticInstance::new(self.db, key), HaltPhase::Entry),
                        SemOrigin::Body(owner),
                    ));
                }
            }
            return summary;
        }
        let Ok(artifacts) = normalize_runtime_semantic_body(self.db, instance) else {
            return summary;
        };
        let body = &artifacts.body;
        let mut push_callee = |key: SemanticInstanceKey<'db>, origin: SemOrigin<'db>| {
            if !matches!(
                key.owner(self.db),
                BodyOwner::Const(_) | BodyOwner::AnonConstBody { .. }
            ) && is_concrete_runtime_instance(self.db, key)
            {
                summary.callees.push((
                    (SemanticInstance::new(self.db, key), HaltPhase::Entry),
                    origin,
                ));
            }
        };
        let mut generated = Vec::new();
        let mut unwinds = Vec::new();
        let mut slides = Vec::new();
        if phase == HaltPhase::Entry {
            let boundary = generated_boundary_callees(self.db, instance);
            let origin = SemOrigin::Body(owner);
            let mut sessions = Vec::new();
            let mut flushed = 0;
            for key in boundary.inputs {
                push_callee(key, origin);
                let input = SemanticInstance::new(self.db, key);
                // A halt during entry only flushes previously yielded sessions.
                if flushed < sessions.len()
                    && may_halt_successfully(self.db, input, HaltPhase::Entry)
                {
                    unwinds.extend_from_slice(&sessions[flushed..]);
                    flushed = sessions.len();
                }
                if !semantic_may_return(self.db, input) {
                    summary.callees.extend(
                        unwinds
                            .into_iter()
                            .map(|(callee, origin)| ((callee, HaltPhase::Unwind), origin)),
                    );
                    return summary;
                }
                if input.is_projection(self.db) {
                    sessions.push((input, origin));
                }
            }
            if !sessions.is_empty() || boundary.output.is_some() {
                let mut returns = semantic_may_return(self.db, instance);
                let mut halts = !sessions.is_empty()
                    && may_halt_successfully(self.db, instance, HaltPhase::Entry);
                // End sessions in reverse order before encoding the result.
                for (idx, (decoder, origin)) in sessions.into_iter().enumerate().rev() {
                    if halts && idx >= flushed {
                        unwinds.push((decoder, origin));
                    }
                    if returns {
                        slides.push((decoder, origin));
                        halts |= slide_may_halt(self.db, decoder);
                        returns = slide_may_return(self.db, decoder);
                    }
                }
                if returns && let Some(key) = boundary.output {
                    push_callee(key, origin);
                }
            }
        }
        let reach = phase_reach(self.db, body, instance.is_projection(self.db), phase);
        let statements = reach.statements.iter().copied();
        if phase != HaltPhase::Unwind {
            for statement in statements.clone() {
                match &statement.kind {
                    NStatementKind::Define {
                        expr: NExpr::Const(SConst::Ref(cref)),
                        ..
                    } => {
                        let const_key = cref.instance(self.db);
                        if !const_key.subst(self.db).generic_args(self.db).is_empty()
                            && is_concrete_runtime_instance(self.db, const_key)
                            && let Some(failure) = self.eval_const(*cref, const_key)
                        {
                            summary.direct_failures.push((
                                const_key,
                                failure,
                                cref.origin(self.db),
                            ));
                        }
                    }
                    NStatementKind::Define {
                        expr: NExpr::Call { callee, .. },
                        result,
                    } => {
                        let projection = SemanticInstance::new(self.db, callee.key);
                        if projection.is_projection(self.db)
                            && statements_may_halt(
                                self.db,
                                instance,
                                body,
                                access_reach(self.db, body, *result).statements,
                            )
                        {
                            unwinds.push((projection, statement.origin));
                        }
                        push_callee(callee.key, statement.origin);
                        if let Some(key) = payload_revert(self.db, instance, callee.key) {
                            push_callee(key, statement.origin);
                        }
                    }
                    _ => {}
                }
            }
        }
        let drop_elaboration = runtime_drop_elaboration(self.db, instance);
        generated_statement_callees(
            self.db,
            instance,
            body,
            drop_elaboration.as_ref(),
            statements,
            if phase == HaltPhase::Unwind {
                CalleeMode::Unwind(&mut unwinds)
            } else {
                CalleeMode::ConstEval(&mut slides)
            },
            &mut generated,
        );
        // A successful halt in the slide also flushes holds inherited from
        // the ramp. Only follow resumes reached with that particular hold live.
        if phase == HaltPhase::Slide && instance.is_projection(self.db) {
            let ramp = phase_reach(self.db, body, true, HaltPhase::Entry);
            generated_statement_callees(
                self.db,
                instance,
                body,
                drop_elaboration.as_ref(),
                ramp.statements,
                CalleeMode::ResumeHalt(&mut unwinds),
                &mut generated,
            );
        }
        for (key, origin) in generated {
            push_callee(key, origin);
        }
        summary.callees.extend(
            unwinds
                .into_iter()
                .map(|(callee, origin)| ((callee, HaltPhase::Unwind), origin)),
        );
        summary.callees.extend(
            slides
                .into_iter()
                .map(|(callee, origin)| ((callee, HaltPhase::Slide), origin)),
        );
        summary
    }

    fn enter_tarjan_node(
        &mut self,
        node: ConstEvalNode<'db>,
        frames: &mut Vec<(ConstEvalNode<'db>, usize)>,
    ) {
        self.summary(node);
        let index = self.next_index;
        self.next_index += 1;
        self.indices.insert(node, index);
        self.lowlink.insert(node, index);
        self.tarjan_stack.push(node);
        self.on_stack.insert(node);
        frames.push((node, 0));
    }

    // Flatten only the requested component, preserving depth-first diagnostic order.
    fn reachable_failures(
        &self,
        start: usize,
    ) -> Vec<&(SemanticInstanceKey<'db>, EvalFailure<'db>)> {
        let mut pending = vec![start];
        let mut visited = FxHashSet::default();
        let mut seen = FxHashSet::default();
        let mut failures = Vec::new();
        while let Some(id) = pending.pop() {
            if visited.insert(id) {
                let component = &self.components[id];
                failures.extend(component.direct.iter().filter(|(key, _)| seen.insert(*key)));
                pending.extend(component.children.iter().rev().copied());
            }
        }
        failures
    }

    fn reachable_failures_scc(&mut self, start: ConstEvalNode<'db>) -> usize {
        if let Some(&scc_id) = self.scc_of.get(&start) {
            return scc_id;
        }
        let mut frames = Vec::new();
        self.enter_tarjan_node(start, &mut frames);
        while let Some((node, next_edge)) = frames.last_mut() {
            let v = *node;
            let callee = self.summaries[&v].callees.get(*next_edge).map(|(c, _)| *c);
            if let Some(w) = callee {
                *next_edge += 1;
                if self.root_set.contains(&w) || self.scc_of.contains_key(&w) {
                    continue;
                }
                if !self.indices.contains_key(&w) {
                    self.enter_tarjan_node(w, &mut frames);
                } else if self.on_stack.contains(&w) {
                    let w_idx = self.indices[&w];
                    let low = self.lowlink.get_mut(&v).unwrap();
                    *low = (*low).min(w_idx);
                }
                continue;
            }
            frames.pop();
            if self.lowlink[&v] == self.indices[&v] {
                let mut members = Vec::new();
                while let Some(member) = self.tarjan_stack.pop() {
                    self.on_stack.remove(&member);
                    members.push(member);
                    if member == v {
                        break;
                    }
                }
                let scc_id = self.components.len();
                let mut seen_consts = FxHashSet::default();
                let mut children = Vec::new();
                let mut seen_child_sccs = FxHashSet::default();
                let mut failures = Vec::new();
                for &member in &members {
                    self.scc_of.insert(member, scc_id);
                    for (const_key, failure, _) in &self.summaries[&member].direct_failures {
                        if seen_consts.insert(*const_key) {
                            failures.push((*const_key, failure.clone()));
                        }
                    }
                }
                for &member in &members {
                    for &(callee, _) in &self.summaries[&member].callees {
                        if let Some(&child_scc) = self.scc_of.get(&callee)
                            && child_scc != scc_id
                            && seen_child_sccs.insert(child_scc)
                        {
                            children.push(child_scc);
                        }
                    }
                }
                self.components.push(ConstFailureComponent {
                    direct: failures,
                    children,
                });
            }
            if let Some(&(parent, _)) = frames.last() {
                let v_low = self.lowlink[&v];
                let p_low = self.lowlink.get_mut(&parent).unwrap();
                *p_low = (*p_low).min(v_low);
            }
        }
        self.scc_of[&start]
    }
}

fn collect_runtime_const_eval_failures<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
    let mut roots = Vec::new();
    for item in top_mod
        .all_items(db)
        .iter()
        .filter(|item| item.top_mod(db) == top_mod)
    {
        match item {
            ItemKind::Func(func) => {
                let entry = func.is_main_entry(db)
                    || func.is_test(db)
                    || func.is_exported(db)
                    || func.is_manual_contract_root(db);
                if entry || !func.is_const(db) {
                    roots.extend(BodyOwner::func_bodies(db, *func).map(|owner| (owner, entry)));
                }
            }
            ItemKind::Contract(contract) => {
                roots.extend(contract_bodies(db, *contract).map(|owner| (owner, true)));
            }
            ItemKind::Const(_)
            | ItemKind::Mod(_)
            | ItemKind::Struct(_)
            | ItemKind::Enum(_)
            | ItemKind::Trait(_)
            | ItemKind::Impl(_)
            | ItemKind::ImplTrait(_)
            | ItemKind::TypeAlias(_)
            | ItemKind::StaticAssert(_)
            | ItemKind::Use(_)
            | ItemKind::TopMod(_)
            | ItemKind::Body(_) => {}
        }
    }
    let mut root_set = FxHashSet::default();
    let mut root_instances = Vec::new();
    for key in roots
        .into_iter()
        .flat_map(|(owner, entry)| {
            let root = entry
                .then(|| root_semantic_instance_key(db, owner).ok())
                .flatten();
            iter::once(identity_semantic_instance_key(db, owner)).chain(root)
        })
        .filter(|key| is_concrete_runtime_instance(db, *key))
    {
        let instance = SemanticInstance::new(db, key);
        if root_set.insert((instance, HaltPhase::Entry)) {
            root_instances.push(instance);
        }
    }
    let mut collector = RuntimeConstEvalCollector {
        db,
        root_set,
        const_evals: FxHashMap::default(),
        summaries: FxHashMap::default(),
        next_index: 0,
        indices: FxHashMap::default(),
        lowlink: FxHashMap::default(),
        on_stack: FxHashSet::default(),
        tarjan_stack: Vec::new(),
        scc_of: FxHashMap::default(),
        components: Vec::new(),
    };
    let mut emitted = FxHashSet::default();
    let mut diags: Vec<Box<dyn DiagnosticVoucher + 'db>> = Vec::new();
    for root in root_instances {
        let owner = root.key(db).owner(db);
        let make_site = |origin| SemanticDiagnosticSpan::OriginWithTemplateFallback {
            owner,
            template_owner: owner,
            origin,
        };
        let (direct_failures, callees) = {
            let summary = collector.summary((root, HaltPhase::Entry));
            (summary.direct_failures.clone(), summary.callees.clone())
        };
        for (const_key, failure, origin) in direct_failures {
            let site = make_site(origin);
            if emitted.insert((const_key, site.clone())) {
                diags.push(Box::new(ReachedConstEvalFailure {
                    const_owner: const_key.owner(db),
                    failure,
                    call: Some(site),
                }));
            }
        }
        for (callee, origin) in callees {
            if collector.root_set.contains(&callee) {
                continue;
            }
            let site = make_site(origin);
            let scc_id = collector.reachable_failures_scc(callee);
            for (const_key, failure) in collector.reachable_failures(scc_id) {
                if emitted.insert((*const_key, site.clone())) {
                    diags.push(Box::new(ReachedConstEvalFailure {
                        const_owner: const_key.owner(db),
                        failure: failure.clone(),
                        call: Some(site.clone()),
                    }));
                }
            }
        }
    }
    diags
}

fn emit_target_type_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    diags: &mut Vec<Box<dyn DiagnosticVoucher + 'db>>,
) {
    use crate::analysis::ty::diagnostics::TyLowerDiag;
    use crate::analysis::ty::ty_check::LocalBinding;
    use crate::analysis::ty::ty_def::TyId;
    use crate::hir_def::CallableDef;
    use crate::span::DynLazySpan;

    let owner = instance.key(db).owner(db);
    let Some(body) = owner.body(db) else {
        return;
    };
    if crate::analysis::ty::is_builtin_ingot(owner.scope().ingot(db).kind(db)) {
        return;
    }
    let typed = instance.key(db).typed_body(db);
    let scope = owner.scope();
    let assumptions = instance.assumptions(db);
    // Closures share the expression arena with their enclosing function, but
    // number their effect slots independently. Only look up a specialized
    // provider in the instance that owns the slot.
    let site = crate::analysis::semantic::effect_param_site_with_db(db, owner);
    let value_ty = |id| match typed.expr_binding(id) {
        Some(
            binding @ LocalBinding::EffectParam {
                site: binding_site, ..
            },
        ) if Some(binding_site) == site => instance.binding_ty(db, binding),
        _ => typed.expr_ty(db, id),
    };
    for (_, expr) in body.exprs(db).iter() {
        let crate::hir_def::Partial::Present(crate::hir_def::Expr::With(entries, _)) = expr else {
            continue;
        };
        for entry in entries {
            if entry.key_path.is_some() {
                continue;
            }
            let ty = instance.normalized_ty(db, value_ty(entry.value));
            if crate::analysis::ty::denies_unkeyed_provider(db, scope, assumptions, ty) {
                diags.push(Box::new(
                    crate::analysis::ty::diagnostics::BodyDiag::WithRootOnlyEffect {
                        primary: entry.value.span(body).into(),
                        key: None,
                        given: ty,
                    },
                ));
            }
        }
    }
    if !crate::analysis::ty::scope_allows_all_primitives(db, scope)
        && (body
            .exprs(db)
            .iter()
            .any(|(id, _)| typed.associated_receiver_denied(db, id, scope, assumptions))
            || typed
                .const_refs()
                .any(|reference| reference.receiver_denied(db, scope, assumptions))
            || instance
                .effect_requirements(db)
                .iter()
                .any(|req| req.key.contains_denied_primitive(db, scope, assumptions))
            || typed
                .signature()
                .list(db)
                .iter()
                .any(|inst| inst.contains_denied_primitive(db, scope, assumptions, true)))
    {
        diags.push(Box::new(TyLowerDiag::GpuU64RequiresCapability {
            span: body.span().into(),
        }));
    }
    if let BodyOwner::Func(func, _) = owner {
        let args = instance.key(db).subst(db).generic_args(db);
        if !args.is_empty() {
            for diag in func.target_signature_diags(db, |ty| {
                let ty = crate::analysis::ty::binder::Binder::bind(func.into(), ty)
                    .instantiate(db, args);
                crate::analysis::ty::normalize::normalize_ty(db, ty, scope, assumptions)
            }) {
                diags.push(Box::new(diag));
            }
        }
    }
    let mut check = |ty: TyId<'db>, span: DynLazySpan<'db>, position| {
        let ty = crate::analysis::ty::normalize::normalize_ty(db, ty, scope, assumptions);
        if ty.contains_denied_primitive(db, Some(scope)) {
            diags.push(Box::new(TyLowerDiag::GpuU64RequiresCapability {
                span: span.clone(),
            }));
        }
        if ty.contains_root_only_provider(db) {
            diags.push(Box::new(TyLowerDiag::RootEffectTypeInValuePosition {
                span,
                ty,
                position,
            }));
        }
    };
    for (ty, span) in typed.written_target_types() {
        check(*ty, span.clone(), "a type annotation or argument");
    }
    for (id, pat) in body.pats(db).iter() {
        if pat.is_present() {
            check(
                typed.pat_ty(db, id),
                id.span(body).into(),
                "a local variable",
            );
        }
    }
    for id in typed.ordinary_value_exprs(db, body) {
        check(value_ty(id), id.span(body).into(), "a value expression");
        if let Some(call) = typed.callable_expr(id)
            && let CallableDef::Func(func) = call.callable_def
        {
            // Hidden provider parameters and the method receiver are not
            // source generic arguments.
            let params = crate::analysis::ty::ty_lower::collect_generic_params(db, func.into());
            let start = params.offset_to_explicit_params_position(db);
            for &arg in call.generic_args().iter().skip(start).take(
                crate::hir_def::GenericParamOwner::Func(func)
                    .params(db)
                    .count(),
            ) {
                check(arg, id.span(body).into(), "a generic argument");
            }
        }
    }
}

fn emit_runtime_type_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    diags: &mut Vec<Box<dyn DiagnosticVoucher + 'db>>,
) {
    use crate::analysis::semantic::normalized::NRootKind;
    use crate::analysis::ty::diagnostics::TyLowerDiag;
    use crate::analysis::ty::ty_check::LocalBinding;
    use crate::analysis::ty::ty_def::TyId;
    use crate::hir_def::CallableDef;
    use crate::span::DynLazySpan;

    let owner = instance.key(db).owner(db);
    if let BodyOwner::Func(func, _) = owner
        && !func.is_extern(db)
    {
        let is_exported = func.is_exported(db);
        let decl_checked = is_exported
            || func.is_main_entry(db)
            || func.is_test(db)
            || func.is_manual_contract_root(db);
        let (param_pos, ret_pos) = if is_exported {
            (
                "an exported function parameter",
                "an exported function return type",
            )
        } else {
            (
                "a runtime function parameter",
                "a runtime function return type",
            )
        };
        let decl_assumptions = func.assumptions(db);
        let scope = func.scope();
        let decl_already_diagnosed = |raw_ty: TyId<'db>| {
            if !decl_checked {
                return false;
            }
            let decl_ty =
                crate::analysis::ty::normalize::normalize_ty(db, raw_ty, scope, decl_assumptions);
            !decl_ty.has_invalid(db)
                && decl_ty.runtime_shape(db, decl_assumptions)
                    != crate::analysis::ty::adt_def::RuntimeShape::Representable
        };
        let args = instance.key(db).subst(db).generic_args(db);
        let assumptions = instance.assumptions(db);
        let callable = CallableDef::Func(func);
        for (idx, (param, param_ty)) in func.params(db).zip(callable.arg_tys(db).iter()).enumerate()
        {
            let ty = if args.is_empty() {
                param_ty.instantiate_identity()
            } else {
                param_ty.instantiate(db, args)
            };
            let ty = crate::analysis::ty::normalize::normalize_ty(db, ty, scope, assumptions);
            if ty.has_invalid(db) {
                continue;
            }
            let shape = ty.runtime_shape(db, assumptions);
            if shape != crate::analysis::ty::adt_def::RuntimeShape::Representable
                && !decl_already_diagnosed(param.ty(db))
            {
                let span = if param.is_self_param(db) {
                    param.span().into()
                } else {
                    func.span().params().param(idx).ty().into()
                };
                diags.push(Box::new(TyLowerDiag::CompileTimeOnlyType {
                    shape,
                    span,
                    ty,
                    position: param_pos,
                }));
            }
        }
        let ret_ty = if args.is_empty() {
            callable.ret_ty(db).instantiate_identity()
        } else {
            callable.ret_ty(db).instantiate(db, args)
        };
        let ret_ty = crate::analysis::ty::normalize::normalize_ty(db, ret_ty, scope, assumptions);
        if !ret_ty.has_invalid(db) {
            let shape = ret_ty.runtime_shape(db, assumptions);
            if shape != crate::analysis::ty::adt_def::RuntimeShape::Representable
                && !(func.has_explicit_return_ty(db) && decl_already_diagnosed(func.return_ty(db)))
            {
                diags.push(Box::new(TyLowerDiag::CompileTimeOnlyType {
                    shape,
                    span: if func.has_explicit_return_ty(db) {
                        func.span().ret_ty().into()
                    } else {
                        func.span().name().into()
                    },
                    ty: ret_ty,
                    position: ret_pos,
                }));
            }
        }
    }
    let Some(body) = owner.body(db) else {
        return;
    };
    let Ok(artifacts) = normalize_semantic_body(db, instance) else {
        return;
    };
    let sbody = &artifacts.body;
    let mut reported_bindings = FxHashSet::default();
    let mut reported_fallback = false;
    let mut check_ty =
        |ty: TyId<'db>, binding: Option<LocalBinding<'db>>, origin: SemOrigin<'db>| {
            let shape = ty.runtime_shape(db, instance.assumptions(db));
            if shape == crate::analysis::ty::adt_def::RuntimeShape::Representable {
                return;
            }
            let span: DynLazySpan<'db> = match binding {
                Some(b @ LocalBinding::Local { pat, .. }) => {
                    if !reported_bindings.insert(b) {
                        return;
                    }
                    pat.span(body).into()
                }
                _ => {
                    if reported_fallback {
                        return;
                    }
                    reported_fallback = true;
                    match origin {
                        SemOrigin::Expr(expr) => expr.span(body).into(),
                        SemOrigin::Pat(pat) => pat.span(body).into(),
                        SemOrigin::Stmt(stmt) => stmt.span(body).into(),
                        _ => body.span().into(),
                    }
                }
            };
            diags.push(Box::new(TyLowerDiag::CompileTimeOnlyType {
                shape,
                span,
                ty,
                position: "a runtime value",
            }));
        };
    for root in &sbody.roots {
        let binding = match root.kind {
            NRootKind::LocalSlot { binding } => binding,
            _ => None,
        };
        check_ty(root.ty, binding, root.origin);
    }
    for value in &sbody.values {
        check_ty(value.ty, value.source, value.origin);
    }
}

/// A contract's bodies: its `init` and each recv arm.
fn contract_bodies<'db>(
    db: &'db dyn HirAnalysisDb,
    contract: Contract<'db>,
) -> impl Iterator<Item = BodyOwner<'db>> {
    let arms = contract
        .recvs(db)
        .data(db)
        .iter()
        .enumerate()
        .flat_map(move |(recv_idx, recv)| {
            (0..recv.arms.data(db).len()).map(move |arm_idx| BodyOwner::ContractRecvArm {
                contract,
                recv_idx: recv_idx as u32,
                arm_idx: arm_idx as u32,
            })
        });
    iter::once(BodyOwner::ContractInit { contract }).chain(arms)
}

/// The instances the compiler runs for `instance` that no semantic call site
/// records, each with the statement or body that makes it run:
/// - for each entry of a place it names, the collection's
///   `StateIndex::locate` and, for a collection that packs its elements
///   into lanes, its codec's `get` and `set`;
/// - for each value it drops, the `Drop::drop` of each part of it whose
///   type implements `Drop`;
/// - for each constant it names, the constant's body, which compile-time
///   evaluation runs;
/// - for each `panic_with_value` or `panic_unwrap_err` of a concrete
///   payload, the function that reverts with it (a generic payload's is
///   found in each concrete instance);
/// - for a contract's init, the `Decode` of its arguments, and for a recv
///   arm, the `decode_runtime_args` that decodes its message and the
///   `ContractHost::return_value` that encodes its result;
/// - the bodies of a contract whose code it embeds to create it: a
///   high-level contract's, named by a `Contract` metadata builtin's type
///   argument, or a manual contract root named by a code region.
fn generated_callees<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> Vec<(SemanticInstanceKey<'db>, SemOrigin<'db>)> {
    let root = |owner| root_semantic_instance_key(db, owner).ok();
    if let Some((_, contract)) = instance.contract_metadata(db) {
        let owner = instance.key(db).owner(db);
        return contract_bodies(db, contract)
            .filter_map(root)
            .map(|key| (key, SemOrigin::Body(owner)))
            .collect();
    }
    let SemanticBodyAdmission::Ready(admitted) = semantic_body_admission(db, instance) else {
        return Vec::new();
    };
    let body = admitted.body(db);
    // Admission folds constants, so they are found before it.
    let mut callees: Vec<_> = instance
        .body(db)
        .blocks
        .iter()
        .flat_map(|block| &block.stmts)
        .filter_map(|stmt| match &stmt.kind {
            SStmtKind::Assign {
                expr: SExpr::Const(SConst::Ref(constant)),
                ..
            } => Some((constant.instance(db), stmt.origin)),
            _ => None,
        })
        .collect();
    let env = instance.key(db).impl_env(db);
    callees.extend(instance.call_sites(db).iter().filter_map(|(&expr, site)| {
        let callee = site.callee?.key;
        let BodyOwner::Func(func, _) = callee.owner(db) else {
            return None;
        };
        let &[ty] = callee.subst(db).generic_args(db) else {
            return None;
        };
        if !runtime_builtin_func_kind(db, func)
            .is_some_and(RuntimeBuiltinFuncKind::is_panic_with_value)
            || ty.has_param(db)
        {
            return None;
        }
        let key =
            panic_payload_revert_key(db, env.normalization_scope(db), env.assumptions(db), ty)
                .ok()??;
        Some((key, SemOrigin::Expr(expr)))
    }));
    let boundary = generated_boundary_callees(db, instance);
    callees.extend(
        boundary
            .inputs
            .into_iter()
            .chain(boundary.output)
            .map(|key| (key, SemOrigin::Body(instance.key(db).owner(db)))),
    );
    generated_statement_callees(
        db,
        instance,
        body,
        None,
        body.blocks.iter().flat_map(|block| &block.statements),
        CalleeMode::All,
        &mut callees,
    );
    callees
}

fn drop_part_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    ty: TyId<'db>,
    path: &[DropStep],
) -> TyId<'db> {
    path.iter().fold(ty, |ty, step| match *step {
        DropStep::Field(field) => instance.normalized_field_types(db, ty)[field as usize],
        DropStep::Variant { variant, field } => {
            instance.normalized_enum_variant_field_tys(db, ty, VariantIndex(variant))
                [field as usize]
        }
        DropStep::Index(_) => instance.normalized_ty(db, ty.generic_args(db)[0]),
    })
}

// Mirror MIR's runtime_zero_sized_ty and runtime_zero_sized_transport_ty.
// Capabilities forward their target at the call boundary, but fields of a
// stored product must be checked in their own representation.
fn runtime_zero_sized_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    ty: TyId<'db>,
    transport: bool,
    visiting: &mut FxHashSet<TyId<'db>>,
) -> bool {
    use crate::analysis::ty::{
        const_ty::demand_concrete_array_length,
        ty_def::{TyBase, TyData},
    };
    use num_traits::ToPrimitive;

    let ty = instance.normalized_ty(db, ty);
    if !visiting.insert(ty) {
        return false;
    }
    let erased = if ty.is_uninhabited_in(
        db,
        Some(instance.key(db).owner(db).scope()),
        instance.assumptions(db),
    ) || matches!(ty.base_ty(db).data(db), TyData::TyBase(TyBase::Func(_)))
    {
        true
    } else if let Some(inner) = ty.as_view(db) {
        runtime_zero_sized_ty(db, instance, inner, transport, visiting)
    } else if transport && let Some((_, inner)) = ty.as_capability(db) {
        runtime_zero_sized_ty(db, instance, inner, true, visiting)
    } else if ty.is_array(db) {
        let (_, args) = ty.decompose_ty_app(db);
        args.get(1)
            .and_then(|&len| demand_concrete_array_length(db, len, len).ok().flatten())
            .and_then(|len| len.to_usize())
            .is_some_and(|len| {
                len == 0 || runtime_zero_sized_ty(db, instance, args[0], false, visiting)
            })
    } else {
        ty.is_product(db)
            && ty.pin(db).is_none()
            && ty
                .field_types(db)
                .into_iter()
                .all(|field| runtime_zero_sized_ty(db, instance, field, false, visiting))
    };
    visiting.remove(&ty);
    erased
}

// Keep in sync with MIR's runtime_effect_binding_plan_for_binding_idx and
// provider_erases_runtime_root. The caller's place can have a runtime address
// even when the callee takes no input for this effect.
fn effect_is_erased<'db>(
    db: &'db dyn HirAnalysisDb,
    callee: SemanticInstance<'db>,
    binding_idx: u32,
) -> bool {
    use crate::{
        analysis::{
            semantic::{PlaceProvenance, SemanticLocalRole, ValueProvenance},
            ty::ty_check::LocalBinding,
        },
        semantic::ProviderSource,
    };

    let Some(binding) = callee.effect_bindings(db).into_iter().find(|binding| {
        matches!(binding, LocalBinding::EffectParam { idx, .. } if *idx == binding_idx as usize)
    }) else {
        return true;
    };
    let ty = match callee.binding_role(db, binding) {
        SemanticLocalRole::DirectValue {
            provenance: ValueProvenance::RootProvider(provider),
        }
        | SemanticLocalRole::PlaceBoundValue {
            provenance: PlaceProvenance::RootProvider(provider),
            ..
        } => {
            if let ProviderSource::ContractField { field } = provider.source {
                return field
                    .contract
                    .storage_layout(db)
                    .values()
                    .find(|entry| entry.field == field)
                    .is_none_or(|entry| entry.slot_count == 0);
            }
            // Inert provider values are a subset of zero-sized transports.
            provider.semantics.target_ty.unwrap_or(provider.provider_ty)
        }
        SemanticLocalRole::DirectValue { .. } => callee.binding_ty(db, binding),
        SemanticLocalRole::Erased
        | SemanticLocalRole::PlaceBoundValue {
            provenance: PlaceProvenance::Derived(_),
            ..
        } => return true,
        SemanticLocalRole::PlaceCarrier { .. } => unreachable!("effect bindings cannot be borrows"),
    };
    runtime_zero_sized_ty(db, callee, ty, true, &mut FxHashSet::default())
}

/// MIR stores session copies after End, which only a returning slide reaches.
/// Successful EVM halts flush held copies separately, including in the slide.
fn slide_may_write_back<'db>(
    db: &'db dyn HirAnalysisDb,
    projection: SemanticInstance<'db>,
) -> bool {
    slide_may_return(db, projection) || slide_may_halt(db, projection)
}

fn slide_may_halt<'db>(db: &'db dyn HirAnalysisDb, projection: SemanticInstance<'db>) -> bool {
    may_halt_successfully(db, projection, HaltPhase::Slide)
}

#[salsa::tracked(returns(copy), cycle_initial = slide_return_cycle_initial)]
fn slide_may_return<'db>(db: &'db dyn HirAnalysisDb, projection: SemanticInstance<'db>) -> bool {
    let Ok(mut artifacts) = normalize_semantic_body(db, projection) else {
        return true;
    };
    // Runtime normalization queries executable flow, which can depend on this
    // summary. Compute it inside the return fixpoint so traps and infeasible
    // edges still exclude unreachable yields and returns.
    let (flow, _) = control::executable_flow(db, &artifacts.body);
    super::normalized::prune_to_executable_flow(&mut artifacts.body, &flow);
    phase_reach(db, &artifacts.body, true, HaltPhase::Slide).returns
}

fn slide_return_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: SemanticInstance<'db>,
) -> bool {
    false
}

fn defining_statement<'a, 'db>(
    body: &'a NormalizedBody<'db>,
    value: NValueId,
) -> Option<&'a NStatement<'db>> {
    let NValueDefinition::Statement { block, statement } = body.values[value.index()].definition
    else {
        return None;
    };
    Some(&body.blocks[block.index()].statements[statement as usize])
}

fn statement_may_complete<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    stmt: &NStatement<'db>,
) -> bool {
    match &stmt.kind {
        NStatementKind::Define {
            expr: NExpr::Call { callee, .. },
            ..
        } => semantic_may_return(db, SemanticInstance::new(db, callee.key)),
        NStatementKind::End { access } => {
            let Some(NStatementKind::Define {
                expr: NExpr::Call { callee, .. },
                ..
            }) = defining_statement(body, *access).map(|def| &def.kind)
            else {
                return true;
            };
            let instance = SemanticInstance::new(db, callee.key);
            !instance.is_projection(db) || slide_may_return(db, instance)
        }
        _ => true,
    }
}

/// Borrow and projection holds last until End. Runtime normalization can
/// remove every End, leaving only successful halts able to flush the copy.
fn lane_access_may_write_back<'db>(
    db: &'db dyn HirAnalysisDb,
    caller: SemanticInstance<'db>,
    body: &NormalizedBody<'db>,
    value: NValueId,
    projection: Option<SemanticInstance<'db>>,
) -> bool {
    let reach = access_reach(db, body, value);
    (reach.reaches_end && projection.is_none_or(|callee| slide_may_write_back(db, callee)))
        || statements_may_halt(db, caller, body, reach.statements)
}

struct AccessReach<'a, 'db> {
    reaches_end: bool,
    resumes: Vec<NBlockId>,
    statements: Vec<&'a NStatement<'db>>,
}

// Stop each path independently. An End on one branch does not rule out a
// successful halt with the access still live on another.
fn access_reach<'a, 'db>(
    db: &'db dyn HirAnalysisDb,
    body: &'a NormalizedBody<'db>,
    value: NValueId,
) -> AccessReach<'a, 'db> {
    let NValueDefinition::Statement { block, statement } = body.values[value.index()].definition
    else {
        unreachable!("lane access is defined by a statement")
    };
    access_reach_from(db, body, value, vec![(block, statement as usize + 1)])
}

fn access_reach_from<'a, 'db>(
    db: &'db dyn HirAnalysisDb,
    body: &'a NormalizedBody<'db>,
    value: NValueId,
    mut pending: Vec<(NBlockId, usize)>,
) -> AccessReach<'a, 'db> {
    let mut seen = FxHashSet::default();
    let mut statements = Vec::new();
    let mut reaches_end = false;
    let mut resumes = Vec::new();
    'blocks: while let Some((block, start)) = pending.pop() {
        if !seen.insert(block) {
            continue;
        }
        let data = &body.blocks[block.index()];
        for stmt in &data.statements[start..] {
            if matches!(stmt.kind, NStatementKind::End { access } if access == value) {
                reaches_end = true;
                continue 'blocks;
            }
            statements.push(stmt);
            if !statement_may_complete(db, body, stmt) {
                continue 'blocks;
            }
        }
        // A projection resumes only when its caller ends the access.
        if let NTerminatorKind::Yield { resume, .. } = &data.terminator.kind {
            resumes.push(resume.block);
        } else {
            pending.extend(
                data.terminator
                    .kind
                    .successors()
                    .into_iter()
                    .map(|succ| (succ.block, 0)),
            );
        }
    }
    AccessReach {
        reaches_end,
        resumes,
        statements,
    }
}

fn effect_may_write_back<'db>(
    db: &'db dyn HirAnalysisDb,
    caller: SemanticInstance<'db>,
    body: &NormalizedBody<'db>,
    result: NValueId,
    instance: SemanticInstance<'db>,
) -> bool {
    // Ordinary effects release on return. Projections keep the session open.
    (semantic_may_return(db, instance)
        && (!instance.is_projection(db)
            || lane_access_may_write_back(db, caller, body, result, Some(instance))))
        || may_halt_successfully(db, instance, HaltPhase::Entry)
}

fn payload_revert<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    key: SemanticInstanceKey<'db>,
) -> Option<SemanticInstanceKey<'db>> {
    let env = instance.key(db).impl_env(db);
    if let BodyOwner::Func(func, _) = key.owner(db)
        && let &[ty] = key.subst(db).generic_args(db)
        && runtime_builtin_func_kind(db, func)
            .is_some_and(RuntimeBuiltinFuncKind::is_panic_with_value)
        && !ty.has_param(db)
        && let Some(revert_key) =
            panic_payload_revert_key(db, env.normalization_scope(db), env.assumptions(db), ty)
                .ok()
                .flatten()
    {
        return Some(revert_key);
    }
    None
}

// MIR follows both ordinary and terminal calls. Only executable edges count
// here: taking a code region's address does not run the embedded contract.
fn statements_may_halt<'a, 'db: 'a>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    body: &NormalizedBody<'db>,
    statements: impl IntoIterator<Item = &'a NStatement<'db>>,
) -> bool {
    let mut calls = Vec::new();
    let mut slides = Vec::new();
    let drops = runtime_drop_elaboration(db, instance);
    generated_statement_callees(
        db,
        instance,
        body,
        drops.as_ref(),
        statements,
        CalleeMode::Halt(&mut slides),
        &mut calls,
    );
    calls
        .into_iter()
        .any(|(key, _)| may_halt_successfully(db, SemanticInstance::new(db, key), HaltPhase::Entry))
        || slides
            .into_iter()
            .any(|(callee, _)| slide_may_halt(db, callee))
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum HaltPhase {
    Entry,
    Slide,
    // A caller halts while this projection is suspended. Only flush holds.
    Unwind,
}

#[salsa::tracked(returns(copy), cycle_initial = halt_cycle_initial)]
fn may_halt_successfully<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    phase: HaltPhase,
) -> bool {
    if let BodyOwner::Func(func, _) = instance.key(db).owner(db)
        && let Some(kind) = runtime_builtin_func_kind(db, func)
    {
        if let Some(path) =
            kind.hash_routine_path(db.compilation_settings().target(db) == Target::Evm)
        {
            let Some(routine) = resolve_lib_func_path(db, func.scope(), path) else {
                return false;
            };
            let key = instance.key(db);
            let env = key.impl_env(db);
            return generated_callee_key(
                db,
                env.normalization_scope(db),
                env.assumptions(db),
                routine,
                None,
                key.subst(db).generic_args(db),
            )
            .is_ok_and(|key| {
                may_halt_successfully(db, SemanticInstance::new(db, key), HaltPhase::Entry)
            });
        }
        return matches!(
            kind,
            RuntimeBuiltinFuncKind::ReturnData
                | RuntimeBuiltinFuncKind::Stop
                | RuntimeBuiltinFuncKind::SelfDestruct
        );
    }
    let Ok(artifacts) = normalize_runtime_semantic_body(db, instance) else {
        return false;
    };
    let body = &artifacts.body;
    let reach = phase_reach(db, body, instance.is_projection(db), phase);
    statements_may_halt(db, instance, body, reach.statements)
}

struct PhaseReach<'a, 'db> {
    resumes: Vec<NBlockId>,
    statements: Vec<&'a NStatement<'db>>,
    returns: bool,
}

fn phase_reach<'a, 'db>(
    db: &'db dyn HirAnalysisDb,
    body: &'a NormalizedBody<'db>,
    is_projection: bool,
    phase: HaltPhase,
) -> PhaseReach<'a, 'db> {
    // MIR enters the ramp at the call and dispatches to a yield's resume
    // block only at End. A shared block can be reachable in both phases.
    let mut pending = match phase {
        _ if !is_projection => vec![body.entry],
        HaltPhase::Entry | HaltPhase::Unwind => vec![body.entry],
        HaltPhase::Slide => phase_reach(db, body, true, HaltPhase::Entry).resumes,
    };
    let mut seen = FxHashSet::default();
    let mut reach = PhaseReach {
        resumes: Vec::new(),
        statements: Vec::new(),
        returns: false,
    };
    'blocks: while let Some(block) = pending.pop() {
        if !seen.insert(block) {
            continue;
        }
        let data = &body.blocks[block.index()];
        for stmt in &data.statements {
            // The stopping statement can itself halt successfully.
            reach.statements.push(stmt);
            if !statement_may_complete(db, body, stmt) {
                continue 'blocks;
            }
        }
        let term = &data.terminator.kind;
        reach.returns |= matches!(term, NTerminatorKind::Return(_));
        if let NTerminatorKind::Yield { resume, .. } = term {
            reach.resumes.push(resume.block);
        } else {
            pending.extend(term.successors().into_iter().map(|succ| succ.block));
        }
    }
    reach
}

fn halt_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: SemanticInstance<'db>,
    _: HaltPhase,
) -> bool {
    false
}

#[derive(Default)]
struct BoundaryCallees<'db> {
    inputs: Vec<SemanticInstanceKey<'db>>,
    output: Option<SemanticInstanceKey<'db>>,
}

fn generated_boundary_callees<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> BoundaryCallees<'db> {
    let mut boundary = BoundaryCallees::default();
    if db.compilation_settings().target(db) != Target::Evm {
        return boundary;
    }
    match instance.key(db).owner(db) {
        BodyOwner::ContractInit { contract } => {
            boundary
                .inputs
                .extend(contract_init_decode_key(db, contract).ok().flatten());
        }
        BodyOwner::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => {
            if let Some(arm) = contract
                .recv(db, recv_idx)
                .and_then(|recv| recv.arm(db, arm_idx))
            {
                boundary
                    .inputs
                    .extend(recv_arm_decode_args_key(db, arm).ok().flatten());
                for field in recv_arm_field_decoders(db, arm).unwrap_or_default() {
                    boundary.inputs.push(field.decode);
                    boundary.inputs.extend(field.advance);
                }
                boundary.output = recv_arm_return_value_key(db, arm).ok().flatten();
            }
        }
        _ => {}
    }
    boundary
}

type ProjectionSessions<'db> = Vec<(SemanticInstance<'db>, SemOrigin<'db>)>;

enum CalleeMode<'a, 'db> {
    All,
    ConstEval(&'a mut ProjectionSessions<'db>),
    Unwind(&'a mut ProjectionSessions<'db>),
    ResumeHalt(&'a mut ProjectionSessions<'db>),
    Halt(&'a mut ProjectionSessions<'db>),
}

fn generated_statement_callees<'a, 'db: 'a>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    body: &NormalizedBody<'db>,
    drop_elaboration: Option<&DropElaboration>,
    statements: impl IntoIterator<Item = &'a NStatement<'db>>,
    mode: CalleeMode<'_, 'db>,
    callees: &mut Vec<(SemanticInstanceKey<'db>, SemOrigin<'db>)>,
) {
    let runtime = !matches!(mode, CalleeMode::All);
    let runtime_calls = matches!(mode, CalleeMode::Halt(_));
    let resume_halt = matches!(mode, CalleeMode::ResumeHalt(_));
    let unwind = resume_halt || matches!(mode, CalleeMode::Unwind(_));
    let mut sessions = match mode {
        CalleeMode::All => None,
        CalleeMode::Unwind(sessions)
        | CalleeMode::ResumeHalt(sessions)
        | CalleeMode::ConstEval(sessions)
        | CalleeMode::Halt(sessions) => Some(sessions),
    };
    let root = |owner| root_semantic_instance_key(db, owner).ok();
    let scope = instance.key(db).owner(db).scope();
    let assumptions = instance.assumptions(db);
    #[derive(Clone, Copy)]
    enum LaneAccess<'db> {
        Read,
        Write,
        ReadWrite,
        Release(SemOrigin<'db>),
    }

    let has_payload =
        |ty| !runtime_zero_sized_ty(db, instance, ty, false, &mut FxHashSet::default());
    // MIR erases a borrow's transport when its target has no payload.
    // An erased borrow neither opens a lane nor writes it back at End.
    let borrow_is_erased = |result: NValueId| {
        runtime
            && runtime_zero_sized_ty(
                db,
                instance,
                body.values[result.index()].ty,
                true,
                &mut FxHashSet::default(),
            )
    };
    // Each type's drop (and field-wise `self` drop) is followed once.
    let mut dropped = FxHashSet::default();
    for statement in statements {
        let mut visit = |place: &NPlace<'db>, access: LaneAccess<'db>| {
            for (idx, projection) in place.path.iter().enumerate() {
                let NDataProjection::Entry(_) = projection else {
                    continue;
                };
                let Some(collection) = body.place_prefix_ty(db, place, idx) else {
                    continue;
                };
                let collection = instance.normalized_ty(db, collection);
                let locate = core_method_callee_key(
                    db,
                    scope,
                    assumptions,
                    &["ops", "StateIndex"],
                    "locate",
                    vec![collection],
                );
                let methods: &[&str] = if drop_elaboration.is_some() {
                    match access {
                        LaneAccess::Read => &["get"],
                        LaneAccess::Release(_) => &["set"],
                        LaneAccess::ReadWrite => &["get", "set"],
                        LaneAccess::Write => {
                            if idx + 1 == place.path.len() {
                                &["set"]
                            } else {
                                &["get", "set"]
                            }
                        }
                    }
                } else {
                    &["get", "set"]
                };
                let codec_args = instance
                    .state_index_lanes(db, collection)
                    .zip(body.place_prefix_ty(db, place, idx + 1))
                    .map(|(lanes, element)| vec![lanes.codec, instance.normalized_ty(db, element)]);
                let codec = codec_args.into_iter().flat_map(|args| {
                    methods.iter().map(move |name| {
                        core_method_callee_key(
                            db,
                            scope,
                            assumptions,
                            &["ops", "LaneCodec"],
                            name,
                            args.clone(),
                        )
                    })
                });
                // End may be synthetic. Attribute write-back to the original access so
                // a same-phase release and its borrow report a single diagnostic.
                let origin = match access {
                    LaneAccess::Release(origin) => origin,
                    _ => statement.origin,
                };
                callees.extend(
                    iter::once(locate)
                        .filter(|_| !matches!(access, LaneAccess::Release(_)))
                        .chain(codec)
                        .filter_map(Result::ok)
                        .map(|key| (key, origin)),
                );
            }
        };
        let place_is_lane_entry = |place: &NPlace<'db>| {
            place
                .path
                .as_slice()
                .iter()
                .rposition(|projection| matches!(projection, NDataProjection::Entry(_)))
                .is_some_and(|idx| {
                    body.place_prefix_ty(db, place, idx).is_some_and(|ty| {
                        instance
                            .state_index_lanes(db, instance.normalized_ty(db, ty))
                            .is_some()
                    })
                })
        };
        // End runs the slide. MIR's unwind_halts instead flushes the same
        // copies at suspension without executing any slide statements.
        if unwind || matches!(statement.kind, NStatementKind::End { .. }) {
            let Some(sessions) = sessions.as_mut() else {
                continue;
            };
            let (access, def) = match &statement.kind {
                NStatementKind::Define { result, .. } => (*result, statement),
                NStatementKind::End { access } if !unwind => {
                    let Some(def) = defining_statement(body, *access) else {
                        continue;
                    };
                    (*access, def)
                }
                _ => continue,
            };
            let NStatementKind::Define { expr, .. } = &def.kind else {
                continue;
            };
            let held = || {
                if !unwind {
                    return true;
                }
                let resumes = access_reach(db, body, access).resumes;
                if !resume_halt || resumes.is_empty() {
                    return !resumes.is_empty();
                }
                let starts = resumes.into_iter().map(|block| (block, 0)).collect();
                statements_may_halt(
                    db,
                    instance,
                    body,
                    access_reach_from(db, body, access, starts).statements,
                )
            };
            match expr {
                NExpr::Borrow {
                    place,
                    kind: BorrowKind::Mut,
                    ..
                } if !borrow_is_erased(access)
                    && body.access_is_used(access)
                    && place_is_lane_entry(place)
                    && held() =>
                {
                    visit(place, LaneAccess::Release(def.origin))
                }
                NExpr::Call {
                    callee,
                    effect_args,
                    ..
                } => {
                    let callee = SemanticInstance::new(db, callee.key);
                    if callee.is_projection(db) && held() {
                        sessions.push((callee, statement.origin));
                        for arg in effect_args {
                            if arg.required_mut
                                && place_is_lane_entry(&arg.place)
                                && !effect_is_erased(db, callee, arg.binding_idx)
                                && (unwind || slide_may_write_back(db, callee))
                            {
                                visit(&arg.place, LaneAccess::Release(def.origin));
                            }
                        }
                    }
                }
                _ => {}
            }
            continue;
        }
        match &statement.kind {
            NStatementKind::Define { result, expr } => {
                match expr {
                    NExpr::Load { place, .. } => {
                        if !runtime || has_payload(body.values[result.index()].ty) {
                            visit(place, LaneAccess::Read);
                        }
                    }
                    NExpr::MakeView { place, .. } => {
                        // MIR's normalized_view_class erases even used views of empty places.
                        if runtime && !has_payload(place.ty) {
                            continue;
                        }
                        let dead = drop_elaboration.is_some()
                            && !body.access_is_used(*result)
                            && (place_is_lane_entry(place)
                                || !body.roots.iter().any(|root| {
                                    matches!(
                                        root.kind,
                                        NRootKind::CapabilityRepresentation { carrier }
                                            if carrier == *result
                                    )
                                }));
                        if !dead {
                            visit(place, LaneAccess::Read);
                        }
                    }
                    NExpr::Borrow { place, kind, .. } => {
                        let dead = drop_elaboration.is_some()
                            && !body.access_is_used(*result)
                            && place_is_lane_entry(place);
                        if !dead && !borrow_is_erased(*result) {
                            let access = match kind {
                                BorrowKind::Mut
                                    if !runtime_calls
                                        && (drop_elaboration.is_none()
                                            || !place_is_lane_entry(place)
                                            || lane_access_may_write_back(
                                                db, instance, body, *result, None,
                                            )) =>
                                {
                                    LaneAccess::ReadWrite
                                }
                                BorrowKind::Mut | BorrowKind::Ref => LaneAccess::Read,
                            };
                            visit(place, access);
                        }
                    }
                    NExpr::Call {
                        callee,
                        effect_args,
                        ..
                    } => {
                        let callee = SemanticInstance::new(db, callee.key);
                        for arg in effect_args {
                            if drop_elaboration.is_some()
                                && effect_is_erased(db, callee, arg.binding_idx)
                            {
                                continue;
                            }
                            let access = if arg.required_mut
                                && (if runtime_calls {
                                    !callee.is_projection(db) && semantic_may_return(db, callee)
                                } else {
                                    drop_elaboration.is_none()
                                        || !place_is_lane_entry(&arg.place)
                                        || effect_may_write_back(
                                            db, instance, body, *result, callee,
                                        )
                                }) {
                                LaneAccess::ReadWrite
                            } else {
                                LaneAccess::Read
                            };
                            visit(&arg.place, access);
                        }
                    }
                    NExpr::Forward { .. }
                    | NExpr::ProjectValue { .. }
                    | NExpr::StructuralRepack { .. }
                    | NExpr::CodeRegionRef { .. }
                    | NExpr::Const(_)
                    | NExpr::Unary { .. }
                    | NExpr::Binary { .. }
                    | NExpr::PointerCast { .. }
                    | NExpr::ScalarCast { .. }
                    | NExpr::ArrayRepeat { .. }
                    | NExpr::ConstructType { .. }
                    | NExpr::AggregateMake { .. }
                    | NExpr::EnumMake { .. }
                    | NExpr::GetEnumTag { .. }
                    | NExpr::IsEnumVariant { .. }
                    | NExpr::CodeRegionOffset { .. }
                    | NExpr::ItemQuote { .. }
                    | NExpr::CodeRegionLen { .. } => {}
                }
                if runtime_calls {
                    if let NExpr::Call { callee, .. } = expr {
                        callees.push((callee.key, statement.origin));
                        if let Some(key) = payload_revert(db, instance, callee.key) {
                            callees.push((key, statement.origin));
                        }
                    }
                } else if let NExpr::CodeRegionRef { region }
                | NExpr::CodeRegionOffset {
                    target: SemanticCodeRegionTarget::Resolved(region),
                }
                | NExpr::CodeRegionLen {
                    target: SemanticCodeRegionTarget::Resolved(region),
                } = expr
                {
                    let SemanticCodeRegionRef::ManualContractRoot { func } = region;
                    callees.extend(
                        root(BodyOwner::Func(*func, None)).map(|key| (key, statement.origin)),
                    );
                }
            }
            NStatementKind::Store { destination, .. } => visit(destination, LaneAccess::Write),
            NStatementKind::Drop { target } => {
                if drop_elaboration.is_some() {
                    dropped.clear();
                }
                let ty = match target {
                    NDropTarget::Place(place) => place.ty,
                    NDropTarget::Value(value) => body.values[value.index()].ty,
                };
                let drops_own_self = match instance.key(db).owner(db) {
                    BodyOwner::Func(func, _) if implements_drop(db, func) => match target {
                        NDropTarget::Value(value) => matches!(
                            body.values[value.index()].definition,
                            NValueDefinition::EntryParam { param: 0 }
                        ),
                        NDropTarget::Place(place) => {
                            place.path.is_empty()
                                && matches!(
                                    place.base,
                                    NPlaceBase::Root(root)
                                        if matches!(
                                            body.roots[root.index()].kind,
                                            NRootKind::ParamPlace { param: 0 }
                                        )
                                )
                        }
                    },
                    _ => false,
                };
                // Destroying a value runs the `drop` of each part whose type
                // implements `Drop`, and that `drop` destroys its `self`
                // field by field.
                let mut reads_source = drop_elaboration.is_none();
                let mut destructors = Vec::new();
                let mut parts: Vec<_> = match drop_elaboration {
                    Some(elaboration) => elaboration
                        .parts(statement.id)
                        .iter()
                        .map(|part| {
                            let part_ty = instance
                                .normalized_ty(db, drop_part_ty(db, instance, ty, &part.path));
                            // MIR tests variant guards before destroying the part.
                            if part
                                .path
                                .iter()
                                .any(|step| matches!(step, DropStep::Variant { .. }))
                                && db.runtime_needs_drop(part_ty)
                            {
                                reads_source = true;
                            }
                            (part_ty, drops_own_self && part.path.is_empty())
                        })
                        .collect(),
                    None => vec![(instance.normalized_ty(db, ty), false)],
                };
                while let Some((ty, field_wise)) = parts.pop() {
                    if drop_elaboration.is_some() && !field_wise && !db.runtime_needs_drop(ty) {
                        continue;
                    }
                    if !dropped.insert((ty, field_wise))
                        || ty.is_uninhabited_in(db, Some(scope), assumptions)
                        || ty_destructor_status(db, scope, assumptions, ty)
                            == DestructorStatus::Trivial
                    {
                        continue;
                    }
                    if !field_wise
                        && ty
                            .adt_def(db)
                            .is_some_and(|adt| adt_drop_impl(db, adt.adt_ref(db)).is_some())
                    {
                        // MIR read_part supplies an erased argument without
                        // resolving the place, but still calls the destructor.
                        reads_source = reads_source || has_payload(ty);
                        destructors.extend(
                            core_method_callee_key(
                                db,
                                scope,
                                assumptions,
                                &["ops", "Drop"],
                                "drop",
                                vec![ty],
                            )
                            .ok()
                            .map(|key| (key, statement.origin)),
                        );
                        if drop_elaboration.is_some() {
                            continue;
                        }
                    }
                    // An array's elements share their type.
                    if ty.is_array(db)
                        && let Some(len) = ty.array_len(db)
                    {
                        // MIR hoists the array source before looping over elements.
                        let element = instance.normalized_ty(db, ty.generic_args(db)[0]);
                        if len > 1 && !reads_source && db.runtime_needs_drop(element) {
                            reads_source = has_payload(ty);
                        }
                        parts.extend((len > 0).then_some((element, false)));
                    } else if let Some(adt) = ty.adt_def(db)
                        && matches!(adt.adt_ref(db), AdtRef::Enum(_))
                    {
                        for variant in 0..adt.fields(db).len() as u16 {
                            if ty.is_enum_variant_uninhabited_in(
                                db,
                                usize::from(variant),
                                Some(scope),
                                assumptions,
                            ) {
                                continue;
                            }
                            let fields = instance.normalized_enum_variant_field_tys(
                                db,
                                ty,
                                VariantIndex(variant),
                            );
                            // MIR guards the variant even for an erased payload,
                            // but skips the tag test if no field needs destruction.
                            reads_source |=
                                fields.iter().any(|&field| db.runtime_needs_drop(field));
                            parts.extend(fields.into_iter().map(|&ty| (ty, false)));
                        }
                    } else {
                        parts.extend(
                            drop_components(db, instance, ty)
                                .into_iter()
                                .map(|(_, ty)| (ty, false)),
                        );
                    }
                }
                if reads_source && let NDropTarget::Place(place) = target {
                    visit(place, LaneAccess::Read);
                }
                callees.extend(destructors);
            }
            NStatementKind::End { .. } => unreachable!(),
            NStatementKind::CheckIndex { .. } => {}
        }
    }
}

struct ReachedConstEvalFailure<'db> {
    const_owner: BodyOwner<'db>,
    failure: EvalFailure<'db>,
    call: Option<SemanticDiagnosticSpan<'db>>,
}

impl DiagnosticVoucher for ReachedConstEvalFailure<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        const_eval_failure_diagnostic(
            db,
            self.const_owner,
            self.failure.clone(),
            self.call.clone(),
        )
        .unwrap_or_else(|| {
            CompleteDiagnostic::new(
                Severity::Error,
                "compile-time constant evaluation failed".to_string(),
                Vec::new(),
                Vec::new(),
                GlobalErrorCode::new(DiagnosticPass::TypeDefinition, 73),
            )
        })
    }
}

/// A definite destructor takes priority over any unresolved part. Return
/// the first type still needed to prove trivial destruction, if any.
pub(crate) fn check_const_drops<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    drops: &DropElaboration,
) -> Result<Option<TyId<'db>>, SemanticDiagnosticId<'db>> {
    if drops.drops.iter().all(|(_, parts)| parts.is_empty()) {
        return Ok(None);
    }
    let body = &normalize_semantic_body(db, instance)
        .expect("body already passed access checking")
        .body;
    let owner = instance.key(db).owner(db);
    let assumptions = instance.assumptions(db);
    let mut unresolved = None;
    for statement in body.blocks.iter().flat_map(|block| &block.statements) {
        let NStatementKind::Drop { target } = &statement.kind else {
            continue;
        };
        let ty = match target {
            NDropTarget::Place(place) => place.ty,
            NDropTarget::Value(value) => body.values[value.index()].ty,
        };
        for part in drops.parts(statement.id) {
            let part_ty = instance.normalized_ty(db, drop_part_ty(db, instance, ty, &part.path));
            match ty_destructor_status(db, owner.scope(), assumptions, part_ty) {
                DestructorStatus::Trivial => continue,
                DestructorStatus::Unresolved => {
                    unresolved.get_or_insert(part_ty);
                    continue;
                }
                DestructorStatus::HasDrop => {}
            }
            let fallback_origin = match statement.origin {
                SemOrigin::Synthetic => match target {
                    NDropTarget::Place(place) => match place.origin {
                        SemOrigin::Synthetic => match place.base {
                            NPlaceBase::Root(root) => body.roots[root.index()].origin,
                            _ => SemOrigin::Body(owner),
                        },
                        origin => origin,
                    },
                    NDropTarget::Value(value) => body.values[value.index()].origin,
                },
                origin => origin,
            };
            let origin = if matches!(fallback_origin, SemOrigin::Synthetic) {
                SemOrigin::Body(owner)
            } else {
                fallback_origin
            };
            return Err(SemanticDiagnosticId::new(
                db,
                SemanticDiagnostic::new(
                    instance,
                    SemanticDiagnosticKind::ConstDestructor,
                    format!(
                        "destroying `{}` may run a `Drop` implementation, which compile-time code cannot",
                        ty.pretty_print(db)
                    ),
                    SemanticDiagnosticSpan::OriginWithTemplateFallback {
                        owner,
                        template_owner: body.template_owner,
                        origin,
                    },
                ),
            ));
        }
    }
    Ok(unresolved)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_db::{HirAnalysisTestDb, find_func};

    fn native_target_diags(source: &str) -> String {
        use common::InputDb;
        use salsa::Setter;

        let mut db = HirAnalysisTestDb::default();
        db.compilation_settings()
            .set_target(&mut db)
            .to(Target::Native);
        let file = db.new_stand_alone("closure_effects.fe".into(), source);
        let (module, _) = db.top_mod(file);
        let diags = collect_semantic_access_diagnostic_vouchers(&db, module);
        crate::test_db::format_diagnostics(&db, &diags)
    }

    #[test]
    fn target_closure_ordinary_effect_does_not_alias_outer_host() {
        let diags = native_target_diags(
            "use std::native::Host\nfn helper() uses (h: Host, n: u32) { let f = || n }",
        );
        assert!(diags.is_empty(), "{diags}");
    }

    #[test]
    fn target_closure_unkeyed_provider_uses_its_own_effect_row() {
        let diags = native_target_diags(
            "use std::native::Host\nfn helper() uses (h: Host, n: u32) { let f = || with (n) { 1u32 } }",
        );
        assert!(diags.is_empty(), "{diags}");
    }

    #[test]
    fn target_closure_host_cannot_be_used_as_a_value() {
        let diags = native_target_diags(
            "use std::native::Host\nfn helper() uses (n: u32, h: Host) { let f = || h }",
        );
        assert!(
            diags.contains("error[3-0101]") && diags.contains("a value expression"),
            "{diags}"
        );
    }

    #[test]
    fn cold_executable_flow_for_recursive_projection() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "recursive_projection.fe".into(),
            r#"fn projected() -> mut u32 uses (x: mut u32) {
    yield mut x
    helper()
}
fn update(_ x: mut u32) { x = 1 }
fn helper() uses (x: mut u32) {
    update(mut projected())
}"#,
        );
        let (module, _) = db.top_mod(file);
        let owner = BodyOwner::Func(find_func(&db, module, "projected"), None);
        // Use the effect bindings from the recursive call, which can give
        // projected a different query key from its identity instance.
        let helper = BodyOwner::Func(find_func(&db, module, "helper"), None);
        let helper = SemanticInstance::new(&db, identity_semantic_instance_key(&db, helper));
        let callee = helper
            .callees(&db)
            .iter()
            .find(|callee| callee.key.owner(&db) == owner)
            .unwrap();
        let projected = SemanticInstance::new(&db, callee.key);

        // Query flow before diagnostics can populate the return summaries.
        let flow = semantic_executable_control_flow(&db, projected).unwrap();
        assert!(
            flow.0
                .iter()
                .any(|block| matches!(block, ExecutableBlock::Diverges(_)))
        );
    }
}
