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
mod trust;

use std::{collections::VecDeque, fmt, iter};

use common::{compilation::Target, diagnostics::CompleteDiagnostic};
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
            EvidenceBuilder, PackageEvidence, SConst, SExpr, SStmtKind, SemOrigin,
            SemanticCodeRegionRef, SemanticCodeRegionTarget, SemanticInstance, SemanticInstanceKey,
            contract_init_decode_key, core_method_callee_key,
            diagnostics::{
                BlockedSemanticBody, SemanticDiagnosticId, SemanticDiagnosticSpan,
                SemanticNormalizationFailure,
            },
            identity_semantic_instance_key,
            normalized::{
                NBlockId, NDataProjection, NDropTarget, NExpr, NPlace, NPlaceBase, NStatementId,
                NStatementKind, NormalizedBody, SemanticBodyAdmission, normalize_semantic_body,
                runtime_semantic_body_admission, semantic_body_admission,
            },
            panic_payload_revert_key, recv_arm_decode_args_key, recv_arm_field_decoders,
            recv_arm_return_value_key, root_semantic_instance_key,
        },
        ty::{
            corelib::{RuntimeBuiltinFuncKind, runtime_builtin_func_kind},
            drop_glue::{adt_drop_impl, ty_has_drop_glue},
            provider::AddressSpace,
            ty_check::{
                BodyOwner, ReturnProjectionStep, contract_selector_evaluations,
                declaration_const_evaluations, declaration_evaluation_evidence,
            },
        },
    },
    hir_def::{Contract, ItemKind, StmtId, TopLevelMod},
};

use self::trust::declaration_judged;
pub use self::trust::{IncompleteTrustCheck, TrustSite, UntrustedUnsafeUse};
pub(crate) use self::trust::{
    candidate_binding_evidence, candidate_projection_evidence, const_selection_reliance,
    entry_evidence, unsafe_entry_site,
};
use self::{
    check::{access_components, drop_components},
    place::Step,
    trust::{DirectCall, UnsafeTrust, instance_ctfe_evidence},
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
    collect_semantic_access_with_blocked(db, top_mod, &mut Vec::new())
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
            ItemKind::Contract(contract) => owners.extend(contract_bodies(db, *contract)),
            ItemKind::Mod(_)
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
    // Each instance carries the call in the module's own code that reached
    // it, `None` for the module's own bodies, and whether it runs only at
    // compile time: a constant's body, and what that body calls. What
    // compile-time code used is judged by the evidence of the evaluation
    // that its declaration check makes, not by the static descent into the
    // functions it calls, so a branch it does not take is not judged. A build enters an entry with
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
                        || func.manual_contract_root_attr(db).is_some()
                }
                BodyOwner::ContractInit { .. } | BodyOwner::ContractRecvArm { .. } => true,
                BodyOwner::Func(..)
                | BodyOwner::Const(_)
                | BodyOwner::AnonConstBody { .. }
                | BodyOwner::Closure { .. } => false,
            };
            let root = entry
                .then(|| root_semantic_instance_key(db, owner).ok())
                .flatten();
            iter::once(identity_semantic_instance_key(db, owner)).chain(root)
        })
        .map(|key| {
            let compile_time = matches!(
                key.owner(db),
                BodyOwner::Const(_) | BodyOwner::AnonConstBody { .. }
            );
            (
                SemanticInstance::new(db, key),
                None::<SemanticDiagnosticSpan>,
                compile_time,
                None::<DirectCall>,
            )
        })
        .collect();
    // Warnings are reported once, for the module's own bodies.
    let own: FxHashSet<_> = pending
        .iter()
        .map(|(instance, _, _, _)| *instance)
        .collect();
    let trust = UnsafeTrust::for_root(db, top_mod).filter(|trust| {
        // Keep the oracle's evidence production and recording path intact.
        // Only this diagnostic walk can omit evidence for an all-trusted root.
        crate::analysis::semantic::ctfe::oracle::enabled() || !trust.covers_reachable_unsafe(db)
    });
    let mut seen = FxHashSet::default();
    let mut seen_diags = FxHashSet::default();
    let mut seen_untrusted = FxHashSet::default();
    let mut incomplete = FxHashSet::default();
    let mut seen_contracts = FxHashSet::default();
    // An instance reached both as run-time code and as compile-time code is
    // walked in each state for trust, but its ordinary warnings are reported once.
    let mut warned = FxHashSet::default();
    let mut diags: Vec<Box<dyn DiagnosticVoucher + 'db>> = Vec::new();
    // What the checks of the module's own declarations evaluate is judged where
    // the declaration is, by the one function that lists it
    // (`declaration_judged`). (A function's body and signature are judged with
    // the function.)
    if let Some(trust) = &trust {
        for &item in top_mod
            .all_items(db)
            .iter()
            .filter(|item| item.top_mod(db) == top_mod)
        {
            for (place, evidence) in declaration_judged(db, item) {
                diags.extend(trust.judge_request(
                    db,
                    evidence,
                    place,
                    &mut seen_untrusted,
                    &mut incomplete,
                ));
            }
        }
    }
    while let Some((instance, call, compile_time, incoming)) = pending.pop_front() {
        if !seen.insert((instance, compile_time)) {
            continue;
        }
        let owner = instance.key(db).owner(db);
        // A body of the module itself is judged where it runs: its own unsafe
        // code is trusted, but what its entry relies on is not.
        if let Some(trust) = trust.as_ref().filter(|_| !compile_time) {
            let sites = trust.untrusted_sites(db, instance);
            if !sites.is_empty() {
                let call = call.clone().unwrap_or_else(|| body_span(owner));
                for (site, author) in sites {
                    if seen_untrusted.insert((author, call.clone())) {
                        diags.push(Box::new(UntrustedUnsafeUse {
                            root: top_mod.ingot(db),
                            call: call.clone(),
                            user: owner,
                            site,
                            author,
                            through: None,
                        }));
                    }
                }
            }
        }
        // A contract of another package that this module's code receives
        // messages for, or creates, is checked and built for this package: what
        // its declaration evaluates (its slots, the selectors of the variants it
        // receives) is judged where it is reached, the first time.
        if let Some(trust) = trust.as_ref().filter(|_| !compile_time)
            && let BodyOwner::ContractInit { contract }
            | BodyOwner::ContractRecvArm { contract, .. } = owner
            && contract.top_mod(db).ingot(db) != top_mod.ingot(db)
            && seen_contracts.insert(contract)
        {
            let requesting = call.clone().unwrap_or_else(|| body_span(owner));
            let evaluations = declaration_const_evaluations(db, ItemKind::Contract(contract))
                .into_iter()
                .chain(
                    contract_selector_evaluations(db, contract)
                        .into_iter()
                        .map(|(_, evaluation)| evaluation),
                );
            for evaluation in evaluations {
                diags.extend(trust.judge_request(
                    db,
                    declaration_evaluation_evidence(db, evaluation),
                    requesting.clone(),
                    &mut seen_untrusted,
                    &mut incomplete,
                ));
            }
        }
        // The constants it names run at compile time, wherever its code
        // runs: what they used is judged here, at the place that names them.
        if let Some(trust) = trust.as_ref().filter(|_| !compile_time) {
            let mut reported_here = EvidenceBuilder::default();
            let (entries, forwarded) = instance_ctfe_evidence(db, instance, incoming);
            for &(origin, evidence, constant_ingot) in entries {
                // The only place where ownership of evidence is decided. Report
                // law: a denial for an author may be left out only when another
                // denial for that author is emitted for this package. So the
                // authors that the checked package's own check of the declaration
                // already answered for are taken out of the use's evidence, by
                // comparing the two; what the declaration could not have judged,
                // the proofs that select an implementation for the use's own
                // arguments, stays and is reported at the use.
                let owned = constant_ingot
                    .and_then(|declared| declared.judged_evidence(db, top_mod.ingot(db)));
                // Self-test of the completeness check, which changes no
                // verdict: with `FE_TRUST_ORACLE_SELFTEST=hide-use-denials`
                // the denials of a use whose declaration judged something are
                // reported as usual but left out of the record that the check
                // compares evidence with, as if the walk had dropped them, so
                // that the check can be seen to fire.
                let hide_denials = owned.is_some()
                    && crate::analysis::semantic::ctfe::oracle::selftest_hide_use_denials();
                let evidence = match owned {
                    Some(owned) => evidence.without_authors(db, owned),
                    None => evidence,
                };
                if evidence.is_empty() {
                    continue;
                }
                // Written occurrences and specific expression/statement origins have
                // their own requesting span, even when an earlier entry names the same
                // author; `judge_request` deduplicates by `(author, requesting)`. Only
                // a fallback body entry can be covered by an earlier report without a
                // specific site.
                let written = constant_ingot
                    .filter(|declared| declared.ingot == top_mod.ingot(db))
                    .and_then(|declared| declared.written_span(db));
                let fallback_body = written.is_none()
                    && matches!(origin, SemOrigin::Body(_) | SemOrigin::Synthetic);
                let evidence = if fallback_body {
                    evidence.without_authors(db, reported_here.finish(db))
                } else {
                    evidence
                };
                if evidence.is_empty() {
                    continue;
                }
                let requesting = written
                    .map(SemanticDiagnosticSpan::Written)
                    .or_else(|| call.clone())
                    .unwrap_or(SemanticDiagnosticSpan::Origin { owner, origin });
                // Only the self-test copies the denials.
                let mut hidden = hide_denials.then(|| seen_untrusted.clone());
                let seen = hidden.as_mut().unwrap_or(&mut seen_untrusted);
                diags.extend(trust.judge_request(db, evidence, requesting, seen, &mut incomplete));
                reported_here.union(db, evidence);
            }
            if let Some((caller, _)) = incoming {
                diags.extend(trust.judge_request(
                    db,
                    *forwarded,
                    body_span(caller.owner(db)),
                    &mut seen_untrusted,
                    &mut incomplete,
                ));
            }
        }
        match body_check(db, instance) {
            SemanticAccessCheckResult::Ok { warnings, .. } => {
                if own.contains(&instance) && warned.insert(instance) {
                    diags.extend(
                        warnings
                            .iter()
                            .map(|diag| Box::new(*diag) as Box<dyn DiagnosticVoucher + 'db>),
                    );
                }
                let generated = generated_callees(db, instance);
                // The lanes of a collection it indexes are found by evaluating
                // the codec's `BITS`.
                if let Some(trust) = trust.as_ref().filter(|_| !compile_time) {
                    for &(origin, evidence) in &generated.lanes {
                        let requesting = call
                            .clone()
                            .unwrap_or(SemanticDiagnosticSpan::Origin { owner, origin });
                        diags.extend(trust.judge_request(
                            db,
                            evidence,
                            requesting,
                            &mut seen_untrusted,
                            &mut incomplete,
                        ));
                    }
                }
                let entry_call = call.clone();
                let callees: Vec<_> = match call {
                    Some(call) => instance
                        .callees(db)
                        .iter()
                        .map(|callee| callee.key)
                        .chain(generated.callees.iter().map(|&(key, _)| key))
                        .map(|key| (key, call.clone(), None))
                        .collect(),
                    None => {
                        // The compiler's own statements, such as the drops that
                        // drop elaboration inserts, have no place in the text:
                        // they stand for the body that runs them.
                        let at = |origin| match origin {
                            SemOrigin::Synthetic => body_span(owner),
                            origin => SemanticDiagnosticSpan::Origin { owner, origin },
                        };
                        let calls = instance.call_sites(db).iter().filter_map(|(&expr, site)| {
                            Some((
                                site.callee?.key,
                                at(SemOrigin::Expr(expr)),
                                Some((instance.key(db), expr)),
                            ))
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
                                            None,
                                        ))
                                    })
                                })
                            });
                        let generated = generated
                            .callees
                            .iter()
                            .map(|&(key, origin)| (key, at(origin), None));
                        calls.chain(loops).chain(generated).collect()
                    }
                };
                pending.extend(callees.into_iter().map(|(key, call, incoming)| {
                    (
                        SemanticInstance::new(db, key),
                        Some(call),
                        compile_time,
                        incoming,
                    )
                }));
                // A constant the body names runs at compile time: its body, and
                // what it calls, are checked as the body that names it is, and
                // what they use is judged by the evidence of the evaluation.
                pending.extend(generated.consts.iter().map(|&(key, origin)| {
                    let at = match &entry_call {
                        Some(call) => call.clone(),
                        None => match origin {
                            SemOrigin::Synthetic => body_span(owner),
                            origin => SemanticDiagnosticSpan::Origin { owner, origin },
                        },
                    };
                    (SemanticInstance::new(db, key), Some(at), true, None)
                }));
            }
            SemanticAccessCheckResult::Blocked(body) => blocked.push(body.clone()),
            SemanticAccessCheckResult::Err(diag) => {
                if seen_diags.insert(*diag) {
                    diags.push(Box::new(*diag));
                }
            }
        }
    }
    if crate::analysis::semantic::ctfe::oracle::enabled()
        && let Some(trust) = &trust
    {
        trust.record_oracle_denials(db, &seen_untrusted);
    }
    diags
}

/// Compares package-wide recorded oracle evidence against denials collected
/// across all modules of `top_mod`'s ingot, reporting any unjudged packages.
pub fn report_trust_oracle_unjudged<'db>(db: &'db dyn HirAnalysisDb, top_mod: TopLevelMod<'db>) {
    if crate::analysis::semantic::ctfe::oracle::enabled()
        && let Some(trust) = UnsafeTrust::for_root(db, top_mod)
    {
        trust.report_unjudged(db);
    }
}

/// What a drop of `target` is attributed to: the statement, or for a drop at
/// the end of a scope, which has no syntax of its own, where the dropped value
/// was defined, or else the body.
fn drop_origin<'db>(
    owner: BodyOwner<'db>,
    body: &NormalizedBody<'db>,
    statement: SemOrigin<'db>,
    target: &NDropTarget<'db>,
) -> SemOrigin<'db> {
    let defined = match target {
        NDropTarget::Value(value) => body.values[value.index()].origin,
        NDropTarget::Place(place) => match place.base {
            NPlaceBase::Root(root) => body.roots[root.index()].origin,
            NPlaceBase::CapabilityTarget { .. } | NPlaceBase::Deref { .. } => place.origin,
        },
    };
    [statement, defined]
        .into_iter()
        .find(|origin| !matches!(origin, SemOrigin::Synthetic))
        .unwrap_or(SemOrigin::Body(owner))
}

/// The body of `owner` as the place of something it runs.
fn body_span(owner: BodyOwner<'_>) -> SemanticDiagnosticSpan<'_> {
    SemanticDiagnosticSpan::Origin {
        owner,
        origin: SemOrigin::Body(owner),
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

/// What an instance generates: the callees its statements stand for, and the
/// unsafe code that finding the lanes of each collection it indexes used
/// (`LaneCodec::BITS`), each with the indexing statement.
#[derive(Default)]
struct GeneratedCallees<'db> {
    callees: Vec<(SemanticInstanceKey<'db>, SemOrigin<'db>)>,
    /// The constants the body names, which run at compile time.
    consts: Vec<(SemanticInstanceKey<'db>, SemOrigin<'db>)>,
    lanes: Vec<(SemOrigin<'db>, PackageEvidence<'db>)>,
}

/// The instances the compiler runs for `instance` that no semantic call site
/// records, each with the statement or body that makes it run:
/// - for each entry of a place it names, the collection's
///   `StateIndex::locate` and, for a collection that packs its elements
///   into lanes, its codec's `get` and `set`;
/// - for each value it drops, the `Drop::drop` of each part of it whose
///   type implements `Drop`;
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
) -> GeneratedCallees<'db> {
    let root = |owner| root_semantic_instance_key(db, owner).ok();
    if let Some((_, contract)) = instance.contract_metadata(db) {
        let owner = instance.key(db).owner(db);
        return GeneratedCallees {
            callees: contract_bodies(db, contract)
                .filter_map(root)
                .map(|key| (key, SemOrigin::Body(owner)))
                .collect(),
            consts: Vec::new(),
            lanes: Vec::new(),
        };
    }
    let SemanticBodyAdmission::Ready(admitted) = semantic_body_admission(db, instance) else {
        return GeneratedCallees::default();
    };
    let body = admitted.body(db);
    let owner = instance.key(db).owner(db);
    let scope = owner.scope();
    let assumptions = instance.assumptions(db);
    // Admission folds constants, so the constants the body names are found
    // before it. They run at compile time, so their bodies are walked for their
    // ordinary diagnostics but not judged for trust (`compile_time`).
    let consts: Vec<(SemanticInstanceKey<'db>, SemOrigin<'db>)> = instance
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
    let mut callees: Vec<(SemanticInstanceKey<'db>, SemOrigin<'db>)> = Vec::new();
    let mut lanes: Vec<(SemOrigin<'db>, PackageEvidence<'db>)> = Vec::new();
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
    // Only the EVM builds contracts.
    if db.compilation_settings().target(db) == Target::Evm {
        let boundary = match owner {
            BodyOwner::ContractInit { contract } => vec![contract_init_decode_key(db, contract)],
            BodyOwner::ContractRecvArm {
                contract,
                recv_idx,
                arm_idx,
            } => contract
                .recv(db, recv_idx)
                .and_then(|recv| recv.arm(db, arm_idx))
                .map_or_else(Vec::new, |arm| {
                    let mut calls = vec![
                        recv_arm_decode_args_key(db, arm),
                        recv_arm_return_value_key(db, arm),
                    ];
                    for field in recv_arm_field_decoders(db, arm).unwrap_or_default() {
                        calls.push(Ok(Some(field.decode)));
                        calls.push(Ok(field.advance));
                    }
                    calls
                }),
            BodyOwner::Func(..)
            | BodyOwner::Const(_)
            | BodyOwner::AnonConstBody { .. }
            | BodyOwner::Closure { .. } => Vec::new(),
        };
        callees.extend(
            boundary
                .into_iter()
                .filter_map(|key| key.ok().flatten())
                .map(|key| (key, SemOrigin::Body(owner))),
        );
    }
    // Each type's drop is followed once, whichever drop reaches it first.
    let mut dropped = FxHashSet::default();
    for statement in body.blocks.iter().flat_map(|block| &block.statements) {
        let mut visit = |place: &NPlace<'db>| {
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
                let found = instance.state_index_lanes_evaluated(db, collection);
                if !found.evidence.is_empty() {
                    lanes.push((statement.origin, found.evidence));
                }
                let codec_args = found
                    .lanes
                    .zip(body.place_prefix_ty(db, place, idx + 1))
                    .map(|(lanes, element)| vec![lanes.codec, instance.normalized_ty(db, element)]);
                let codec = codec_args.into_iter().flat_map(|args| {
                    ["get", "set"].map(|name| {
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
                callees.extend(
                    iter::once(locate)
                        .chain(codec)
                        .filter_map(Result::ok)
                        .map(|key| (key, statement.origin)),
                );
            }
        };
        match &statement.kind {
            NStatementKind::Define { expr, .. } => {
                expr.for_each_place_operand(&mut visit);
                if let NExpr::CodeRegionRef { region }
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
            NStatementKind::Store { destination, .. } => visit(destination),
            NStatementKind::Drop { target } => {
                let origin = drop_origin(owner, body, statement.origin, target);
                let ty = match target {
                    NDropTarget::Place(place) => {
                        visit(place);
                        place.ty
                    }
                    NDropTarget::Value(value) => body.values[value.index()].ty,
                };
                // Destroying a value runs the `drop` of each part whose type
                // implements `Drop`, and that `drop` destroys its `self`
                // field by field.
                let mut parts = vec![instance.normalized_ty(db, ty)];
                while let Some(ty) = parts.pop() {
                    if !dropped.insert(ty) || !ty_has_drop_glue(db, ty) {
                        continue;
                    }
                    if ty
                        .adt_def(db)
                        .is_some_and(|adt| adt_drop_impl(db, adt.adt_ref(db)).is_some())
                    {
                        callees.extend(
                            core_method_callee_key(
                                db,
                                scope,
                                assumptions,
                                &["ops", "Drop"],
                                "drop",
                                vec![ty],
                            )
                            .ok()
                            .map(|key| (key, origin)),
                        );
                    }
                    // An array's elements share their type.
                    if ty.is_array(db)
                        && let Some(len) = ty.array_len(db)
                    {
                        parts.extend(
                            (len > 0).then(|| instance.normalized_ty(db, ty.generic_args(db)[0])),
                        );
                    } else {
                        parts.extend(
                            drop_components(db, instance, ty)
                                .into_iter()
                                .map(|(_, ty)| ty),
                        );
                    }
                }
            }
            NStatementKind::End { .. } | NStatementKind::CheckIndex { .. } => {}
        }
    }
    GeneratedCallees {
        callees,
        consts,
        lanes,
    }
}

/// The result of judging compile-time evidence against a set of trust roots.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TrustJudgment<'db> {
    /// Unsafe code used by the evidence that a root does not allow, in root order.
    pub denied: Vec<UntrustedUnsafeUse<'db>>,
    /// Work-limit failures for roots that do not cover the dependency graph
    /// when the evidence's candidate search was incomplete, in root order.
    pub incomplete: Vec<IncompleteTrustCheck<'db>>,
}

impl<'db> TrustJudgment<'db> {
    pub fn is_empty(&self) -> bool {
        self.denied.is_empty() && self.incomplete.is_empty()
    }

    pub fn into_diagnostics(self) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let mut diagnostics: Vec<Box<dyn DiagnosticVoucher + 'db>> = self
            .denied
            .into_iter()
            .map(|used| Box::new(used) as Box<dyn DiagnosticVoucher + 'db>)
            .collect();
        diagnostics.extend(
            self.incomplete
                .into_iter()
                .map(|limit| Box::new(limit) as Box<dyn DiagnosticVoucher + 'db>),
        );
        diagnostics
    }
}

/// The unsafe trust of a build for the compile-time evaluations that
/// prepare a package: one trust for each root that reaches it. The policy
/// is the walk's (`UnsafeTrust::judge_evidence`); this type only names the
/// roots.
pub struct EvaluationTrust<'db>(Vec<UnsafeTrust<'db>>);

impl<'db> EvaluationTrust<'db> {
    /// The trusts of every trust root of the dependency graph that reaches
    /// `top_mod`'s ingot, including the ingot itself when it is one.
    pub fn new(db: &'db dyn HirAnalysisDb, top_mod: TopLevelMod<'db>) -> Self {
        Self::for_roots(db, top_mod, &[])
    }

    /// The trusts of the explicit build `roots`, in the order given, or those
    /// `new` finds when `roots` is empty, in the order of their package URLs
    /// (so the order does not depend on how the dependency graph was loaded).
    pub fn for_roots(
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
        roots: &[common::ingot::Ingot<'db>],
    ) -> Self {
        let mut trusts = Vec::new();
        let mut seen = FxHashSet::default();
        if !roots.is_empty() {
            for &root in roots {
                let base = root.base(db);
                if common::stdlib::is_embedded_builtin(base) || !seen.insert(base.clone()) {
                    continue;
                }
                trusts.push(UnsafeTrust::for_explicit_root(db, root));
            }
            return Self(trusts);
        }
        let ingot = top_mod.ingot(db);
        let base = ingot.base(db);
        if common::stdlib::is_embedded_builtin(base) {
            return Self(trusts);
        }
        let graph = db.dependency_graph();
        let mut found = Vec::new();
        if graph.is_trust_root(db, base) && seen.insert(base.clone()) {
            found.push((base.clone(), UnsafeTrust::for_explicit_root(db, ingot)));
        }
        let mut pending = VecDeque::from([base.clone()]);
        let mut visited = FxHashSet::default();
        visited.insert(base.clone());
        while let Some(url) = pending.pop_front() {
            let dependents = graph
                .dependents(db, &url)
                .into_iter()
                .map(|(dependent, _)| dependent)
                .chain(graph.implicit_builtin_dependents(db, &url));
            for dependent in dependents {
                if !visited.insert(dependent.clone()) {
                    continue;
                }
                if graph.is_workspace_root(db, &dependent) {
                    continue;
                }
                if graph.is_trust_root(db, &dependent)
                    && seen.insert(dependent.clone())
                    && let Some(root) = db.workspace().containing_ingot(db, dependent.clone())
                {
                    found.push((dependent.clone(), UnsafeTrust::for_explicit_root(db, root)));
                }
                pending.push_back(dependent);
            }
        }
        found.sort_by(|(left, _), (right, _)| left.as_str().cmp(right.as_str()));
        Self(found.into_iter().map(|(_, trust)| trust).collect())
    }

    /// The unsafe code that `evidence` names which some root does not allow,
    /// and any incomplete permission checks for roots that do not cover the
    /// dependency graph, reported for the code at `requesting` in the order of
    /// the roots. A package already in `seen` (or request already in
    /// `incomplete`) when the call starts is not reported again, and entries
    /// reported by this call are added when it ends, so that one root's
    /// denial or incomplete check does not hide another root's.
    pub fn judge_evidence(
        &self,
        db: &'db dyn HirAnalysisDb,
        evidence: PackageEvidence<'db>,
        requesting: SemanticDiagnosticSpan<'db>,
        seen: &mut FxHashSet<(common::ingot::Ingot<'db>, SemanticDiagnosticSpan<'db>)>,
        incomplete: &mut FxHashSet<SemanticDiagnosticSpan<'db>>,
    ) -> TrustJudgment<'db> {
        let mut denied = Vec::new();
        let mut reported = FxHashSet::default();
        let mut incomplete_checks = Vec::new();
        let reason = evidence.incomplete_charge_reason(db);
        let check_incomplete = reason.is_incomplete() && !incomplete.contains(&requesting);
        for trust in &self.0 {
            // Each root judges against what was reported before this call.
            let mut local = seen.clone();
            denied.extend(trust.judge_evidence(db, evidence, requesting.clone(), &mut local));
            reported.extend(local.into_iter().filter(|key| !seen.contains(key)));
            if check_incomplete && !trust.covers_reachable_unsafe(db) {
                incomplete_checks.push(IncompleteTrustCheck {
                    root: trust.root(),
                    call: requesting.clone(),
                    reason,
                });
            }
        }
        seen.extend(reported);
        if !incomplete_checks.is_empty() {
            incomplete.insert(requesting);
        }
        TrustJudgment {
            denied,
            incomplete: incomplete_checks,
        }
    }
}
