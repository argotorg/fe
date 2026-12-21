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
            SConst, SExpr, SStmtKind, SemOrigin, SemanticCodeRegionRef, SemanticCodeRegionTarget,
            SemanticInstance, SemanticInstanceKey, contract_init_decode_key,
            core_method_callee_key,
            diagnostics::{
                BlockedSemanticBody, SemanticDiagnostic, SemanticDiagnosticId,
                SemanticDiagnosticKind, SemanticDiagnosticSpan, SemanticNormalizationFailure,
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
            drop_glue::{DestructorStatus, adt_drop_impl, ty_destructor_status},
            provider::AddressSpace,
            ty_check::{BodyOwner, ReturnProjectionStep},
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
        if first_runtime_visit {
            emit_runtime_compile_time_only_diags(db, instance, &mut diags);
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
                pending.extend(
                    callees.into_iter().map(|(key, call)| {
                        (SemanticInstance::new(db, key), Some(call), is_runtime)
                    }),
                );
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

fn emit_runtime_compile_time_only_diags<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    diags: &mut Vec<Box<dyn DiagnosticVoucher + 'db>>,
) {
    use crate::analysis::semantic::normalized::NRootKind;
    use crate::analysis::ty::diagnostics::TyLowerDiag;
    use crate::analysis::ty::ty_check::LocalBinding;
    use crate::analysis::ty::ty_def::TyId;
    use crate::span::DynLazySpan;

    let owner = instance.key(db).owner(db);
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
            if !ty.contains_compile_time_only(db) {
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
    let scope = instance.key(db).owner(db).scope();
    let assumptions = instance.assumptions(db);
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
    // Only the EVM builds contracts.
    if db.compilation_settings().target(db) == Target::Evm {
        let owner = instance.key(db).owner(db);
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
                let codec_args = instance
                    .state_index_lanes(db, collection)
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
                    if !dropped.insert(ty)
                        || ty_destructor_status(db, scope, assumptions, ty)
                            == DestructorStatus::Trivial
                    {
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
                            .map(|key| (key, statement.origin)),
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
    callees
}

/// Returns the first compile-time destructor diagnostic for an instance whose
/// `DropElaboration` still contains non-trivial destruction parts.
pub(crate) fn first_non_trivial_drop_diag<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    drops: &DropElaboration,
) -> Option<SemanticDiagnosticId<'db>> {
    let (stmt_id, _) = drops.drops.iter().find(|(_, parts)| !parts.is_empty())?;
    let body = &normalize_semantic_body(db, instance).ok()?.body;
    let statement = body
        .blocks
        .iter()
        .flat_map(|block| &block.statements)
        .find(|statement| statement.id == *stmt_id)?;
    let NStatementKind::Drop { target } = &statement.kind else {
        return None;
    };
    let ty = match target {
        NDropTarget::Place(place) => place.ty,
        NDropTarget::Value(value) => body.values[value.index()].ty,
    };
    let owner = instance.key(db).owner(db);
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
    Some(SemanticDiagnosticId::new(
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
    ))
}
