//! Pure tracked Salsa queries for compile-time `Derive` and `Generate` expansion.
//!
//! Every request is indexed by an offset-free [`RequestSlot`] `(file, kind, ordinal)`
//! discovered from `(file, Stage::InterfaceInput)`. Cross-ingot dependencies always
//! project to `Stage::Prepared`, while intra-ingot evaluation reads only
//! `Stage::InterfaceInput` and validates headers/locality at `Stage::ClosedInterface`.

use common::{
    file::File,
    generation::{
        DerivePlanLevel, FrozenCode, FrozenDerivePlan, FrozenGenerationDiag, FrozenModulePlan,
        QuoteProvenance, RequestKey, RequestKind,
    },
    ingot::{Ingot, Stage},
};
use rustc_hash::FxHashSet;
use salsa::SalsaValue;
use std::sync::Arc;
use url::Url;

use crate::{
    analysis::HirAnalysisDb,
    core::{
        meta::{
            CodeKind, HookEvalError, resolve_derive_provider_with_observations,
            resolve_module_provider_with_observations,
        },
        meta_pending::validate_generated_module_locality,
    },
    hir_def::{Body, ExprId, IdentId, ImplTrait, IngotView, ItemKind, Mod},
    lower::map_file_to_mod_at_stage_impl,
    span::HirOrigin,
};

/// A failure belongs to the requesting file even if a provider points to a
/// declaration or a call in another module.
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub enum GenerationDiag<'db> {
    Request(Arc<FrozenGenerationDiag>),
    Reported {
        key: RequestKey,
        report: Arc<crate::analysis::diagnostics::UserReport<'db>>,
    },
}

impl From<FrozenGenerationDiag> for GenerationDiag<'_> {
    fn from(diag: FrozenGenerationDiag) -> Self {
        Self::Request(Arc::new(diag))
    }
}

impl GenerationDiag<'_> {
    pub(crate) fn requesting_file(&self) -> &Url {
        match self {
            Self::Request(diag) => &diag.file,
            Self::Reported { key, .. } => &key.file,
        }
    }
}

/// Each request fails once. The ingot query collects errors across requests.
pub type RequestEvalOutcome<'db, T> = Result<T, GenerationDiag<'db>>;

/// Offset-free per-file identity of an authored generation request.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, SalsaValue)]
pub struct RequestSlot {
    pub file: File,
    pub kind: RequestKind,
    pub ordinal: u32,
}

/// Lists all authored generation requests in `file` in deterministic DFS order.
#[salsa::tracked]
pub fn file_generation_requests(db: &dyn HirAnalysisDb, file: File) -> Vec<RequestSlot> {
    let root = parser::SyntaxNode::new_root(crate::lower::parse_file_impl(db, file).root.clone());
    if !root
        .descendants()
        .any(|node| node.kind() == parser::SyntaxKind::WithProvider)
    {
        return Vec::new();
    }
    let top_mod = map_file_to_mod_at_stage_impl(db, file, Stage::InterfaceInput);
    let mut slots = Vec::new();
    let mut derive_ordinal = 0u32;
    let mut module_ordinal = 0u32;
    for item in top_mod.scope_graph(db).items_dfs() {
        match item {
            ItemKind::ImplTrait(impl_trait) if impl_trait.derive_request_key(db).is_some() => {
                slots.push(RequestSlot {
                    file,
                    kind: RequestKind::Derive,
                    ordinal: derive_ordinal,
                });
                derive_ordinal += 1;
            }
            ItemKind::Mod(m) if m.generate_request_key(db).is_some() => {
                slots.push(RequestSlot {
                    file,
                    kind: RequestKind::Module,
                    ordinal: module_ordinal,
                });
                module_ordinal += 1;
            }
            _ => {}
        }
    }
    slots
}

fn resolve_derive_slot<'db>(
    db: &'db dyn HirAnalysisDb,
    slot: RequestSlot,
    stage: Stage,
) -> Option<(RequestKey, ImplTrait<'db>)> {
    if slot.kind != RequestKind::Derive {
        return None;
    }
    let top_mod = map_file_to_mod_at_stage_impl(db, slot.file, stage);
    let mut ordinal = 0u32;
    for item in top_mod.scope_graph(db).items_dfs() {
        if let ItemKind::ImplTrait(impl_trait) = item
            && let Some(key) = impl_trait.derive_request_key(db)
        {
            if ordinal == slot.ordinal {
                return Some((key, impl_trait));
            }
            ordinal += 1;
        }
    }
    None
}

fn resolve_module_slot<'db>(
    db: &'db dyn HirAnalysisDb,
    slot: RequestSlot,
    stage: Stage,
) -> Option<(RequestKey, Mod<'db>)> {
    if slot.kind != RequestKind::Module {
        return None;
    }
    let top_mod = map_file_to_mod_at_stage_impl(db, slot.file, stage);
    let mut ordinal = 0u32;
    for item in top_mod.scope_graph(db).items_dfs() {
        if let ItemKind::Mod(m) = item
            && let Some(key) = m.generate_request_key(db).clone()
        {
            if ordinal == slot.ordinal {
                return Some((key, m));
            }
            ordinal += 1;
        }
    }
    None
}

pub(crate) fn slot_for_derive_key(
    db: &dyn HirAnalysisDb,
    file: File,
    target_key: &RequestKey,
) -> Option<RequestSlot> {
    let top_mod = map_file_to_mod_at_stage_impl(db, file, Stage::InterfaceInput);
    let mut ordinal = 0u32;
    for item in top_mod.scope_graph(db).items_dfs() {
        if let ItemKind::ImplTrait(impl_trait) = item
            && let Some(key) = impl_trait.derive_request_key(db)
        {
            if &key == target_key {
                return Some(RequestSlot {
                    file,
                    kind: RequestKind::Derive,
                    ordinal,
                });
            }
            ordinal += 1;
        }
    }
    None
}

pub(crate) fn slot_for_module_key(
    db: &dyn HirAnalysisDb,
    file: File,
    target_key: &RequestKey,
) -> Option<RequestSlot> {
    let top_mod = map_file_to_mod_at_stage_impl(db, file, Stage::InterfaceInput);
    let mut ordinal = 0u32;
    for item in top_mod.scope_graph(db).items_dfs() {
        if let ItemKind::Mod(m) = item
            && let Some(key) = m.generate_request_key(db)
        {
            if key == target_key {
                return Some(RequestSlot {
                    file,
                    kind: RequestKind::Module,
                    ordinal,
                });
            }
            ordinal += 1;
        }
    }
    None
}

fn stale_slot_diag(db: &dyn HirAnalysisDb, slot: RequestSlot) -> FrozenGenerationDiag {
    let file = slot
        .file
        .url(db)
        .unwrap_or_else(|| Url::parse("file:///unknown.fe").expect("fallback url"));
    FrozenGenerationDiag {
        message: format!(
            "stale {:?} generation request slot {}",
            slot.kind, slot.ordinal
        ),
        file,
        range: parser::TextRange::default(),
        is_pending_dependency: false,
        secondary_labels: Vec::new(),
    }
}

fn plain_diag(key: &RequestKey, message: String) -> FrozenGenerationDiag {
    FrozenGenerationDiag {
        message,
        file: key.file.clone(),
        range: key.range,
        is_pending_dependency: false,
        secondary_labels: Vec::new(),
    }
}

fn hook_issue<'db>(key: &RequestKey, error: HookEvalError<'db>) -> GenerationDiag<'db> {
    match error {
        HookEvalError::Message(message) => plain_diag(key, message).into(),
        HookEvalError::Located {
            message,
            primary_range,
            secondary_labels,
        } => FrozenGenerationDiag {
            message,
            file: key.file.clone(),
            range: primary_range.unwrap_or(key.range),
            is_pending_dependency: false,
            secondary_labels,
        }
        .into(),
        HookEvalError::Exhaustion(cause) => {
            let cause = cause.with_parent_request(key.clone());
            FrozenGenerationDiag {
                message: cause.format_message(),
                file: key.file.clone(),
                range: key.range,
                is_pending_dependency: false,
                secondary_labels: cause.secondary_labels(),
            }
            .into()
        }
        HookEvalError::PendingDependency(message) => FrozenGenerationDiag {
            is_pending_dependency: true,
            ..plain_diag(key, message)
        }
        .into(),
        HookEvalError::Reported(report) => GenerationDiag::Reported {
            key: key.clone(),
            report,
        },
    }
}

fn merge_reflected_ingots(lists: &[&[Url]]) -> Vec<Url> {
    let mut out = Vec::new();
    for list in lists {
        for url in *list {
            if !out.contains(url) {
                out.push(url.clone());
            }
        }
    }
    out.sort_by(|a, b| a.as_str().cmp(b.as_str()));
    out
}

fn merge_contributors(
    requires: &Option<FrozenCode>,
    interface_items: &Option<FrozenCode>,
    derive_items: &Option<FrozenCode>,
) -> Vec<QuoteProvenance> {
    let mut out = Vec::new();
    if let Some(code) = requires {
        code.collect_contributors(&mut out);
    }
    if let Some(code) = interface_items {
        code.collect_contributors(&mut out);
    }
    if let Some(code) = derive_items {
        code.collect_contributors(&mut out);
    }
    out
}

/// Evaluates `Generate::generate` for a single module generation request at `Stage::InterfaceInput`.
pub fn eval_module_request<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> &'db RequestEvalOutcome<'db, FrozenModulePlan> {
    eval_module_request_plan(db, ingot, slot)
}

#[salsa::tracked]
fn eval_module_request_plan<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> RequestEvalOutcome<'db, FrozenModulePlan> {
    tracked_eval::eval_module_request(db, ingot, slot).0.clone()
}

mod tracked_eval {
    use super::*;

    #[salsa::tracked]
    pub(super) fn eval_module_request<'db>(
        db: &'db dyn HirAnalysisDb,
        _ingot: Ingot<'db>,
        slot: RequestSlot,
    ) -> (
        RequestEvalOutcome<'db, FrozenModulePlan>,
        MethodFallbackEvidence<'db>,
    ) {
        eval_module_at(db, slot, Stage::InterfaceInput)
    }

    #[salsa::tracked]
    pub(super) fn eval_derive_interface<'db>(
        db: &'db dyn HirAnalysisDb,
        _ingot: Ingot<'db>,
        slot: RequestSlot,
    ) -> (
        RequestEvalOutcome<'db, FrozenDerivePlan>,
        MethodFallbackEvidence<'db>,
    ) {
        eval_derive_at(db, slot, Stage::InterfaceInput)
    }

    #[salsa::tracked]
    pub(super) fn eval_derive_body<'db>(
        db: &'db dyn HirAnalysisDb,
        _ingot: Ingot<'db>,
        slot: RequestSlot,
    ) -> (
        RequestEvalOutcome<'db, crate::core::meta::EvaluatedHook>,
        MethodFallbackEvidence<'db>,
    ) {
        eval_derive_body_at(db, slot, Stage::InterfaceInput)
    }
}

fn eval_module_at<'db>(
    db: &'db dyn HirAnalysisDb,
    slot: RequestSlot,
    stage: Stage,
) -> (
    RequestEvalOutcome<'db, FrozenModulePlan>,
    MethodFallbackEvidence<'db>,
) {
    let Some((key, mod_)) = resolve_module_slot(db, slot, stage) else {
        return (
            Err(stale_slot_diag(db, slot).into()),
            MethodFallbackEvidence::EMPTY,
        );
    };
    crate::analysis::semantic::ctfe::maybe_trace_request(&key, "module");
    let (provider_res, mut fallbacks) = resolve_module_provider_with_observations(db, mod_);
    let provider = match provider_res {
        Ok(provider) => provider,
        Err(error) => return (Err(hook_issue(&key, error)), fallbacks),
    };
    let (eval_res, eval_fallbacks) = provider.eval_generate_with_observations(db);
    fallbacks = fallbacks.union(db, eval_fallbacks);
    let eval = match eval_res {
        Ok(eval) => eval,
        Err(error) => return (Err(hook_issue(&key, error)), fallbacks),
    };
    let mut contributors = Vec::new();
    eval.code.collect_contributors(&mut contributors);
    (
        Ok(FrozenModulePlan {
            items: eval.code,
            contributors,
            reflected_ingots: eval.reflected_ingots,
        }),
        fallbacks,
    )
}

/// Evaluates `Derive::{requires, interface}` for a single derive request at `Stage::InterfaceInput`.
pub fn eval_derive_interface<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> &'db RequestEvalOutcome<'db, FrozenDerivePlan> {
    eval_derive_interface_plan(db, ingot, slot)
}

#[salsa::tracked]
fn eval_derive_interface_plan<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> RequestEvalOutcome<'db, FrozenDerivePlan> {
    tracked_eval::eval_derive_interface(db, ingot, slot)
        .0
        .clone()
}

fn eval_derive_at<'db>(
    db: &'db dyn HirAnalysisDb,
    slot: RequestSlot,
    stage: Stage,
) -> (
    RequestEvalOutcome<'db, FrozenDerivePlan>,
    MethodFallbackEvidence<'db>,
) {
    let Some((key, impl_trait)) = resolve_derive_slot(db, slot, stage) else {
        return (
            Err(stale_slot_diag(db, slot).into()),
            MethodFallbackEvidence::EMPTY,
        );
    };
    crate::analysis::semantic::ctfe::maybe_trace_request(&key, "derive_interface");
    let (provider_res, mut fallbacks) = resolve_derive_provider_with_observations(db, impl_trait);
    let provider = match provider_res {
        Ok(provider) => provider,
        Err(error) => return (Err(hook_issue(&key, error)), fallbacks),
    };
    let (req_res, req_fallbacks) =
        provider.eval_hook_with_observations(db, "requires", CodeKind::Where);
    let (iface_res, iface_fallbacks) =
        provider.eval_hook_with_observations(db, "interface", CodeKind::Item);
    fallbacks = fallbacks
        .union(db, req_fallbacks)
        .union(db, iface_fallbacks);
    let outcome = match (req_res, iface_res) {
        (Ok(req_eval), Ok(iface_eval)) => {
            let requires = (!req_eval.code.is_empty()).then_some(req_eval.code);
            let interface_items = (!iface_eval.code.is_empty()).then_some(iface_eval.code);
            let contributors = merge_contributors(&requires, &interface_items, &None);
            let reflected_ingots =
                merge_reflected_ingots(&[&req_eval.reflected_ingots, &iface_eval.reflected_ingots]);
            Ok(FrozenDerivePlan {
                level: DerivePlanLevel::InterfaceOnly,
                requires,
                interface_items,
                derive_items: None,
                contributors,
                reflected_ingots,
            })
        }
        (Err(error), _) | (_, Err(error)) => Err(hook_issue(&key, error)),
    };
    (outcome, fallbacks)
}

/// Evaluates `Derive::derive` for a single derive request at `Stage::InterfaceInput`.
pub fn eval_derive_body<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> &'db RequestEvalOutcome<'db, crate::core::meta::EvaluatedHook> {
    eval_derive_body_plan(db, ingot, slot)
}

#[salsa::tracked]
fn eval_derive_body_plan<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> RequestEvalOutcome<'db, crate::core::meta::EvaluatedHook> {
    tracked_eval::eval_derive_body(db, ingot, slot).0.clone()
}

fn eval_derive_body_at<'db>(
    db: &'db dyn HirAnalysisDb,
    slot: RequestSlot,
    stage: Stage,
) -> (
    RequestEvalOutcome<'db, crate::core::meta::EvaluatedHook>,
    MethodFallbackEvidence<'db>,
) {
    let Some((key, impl_trait)) = resolve_derive_slot(db, slot, stage) else {
        return (
            Err(stale_slot_diag(db, slot).into()),
            MethodFallbackEvidence::EMPTY,
        );
    };
    crate::analysis::semantic::ctfe::maybe_trace_request(&key, "derive_body");
    let (provider_res, mut fallbacks) = resolve_derive_provider_with_observations(db, impl_trait);
    let provider = match provider_res {
        Ok(provider) => provider,
        Err(error) => return (Err(hook_issue(&key, error)), fallbacks),
    };
    let (eval_res, eval_fallbacks) =
        provider.eval_hook_with_observations(db, "derive", CodeKind::Item);
    fallbacks = fallbacks.union(db, eval_fallbacks);
    (eval_res.map_err(|error| hook_issue(&key, error)), fallbacks)
}

fn interface_issue<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> Option<&'db GenerationDiag<'db>> {
    match slot.kind {
        RequestKind::Module => eval_module_request(db, ingot, slot).as_ref().err(),
        RequestKind::Derive => eval_derive_interface(db, ingot, slot).as_ref().err(),
    }
}

/// Returns `true` iff every module request and derive interface request in `ingot` succeeded.
#[salsa::tracked(returns(copy))]
pub fn ingot_interface_ok<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    let view = IngotView::new(db, ingot, Stage::InterfaceInput);
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            if interface_issue(db, ingot, slot).is_some() {
                return false;
            }
        }
    }
    true
}

/// A type-qualified method path also observes the absence of a higher
/// priority constant. Keep that observation through cached calls and constants.
#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct MethodFallback {
    pub(crate) stage: Stage,
    pub(crate) site: (File, parser::TextRange),
    pub(crate) name: String,
}

fn stage_sort_rank(stage: Stage) -> u8 {
    match stage {
        Stage::InterfaceInput => 0,
        Stage::ClosedInterface => 1,
        Stage::Prepared => 2,
    }
}

fn sort_and_dedup_fallbacks(entries: &mut Vec<MethodFallback>) {
    entries.sort_by(|a, b| {
        (
            stage_sort_rank(a.stage),
            a.site.0,
            a.site.1.start(),
            a.site.1.end(),
            a.name.as_str(),
        )
            .cmp(&(
                stage_sort_rank(b.stage),
                b.site.0,
                b.site.1.start(),
                b.site.1.end(),
                b.name.as_str(),
            ))
    });
    entries.dedup();
}

#[salsa::interned]
#[derive(Debug)]
struct MethodFallbackSet<'db> {
    #[returns(ref)]
    entries: Vec<MethodFallback>,
}

/// Copyable handle to the method-fallback observations collected during a query.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, SalsaValue)]
pub(crate) struct MethodFallbackEvidence<'db>(Option<MethodFallbackSet<'db>>);

impl<'db> MethodFallbackEvidence<'db> {
    pub(crate) const EMPTY: Self = Self(None);

    pub(crate) fn is_empty(self) -> bool {
        self.0.is_none()
    }

    pub(crate) fn as_slice(self, db: &'db dyn HirAnalysisDb) -> &'db [MethodFallback] {
        self.0.map_or(&[], |set| set.entries(db).as_slice())
    }

    pub(crate) fn single(db: &'db dyn HirAnalysisDb, entry: MethodFallback) -> Self {
        Self(Some(MethodFallbackSet::new(db, vec![entry])))
    }

    pub(crate) fn union(self, db: &'db dyn HirAnalysisDb, other: Self) -> Self {
        match (self.0, other.0) {
            (None, _) => other,
            (_, None) => self,
            (Some(a), Some(b)) if a == b => self,
            (Some(a), Some(b)) => {
                let mut merged = a.entries(db).clone();
                merged.extend(b.entries(db).iter().cloned());
                sort_and_dedup_fallbacks(&mut merged);
                Self(Some(MethodFallbackSet::new(db, merged)))
            }
        }
    }
}

pub(crate) fn method_fallback_entry<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr: ExprId,
    name: IdentId<'db>,
) -> Option<MethodFallback> {
    let stage = body.top_mod(db).stage(db);
    if stage == Stage::Prepared {
        return None;
    }
    let range = match body.source_map(db).expr_map.node_to_source(expr) {
        HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
        HirOrigin::Expanded(ptr) => ptr.text_range(),
        _ => return None,
    };
    Some(MethodFallback {
        stage,
        site: (body.top_mod(db).file(db), range),
        name: name.data(db).to_string(),
    })
}

// Only the interface-input queries above return plans. The closed pass
// observes how the same lookups resolve, discarding every generated item.
#[salsa::tracked(returns(copy))]
fn observe_closed_request<'db>(
    db: &'db dyn HirAnalysisDb,
    _ingot: Ingot<'db>,
    slot: RequestSlot,
) -> MethodFallbackEvidence<'db> {
    match slot.kind {
        RequestKind::Module => eval_module_at(db, slot, Stage::ClosedInterface).1,
        RequestKind::Derive => {
            let iface = eval_derive_at(db, slot, Stage::ClosedInterface).1;
            let body = eval_derive_body_at(db, slot, Stage::ClosedInterface).1;
            iface.union(db, body)
        }
    }
}

// Only recheck requests with a matching generated constant.
fn changed_method_fallback<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
    constants: &FxHashSet<String>,
) -> Option<FrozenGenerationDiag> {
    let observed = match slot.kind {
        RequestKind::Module => tracked_eval::eval_module_request(db, ingot, slot).1,
        RequestKind::Derive => tracked_eval::eval_derive_interface(db, ingot, slot)
            .1
            .union(db, tracked_eval::eval_derive_body(db, ingot, slot).1),
    };
    let mut sites = observed
        .as_slice(db)
        .iter()
        .filter(|obs| {
            obs.stage == Stage::InterfaceInput
                && constants.contains(&obs.name)
                && obs.site.0.containing_ingot(db) == Some(ingot)
        })
        .map(|obs| &obs.site)
        .collect::<FxHashSet<_>>();
    if sites.is_empty() {
        return None;
    }
    for obs in observe_closed_request(db, ingot, slot).as_slice(db) {
        if obs.stage == Stage::ClosedInterface {
            sites.remove(&obs.site);
        }
    }
    if sites.is_empty() {
        return None;
    }
    let key = match slot.kind {
        RequestKind::Module => resolve_module_slot(db, slot, Stage::InterfaceInput)?.0,
        RequestKind::Derive => resolve_derive_slot(db, slot, Stage::InterfaceInput)?.0,
    };
    Some(FrozenGenerationDiag {
        is_pending_dependency: true,
        ..plain_diag(
            &key,
            "generation depends on a method lookup changed by a generated associated constant"
                .into(),
        )
    })
}

/// Check generated headers, implementation locality and method fallbacks.
#[salsa::tracked]
pub fn ingot_closed_interface_check<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
) -> Vec<FrozenGenerationDiag> {
    if !ingot_interface_ok(db, ingot) {
        return Vec::new();
    }
    let view = IngotView::new(db, ingot, Stage::ClosedInterface);
    let mut diags = Vec::new();
    let mut constants = FxHashSet::default();
    for &top_mod in view.all_modules_at(db) {
        let Some(file_url) = top_mod.file(db).url(db) else {
            continue;
        };
        let sg = top_mod.scope_graph(db);
        for (range, err) in &sg.generation_errors {
            diags.push(FrozenGenerationDiag {
                message: err.clone(),
                file: file_url.clone(),
                range: *range,
                is_pending_dependency: false,
                secondary_labels: Vec::new(),
            });
        }
        for item in sg.items_dfs() {
            // Include implementations in blocks and bodies, just as impl collection does.
            if matches!(item, ItemKind::Impl(_) | ItemKind::ImplTrait(_))
                && let Some(crate::hir_def::scope_graph::ScopeId::Item(ItemKind::Mod(mod_))) =
                    crate::analysis::name_resolution::path_resolver::nearest_generated_root_mod(
                        db,
                        item.scope(),
                    )
                && let Some(key) = mod_.generate_request_key(db)
            {
                if let Some(err) = validate_generated_module_locality(db, mod_, item) {
                    diags.push(plain_diag(key, err));
                } else if let ItemKind::ImplTrait(imp) = item
                    && let Some(inst) = imp.trait_inst(db)
                {
                    constants.extend(
                        inst.def(db)
                            .assoc_consts(db)
                            .filter_map(|c| c.name(db))
                            .map(|name| name.data(db).to_string()),
                    );
                }
            }
        }
    }
    if diags.is_empty() && !constants.is_empty() {
        for &top_mod in view.all_modules_at(db) {
            for &slot in file_generation_requests(db, top_mod.file(db)) {
                if let Some(diag) = changed_method_fallback(db, ingot, slot, &constants) {
                    diags.push(diag);
                }
            }
        }
    }
    diags
}

fn has_generation_requests<'db>(db: &'db dyn HirAnalysisDb, view: IngotView<'db>) -> bool {
    view.all_modules_at(db)
        .iter()
        .any(|m| !file_generation_requests(db, m.file(db)).is_empty())
}

/// Returns `true` iff all interface checks, closed-interface locality checks,
/// and derive body evaluations succeeded for `ingot`.
#[salsa::tracked(returns(copy))]
pub fn ingot_generation_gate<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    let view = IngotView::new(db, ingot, Stage::InterfaceInput);
    if !has_generation_requests(db, view) {
        return true;
    }
    if !ingot_interface_ok(db, ingot) {
        return false;
    }
    if !ingot_closed_interface_check(db, ingot).is_empty() {
        return false;
    }
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            if slot.kind == RequestKind::Derive && eval_derive_body(db, ingot, slot).is_err() {
                return false;
            }
        }
    }
    true
}

/// Collects all generation diagnostics for `ingot` across interface, closed-interface,
/// and derive-body evaluation stages.
#[salsa::tracked]
pub fn ingot_generation_diagnostics<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
) -> Vec<GenerationDiag<'db>> {
    let view = IngotView::new(db, ingot, Stage::InterfaceInput);
    if !has_generation_requests(db, view) {
        return Vec::new();
    }
    let mut iface_diags = Vec::new();
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            if let Some(issue) = interface_issue(db, ingot, slot) {
                iface_diags.push(issue.clone());
            }
        }
    }
    if !iface_diags.is_empty() {
        return iface_diags;
    }

    let closed_diags = ingot_closed_interface_check(db, ingot);
    if !closed_diags.is_empty() {
        return closed_diags
            .iter()
            .cloned()
            .map(GenerationDiag::from)
            .collect();
    }

    let mut body_diags = Vec::new();
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            if slot.kind == RequestKind::Derive
                && let Err(issue) = eval_derive_body(db, ingot, slot)
            {
                body_diags.push(issue.clone());
            } else if slot.kind == RequestKind::Derive
                && let Some((key, implementation)) = resolve_derive_slot(db, slot, Stage::Prepared)
            {
                for func in implementation.methods(db) {
                    if let Some(expected) = func.header(db).1
                        && !matches_derived_interface(db, func, expected)
                    {
                        let name = func.name(db).to_opt().expect("named derived function");
                        body_diags.push(GenerationDiag::from(plain_diag(
                            &key,
                            format!("incompatible derived signature for {}", name.data(db)),
                        )));
                    }
                }
            }
        }
    }
    body_diags
}

/// Returns quote contributors for a prepared derive `ImplTrait`, or `None` if
/// not at `Stage::Prepared` or generation did not succeed.
pub(crate) fn derive_contributors<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: ImplTrait<'db>,
) -> Option<Vec<QuoteProvenance>> {
    let top_mod = impl_trait.top_mod(db);
    if top_mod.stage(db) != Stage::Prepared {
        return None;
    }
    let key = impl_trait.derive_request_key(db)?;
    let ingot = top_mod.ingot(db);
    if !ingot_generation_gate(db, ingot) {
        return None;
    }
    let slot = slot_for_derive_key(db, top_mod.file(db), &key)?;
    let Ok(iface_plan) = eval_derive_interface(db, ingot, slot) else {
        return None;
    };
    let Ok(derive_items) = eval_derive_body(db, ingot, slot) else {
        return None;
    };
    let mut contributors = iface_plan.contributors.clone();
    derive_items.code.collect_contributors(&mut contributors);
    Some(contributors)
}

/// Returns quote contributors for a prepared generated `Mod`, or `None` if
/// not at `Stage::Prepared` or generation did not succeed.
pub(crate) fn module_contributors<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: Mod<'db>,
) -> Option<Vec<QuoteProvenance>> {
    let top_mod = mod_.top_mod(db);
    if top_mod.stage(db) != Stage::Prepared {
        return None;
    }
    let key = mod_.generate_request_key(db).as_ref()?;
    let ingot = top_mod.ingot(db);
    if !ingot_generation_gate(db, ingot) {
        return None;
    }
    let slot = slot_for_module_key(db, top_mod.file(db), key)?;
    let Ok(plan) = eval_module_request(db, ingot, slot) else {
        return None;
    };
    Some(plan.contributors.clone())
}

/// Compare the two expanded method headers after their shared scope exists.
///
/// Runs only at `Stage::Prepared` inside `ingot_generation_diagnostics` (after
/// `InterfaceInput` / `ClosedInterface` method-fallback validation has passed
/// and while generated bodies/defaults undergo ordinary HIR/MIR trust checks),
/// so `same_const_body` discarding structural-comparison observations here is
/// intentional.
fn matches_derived_interface<'db>(
    db: &'db dyn HirAnalysisDb,
    func: crate::hir_def::Func<'db>,
    expected: crate::hir_def::item::DerivedSignature<'db>,
) -> bool {
    use crate::analysis::ty::unify::{UnificationTable, same_const_body};
    use crate::analysis::ty::{trait_resolution::PredicateListId, ty_lower::lower_hir_ty};
    let assumptions = PredicateListId::empty_list(db);
    let same_type = |left, right| {
        let a = lower_hir_ty(db, left, func.scope(), assumptions);
        let b = lower_hir_ty(db, right, func.scope(), assumptions);
        // The shared binder keeps parameters rigid. Only compare closed
        // inference state so this check cannot assign fresh variables.
        !a.has_invalid(db)
            && !b.has_invalid(db)
            && (a == b
                || (!a.has_var(db)
                    && !b.has_var(db)
                    && (a.contains_type_eval(db) || b.contains_type_eval(db))
                    && UnificationTable::new(db).unify(a, b).is_ok()))
    };
    use crate::analysis::ty::{trait_lower::lower_trait_ref, ty_lower::collect_generic_params};
    use crate::hir_def::{GenericParam, GenericParamOwner, TypeBound, WhereClausePredicate};
    let same_bounds = |subject, a: &[TypeBound<'db>], b: &[TypeBound<'db>]| {
        let resolve = |tr| lower_trait_ref(db, subject, tr, func.scope(), assumptions, None).ok();
        a.len() == b.len()
            && a.iter().zip(b).all(|(left, right)| match (left, right) {
                (TypeBound::Trait(l, lm), TypeBound::Trait(r, rm)) => {
                    lm == rm && resolve(*l).zip(resolve(*r)).is_some_and(|(l, r)| l == r)
                }
                (TypeBound::Kind(l), TypeBound::Kind(r)) => l == r,
                _ => false,
            })
    };
    let params = collect_generic_params(db, GenericParamOwner::Func(func));
    let left = expected.generics.data(db);
    let right = func.generic_params(db).data(db);
    if left.len() != right.len()
        || !left.iter().zip(right).enumerate().all(|(index, (a, b))| {
            a.name() == b.name()
                && match (a, b) {
                    (GenericParam::Type(a), GenericParam::Type(b)) => {
                        params
                            .param_by_original_idx(db, index)
                            .is_some_and(|subject| same_bounds(subject, &a.bounds, &b.bounds))
                            && match (a.default_ty, b.default_ty) {
                                (Some(a), Some(b)) => same_type(a, b),
                                (None, None) => true,
                                _ => false,
                            }
                    }
                    (GenericParam::Const(a), GenericParam::Const(b)) => {
                        let Some((left, right)) = a.ty.to_opt().zip(b.ty.to_opt()) else {
                            return false;
                        };
                        same_type(left, right)
                            && match (a.default, b.default) {
                                (Some(a), Some(b)) => same_const_body(
                                    db,
                                    a,
                                    b,
                                    lower_hir_ty(db, left, func.scope(), assumptions),
                                ),
                                (None, None) => true,
                                _ => false,
                            }
                    }
                    _ => false,
                }
        })
    {
        return false;
    }
    let left = expected.predicates.predicates(db);
    let right = func.where_clause(db).predicates(db);
    if left.len() != right.len()
        || !left.iter().zip(right).all(|(a, b)| match (a, b) {
            (WhereClausePredicate::Type(a), WhereClausePredicate::Type(b)) => {
                a.ty.to_opt().zip(b.ty.to_opt()).is_some_and(|(l, r)| {
                    same_type(l, r)
                        && same_bounds(
                            lower_hir_ty(db, l, func.scope(), assumptions),
                            &a.bounds,
                            &b.bounds,
                        )
                })
            }
            (WhereClausePredicate::Const(a), WhereClausePredicate::Const(b)) => {
                same_const_body(db, *a, *b, crate::analysis::ty::ty_def::TyId::bool(db))
            }
            _ => false,
        })
    {
        return false;
    }
    if expected.modifiers != func.modifiers(db)
        || !match (expected.result, func.ret_type_ref(db)) {
            (Some(a), Some(b)) => same_type(a, b),
            (None, None) => true,
            _ => false,
        }
    {
        return false;
    }
    let (Some(a), Some(b)) = (expected.params.to_opt(), func.params_list(db).to_opt()) else {
        return false;
    };
    let (a, b) = (a.data(db), b.data(db));
    let same_effect_key = |left, right| {
        use crate::analysis::ty::effects::{ResolvedEffectKey, resolve_effect_key};
        let resolve = |key| resolve_effect_key(db, key, func.scope(), func.assumptions(db));
        let left = resolve(left);
        matches!(
            left,
            ResolvedEffectKey::Type(_) | ResolvedEffectKey::Trait(_) | ResolvedEffectKey::Row(_)
        ) && left == resolve(right)
    };
    let (ea, eb) = (
        expected.effects.data(db),
        func.declared_effects(db).data(db),
    );
    a.len() == b.len()
        && a.iter().zip(b).all(|(a, b)| {
            a.label_or_name() == b.label_or_name()
                && a.is_spread() == b.is_spread()
                && a.mode == b.mode
                && a.has_ref_prefix == b.has_ref_prefix
                && a.has_mut_prefix == b.has_mut_prefix
                && a.has_own_prefix == b.has_own_prefix
                && a.ty
                    .to_opt()
                    .zip(b.ty.to_opt())
                    .is_some_and(|(a, b)| same_type(a, b))
        })
        && ea.len() == eb.len()
        && ea.iter().zip(eb).all(|(a, b)| {
            a.name == b.name
                && a.mode == b.mode
                && a.key_ty
                    .to_opt()
                    .zip(b.key_ty.to_opt())
                    .is_some_and(|(a, b)| same_effect_key(a, b))
        })
}
