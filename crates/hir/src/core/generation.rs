//! Pure tracked Salsa queries for compile-time `Derive` and `Generate` expansion.
//!
//! Every request is indexed by an offset-free [`RequestSlot`] `(file, kind, ordinal)`
//! discovered from `(file, Stage::InterfaceInput)`. Cross-ingot dependencies always
//! project to `Stage::Prepared`, while intra-ingot evaluation reads only
//! `Stage::InterfaceInput` and validates headers/locality at `Stage::ClosedInterface`.

use common::{
    file::File,
    generation::{
        DerivePlanLevel, FrozenCode, FrozenDeriveBody, FrozenDerivePlan, FrozenGenerationDiag,
        FrozenModulePlan, QuoteProvenance, RequestKey, RequestKind,
    },
    ingot::{Ingot, Stage},
};
use salsa::SalsaValue;
use url::Url;

use crate::{
    analysis::HirAnalysisDb,
    core::{
        meta::{CodeKind, HookEvalDiag, resolve_derive_provider, resolve_module_provider},
        meta_pending::{
            PendingDiag, check_derive_request_pending, check_hook_body_pending,
            check_module_request_pending, validate_generated_module_locality,
        },
    },
    hir_def::{ImplTrait, IngotView, ItemKind, Mod},
    lower::map_file_to_mod_at_stage_impl,
    span::DynLazySpan,
};

/// Offset-free per-file identity of an authored generation request.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, SalsaValue)]
pub struct RequestSlot {
    pub file: File,
    pub kind: RequestKind,
    pub ordinal: u32,
}

/// Generation diagnostic record carrying optional lazy spans for located
/// compile-time failures (`DiagSite::fail`) without coupling tracked queries to
/// `SpannedHirDb`.
#[derive(Debug, Clone, PartialEq, Eq, Hash, SalsaValue)]
pub struct GenerationDiagEntry<'db> {
    pub frozen: FrozenGenerationDiag,
    pub primary_site: Option<DynLazySpan<'db>>,
    pub call_site: Option<DynLazySpan<'db>>,
    pub request_note: Option<&'static str>,
}

impl<'db> GenerationDiagEntry<'db> {
    pub fn from_frozen(frozen: FrozenGenerationDiag) -> Self {
        Self {
            frozen,
            primary_site: None,
            call_site: None,
            request_note: None,
        }
    }
}

/// Result of evaluating a single generation request query.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum RequestEvalOutcome<'db, T> {
    Ok(T),
    Err(Vec<GenerationDiagEntry<'db>>),
}

// SAFETY: `T: 'static` contains no database-lifetime references, and
// `Vec<GenerationDiagEntry<'db>>` implements `SalsaValue`.
unsafe impl<T: 'static> salsa::SalsaValue for RequestEvalOutcome<'_, T> {}

/// Lists all authored generation requests in `file` in deterministic DFS order.
#[salsa::tracked]
pub fn file_generation_requests(db: &dyn HirAnalysisDb, file: File) -> Vec<RequestSlot> {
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

fn plain_diag<'db>(key: &RequestKey, message: String) -> GenerationDiagEntry<'db> {
    GenerationDiagEntry::from_frozen(FrozenGenerationDiag {
        message,
        file: key.file.clone(),
        range: key.range,
        is_pending_dependency: false,
        secondary_labels: Vec::new(),
    })
}

fn hook_diag<'db>(
    key: &RequestKey,
    diag: HookEvalDiag<'db>,
    request_note: &'static str,
) -> GenerationDiagEntry<'db> {
    GenerationDiagEntry {
        frozen: FrozenGenerationDiag {
            message: diag.message,
            file: key.file.clone(),
            range: key.range,
            is_pending_dependency: false,
            secondary_labels: Vec::new(),
        },
        primary_site: diag.primary_site,
        call_site: diag.call_site,
        request_note: Some(request_note),
    }
}

fn pending_diag(key: &RequestKey, pending: PendingDiag) -> FrozenGenerationDiag {
    FrozenGenerationDiag {
        message: pending.message,
        file: key.file.clone(),
        range: key.range,
        is_pending_dependency: true,
        secondary_labels: pending.secondary_labels,
    }
}

fn merge_ingot_urls(lists: &[&[Url]]) -> Vec<Url> {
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

/// Checks whether an authored derive request header depends on any pending generated module.
#[salsa::tracked]
pub fn derive_request_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    _ingot: Ingot<'db>,
    slot: RequestSlot,
) -> Option<FrozenGenerationDiag> {
    let (key, impl_trait) = resolve_derive_slot(db, slot, Stage::InterfaceInput)?;
    check_derive_request_pending(db, impl_trait).map(|pending| pending_diag(&key, pending))
}

/// Checks whether an authored module generation request header depends on any pending generated module.
#[salsa::tracked]
pub fn module_request_pending<'db>(
    db: &'db dyn HirAnalysisDb,
    _ingot: Ingot<'db>,
    slot: RequestSlot,
) -> Option<FrozenGenerationDiag> {
    let (key, mod_) = resolve_module_slot(db, slot, Stage::InterfaceInput)?;
    check_module_request_pending(db, mod_).map(|pending| pending_diag(&key, pending))
}

/// Evaluates `Generate::generate` for a single module generation request at `Stage::InterfaceInput`.
#[salsa::tracked]
pub fn eval_module_request<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> RequestEvalOutcome<'db, FrozenModulePlan> {
    if let Some(diag) = module_request_pending(db, ingot, slot) {
        return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(diag.clone())]);
    }
    let Some((key, mod_)) = resolve_module_slot(db, slot, Stage::InterfaceInput) else {
        return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(stale_slot_diag(
            db, slot,
        ))]);
    };
    match resolve_module_provider(db, mod_) {
        Ok(provider) => {
            let pending_body = provider
                .provider_impl
                .methods(db)
                .find(|f| {
                    f.name(db)
                        .to_opt()
                        .is_some_and(|n| n.data(db) == "generate")
                })
                .and_then(|hook_fn| {
                    check_hook_body_pending(
                        db,
                        hook_fn,
                        IngotView::new(db, provider.target_ingot, Stage::InterfaceInput),
                    )
                });
            if let Some(pending) = pending_body {
                return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(
                    pending_diag(&key, pending),
                )]);
            }
            match provider.eval_generate(db) {
                Ok(eval) => {
                    let mut contributors = Vec::new();
                    eval.code.collect_contributors(&mut contributors);
                    RequestEvalOutcome::Ok(FrozenModulePlan {
                        items: eval.code,
                        contributors,
                        reflected_ingots: eval.reflected_ingots,
                        impl_ingots: eval.impl_ingots,
                    })
                }
                Err(diag) => RequestEvalOutcome::Err(vec![hook_diag(
                    &key,
                    diag,
                    "while expanding this generated module request",
                )]),
            }
        }
        Err(msg) => RequestEvalOutcome::Err(vec![plain_diag(&key, msg)]),
    }
}

/// Evaluates `Derive::{requires, interface}` for a single derive request at `Stage::InterfaceInput`.
#[salsa::tracked]
pub fn eval_derive_interface<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> RequestEvalOutcome<'db, FrozenDerivePlan> {
    if let Some(diag) = derive_request_pending(db, ingot, slot) {
        return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(diag.clone())]);
    }
    let Some((key, impl_trait)) = resolve_derive_slot(db, slot, Stage::InterfaceInput) else {
        return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(stale_slot_diag(
            db, slot,
        ))]);
    };
    match resolve_derive_provider(db, impl_trait) {
        Ok(provider) => {
            for hook_name in ["requires", "interface"] {
                if let Some(hook_fn) = provider
                    .provider_impl
                    .methods(db)
                    .find(|f| f.name(db).to_opt().is_some_and(|n| n.data(db) == hook_name))
                    && let Some(pending) = check_hook_body_pending(
                        db,
                        hook_fn,
                        IngotView::new(db, provider.target_ingot, Stage::InterfaceInput),
                    )
                {
                    return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(
                        pending_diag(&key, pending),
                    )]);
                }
            }
            let req_res = provider.eval_hook(db, "requires", CodeKind::Where);
            let iface_res = provider.eval_hook(db, "interface", CodeKind::Item);
            match (req_res, iface_res) {
                (Ok(req_eval), Ok(iface_eval)) => {
                    let requires = (!req_eval.code.is_empty()).then_some(req_eval.code);
                    let interface_items = (!iface_eval.code.is_empty()).then_some(iface_eval.code);
                    let contributors = merge_contributors(&requires, &interface_items, &None);
                    let reflected_ingots = merge_ingot_urls(&[
                        &req_eval.reflected_ingots,
                        &iface_eval.reflected_ingots,
                    ]);
                    let impl_ingots =
                        merge_ingot_urls(&[&req_eval.impl_ingots, &iface_eval.impl_ingots]);
                    RequestEvalOutcome::Ok(FrozenDerivePlan {
                        level: DerivePlanLevel::InterfaceOnly,
                        requires,
                        interface_items,
                        derive_items: None,
                        contributors,
                        reflected_ingots,
                        impl_ingots,
                    })
                }
                (Err(diag), _) | (_, Err(diag)) => RequestEvalOutcome::Err(vec![hook_diag(
                    &key,
                    diag,
                    "while expanding this derive request",
                )]),
            }
        }
        Err(msg) => RequestEvalOutcome::Err(vec![plain_diag(&key, msg)]),
    }
}

/// Evaluates `Derive::derive` for a single derive request at `Stage::InterfaceInput`.
#[salsa::tracked]
pub fn eval_derive_body<'db>(
    db: &'db dyn HirAnalysisDb,
    ingot: Ingot<'db>,
    slot: RequestSlot,
) -> RequestEvalOutcome<'db, FrozenDeriveBody> {
    if let Some(diag) = derive_request_pending(db, ingot, slot) {
        return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(diag.clone())]);
    }
    let Some((key, impl_trait)) = resolve_derive_slot(db, slot, Stage::InterfaceInput) else {
        return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(stale_slot_diag(
            db, slot,
        ))]);
    };
    match resolve_derive_provider(db, impl_trait) {
        Ok(provider) => {
            let pending_body = provider
                .provider_impl
                .methods(db)
                .find(|f| f.name(db).to_opt().is_some_and(|n| n.data(db) == "derive"))
                .and_then(|hook_fn| {
                    check_hook_body_pending(
                        db,
                        hook_fn,
                        IngotView::new(db, provider.target_ingot, Stage::InterfaceInput),
                    )
                });
            if let Some(pending) = pending_body {
                return RequestEvalOutcome::Err(vec![GenerationDiagEntry::from_frozen(
                    pending_diag(&key, pending),
                )]);
            }
            match provider.eval_hook(db, "derive", CodeKind::Item) {
                Ok(derive_eval) => {
                    let items = (!derive_eval.code.is_empty()).then_some(derive_eval.code);
                    RequestEvalOutcome::Ok(FrozenDeriveBody {
                        items,
                        reflected_ingots: derive_eval.reflected_ingots,
                        impl_ingots: derive_eval.impl_ingots,
                    })
                }
                Err(diag) => RequestEvalOutcome::Err(vec![hook_diag(
                    &key,
                    diag,
                    "while expanding this derive request",
                )]),
            }
        }
        Err(msg) => RequestEvalOutcome::Err(vec![plain_diag(&key, msg)]),
    }
}

/// Returns `true` iff every module request and derive interface request in `ingot` succeeded.
#[salsa::tracked(returns(copy))]
pub fn ingot_interface_ok<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    let view = IngotView::new(db, ingot, Stage::InterfaceInput);
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            match slot.kind {
                RequestKind::Module => {
                    if !matches!(
                        eval_module_request(db, ingot, slot),
                        RequestEvalOutcome::Ok(_)
                    ) {
                        return false;
                    }
                }
                RequestKind::Derive => {
                    if !matches!(
                        eval_derive_interface(db, ingot, slot),
                        RequestEvalOutcome::Ok(_)
                    ) {
                        return false;
                    }
                }
            }
        }
    }
    true
}

/// Validates lowered module headers and implementation locality at `Stage::ClosedInterface`.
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
            if let ItemKind::Mod(mod_) = item
                && let Some(key) = mod_.generate_request_key(db)
            {
                for err in validate_generated_module_locality(db, mod_) {
                    diags.push(FrozenGenerationDiag {
                        message: err,
                        file: key.file.clone(),
                        range: key.range,
                        is_pending_dependency: false,
                        secondary_labels: Vec::new(),
                    });
                }
            }
        }
    }
    diags
}

/// Returns `true` iff all interface checks, closed-interface locality checks,
/// and derive body evaluations succeeded for `ingot`.
#[salsa::tracked(returns(copy))]
pub fn ingot_generation_gate<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    if !ingot_interface_ok(db, ingot) {
        return false;
    }
    if !ingot_closed_interface_check(db, ingot).is_empty() {
        return false;
    }
    let view = IngotView::new(db, ingot, Stage::InterfaceInput);
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            if slot.kind == RequestKind::Derive
                && !matches!(eval_derive_body(db, ingot, slot), RequestEvalOutcome::Ok(_))
            {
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
) -> Vec<GenerationDiagEntry<'db>> {
    let view = IngotView::new(db, ingot, Stage::InterfaceInput);
    let mut iface_diags = Vec::new();
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            match slot.kind {
                RequestKind::Module => {
                    if let RequestEvalOutcome::Err(errs) = eval_module_request(db, ingot, slot) {
                        iface_diags.extend(errs.iter().cloned());
                    }
                }
                RequestKind::Derive => {
                    if let RequestEvalOutcome::Err(errs) = eval_derive_interface(db, ingot, slot) {
                        iface_diags.extend(errs.iter().cloned());
                    }
                }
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
            .map(GenerationDiagEntry::from_frozen)
            .collect();
    }

    let mut body_diags = Vec::new();
    for &top_mod in view.all_modules_at(db) {
        let file = top_mod.file(db);
        for &slot in file_generation_requests(db, file) {
            if slot.kind == RequestKind::Derive
                && let RequestEvalOutcome::Err(errs) = eval_derive_body(db, ingot, slot)
            {
                body_diags.extend(errs.iter().cloned());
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
    let RequestEvalOutcome::Ok(iface_plan) = eval_derive_interface(db, ingot, slot) else {
        return None;
    };
    let RequestEvalOutcome::Ok(derive_body) = eval_derive_body(db, ingot, slot) else {
        return None;
    };
    let mut contributors = iface_plan.contributors.clone();
    if let Some(code) = &derive_body.items {
        code.collect_contributors(&mut contributors);
    }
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
    let RequestEvalOutcome::Ok(plan) = eval_module_request(db, ingot, slot) else {
        return None;
    };
    Some(plan.contributors.clone())
}
