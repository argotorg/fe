//! Single-DB staged preparation for compile-time `Derive` requests.
//!
//! All stages (`InterfaceInput` -> `ClosedInterface` -> `Prepared`, or
//! `Diagnostics` on failure) run in-place on a single [`DriverDataBase`] using
//! canonical URL-keyed [`GenerationInputs`] (never forking the database and
//! never storing Salsa `File` IDs or HIR IDs across stages).

use std::collections::{BTreeMap, BTreeSet};

use common::{
    InputDb,
    diagnostics::{
        CompleteDiagnostic, DiagnosticPass, GlobalErrorCode, LabelStyle, Severity, Span, SpanKind,
        SubDiagnostic,
    },
    file::File,
    generation::{
        DerivePlanLevel, FrozenCode, FrozenDerivePlan, FrozenGenerationDiag, FrozenModulePlan,
        QuoteProvenance, RequestKey,
    },
    ingot::Stage,
    stdlib::is_embedded_builtin,
};
use hir::{
    core::{
        meta::{CodeKind, resolve_derive_provider, resolve_module_provider},
        meta_pending::{
            PendingDiag, check_derive_request_pending, check_hook_body_pending,
            check_module_request_pending, validate_generated_module_locality,
        },
    },
    hir_def::{ImplTrait, ItemKind, Mod, TopLevelMod},
};
use url::Url;

use crate::DriverDataBase;

/// Prepares a single standalone file (or single-file test/LSP buffer) in place.
pub fn prepare_file(db: &mut DriverDataBase, file: File) -> Vec<CompleteDiagnostic> {
    let Some(file_url) = file.url(db) else {
        return Vec::new();
    };
    prepare_file_urls(db, &[file_url], None)
}

/// Collects `ingots` and all of their transitive non-builtin dependencies in
/// deterministic topological order (dependencies before dependents).
fn collect_topological_ingots(db: &DriverDataBase, roots: &[Url]) -> Vec<Url> {
    fn visit(
        db: &DriverDataBase,
        url: &Url,
        visiting: &mut BTreeSet<String>,
        visited: &mut BTreeSet<String>,
        out: &mut Vec<Url>,
    ) {
        if is_embedded_builtin(url) {
            return;
        }
        let key = url.as_str().to_string();
        if visited.contains(&key) || !visiting.insert(key.clone()) {
            return;
        }
        let mut deps: Vec<Url> = db
            .dependency_graph()
            .direct_dependencies(db, url)
            .into_iter()
            .map(|(_, dep_url)| dep_url)
            .collect();
        deps.sort_by(|a, b| a.as_str().cmp(b.as_str()));
        deps.dedup();
        for dep in deps {
            visit(db, &dep, visiting, visited, out);
        }
        visiting.remove(&key);
        visited.insert(key);
        out.push(url.clone());
    }

    let mut sorted_roots = roots.to_vec();
    sorted_roots.sort_by(|a, b| a.as_str().cmp(b.as_str()));
    sorted_roots.dedup();

    let mut visiting = BTreeSet::new();
    let mut visited = BTreeSet::new();
    let mut out = Vec::new();
    for root in &sorted_roots {
        visit(db, root, &mut visiting, &mut visited, &mut out);
    }
    out
}

/// Prepares all derive requests across the specified ingots and their transitive
/// dependencies in topological order, in place on a single DB.
///
/// Plans belonging to unrelated ingots already prepared in `db` are preserved.
pub fn prepare_ingots(db: &mut DriverDataBase, ingots: &[Url]) -> Vec<CompleteDiagnostic> {
    let topo_ingots = collect_topological_ingots(db, ingots);
    let mut all_diags = Vec::new();
    for ingot_url in topo_ingots {
        let Some(ingot) = db.workspace().containing_ingot(db, ingot_url.clone()) else {
            continue;
        };
        let ingot_base = ingot.base(db).clone();
        let mut file_urls: Vec<Url> = ingot
            .files(db)
            .iter()
            .filter_map(|(url, _)| url.as_str().ends_with(".fe").then_some(url))
            .collect();
        file_urls.sort_by(|a, b| a.as_str().cmp(b.as_str()));
        file_urls.dedup();
        all_diags.extend(prepare_file_urls(db, &file_urls, Some(&ingot_base)));
    }
    all_diags
}

/// Alias for [`prepare_ingots`] emphasizing single-DB in-place execution.
pub fn prepare_ingots_in_place(db: &mut DriverDataBase, ingots: &[Url]) -> Vec<CompleteDiagnostic> {
    prepare_ingots(db, ingots)
}

fn collect_frozen_diagnostics(
    db: &DriverDataBase,
    scoped_urls: Option<&BTreeSet<&str>>,
) -> Vec<CompleteDiagnostic> {
    let gen_inputs = db.generation_inputs();
    let diag_map = gen_inputs.diagnostics(db);
    let mut out = Vec::new();
    for (key, diags) in diag_map {
        if let Some(urls) = scoped_urls
            && !urls.contains(key.file.as_str())
        {
            continue;
        }
        for diag in diags {
            let span = db
                .workspace()
                .get(db, &diag.file)
                .map(|file| Span::new(file, diag.range, SpanKind::Original));
            let mut subs = vec![SubDiagnostic::new(
                LabelStyle::Primary,
                diag.message.clone(),
                span,
            )];
            for label in &diag.secondary_labels {
                let sec_span = db
                    .workspace()
                    .get(db, &label.file)
                    .map(|file| Span::new(file, label.range, SpanKind::Original));
                subs.push(SubDiagnostic::new(
                    LabelStyle::Secondary,
                    label.message.clone(),
                    sec_span,
                ));
            }
            let code = if diag.is_pending_dependency {
                GlobalErrorCode::new(DiagnosticPass::Generation, 0)
            } else {
                GlobalErrorCode::new(DiagnosticPass::TyCheck, 90)
            };
            out.push(CompleteDiagnostic::new(
                Severity::Error,
                diag.message.clone(),
                subs,
                Vec::new(),
                code,
            ));
        }
    }
    out
}

/// Converts any recorded [`FrozenGenerationDiag`]s on `db` into [`CompleteDiagnostic`]s.
pub fn generation_diagnostics(db: &DriverDataBase) -> Vec<CompleteDiagnostic> {
    collect_frozen_diagnostics(db, None)
}

fn collect_derive_requests<'db>(
    db: &'db DriverDataBase,
    file_urls: &[Url],
) -> BTreeMap<RequestKey, ImplTrait<'db>> {
    let mut requests = BTreeMap::new();
    for url in file_urls {
        let Some(file) = db.workspace().get(db, url) else {
            continue;
        };
        let top_mod: TopLevelMod<'db> = db.top_mod(file);
        for item in top_mod.scope_graph(db).items_dfs() {
            if let ItemKind::ImplTrait(impl_trait) = item
                && let Some(key) = impl_trait.derive_request_key(db)
            {
                requests.insert(key, impl_trait);
            }
        }
    }
    requests
}

fn collect_module_requests<'db>(
    db: &'db DriverDataBase,
    file_urls: &[Url],
) -> BTreeMap<RequestKey, Mod<'db>> {
    let mut requests = BTreeMap::new();
    for url in file_urls {
        let Some(file) = db.workspace().get(db, url) else {
            continue;
        };
        let top_mod: TopLevelMod<'db> = db.top_mod(file);
        for item in top_mod.scope_graph(db).items_dfs() {
            if let ItemKind::Mod(m) = item
                && let Some(key) = m.generate_request_key(db).clone()
            {
                requests.insert(key, m);
            }
        }
    }
    requests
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

fn push_plain_diag(
    diags: &mut BTreeMap<RequestKey, Vec<FrozenGenerationDiag>>,
    key: &RequestKey,
    message: String,
) {
    diags
        .entry(key.clone())
        .or_default()
        .push(FrozenGenerationDiag {
            message,
            file: key.file.clone(),
            range: key.range,
            is_pending_dependency: false,
            secondary_labels: Vec::new(),
        });
}

fn push_pending_diag(
    diags: &mut BTreeMap<RequestKey, Vec<FrozenGenerationDiag>>,
    key: &RequestKey,
    pending: PendingDiag,
) {
    diags
        .entry(key.clone())
        .or_default()
        .push(FrozenGenerationDiag {
            message: pending.message,
            file: key.file.clone(),
            range: key.range,
            is_pending_dependency: true,
            secondary_labels: pending.secondary_labels,
        });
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

fn diagnostics_for_urls(
    db: &DriverDataBase,
    scoped_urls: &BTreeSet<&str>,
) -> Vec<CompleteDiagnostic> {
    collect_frozen_diagnostics(db, Some(scoped_urls))
}

fn set_active_stage(db: &mut DriverDataBase, ingot_base: Option<&Url>, stage: Stage) {
    let gen_inputs = db.generation_inputs();
    if let Some(base) = ingot_base {
        gen_inputs.set_ingot_stage(db, base.clone(), stage);
    } else {
        gen_inputs.set_stage_to(db, stage);
    }
}

fn normalized_dir_prefix(url: &Url) -> String {
    let s = url.as_str();
    if s.ends_with('/') {
        s.to_string()
    } else {
        format!("{s}/")
    }
}

fn prepare_file_urls(
    db: &mut DriverDataBase,
    file_urls: &[Url],
    ingot_base: Option<&Url>,
) -> Vec<CompleteDiagnostic> {
    let gen_inputs = db.generation_inputs();
    let scoped_urls: BTreeSet<&str> = file_urls.iter().map(Url::as_str).collect();
    let norm_base = ingot_base.map(normalized_dir_prefix);
    let known_deeper_bases: Vec<String> = match norm_base.as_deref() {
        Some(base_prefix) => gen_inputs
            .ingot_stages(db)
            .keys()
            .map(normalized_dir_prefix)
            .filter(|other| other.len() > base_prefix.len() && other.starts_with(base_prefix))
            .collect(),
        None => Vec::new(),
    };
    let belongs_to_scope = |url: &Url| -> bool {
        if scoped_urls.contains(url.as_str()) {
            return true;
        }
        let (Some(base), Some(base_prefix)) = (ingot_base, norm_base.as_deref()) else {
            return false;
        };
        if let Some(ingot) = db.workspace().containing_ingot(db, url.clone()) {
            return ingot.base(db) == base;
        }
        // Deleted file with no containing ingot: match normalized directory prefix,
        // excluding any deeper known ingot.
        url.as_str().starts_with(base_prefix)
            && !known_deeper_bases
                .iter()
                .any(|deeper| url.as_str().starts_with(deeper.as_str()))
    };

    // Preserve plans and diagnostics belonging to unrelated files/ingots while
    // purging stale entries (including deleted files) within this scope.
    let preserved_plans: BTreeMap<RequestKey, FrozenDerivePlan> = gen_inputs
        .derive_plans(db)
        .iter()
        .filter(|(k, _)| !belongs_to_scope(&k.file))
        .map(|(k, v)| (k.clone(), v.clone()))
        .collect();
    let preserved_module_plans: BTreeMap<RequestKey, FrozenModulePlan> = gen_inputs
        .module_plans(db)
        .iter()
        .filter(|(k, _)| !belongs_to_scope(&k.file))
        .map(|(k, v)| (k.clone(), v.clone()))
        .collect();
    let preserved_diags: BTreeMap<RequestKey, Vec<FrozenGenerationDiag>> = gen_inputs
        .diagnostics(db)
        .iter()
        .filter(|(k, _)| !belongs_to_scope(&k.file))
        .map(|(k, v)| (k.clone(), v.clone()))
        .collect();

    // Fast path: if this file set has neither derive nor module requests, just
    // remove any stale entries for these files while leaving unrelated ingots untouched.
    let has_any = {
        let derive_reqs = collect_derive_requests(db, file_urls);
        let mod_reqs = collect_module_requests(db, file_urls);
        !derive_reqs.is_empty() || !mod_reqs.is_empty()
    };
    if !has_any {
        gen_inputs.set_derive_plans_map(db, preserved_plans);
        gen_inputs.set_module_plans_map(db, preserved_module_plans);
        gen_inputs.set_diagnostics_map(db, preserved_diags);
        set_active_stage(db, ingot_base, Stage::Prepared);
        return Vec::new();
    }

    // Rollback guard: if stage execution panics or is cancelled by Salsa,
    // never leave `stage` / `ingot_stages` stuck in `InterfaceInput` or
    // `ClosedInterface`; restore `preserved_*_plans` + `Stage::Diagnostics`
    // and resume unwinding.
    let rollback_plans = preserved_plans.clone();
    let rollback_module_plans = preserved_module_plans.clone();
    let rollback_diags = preserved_diags.clone();
    let outcome = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        prepare_file_urls_staged(
            db,
            file_urls,
            ingot_base,
            &scoped_urls,
            preserved_plans,
            preserved_module_plans,
            preserved_diags,
        )
    }));
    match outcome {
        Ok(diags) => diags,
        Err(panic_info) => {
            let gen_inputs = db.generation_inputs();
            gen_inputs.set_derive_plans_map(db, rollback_plans);
            gen_inputs.set_module_plans_map(db, rollback_module_plans);
            gen_inputs.set_diagnostics_map(db, rollback_diags);
            set_active_stage(
                db,
                ingot_base,
                Stage::Diagnostics {
                    headers_checked: false,
                },
            );
            std::panic::resume_unwind(panic_info);
        }
    }
}

fn prepare_file_urls_staged(
    db: &mut DriverDataBase,
    file_urls: &[Url],
    ingot_base: Option<&Url>,
    scoped_urls: &BTreeSet<&str>,
    preserved_plans: BTreeMap<RequestKey, FrozenDerivePlan>,
    preserved_module_plans: BTreeMap<RequestKey, FrozenModulePlan>,
    preserved_diags: BTreeMap<RequestKey, Vec<FrozenGenerationDiag>>,
) -> Vec<CompleteDiagnostic> {
    let gen_inputs = db.generation_inputs();

    // Stage 1: `InterfaceInput` -- evaluate `Generate::generate` and `Derive::{requires, interface}`
    // with no sibling request outputs in this ingot visible (already-prepared dependency ingots
    // keep their own `Stage::Prepared` and remain visible).
    gen_inputs.set_derive_plans_map(db, preserved_plans.clone());
    gen_inputs.set_module_plans_map(db, preserved_module_plans.clone());
    gen_inputs.set_diagnostics_map(db, preserved_diags.clone());
    set_active_stage(db, ingot_base, Stage::InterfaceInput);

    let mut interface_plans: BTreeMap<RequestKey, FrozenDerivePlan> = BTreeMap::new();
    let mut new_module_plans: BTreeMap<RequestKey, FrozenModulePlan> = BTreeMap::new();
    let mut diags: BTreeMap<RequestKey, Vec<FrozenGenerationDiag>> = BTreeMap::new();

    {
        let mod_requests = collect_module_requests(db, file_urls);
        for (key, mod_) in mod_requests {
            if let Some(pending) = check_module_request_pending(db, mod_) {
                push_pending_diag(&mut diags, &key, pending);
                continue;
            }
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
                            check_hook_body_pending(db, hook_fn, provider.target_ingot)
                        });
                    if let Some(pending) = pending_body {
                        push_pending_diag(&mut diags, &key, pending);
                        continue;
                    }
                    match provider.eval_generate(db) {
                        Ok(eval) => {
                            let mut contributors = Vec::new();
                            eval.code.collect_contributors(&mut contributors);
                            new_module_plans.insert(
                                key,
                                FrozenModulePlan {
                                    items: eval.code,
                                    contributors,
                                    reflected_ingots: eval.reflected_ingots,
                                },
                            );
                        }
                        Err(msg) => push_plain_diag(&mut diags, &key, msg),
                    }
                }
                Err(msg) => push_plain_diag(&mut diags, &key, msg),
            }
        }

        let derive_requests = collect_derive_requests(db, file_urls);
        for (key, impl_trait) in derive_requests {
            if let Some(pending) = check_derive_request_pending(db, impl_trait) {
                push_pending_diag(&mut diags, &key, pending);
                continue;
            }
            match resolve_derive_provider(db, impl_trait) {
                Ok(provider) => {
                    let mut hook_pending = None;
                    for hook_name in ["requires", "interface"] {
                        if let Some(hook_fn) = provider
                            .provider_impl
                            .methods(db)
                            .find(|f| f.name(db).to_opt().is_some_and(|n| n.data(db) == hook_name))
                            && let Some(pending) =
                                check_hook_body_pending(db, hook_fn, provider.target_ingot)
                        {
                            hook_pending = Some(pending);
                            break;
                        }
                    }
                    if let Some(pending) = hook_pending {
                        push_pending_diag(&mut diags, &key, pending);
                        continue;
                    }
                    let req_res = provider.eval_hook(db, "requires", CodeKind::Where);
                    let iface_res = provider.eval_hook(db, "interface", CodeKind::Item);
                    match (req_res, iface_res) {
                        (Ok(req_eval), Ok(iface_eval)) => {
                            let requires = (!req_eval.code.is_empty()).then_some(req_eval.code);
                            let interface_items =
                                (!iface_eval.code.is_empty()).then_some(iface_eval.code);
                            let contributors =
                                merge_contributors(&requires, &interface_items, &None);
                            let reflected_ingots = merge_reflected_ingots(&[
                                &req_eval.reflected_ingots,
                                &iface_eval.reflected_ingots,
                            ]);
                            interface_plans.insert(
                                key,
                                FrozenDerivePlan {
                                    level: DerivePlanLevel::InterfaceOnly,
                                    requires,
                                    interface_items,
                                    derive_items: None,
                                    contributors,
                                    reflected_ingots,
                                },
                            );
                        }
                        (Err(msg), _) | (_, Err(msg)) => push_plain_diag(&mut diags, &key, msg),
                    }
                }
                Err(msg) => push_plain_diag(&mut diags, &key, msg),
            }
        }
    }

    if !diags.is_empty() {
        let mut merged_diags = preserved_diags;
        merged_diags.extend(diags);
        gen_inputs.set_derive_plans_map(db, preserved_plans);
        gen_inputs.set_module_plans_map(db, preserved_module_plans);
        gen_inputs.set_diagnostics_map(db, merged_diags);
        set_active_stage(
            db,
            ingot_base,
            Stage::Diagnostics {
                headers_checked: false,
            },
        );
        return diagnostics_for_urls(db, scoped_urls);
    }

    // Stage 2: `ClosedInterface` -- atomically install generated module items and
    // derive interface projections (`requires` + `interface`), validate lowered
    // module/impl headers, and enforce SPEC §4.4 implementation locality.
    let mut closed_plans = preserved_plans.clone();
    closed_plans.extend(interface_plans.clone());
    let mut closed_module_plans = preserved_module_plans.clone();
    closed_module_plans.extend(new_module_plans.clone());
    gen_inputs.set_derive_plans_map(db, closed_plans);
    gen_inputs.set_module_plans_map(db, closed_module_plans);
    set_active_stage(db, ingot_base, Stage::ClosedInterface);
    {
        let mod_requests = collect_module_requests(db, file_urls);
        for url in file_urls {
            if let Some(file) = db.workspace().get(db, url) {
                let top_mod = db.top_mod(file);
                let sg = top_mod.scope_graph(db);
                for (range, err) in &sg.generation_errors {
                    let key = mod_requests
                        .keys()
                        .find(|k| &k.file == url && k.range == *range)
                        .cloned()
                        .unwrap_or_else(|| {
                            RequestKey::new(
                                url.clone(),
                                *range,
                                common::generation::RequestKind::Module,
                            )
                        });
                    push_plain_diag(&mut diags, &key, err.clone());
                }
            }
        }
        for (key, mod_) in mod_requests {
            if !new_module_plans.contains_key(&key) {
                continue;
            }
            for err in validate_generated_module_locality(db, mod_) {
                push_plain_diag(&mut diags, &key, err);
            }
        }
    }

    if !diags.is_empty() {
        let mut merged_diags = preserved_diags;
        merged_diags.extend(diags);
        gen_inputs.set_derive_plans_map(db, preserved_plans);
        gen_inputs.set_module_plans_map(db, preserved_module_plans);
        gen_inputs.set_diagnostics_map(db, merged_diags);
        set_active_stage(
            db,
            ingot_base,
            Stage::Diagnostics {
                headers_checked: false,
            },
        );
        return diagnostics_for_urls(db, scoped_urls);
    }

    // Stage 3: Evaluate `Derive::derive` against the clean `InterfaceInput` view
    // (when any derive requests are present), then atomically install full derive
    // and module plans in `Stage::Prepared`.
    let mut full_plans: BTreeMap<RequestKey, FrozenDerivePlan> = BTreeMap::new();
    if !interface_plans.is_empty() {
        gen_inputs.set_derive_plans_map(db, preserved_plans.clone());
        gen_inputs.set_module_plans_map(db, preserved_module_plans.clone());
        set_active_stage(db, ingot_base, Stage::InterfaceInput);

        let requests = collect_derive_requests(db, file_urls);
        for (key, impl_trait) in requests {
            let Some(iface_plan) = interface_plans.get(&key) else {
                continue;
            };
            match resolve_derive_provider(db, impl_trait) {
                Ok(provider) => {
                    let pending_body = provider
                        .provider_impl
                        .methods(db)
                        .find(|f| f.name(db).to_opt().is_some_and(|n| n.data(db) == "derive"))
                        .and_then(|hook_fn| {
                            check_hook_body_pending(db, hook_fn, provider.target_ingot)
                        });
                    if let Some(pending) = pending_body {
                        push_pending_diag(&mut diags, &key, pending);
                        continue;
                    }
                    match provider.eval_hook(db, "derive", CodeKind::Item) {
                        Ok(derive_eval) => {
                            let derive_items =
                                (!derive_eval.code.is_empty()).then_some(derive_eval.code);
                            let contributors = merge_contributors(
                                &iface_plan.requires,
                                &iface_plan.interface_items,
                                &derive_items,
                            );
                            let reflected_ingots = merge_reflected_ingots(&[
                                &iface_plan.reflected_ingots,
                                &derive_eval.reflected_ingots,
                            ]);
                            full_plans.insert(
                                key,
                                FrozenDerivePlan {
                                    level: DerivePlanLevel::Full,
                                    requires: iface_plan.requires.clone(),
                                    interface_items: iface_plan.interface_items.clone(),
                                    derive_items,
                                    contributors,
                                    reflected_ingots,
                                },
                            );
                        }
                        Err(msg) => push_plain_diag(&mut diags, &key, msg),
                    }
                }
                Err(msg) => push_plain_diag(&mut diags, &key, msg),
            }
        }
    }

    if !diags.is_empty() {
        let mut merged_diags = preserved_diags;
        merged_diags.extend(diags);
        gen_inputs.set_derive_plans_map(db, preserved_plans);
        gen_inputs.set_module_plans_map(db, preserved_module_plans);
        gen_inputs.set_diagnostics_map(db, merged_diags);
        set_active_stage(
            db,
            ingot_base,
            Stage::Diagnostics {
                headers_checked: false,
            },
        );
        return diagnostics_for_urls(db, scoped_urls);
    }

    let mut merged_plans = preserved_plans;
    merged_plans.extend(full_plans);
    let mut merged_module_plans = preserved_module_plans;
    merged_module_plans.extend(new_module_plans);
    gen_inputs.set_derive_plans_map(db, merged_plans);
    gen_inputs.set_module_plans_map(db, merged_module_plans);
    gen_inputs.set_diagnostics_map(db, preserved_diags);
    set_active_stage(db, ingot_base, Stage::Prepared);
    Vec::new()
}
