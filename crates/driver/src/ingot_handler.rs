use std::collections::{HashMap, HashSet};

use camino::{Utf8Path, Utf8PathBuf};
use common::{
    InputDb,
    config::{
        ArithmeticMode, Config, ConfigDiagnostic, DependencyArithmeticMode,
        WorkspaceMemberSelection, resolve_dependency_arithmetic_mode,
    },
    dependencies::{
        DependencyAlias, DependencyArguments, DependencyLocation, LocalFiles, RemoteFiles,
        WorkspaceMemberRecord, graph::OutgoingDependencyEdge,
    },
    urlext::UrlExt,
};
use resolver::{
    ResolutionHandler,
    git::GitDescription,
    graph::{
        DiGraph, GraphNodeOutcome, GraphResolutionHandler, UnresolvedNode, petgraph::visit::EdgeRef,
    },
    ingot::{
        ConfigKind, IngotDescriptor, IngotOrigin, IngotPriority, IngotResolutionDiagnostic,
        IngotResolutionEvent, IngotResolverImpl, IngotResource,
    },
};
use smol_str::SmolStr;
use url::Url;

use crate::IngotInitDiagnostics;

#[derive(Clone)]
struct WorkspaceBuiltinSummary {
    has_diagnostics: bool,
    dependency_aliases: HashSet<SmolStr>,
    owned_all_members: Vec<crate::ExpandedWorkspaceMember>,
    reserved_name_counts: HashMap<SmolStr, usize>,
    unique_builtins: HashMap<SmolStr, (Url, Option<common::ingot::Version>)>,
}

#[derive(Default)]
pub(crate) struct WorkspaceValidationCache {
    pub(crate) validated_workspaces: HashSet<Url>,
    pub(crate) manifests: HashMap<Url, Result<(String, Config), String>>,
    pub(crate) workspace_member_sets: HashMap<Url, Option<HashSet<Url>>>,
    pub(crate) owning_workspaces: HashMap<Url, Option<Url>>,
    workspace_summaries: HashMap<Url, Result<WorkspaceBuiltinSummary, String>>,
    materialized_remote_workspaces: HashSet<Url>,
}

pub struct IngotHandler<'a> {
    pub db: &'a mut dyn InputDb,
    ingot_urls: HashMap<IngotDescriptor, Url>,
    had_diagnostics: bool,
    resolution_error_count: usize,
    reported_checkouts: HashSet<GitDescription>,
    dependency_contexts: HashMap<IngotDescriptor, Vec<DependencyContext>>,
    dependency_arithmetic_requests: HashMap<IngotDescriptor, Vec<DependencyArithmeticRequest>>,
    forced_dependency_arithmetic_sources: HashMap<Url, DependencyArithmeticRequest>,
    emitted_diagnostics: HashSet<String>,
    validation_cache: &'a mut WorkspaceValidationCache,
    loaded_ingots: HashSet<Url>,
    failed_ingots: HashSet<Url>,
    failed_file_paths: Vec<Utf8PathBuf>,
    pending_builtin_snapshots: Vec<(Url, String, Option<String>)>,
    pending_workspace_member_updates: Vec<(Url, Vec<WorkspaceMemberRecord>)>,
    remote_workspace_origins: HashMap<Url, (GitDescription, Utf8PathBuf)>,
}

#[derive(Clone, Debug)]
struct DependencyContext {
    from_ingot_url: Url,
    dependency: SmolStr,
}

#[derive(Clone, Debug)]
struct DependencyArithmeticRequest {
    from_ingot_url: Url,
    dependency: SmolStr,
    mode: ArithmeticMode,
}

fn dependency_arithmetic_mode(mode: DependencyArithmeticMode) -> Option<ArithmeticMode> {
    match mode {
        DependencyArithmeticMode::Defer => None,
        DependencyArithmeticMode::Checked => Some(ArithmeticMode::Checked),
        DependencyArithmeticMode::Unchecked => Some(ArithmeticMode::Unchecked),
    }
}

fn forced_dependency_policy(mode: ArithmeticMode) -> DependencyArithmeticMode {
    match mode {
        ArithmeticMode::Checked => DependencyArithmeticMode::Checked,
        ArithmeticMode::Unchecked => DependencyArithmeticMode::Unchecked,
    }
}

fn workspace_version_for_member(
    db: &dyn InputDb,
    ingot_url: &Url,
) -> Option<common::ingot::Version> {
    let workspace_url = db
        .dependency_graph()
        .workspace_root_for_member(db, ingot_url)?;
    let config_url = workspace_url.join("fe.toml").ok()?;
    let file = db.workspace().get(db, &config_url)?;
    let config_file = Config::parse(file.text(db)).ok()?;
    match config_file {
        Config::Workspace(workspace_config) => workspace_config.workspace.version,
        Config::Ingot(_) => None,
    }
}

impl<'a> IngotHandler<'a> {
    pub(crate) fn new(
        db: &'a mut dyn InputDb,
        validation_cache: &'a mut WorkspaceValidationCache,
    ) -> Self {
        Self {
            db,
            ingot_urls: HashMap::new(),
            had_diagnostics: false,
            resolution_error_count: 0,
            reported_checkouts: HashSet::new(),
            dependency_contexts: HashMap::new(),
            dependency_arithmetic_requests: HashMap::new(),
            forced_dependency_arithmetic_sources: HashMap::new(),
            emitted_diagnostics: HashSet::new(),
            validation_cache,
            loaded_ingots: HashSet::new(),
            failed_ingots: HashSet::new(),
            failed_file_paths: Vec::new(),
            pending_builtin_snapshots: Vec::new(),
            pending_workspace_member_updates: Vec::new(),
            remote_workspace_origins: HashMap::new(),
        }
    }

    pub fn had_diagnostics(&self) -> bool {
        self.had_diagnostics
    }

    pub fn resolution_error_count(&self) -> usize {
        self.resolution_error_count
    }

    pub fn invalidate_failed_builtin(&mut self, builtin_url: &Url) {
        self.loaded_ingots.remove(builtin_url);
        self.db
            .dependency_graph()
            .clear_resolved_manifest_snapshot(self.db, builtin_url);
        if let Some(workspace_root) = self
            .db
            .dependency_graph()
            .workspace_root_for_member(self.db, builtin_url)
        {
            self.db.dependency_graph().remove_workspace_member_record(
                self.db,
                &workspace_root,
                builtin_url,
            );
            self.db
                .dependency_graph()
                .unregister_workspace_builtin_member(
                    self.db,
                    Some(&workspace_root),
                    None,
                    builtin_url,
                );
        }
    }

    pub fn resolved_ingot_urls(&self) -> HashSet<Url> {
        self.ingot_urls.values().cloned().collect()
    }

    pub fn next_pending_implicit_builtin(
        &mut self,
        resolved_urls: &HashSet<Url>,
        failed_builtins: &HashSet<Url>,
    ) -> Option<(Url, IngotDescriptor)> {
        let mut ordered_urls: Vec<Url> = resolved_urls.iter().cloned().collect();
        ordered_urls.sort_by(|left, right| left.as_str().cmp(right.as_str()));
        let mut builtins_by_workspace: HashMap<Url, (Option<Url>, Option<Url>)> = HashMap::new();
        for member_url in &ordered_urls {
            if self
                .db
                .dependency_graph()
                .is_workspace_root(self.db, member_url)
            {
                continue;
            }
            let Some(workspace_root) = self
                .db
                .dependency_graph()
                .workspace_root_for_member(self.db, member_url)
            else {
                continue;
            };
            let (core_url, std_url) = builtins_by_workspace
                .entry(workspace_root.clone())
                .or_insert_with(|| {
                    if let Some((_, pending)) = self
                        .pending_workspace_member_updates
                        .iter()
                        .find(|(ws, _)| ws == &workspace_root)
                    {
                        let mut core_url = None;
                        let mut std_url = None;
                        for record in pending {
                            if core_url.is_none() && record.name.as_str() == "core" {
                                core_url = Some(record.url.clone());
                            } else if std_url.is_none() && record.name.as_str() == "std" {
                                std_url = Some(record.url.clone());
                            }
                            if core_url.is_some() && std_url.is_some() {
                                break;
                            }
                        }
                        (core_url, std_url)
                    } else {
                        self.db
                            .dependency_graph()
                            .selected_workspace_builtins(self.db, &workspace_root)
                    }
                })
                .clone();
            let pending_core = core_url
                .as_ref()
                .filter(|url| !resolved_urls.contains(*url) && !failed_builtins.contains(*url))
                .cloned()
                .filter(|url| !self.is_owned_by_other_workspace(&workspace_root, url));
            let pending_std = std_url
                .as_ref()
                .filter(|url| !resolved_urls.contains(*url) && !failed_builtins.contains(*url))
                .cloned()
                .filter(|url| !self.is_owned_by_other_workspace(&workspace_root, url));
            if pending_core.is_none() && pending_std.is_none() {
                continue;
            }
            let ingot_kind = self
                .db
                .workspace()
                .containing_ingot(self.db, member_url.clone())
                .map(|ingot| ingot.kind(self.db));
            let is_core = core_url.as_ref() == Some(member_url)
                || self
                    .db
                    .dependency_graph()
                    .workspace_builtin_member(self.db, &workspace_root, "core")
                    .as_ref()
                    == Some(member_url)
                || ingot_kind == Some(common::ingot::IngotKind::Core);
            let is_std = std_url.as_ref() == Some(member_url)
                || self
                    .db
                    .dependency_graph()
                    .workspace_builtin_member(self.db, &workspace_root, "std")
                    .as_ref()
                    == Some(member_url)
                || ingot_kind == Some(common::ingot::IngotKind::Std);
            let explicit_deps = self
                .db
                .dependency_graph()
                .direct_dependencies(self.db, member_url);
            let has_explicit = |alias: &str| {
                explicit_deps
                    .iter()
                    .any(|(dep_alias, _)| dep_alias == alias)
            };
            if !is_core
                && !has_explicit("core")
                && let Some(core_url) = pending_core
            {
                let descriptor = self.descriptor_for_workspace_builtin(&workspace_root, &core_url);
                return Some((core_url, descriptor));
            }
            if !is_core
                && !is_std
                && !has_explicit("std")
                && let Some(std_url) = pending_std
            {
                let descriptor = self.descriptor_for_workspace_builtin(&workspace_root, &std_url);
                return Some((std_url, descriptor));
            }
        }
        None
    }

    fn descriptor_for_workspace_builtin(
        &self,
        workspace_root: &Url,
        builtin_url: &Url,
    ) -> IngotDescriptor {
        if let Some((description, checkout_path)) =
            self.remote_workspace_origins.get(workspace_root)
            && let Ok(relative_path) = relative_path_within_checkout(checkout_path, builtin_url)
        {
            let mut git_desc =
                GitDescription::new(description.source.clone(), description.rev.clone());
            if let Some(path) = relative_path {
                git_desc = git_desc.with_path(path);
            }
            return IngotDescriptor::Remote(git_desc);
        }
        IngotDescriptor::Local(builtin_url.clone())
    }

    fn ensure_remote_workspace_materialized(
        &mut self,
        workspace_root: &Url,
        description: &GitDescription,
        checkout_path: &Utf8Path,
    ) {
        if !self
            .validation_cache
            .materialized_remote_workspaces
            .insert(workspace_root.clone())
        {
            return;
        }
        let Ok(ws_rel_path) = relative_path_within_checkout(checkout_path, workspace_root) else {
            return;
        };
        if description.path == ws_rel_path {
            return;
        }
        let Some(remote_checkout_root) = checkout_path.parent() else {
            return;
        };
        let mut ws_description =
            GitDescription::new(description.source.clone(), description.rev.clone());
        if let Some(rel_path) = ws_rel_path {
            ws_description = ws_description.with_path(rel_path);
        }
        struct NoopGitHandler;
        impl resolver::ResolutionHandler<resolver::git::GitResolver> for NoopGitHandler {
            type Item = ();
            fn handle_resolution(
                &mut self,
                _description: &GitDescription,
                _resource: resolver::git::GitResource,
            ) -> Self::Item {
            }
        }
        let mut git_resolver = resolver::git::GitResolver::new(remote_checkout_root.to_owned());
        let mut noop = NoopGitHandler;
        let _ = resolver::Resolver::resolve(&mut git_resolver, &mut noop, &ws_description);
    }

    fn invalidate_remote_checkout_caches(&mut self, checkout_path: &Utf8Path) {
        let Ok(checkout_url) = Url::from_directory_path(checkout_path.as_std_path()) else {
            return;
        };
        let prefix = checkout_url.as_str();
        self.validation_cache
            .workspace_member_sets
            .retain(|url, _| !url.as_str().starts_with(prefix));
        self.validation_cache
            .workspace_summaries
            .retain(|url, _| !url.as_str().starts_with(prefix));
        self.validation_cache
            .owning_workspaces
            .retain(|url, _| !url.as_str().starts_with(prefix));
        self.validation_cache
            .validated_workspaces
            .retain(|url| !url.as_str().starts_with(prefix));
        self.validation_cache
            .manifests
            .retain(|url, res| res.is_ok() || !url.as_str().starts_with(prefix));
    }

    pub fn publish_pending_workspace_members(&mut self, failed_builtins: &HashSet<Url>) {
        let updates = std::mem::take(&mut self.pending_workspace_member_updates);
        for (workspace_root, records) in updates {
            let ws_manifest_text = self
                .manifest_from_db_or_disk(&workspace_root)
                .ok()
                .map(|(text, _)| text);
            let mut retained = Vec::with_capacity(records.len());
            for record in records {
                if self.is_owned_by_other_workspace(&workspace_root, &record.url) {
                    continue;
                }
                if !matches!(record.name.as_str(), "core" | "std") {
                    retained.push(record);
                    continue;
                }
                if failed_builtins.contains(&record.url) {
                    self.revoke_stale_builtin_selection(
                        &workspace_root,
                        record.name.as_str(),
                        &record.url,
                    );
                    continue;
                }
                let Ok((ingot_text, Config::Ingot(_))) = self.manifest_from_db_or_disk(&record.url)
                else {
                    self.revoke_stale_builtin_selection(
                        &workspace_root,
                        record.name.as_str(),
                        &record.url,
                    );
                    continue;
                };
                if self.loaded_ingots.contains(&record.url)
                    || (self
                        .db
                        .dependency_graph()
                        .selected_workspace_builtin(self.db, &workspace_root, record.name.as_str())
                        .as_ref()
                        == Some(&record.url)
                        && self
                            .db
                            .dependency_graph()
                            .contains_url(self.db, &record.url)
                        && self
                            .db
                            .dependency_graph()
                            .resolved_manifest_snapshot_matches(
                                self.db,
                                &record.url,
                                &ingot_text,
                                ws_manifest_text.as_deref(),
                            ))
                {
                    retained.push(record);
                } else {
                    self.revoke_stale_builtin_selection(
                        &workspace_root,
                        record.name.as_str(),
                        &record.url,
                    );
                }
            }
            if !retained.is_empty()
                || self
                    .db
                    .dependency_graph()
                    .has_workspace_members_entry(self.db, &workspace_root)
            {
                self.db.dependency_graph().replace_workspace_members(
                    self.db,
                    &workspace_root,
                    retained,
                );
            }
            self.revalidate_workspace_builtin_entries(&workspace_root);
        }
    }

    fn revoke_stale_builtin_selection(
        &mut self,
        workspace_root: &Url,
        name: &str,
        member_url: &Url,
    ) {
        self.db
            .dependency_graph()
            .clear_resolved_manifest_snapshot(self.db, member_url);
        self.db
            .dependency_graph()
            .unregister_workspace_builtin_member(
                self.db,
                Some(workspace_root),
                Some(name),
                member_url,
            );
    }

    fn expected_member_metadata_map(
        &self,
        workspace_root: &Url,
        members: &[crate::ExpandedWorkspaceMember],
    ) -> HashMap<Url, (SmolStr, common::ingot::Version)> {
        members
            .iter()
            .filter_map(|member| {
                if member.url == *workspace_root
                    || self
                        .db
                        .dependency_graph()
                        .workspace_root_for_member(self.db, &member.url)
                        .is_some_and(|owner| owner != *workspace_root)
                {
                    return None;
                }
                let (Some(name), Some(version)) = (&member.name, &member.version) else {
                    return None;
                };
                Some((member.url.clone(), (name.clone(), version.clone())))
            })
            .collect()
    }

    fn record_dependency_context(
        &mut self,
        descriptor: &IngotDescriptor,
        from_ingot_url: &Url,
        dependency: &SmolStr,
    ) {
        let contexts = self
            .dependency_contexts
            .entry(descriptor.clone())
            .or_default();
        if contexts.iter().any(|context| {
            context.from_ingot_url == *from_ingot_url && context.dependency == *dependency
        }) {
            return;
        }
        contexts.push(DependencyContext {
            from_ingot_url: from_ingot_url.clone(),
            dependency: dependency.clone(),
        });
    }

    fn report_warn(&mut self, diagnostic: IngotInitDiagnostics) {
        let diagnostic_string = diagnostic.to_string();
        if !self.emitted_diagnostics.insert(diagnostic_string.clone()) {
            return;
        }
        self.had_diagnostics = true;
        tracing::warn!(target: "resolver", "{diagnostic_string}");
        eprintln!("Error: {diagnostic_string}");
    }

    fn report_error(&mut self, diagnostic: IngotInitDiagnostics) {
        self.resolution_error_count += 1;
        let diagnostic_string = diagnostic.to_string();
        if !self.emitted_diagnostics.insert(diagnostic_string.clone()) {
            return;
        }
        self.had_diagnostics = true;
        tracing::error!(target: "resolver", "{diagnostic_string}");
        eprintln!("Error: {diagnostic_string}");
    }

    fn record_files_diagnostic(&mut self, diagnostic: resolver::files::FilesResolutionDiagnostic) {
        use resolver::files::FilesResolutionDiagnostic;

        match &diagnostic {
            FilesResolutionDiagnostic::RequiredDirectoryMissing(url, _)
            | FilesResolutionDiagnostic::RequiredFileMissing(url, _) => {
                self.resolution_error_count += 1;
                self.failed_ingots.insert(url.clone());
            }
            FilesResolutionDiagnostic::FileIoError(path, _) => {
                self.resolution_error_count += 1;
                self.failed_file_paths.push(path.clone());
            }
            FilesResolutionDiagnostic::SkippedNonUtf8(_) => {}
        }
        self.report_warn(IngotInitDiagnostics::FileError { diagnostic });
    }

    fn workspace_config_for_root(
        &mut self,
        workspace_root: Option<&Url>,
    ) -> Option<common::config::WorkspaceConfig> {
        let workspace_root = workspace_root?;
        match self.config_at_url(workspace_root).ok()? {
            Config::Workspace(config) => Some(*config),
            Config::Ingot(_) => None,
        }
    }

    fn record_dependency_arithmetic_request(
        &mut self,
        descriptor: &IngotDescriptor,
        from_ingot_url: &Url,
        dependency: &SmolStr,
        mode: ArithmeticMode,
    ) {
        let requests = self
            .dependency_arithmetic_requests
            .entry(descriptor.clone())
            .or_default();
        if requests.iter().any(|request| {
            request.from_ingot_url == *from_ingot_url
                && request.dependency == *dependency
                && request.mode == mode
        }) {
            return;
        }
        requests.push(DependencyArithmeticRequest {
            from_ingot_url: from_ingot_url.clone(),
            dependency: dependency.clone(),
            mode,
        });
    }

    fn requested_dependency_arithmetic(
        &self,
        descriptor: &IngotDescriptor,
    ) -> Option<DependencyArithmeticRequest> {
        self.dependency_arithmetic_requests
            .get(descriptor)
            .and_then(|requests| requests.first().cloned())
    }

    fn register_forced_dependency_arithmetic(
        &mut self,
        dependency_url: &Url,
        request: DependencyArithmeticRequest,
    ) {
        if let Some(existing) = self
            .forced_dependency_arithmetic_sources
            .get(dependency_url)
            .cloned()
        {
            if existing.mode != request.mode {
                self.report_error(IngotInitDiagnostics::DependencyArithmeticConflict {
                    dependency_url: dependency_url.clone(),
                    first_ingot_url: existing.from_ingot_url,
                    first_dependency: existing.dependency,
                    first_mode: existing.mode,
                    second_ingot_url: request.from_ingot_url,
                    second_dependency: request.dependency,
                    second_mode: request.mode,
                });
                return;
            }
        } else {
            self.forced_dependency_arithmetic_sources
                .insert(dependency_url.clone(), request.clone());
        }

        self.db.dependency_graph().force_dependency_arithmetic(
            self.db,
            dependency_url,
            request.mode,
        );
    }

    fn outbound_dependency_policy_for_ingot(
        &mut self,
        descriptor: &IngotDescriptor,
        ingot_url: &Url,
        workspace_root: Option<&Url>,
        config: &common::config::IngotConfig,
    ) -> DependencyArithmeticMode {
        if let Some(mode) = self
            .db
            .dependency_graph()
            .forced_dependency_arithmetic_for(self.db, ingot_url)
            .or_else(|| {
                self.requested_dependency_arithmetic(descriptor)
                    .map(|request| request.mode)
            })
        {
            return forced_dependency_policy(mode);
        }

        let workspace_config = self.workspace_config_for_root(workspace_root);
        let profile = self.db.compilation_settings().profile(self.db);
        resolve_dependency_arithmetic_mode(
            Some(config),
            workspace_config.as_ref(),
            profile.as_str(),
        )
    }

    fn outbound_dependency_policy_for_url(&mut self, ingot_url: &Url) -> DependencyArithmeticMode {
        if let Some(mode) = self
            .db
            .dependency_graph()
            .forced_dependency_arithmetic_for(self.db, ingot_url)
        {
            return forced_dependency_policy(mode);
        }

        let profile = self.db.compilation_settings().profile(self.db).clone();
        let workspace_root = self
            .db
            .dependency_graph()
            .workspace_root_for_member(self.db, ingot_url);
        let workspace_config = self.workspace_config_for_root(workspace_root.as_ref());
        match self.config_at_url(ingot_url) {
            Ok(Config::Ingot(config)) => resolve_dependency_arithmetic_mode(
                Some(&config),
                workspace_config.as_ref(),
                profile.as_str(),
            ),
            Ok(Config::Workspace(config)) => {
                resolve_dependency_arithmetic_mode(None, Some(&config), profile.as_str())
            }
            Err(_) => DependencyArithmeticMode::Defer,
        }
    }

    fn is_external_dependency(
        &self,
        workspace_root: Option<&Url>,
        dependency: &common::dependencies::Dependency,
    ) -> bool {
        match &dependency.location {
            DependencyLocation::WorkspaceCurrent => false,
            DependencyLocation::Remote(_) => true,
            DependencyLocation::Local(local) => workspace_root.is_none_or(|workspace_root| {
                self.db
                    .dependency_graph()
                    .workspace_root_for_member(self.db, &local.url)
                    .as_ref()
                    != Some(workspace_root)
            }),
        }
    }

    fn is_external_dependency_url(&self, from_url: &Url, to_url: &Url) -> bool {
        self.db
            .dependency_graph()
            .workspace_root_for_member(self.db, from_url)
            .is_none_or(|workspace_root| {
                self.db
                    .dependency_graph()
                    .workspace_root_for_member(self.db, to_url)
                    .as_ref()
                    != Some(&workspace_root)
            })
    }

    fn record_files(&mut self, files: &[resolver::files::File]) {
        for file in files {
            let file_url =
                Url::from_file_path(file.path.as_std_path()).expect("resolved path to url");
            self.db
                .workspace()
                .touch(self.db, file_url, Some(file.content.clone()));
        }
    }

    fn record_files_owned(&mut self, files: Vec<resolver::files::File>) {
        for file in files {
            let file_url =
                Url::from_file_path(file.path.as_std_path()).expect("resolved path to url");
            self.db
                .workspace()
                .touch(self.db, file_url, Some(file.content));
        }
    }

    fn register_remote_mapping(&mut self, ingot_url: &Url, origin: &IngotOrigin) {
        if let IngotOrigin::Remote { description, .. } = origin {
            let remote = RemoteFiles {
                source: description.source.clone(),
                rev: SmolStr::new(description.rev.clone()),
                path: description.path.clone(),
            };
            self.db
                .dependency_graph()
                .register_remote_checkout(self.db, ingot_url.clone(), remote);
        }
    }

    fn convert_dependency(
        &mut self,
        ingot_url: &Url,
        origin: &IngotOrigin,
        workspace_root: Option<&Url>,
        dependency: common::dependencies::Dependency,
    ) -> Option<(IngotDescriptor, (DependencyAlias, DependencyArguments))> {
        let common::dependencies::Dependency {
            alias,
            location,
            arguments,
        } = dependency;

        match location {
            DependencyLocation::WorkspaceCurrent => {
                let name = arguments.name.clone().unwrap_or_else(|| alias.clone());

                let Some(workspace_root) = workspace_root else {
                    self.report_error(IngotInitDiagnostics::WorkspaceNameLookupUnavailable {
                        ingot_url: ingot_url.clone(),
                        dependency: alias.clone(),
                    });
                    return None;
                };

                let workspace_current = common::dependencies::Dependency {
                    alias: alias.clone(),
                    location: DependencyLocation::WorkspaceCurrent,
                    arguments: arguments.clone(),
                };
                match self.workspace_dependency_for_alias(
                    ingot_url,
                    origin,
                    workspace_root,
                    &workspace_current,
                ) {
                    Ok(Some(descriptor)) => {
                        return Some((descriptor, (alias, arguments)));
                    }
                    Ok(None) => {}
                    Err(error) => {
                        self.report_error(IngotInitDiagnostics::WorkspaceMemberResolutionFailed {
                            ingot_url: ingot_url.clone(),
                            dependency: alias.clone(),
                            error,
                        });
                        return None;
                    }
                }

                let descriptor = match origin {
                    IngotOrigin::Local => IngotDescriptor::LocalByName {
                        base: workspace_root.clone(),
                        name,
                    },
                    IngotOrigin::Remote {
                        description,
                        checkout_path,
                        ..
                    } => {
                        let base = self.checkout_description(
                            description,
                            checkout_path.as_path(),
                            workspace_root,
                            ingot_url,
                            &alias,
                        )?;
                        IngotDescriptor::RemoteByName { base, name }
                    }
                };
                self.record_dependency_context(&descriptor, ingot_url, &alias);
                Some((descriptor, (alias, arguments)))
            }
            DependencyLocation::Local(local) => {
                let name = arguments.name.clone();
                let descriptor = match origin {
                    IngotOrigin::Local => match name {
                        Some(name) => IngotDescriptor::LocalByName {
                            base: local.url,
                            name,
                        },
                        None => IngotDescriptor::Local(local.url),
                    },
                    IngotOrigin::Remote {
                        description,
                        checkout_path,
                        ..
                    } => {
                        let base = self.checkout_description(
                            description,
                            checkout_path.as_path(),
                            &local.url,
                            ingot_url,
                            &alias,
                        )?;
                        remote_descriptor(base, name)
                    }
                };
                self.record_dependency_context(&descriptor, ingot_url, &alias);
                Some((descriptor, (alias, arguments)))
            }
            DependencyLocation::Remote(remote) => {
                let mut base = GitDescription::new(remote.source.clone(), remote.rev.to_string());
                if let Some(path) = remote.path {
                    base = base.with_path(path);
                }
                let descriptor = remote_descriptor(base, arguments.name.clone());
                self.record_dependency_context(&descriptor, ingot_url, &alias);
                Some((descriptor, (alias, arguments)))
            }
        }
    }

    /// The git description for a dependency that lives inside `checkout_path`,
    /// rooted at `target_url`. Reports a diagnostic and yields `None` when the
    /// target escapes the checkout.
    fn checkout_description(
        &mut self,
        description: &GitDescription,
        checkout_path: &Utf8Path,
        target_url: &Url,
        ingot_url: &Url,
        alias: &DependencyAlias,
    ) -> Option<GitDescription> {
        match relative_path_within_checkout(checkout_path, target_url) {
            Ok(relative_path) => {
                let mut base =
                    GitDescription::new(description.source.clone(), description.rev.clone());
                if let Some(path) = relative_path {
                    base = base.with_path(path);
                }
                Some(base)
            }
            Err(error) => {
                self.report_error(IngotInitDiagnostics::RemotePathResolutionError {
                    ingot_url: ingot_url.clone(),
                    dependency: alias.clone(),
                    error,
                });
                None
            }
        }
    }

    fn workspace_dependency_for_alias(
        &mut self,
        ingot_url: &Url,
        origin: &IngotOrigin,
        workspace_root: &Url,
        dependency: &common::dependencies::Dependency,
    ) -> Result<Option<IngotDescriptor>, String> {
        let config = self.config_at_url(workspace_root)?;
        let Config::Workspace(workspace_config) = config else {
            return Ok(None);
        };

        let Some(entry) = workspace_config
            .workspace
            .dependencies
            .iter()
            .find(|entry| entry.alias == dependency.alias)
        else {
            return Ok(None);
        };

        let location = match &entry.location {
            common::config::DependencyEntryLocation::RelativePath(path) => {
                let url = workspace_root
                    .join_directory(path)
                    .map_err(|_| format!("Failed to join workspace dependency path {path}"))?;
                DependencyLocation::Local(LocalFiles {
                    path: path.clone(),
                    url,
                })
            }
            common::config::DependencyEntryLocation::Remote(remote) => {
                DependencyLocation::Remote(remote.clone())
            }
            common::config::DependencyEntryLocation::WorkspaceCurrent => {
                return Err(format!(
                    "Workspace dependency '{}' must specify a path or a source",
                    entry.alias
                ));
            }
        };

        let mut arguments = entry.arguments.clone();
        if arguments.name.is_none() {
            arguments.name = dependency.arguments.name.clone();
        }
        if dependency.arguments.version.is_some() {
            arguments.version = dependency.arguments.version.clone();
        }

        let workspace_dependency = common::dependencies::Dependency {
            alias: entry.alias.clone(),
            location,
            arguments,
        };

        Ok(self
            .convert_dependency(
                ingot_url,
                origin,
                Some(workspace_root),
                workspace_dependency,
            )
            .map(|(descriptor, _)| descriptor))
    }

    fn workspace_member_metadata(
        &mut self,
        member: &crate::ExpandedWorkspaceMember,
    ) -> Result<(Option<SmolStr>, Option<common::ingot::Version>), String> {
        let config = self.config_from_db_or_disk(&member.url)?;
        let Config::Ingot(ingot) = config else {
            return Err(format!("Expected ingot config at {}", member.url));
        };

        if let Some(expected_name) = member.name.as_ref()
            && ingot.metadata.name.as_ref() != Some(expected_name)
        {
            return Err(format!(
                "Workspace member {} has mismatched metadata: name expected {expected_name} but found {}",
                member.url,
                ingot.metadata.name.as_deref().unwrap_or("<missing name>")
            ));
        }

        if let Some(expected_version) = member.version.as_ref()
            && ingot.metadata.version.as_ref() != Some(expected_version)
        {
            return Err(format!(
                "Workspace member {} has mismatched metadata: version expected {expected_version} but found {}",
                member.url,
                ingot
                    .metadata
                    .version
                    .as_ref()
                    .map_or_else(|| "<missing version>".to_string(), ToString::to_string)
            ));
        }

        let name = member.name.clone().or(ingot.metadata.name.clone());
        let version = member.version.clone().or(ingot.metadata.version);
        Ok((name, version))
    }

    fn manifest_from_db_or_disk(&mut self, url: &Url) -> Result<(String, Config), String> {
        if let Some(cached) = self.validation_cache.manifests.get(url) {
            return cached.clone();
        }
        let result = if let Ok(path) = url.to_file_path() {
            let config_path = path.join("fe.toml");
            let config_url = url.join("fe.toml").ok();
            if !config_path.is_file() {
                if let Some(config_url) = &config_url {
                    self.db
                        .workspace()
                        .clear_explicit_update(self.db, config_url);
                }
                Err(format!("Missing config at {}fe.toml", url))
            } else {
                match std::fs::read_to_string(&config_path) {
                    Ok(disk_text) => {
                        let text = if let Some(config_url) = config_url
                            && let Some(cached) = self.db.workspace().get(self.db, &config_url)
                        {
                            let cached_text = cached.text(self.db).clone();
                            if self
                                .db
                                .workspace()
                                .is_explicitly_updated(self.db, &config_url)
                            {
                                if cached_text == disk_text {
                                    self.db
                                        .workspace()
                                        .clear_explicit_update(self.db, &config_url);
                                    disk_text
                                } else {
                                    cached_text
                                }
                            } else {
                                if cached_text != disk_text {
                                    self.db.workspace().refresh_from_disk(
                                        self.db,
                                        config_url,
                                        disk_text.clone(),
                                    );
                                }
                                disk_text
                            }
                        } else {
                            disk_text
                        };
                        Config::parse(&text)
                            .map(|config| (text, config))
                            .map_err(|err| format!("Failed to parse {}fe.toml: {err}", url))
                    }
                    Err(err) => Err(format!("Failed to read {}fe.toml: {err}", url)),
                }
            }
        } else {
            let config_url = url
                .join("fe.toml")
                .map_err(|_| "failed to locate fe.toml for dependency".to_string())?;
            match self.db.workspace().get(self.db, &config_url) {
                Some(file) => {
                    let text = file.text(self.db).clone();
                    Config::parse(&text)
                        .map(|config| (text, config))
                        .map_err(|err| format!("Failed to parse {config_url}: {err}"))
                }
                None => Err(format!("Missing config at {config_url}")),
            }
        };
        self.validation_cache
            .manifests
            .insert(url.clone(), result.clone());
        result
    }

    fn config_from_db_or_disk(&mut self, url: &Url) -> Result<Config, String> {
        self.manifest_from_db_or_disk(url).map(|(_, config)| config)
    }

    fn workspace_lists_member(&mut self, workspace_root: &Url, member_url: &Url) -> bool {
        if !self
            .validation_cache
            .workspace_member_sets
            .contains_key(workspace_root)
        {
            let member_urls = match self.config_from_db_or_disk(workspace_root) {
                Ok(Config::Workspace(workspace_config)) => crate::expand_workspace_members(
                    &workspace_config.workspace,
                    workspace_root,
                    WorkspaceMemberSelection::All,
                )
                .ok()
                .map(|members| members.into_iter().map(|member| member.url).collect()),
                _ => None,
            };
            self.validation_cache
                .workspace_member_sets
                .insert(workspace_root.clone(), member_urls);
        }
        self.validation_cache
            .workspace_member_sets
            .get(workspace_root)
            .and_then(Option::as_ref)
            .is_some_and(|urls| urls.contains(member_url))
    }

    fn current_owning_workspace(&mut self, member_url: &Url) -> Option<Url> {
        if let Some(cached) = self.validation_cache.owning_workspaces.get(member_url) {
            return cached.clone();
        }
        let owner = if let Ok(member_path) = member_url.to_file_path()
            && let Ok(mut ingot_dir) = Utf8PathBuf::from_path_buf(member_path)
        {
            if ingot_dir.is_file()
                && let Some(parent) = ingot_dir.parent()
            {
                ingot_dir = parent.to_owned();
            }
            let checkout_root = crate::remote_checkout_root(member_url);
            let stop_at = ingot_dir
                .starts_with(&checkout_root)
                .then_some(checkout_root.as_path());
            let mut resolved = None;
            if let Ok(ingot_dir_url) = Url::from_directory_path(ingot_dir.as_std_path()) {
                let mut current = ingot_dir.clone();
                loop {
                    if let Ok(candidate_url) = Url::from_directory_path(current.as_std_path())
                        && current.join("fe.toml").is_file()
                    {
                        let is_owner = if current == ingot_dir {
                            matches!(
                                self.config_from_db_or_disk(&candidate_url),
                                Ok(Config::Workspace(_))
                            )
                        } else {
                            self.workspace_lists_member(&candidate_url, &ingot_dir_url)
                        };
                        if is_owner {
                            resolved = Some(candidate_url);
                            break;
                        }
                    }
                    if stop_at.is_some_and(|stop_at| stop_at == current) {
                        break;
                    }
                    let Some(parent) = current.parent() else {
                        break;
                    };
                    current = parent.to_owned();
                }
            }
            resolved
        } else {
            self.db
                .dependency_graph()
                .workspace_root_for_member(self.db, member_url)
        };
        self.validation_cache
            .owning_workspaces
            .insert(member_url.clone(), owner.clone());
        owner
    }

    /// Removes `member_url` from `previous_ws`'s member records, expected
    /// metadata, and builtin registrations, optionally clearing its reverse
    /// workspace-root mapping as well.
    fn reconcile_previous_workspace_membership(
        &mut self,
        previous_ws: &Url,
        member_url: &Url,
        unregister_member_root: bool,
    ) {
        if unregister_member_root {
            self.db
                .dependency_graph()
                .unregister_workspace_member_root(self.db, member_url);
        } else {
            self.db
                .dependency_graph()
                .clear_expected_member_metadata(self.db, member_url);
        }
        self.db
            .dependency_graph()
            .remove_workspace_member_record(self.db, previous_ws, member_url);
        self.db
            .dependency_graph()
            .unregister_workspace_builtin_member(self.db, Some(previous_ws), None, member_url);
    }

    fn is_owned_by_other_workspace(&mut self, workspace_root: &Url, member_url: &Url) -> bool {
        let actual_owner = self.current_owning_workspace(member_url);
        let cached_owner = self
            .db
            .dependency_graph()
            .workspace_root_for_member(self.db, member_url);

        if let Some(owner) = cached_owner.as_ref()
            && owner != workspace_root
            && actual_owner.as_ref() != Some(owner)
        {
            self.reconcile_previous_workspace_membership(owner, member_url, true);
        }

        if let Some(actual_owner) = actual_owner {
            if actual_owner != *workspace_root {
                if cached_owner.as_ref() == Some(workspace_root) {
                    self.reconcile_previous_workspace_membership(workspace_root, member_url, false);
                }
                self.db.dependency_graph().register_workspace_member_root(
                    self.db,
                    &actual_owner,
                    member_url,
                );
                return true;
            }
            if cached_owner.as_ref() != Some(workspace_root) {
                self.db.dependency_graph().register_workspace_member_root(
                    self.db,
                    workspace_root,
                    member_url,
                );
            }
        }

        false
    }

    /// Computes and caches a single-pass summary of `workspace_root`'s owned
    /// members and reserved `core`/`std` builtin uniqueness.
    fn workspace_builtin_summary(
        &mut self,
        workspace_root: &Url,
    ) -> Result<WorkspaceBuiltinSummary, String> {
        if let Some(cached) = self
            .validation_cache
            .workspace_summaries
            .get(workspace_root)
        {
            return cached.clone();
        }
        let result = match self.config_from_db_or_disk(workspace_root) {
            Ok(Config::Workspace(workspace_config)) => {
                let has_diagnostics = !workspace_config.diagnostics.is_empty();
                let workspace = &workspace_config.workspace;
                let dependency_aliases: HashSet<SmolStr> = workspace
                    .dependencies
                    .iter()
                    .map(|dependency| dependency.alias.clone())
                    .collect();
                match crate::expand_workspace_members(
                    workspace,
                    workspace_root,
                    WorkspaceMemberSelection::All,
                ) {
                    Ok(all_members) => {
                        self.validation_cache.workspace_member_sets.insert(
                            workspace_root.clone(),
                            Some(all_members.iter().map(|m| m.url.clone()).collect()),
                        );
                        let owned_all_members: Vec<_> = all_members
                            .into_iter()
                            .filter(|member| {
                                member.url == *workspace_root
                                    || !self
                                        .is_owned_by_other_workspace(workspace_root, &member.url)
                            })
                            .collect();
                        let mut reserved_name_counts: HashMap<SmolStr, usize> = HashMap::new();
                        let mut first_reserved: HashMap<
                            SmolStr,
                            (Url, Option<common::ingot::Version>),
                        > = HashMap::new();
                        for member in &owned_all_members {
                            if member.url == *workspace_root {
                                continue;
                            }
                            if let Some(name) = self.workspace_member_effective_name(member)
                                && matches!(name.as_str(), "core" | "std")
                            {
                                *reserved_name_counts.entry(name.clone()).or_insert(0) += 1;
                                first_reserved.entry(name).or_insert_with(|| {
                                    (member.url.clone(), member.version.clone())
                                });
                            }
                        }
                        let mut unique_builtins = HashMap::new();
                        if !has_diagnostics {
                            for reserved in ["core", "std"] {
                                let name = SmolStr::new_inline(reserved);
                                if !dependency_aliases.contains(&name)
                                    && reserved_name_counts.get(&name) == Some(&1)
                                    && let Some(entry) = first_reserved.remove(&name)
                                {
                                    unique_builtins.insert(name, entry);
                                }
                            }
                        }
                        Ok(WorkspaceBuiltinSummary {
                            has_diagnostics,
                            dependency_aliases,
                            owned_all_members,
                            reserved_name_counts,
                            unique_builtins,
                        })
                    }
                    Err(error) => Err(error),
                }
            }
            Ok(Config::Ingot(_)) => Err(format!("Expected workspace config at {workspace_root}")),
            Err(error) => Err(error),
        };
        self.validation_cache
            .workspace_summaries
            .insert(workspace_root.clone(), result.clone());
        result
    }

    fn handle_workspace_config(
        &mut self,
        resource: &IngotResource,
        workspace_config: common::config::WorkspaceConfig,
    ) -> Vec<UnresolvedNode<IngotPriority, IngotDescriptor, (DependencyAlias, DependencyArguments)>>
    {
        if !workspace_config.diagnostics.is_empty() {
            self.report_warn(IngotInitDiagnostics::WorkspaceDiagnostics {
                workspace_url: resource.ingot_url.clone(),
                diagnostics: workspace_config.diagnostics.clone(),
            });
        }

        let workspace = workspace_config.workspace;
        let selection = if workspace.default_members.is_some() {
            WorkspaceMemberSelection::DefaultOnly
        } else {
            WorkspaceMemberSelection::All
        };
        self.db
            .dependency_graph()
            .clear_workspace_members(self.db, &resource.ingot_url);
        self.validation_cache
            .validated_workspaces
            .insert(resource.ingot_url.clone());

        let summary = match self.workspace_builtin_summary(&resource.ingot_url) {
            Ok(summary) => summary,
            Err(error) => {
                self.db.dependency_graph().reconcile_workspace_member_roots(
                    self.db,
                    &resource.ingot_url,
                    &HashSet::new(),
                );
                self.report_error(IngotInitDiagnostics::WorkspaceMembersError {
                    workspace_url: resource.ingot_url.clone(),
                    error,
                });
                return Vec::new();
            }
        };

        let all_member_urls: HashSet<Url> = summary
            .owned_all_members
            .iter()
            .filter(|member| member.url != resource.ingot_url)
            .map(|member| member.url.clone())
            .collect();
        let expected_by_member =
            self.expected_member_metadata_map(&resource.ingot_url, &summary.owned_all_members);

        let mut members = match selection {
            WorkspaceMemberSelection::All => summary.owned_all_members.clone(),
            _ => {
                match crate::expand_workspace_members(&workspace, &resource.ingot_url, selection) {
                    Ok(members) => members
                        .into_iter()
                        .filter(|member| {
                            member.url == resource.ingot_url
                                || !self
                                    .is_owned_by_other_workspace(&resource.ingot_url, &member.url)
                        })
                        .collect(),
                    Err(error) => {
                        self.db.dependency_graph().reconcile_workspace_member_roots(
                            self.db,
                            &resource.ingot_url,
                            &all_member_urls,
                        );
                        self.report_error(IngotInitDiagnostics::WorkspaceMembersError {
                            workspace_url: resource.ingot_url.clone(),
                            error,
                        });
                        return Vec::new();
                    }
                }
            }
        };

        self.db.dependency_graph().reconcile_workspace_member_roots(
            self.db,
            &resource.ingot_url,
            &all_member_urls,
        );
        self.db
            .dependency_graph()
            .reconcile_workspace_expected_member_metadata(
                self.db,
                &resource.ingot_url,
                &expected_by_member,
            );

        for member in &mut members {
            let explicit_name = member.name.clone();
            let explicit_version = member.version.clone();
            let (name, version) = match self.workspace_member_metadata(member) {
                Ok(metadata) => metadata,
                Err(error) => {
                    self.db
                        .dependency_graph()
                        .clear_workspace_members(self.db, &resource.ingot_url);
                    self.report_error(IngotInitDiagnostics::WorkspaceMembersError {
                        workspace_url: resource.ingot_url.clone(),
                        error,
                    });
                    return Vec::new();
                }
            };
            member.name = name;
            member.version = version;
            self.db.dependency_graph().register_workspace_member_root(
                self.db,
                &resource.ingot_url,
                &member.url,
            );
            if let (Some(name), Some(version)) = (explicit_name, explicit_version) {
                self.db
                    .dependency_graph()
                    .register_expected_member_metadata(
                        self.db,
                        &resource.ingot_url,
                        &member.url,
                        name.clone(),
                        version.clone(),
                    );
            }

            if let Some(name) = &member.name {
                if summary.dependency_aliases.contains(name) {
                    self.db
                        .dependency_graph()
                        .clear_workspace_members(self.db, &resource.ingot_url);
                    self.report_error(IngotInitDiagnostics::WorkspaceDependencyAliasConflict {
                        workspace_url: resource.ingot_url.clone(),
                        alias: name.clone(),
                    });
                    return Vec::new();
                }
                let existing = self.db.dependency_graph().workspace_members_by_name(
                    self.db,
                    &resource.ingot_url,
                    name,
                );
                if existing.iter().any(|other| other.url != member.url)
                    || (matches!(selection, WorkspaceMemberSelection::DefaultOnly)
                        && summary.reserved_name_counts.get(name).copied().unwrap_or(0) > 1)
                {
                    self.db
                        .dependency_graph()
                        .clear_workspace_members(self.db, &resource.ingot_url);
                    self.report_error(IngotInitDiagnostics::WorkspaceMemberDuplicate {
                        workspace_url: resource.ingot_url.clone(),
                        name: name.clone(),
                        version: None,
                    });
                    return Vec::new();
                }
                let record = WorkspaceMemberRecord {
                    name: name.clone(),
                    version: member.version.clone(),
                    path: member.path.clone(),
                    url: member.url.clone(),
                };
                self.db.dependency_graph().register_workspace_member(
                    self.db,
                    &resource.ingot_url,
                    record,
                );
            }
        }

        let mut dependencies = Vec::new();
        for member in members {
            if member.url == resource.ingot_url {
                continue;
            }
            let arguments = DependencyArguments {
                name: member.name.clone(),
                version: member.version.clone(),
                allow_unsafe: false,
            };
            let alias = member
                .name
                .clone()
                .unwrap_or_else(|| SmolStr::new(member.path.as_str()));
            let descriptor = match &resource.origin {
                IngotOrigin::Local => IngotDescriptor::Local(member.url.clone()),
                IngotOrigin::Remote { description, .. } => {
                    let mut member_path = member.path.clone();
                    if let Some(root_path) = &description.path {
                        member_path = root_path.join(member_path.as_str());
                    }
                    let next_description =
                        GitDescription::new(description.source.clone(), description.rev.clone())
                            .with_path(member_path);
                    IngotDescriptor::Remote(next_description)
                }
            };
            let priority = match &descriptor {
                IngotDescriptor::Local(_) => IngotPriority::local(),
                IngotDescriptor::Remote(_) => IngotPriority::remote(),
                _ => unreachable!("workspace members must resolve to local or remote descriptors"),
            };
            dependencies.push(UnresolvedNode {
                priority,
                description: descriptor,
                edge: (alias, arguments),
            });
        }

        dependencies
    }

    fn config_at_url(&mut self, url: &Url) -> Result<Config, String> {
        let config_url = url
            .join("fe.toml")
            .map_err(|_| "failed to locate fe.toml for dependency".to_string())?;

        let file = self
            .db
            .workspace()
            .get(self.db, &config_url)
            .ok_or_else(|| format!("Missing config at {config_url}"))?;
        Config::parse(file.text(self.db))
            .map_err(|err| format!("Failed to parse {config_url}: {err}"))
    }

    fn ensure_phantom_lib_file(&mut self, ingot_url: &Url) {
        let lib_url = match ingot_url.join("src/lib.fe") {
            Ok(url) => url,
            Err(_) => return,
        };

        if self.db.workspace().get(self.db, &lib_url).is_some() {
            return;
        }

        // If `src/lib.fe` exists on disk but couldn't be read, don't hide that error by
        // synthesizing a replacement.
        if lib_url
            .to_file_path()
            .ok()
            .is_some_and(|path| path.is_file())
        {
            return;
        }

        let src_prefix = match ingot_url.join("src/") {
            Ok(url) => url,
            Err(_) => return,
        };

        let has_sources = self
            .db
            .workspace()
            .items_at_base(self.db, src_prefix)
            .iter()
            .any(|(url, _)| url.as_str().ends_with(".fe"));
        if !has_sources {
            return;
        }

        self.db
            .workspace()
            .touch(self.db, lib_url, Some(String::new()));
    }

    fn effective_metadata_for_ingot(
        &mut self,
        ingot_url: &Url,
    ) -> Option<(Option<SmolStr>, Option<common::ingot::Version>)> {
        let config = self.config_at_url(ingot_url).ok()?;
        match config {
            Config::Ingot(ingot) => {
                let name = ingot.metadata.name.clone();
                let version = ingot
                    .metadata
                    .version
                    .or_else(|| workspace_version_for_member(self.db, ingot_url));
                Some((name, version))
            }
            Config::Workspace(_) => None,
        }
    }

    fn workspace_member_effective_name(
        &mut self,
        member: &crate::ExpandedWorkspaceMember,
    ) -> Option<SmolStr> {
        if let Some(name) = &member.name {
            return Some(name.clone());
        }
        let Ok(Config::Ingot(cfg)) = self.config_from_db_or_disk(&member.url) else {
            return None;
        };
        cfg.metadata.name
    }

    /// Returns `true` when `workspace_root` has a valid workspace manifest whose
    /// full member list uniquely registers the reserved `core` or `std` name to
    /// `ingot_url` with matching metadata.
    fn is_unique_workspace_builtin_member(
        &mut self,
        workspace_root: &Url,
        ingot_url: &Url,
        name: &SmolStr,
        declared_version: Option<&common::ingot::Version>,
    ) -> bool {
        if !matches!(name.as_str(), "core" | "std") {
            return false;
        }
        let Ok(summary) = self.workspace_builtin_summary(workspace_root) else {
            return false;
        };
        summary
            .unique_builtins
            .get(name)
            .is_some_and(|(url, expected_version)| {
                url == ingot_url
                    && expected_version
                        .as_ref()
                        .is_none_or(|expected| declared_version == Some(expected))
            })
    }

    fn revalidate_workspace_builtins(&mut self, workspace_root: &Url) {
        if !self
            .validation_cache
            .validated_workspaces
            .insert(workspace_root.clone())
        {
            return;
        }
        let has_tracked_workspace = self
            .db
            .dependency_graph()
            .has_workspace_members_entry(self.db, workspace_root);

        match self.config_from_db_or_disk(workspace_root) {
            Ok(Config::Workspace(workspace_config)) => {
                let workspace = workspace_config.workspace;
                let Ok(summary) = self.workspace_builtin_summary(workspace_root) else {
                    self.db
                        .dependency_graph()
                        .clear_workspace_members(self.db, workspace_root);
                    self.db.dependency_graph().reconcile_workspace_member_roots(
                        self.db,
                        workspace_root,
                        &HashSet::new(),
                    );
                    return;
                };
                let expected_by_member =
                    self.expected_member_metadata_map(workspace_root, &summary.owned_all_members);
                let all_member_urls: HashSet<Url> = summary
                    .owned_all_members
                    .iter()
                    .filter(|member| member.url != *workspace_root)
                    .map(|member| member.url.clone())
                    .collect();
                self.db.dependency_graph().reconcile_workspace_member_roots(
                    self.db,
                    workspace_root,
                    &all_member_urls,
                );
                self.db
                    .dependency_graph()
                    .reconcile_workspace_expected_member_metadata(
                        self.db,
                        workspace_root,
                        &expected_by_member,
                    );

                let selection = if workspace.default_members.is_some() {
                    WorkspaceMemberSelection::DefaultOnly
                } else {
                    WorkspaceMemberSelection::All
                };
                let selected_members = match selection {
                    WorkspaceMemberSelection::All => Ok(summary.owned_all_members.clone()),
                    _ => crate::expand_workspace_members(&workspace, workspace_root, selection)
                        .map(|members| {
                            members
                                .into_iter()
                                .filter(|member| {
                                    member.url == *workspace_root
                                        || !self.is_owned_by_other_workspace(
                                            workspace_root,
                                            &member.url,
                                        )
                                })
                                .collect()
                        }),
                };
                match selected_members {
                    Ok(selected_members) => {
                        let mut seen_names: HashMap<SmolStr, Url> = HashMap::new();
                        let mut conflicting_names: HashSet<SmolStr> = HashSet::new();
                        let mut selected_records = Vec::new();
                        for member in selected_members {
                            if member.url == *workspace_root {
                                continue;
                            }
                            let Ok((name, version)) = self.workspace_member_metadata(&member)
                            else {
                                if let Some(failed_name) =
                                    self.workspace_member_effective_name(&member)
                                {
                                    conflicting_names.insert(failed_name);
                                }
                                continue;
                            };
                            if let Some(name) = name {
                                if summary.dependency_aliases.contains(&name)
                                    || seen_names
                                        .get(&name)
                                        .is_some_and(|existing| existing != &member.url)
                                    || (matches!(name.as_str(), "core" | "std")
                                        && (summary.has_diagnostics
                                            || summary
                                                .reserved_name_counts
                                                .get(&name)
                                                .copied()
                                                .unwrap_or(0)
                                                > 1))
                                {
                                    conflicting_names.insert(name);
                                    continue;
                                }
                                seen_names.insert(name.clone(), member.url.clone());
                                selected_records.push(WorkspaceMemberRecord {
                                    name,
                                    version,
                                    path: member.path,
                                    url: member.url,
                                });
                            }
                        }
                        if !conflicting_names.is_empty() {
                            selected_records
                                .retain(|record| !conflicting_names.contains(&record.name));
                        }
                        if let Some((_, pending)) = self
                            .pending_workspace_member_updates
                            .iter_mut()
                            .find(|(ws, _)| ws == workspace_root)
                        {
                            *pending = selected_records;
                        } else {
                            self.pending_workspace_member_updates
                                .push((workspace_root.clone(), selected_records));
                        }
                    }
                    Err(_) => {
                        self.db
                            .dependency_graph()
                            .clear_workspace_members(self.db, workspace_root);
                    }
                }
            }
            Ok(Config::Ingot(_)) => {
                if has_tracked_workspace {
                    self.db
                        .dependency_graph()
                        .remove_workspace_root(self.db, workspace_root);
                }
                return;
            }
            Err(_) => {
                if has_tracked_workspace {
                    let missing_manifest = workspace_root
                        .to_file_path()
                        .ok()
                        .is_some_and(|path| !path.join("fe.toml").is_file());
                    if missing_manifest {
                        self.db
                            .dependency_graph()
                            .remove_workspace_root(self.db, workspace_root);
                    } else {
                        self.db
                            .dependency_graph()
                            .clear_workspace_members(self.db, workspace_root);
                        self.db.dependency_graph().reconcile_workspace_member_roots(
                            self.db,
                            workspace_root,
                            &HashSet::new(),
                        );
                    }
                }
                return;
            }
        }

        self.revalidate_workspace_builtin_entries(workspace_root);
    }

    fn revalidate_workspace_builtin_entries(&mut self, workspace_root: &Url) {
        let ws_manifest_text = self
            .manifest_from_db_or_disk(workspace_root)
            .ok()
            .map(|(text, _)| text);
        for reserved in ["core", "std"] {
            let name = SmolStr::new(reserved);
            let Some(existing_url) =
                self.db
                    .dependency_graph()
                    .workspace_builtin_member(self.db, workspace_root, &name)
            else {
                continue;
            };
            let moved_elsewhere = self
                .db
                .dependency_graph()
                .workspace_root_for_member(self.db, &existing_url)
                .is_some_and(|owner| owner != *workspace_root);
            let still_valid = if moved_elsewhere {
                false
            } else {
                match self.manifest_from_db_or_disk(&existing_url) {
                    Ok((ingot_text, Config::Ingot(existing_config))) => {
                        let snapshot_valid = self.loaded_ingots.contains(&existing_url)
                            || (self
                                .db
                                .dependency_graph()
                                .contains_url(self.db, &existing_url)
                                && self
                                    .db
                                    .dependency_graph()
                                    .resolved_manifest_snapshot_matches(
                                        self.db,
                                        &existing_url,
                                        &ingot_text,
                                        ws_manifest_text.as_deref(),
                                    ));
                        existing_config.metadata.name.as_ref() == Some(&name)
                            && snapshot_valid
                            && self.is_unique_workspace_builtin_member(
                                workspace_root,
                                &existing_url,
                                &name,
                                existing_config.metadata.version.as_ref(),
                            )
                    }
                    _ => false,
                }
            };
            if !still_valid {
                self.db
                    .dependency_graph()
                    .unregister_workspace_builtin_name(self.db, workspace_root, &name);
                self.db
                    .dependency_graph()
                    .clear_resolved_manifest_snapshot(self.db, &existing_url);
            }
        }
    }
}

impl<'a> ResolutionHandler<IngotResolverImpl> for IngotHandler<'a> {
    type Item = Result<
        GraphNodeOutcome<IngotPriority, IngotDescriptor, (DependencyAlias, DependencyArguments)>,
        resolver::ingot::IngotResolutionError,
    >;

    fn on_resolution_diagnostic(&mut self, diagnostic: IngotResolutionDiagnostic) {
        match diagnostic {
            IngotResolutionDiagnostic::Files(diagnostic) => {
                self.record_files_diagnostic(diagnostic);
            }
        }
    }

    fn on_resolution_event(&mut self, event: IngotResolutionEvent) {
        match event {
            IngotResolutionEvent::FilesResolved { files } => {
                self.record_files_owned(files);
            }
            IngotResolutionEvent::RemoteCheckoutStart { description } => {
                tracing::info!(target: "resolver", "Checking out {description}");
            }
            IngotResolutionEvent::RemoteCheckoutComplete {
                ingot_url,
                reused_checkout,
                description,
                ..
            } => {
                if reused_checkout {
                    if self.reported_checkouts.contains(&description) {
                        return;
                    }
                    tracing::debug!(target: "resolver", "Using cached checkout {}", ingot_url);
                    return;
                }
                tracing::info!(target: "resolver", "Checked out {}", ingot_url);
            }
        }
    }

    fn on_resolution_error(
        &mut self,
        description: &IngotDescriptor,
        error: resolver::ingot::IngotResolutionError,
    ) {
        if let Some(contexts) = self.dependency_contexts.get(description) {
            for context in contexts {
                self.failed_ingots.insert(context.from_ingot_url.clone());
            }
        }
        if let IngotDescriptor::Local(target) = description {
            self.failed_ingots.insert(target.clone());
        }

        if matches!(
            description,
            IngotDescriptor::Remote(_) | IngotDescriptor::RemoteByName { .. }
        ) {
            tracing::error!(
                target: "resolver",
                "Failed to check out {description}: {error}"
            );
        }

        if let resolver::ingot::IngotResolutionError::Selection(selection) = &error
            && let Some(contexts) = self.dependency_contexts.get(description).cloned()
        {
            use resolver::ingot::IngotSelectionError;

            for context in contexts {
                match selection.as_ref() {
                    IngotSelectionError::NoResolvedIngotByMetadata { name, version } => {
                        self.report_error(IngotInitDiagnostics::IngotByNameResolutionFailed {
                            ingot_url: context.from_ingot_url.clone(),
                            dependency: context.dependency.clone(),
                            name: name.clone(),
                            version: version.clone(),
                        });
                    }
                    IngotSelectionError::WorkspacePathRequiresSelection { workspace_url } => {
                        self.report_error(IngotInitDiagnostics::WorkspacePathRequiresSelection {
                            ingot_url: context.from_ingot_url.clone(),
                            dependency: context.dependency.clone(),
                            workspace_url: workspace_url.clone(),
                        });
                    }
                    IngotSelectionError::WorkspaceMemberNotFound {
                        workspace_url,
                        name,
                    }
                    | IngotSelectionError::WorkspaceMemberDuplicate {
                        workspace_url,
                        name,
                    } => {
                        self.report_error(IngotInitDiagnostics::WorkspaceMemberResolutionFailed {
                            ingot_url: context.from_ingot_url.clone(),
                            dependency: context.dependency.clone(),
                            error: format!(
                                "No workspace member named \"{name}\" found in {workspace_url}"
                            ),
                        });
                    }
                    IngotSelectionError::DependencyMetadataMismatch {
                        dependency_url,
                        expected_name,
                        found_name,
                        found_version,
                    } => {
                        self.report_error(IngotInitDiagnostics::DependencyMetadataMismatch {
                            ingot_url: context.from_ingot_url.clone(),
                            dependency: context.dependency.clone(),
                            dependency_url: dependency_url.clone(),
                            expected_name: expected_name.clone(),
                            expected_version: None,
                            found_name: found_name.clone(),
                            found_version: found_version.clone(),
                        });
                    }
                    IngotSelectionError::MissingConfig { config_url } => {
                        self.report_error(IngotInitDiagnostics::WorkspaceMemberResolutionFailed {
                            ingot_url: context.from_ingot_url.clone(),
                            dependency: context.dependency.clone(),
                            error: format!("Missing config at {config_url}"),
                        });
                    }
                    IngotSelectionError::ConfigParseError { config_url, error } => {
                        self.report_error(IngotInitDiagnostics::WorkspaceMemberResolutionFailed {
                            ingot_url: context.from_ingot_url.clone(),
                            dependency: context.dependency.clone(),
                            error: format!("Failed to parse {config_url}: {error}"),
                        });
                    }
                }
            }
            return;
        }

        match description {
            IngotDescriptor::Local(target) => {
                self.report_error(IngotInitDiagnostics::UnresolvableIngotDependency {
                    target: target.clone(),
                    error,
                })
            }
            IngotDescriptor::LocalByName { base, .. } => {
                self.report_error(IngotInitDiagnostics::UnresolvableIngotDependency {
                    target: base.clone(),
                    error,
                })
            }
            IngotDescriptor::ByNameVersion { .. } => {
                tracing::error!(
                    target: "resolver",
                    "Unhandled ByNameVersion resolution error for {description}: {error}"
                );
            }
            IngotDescriptor::Remote(target) => {
                self.report_error(IngotInitDiagnostics::UnresolvableRemoteDependency {
                    target: target.clone(),
                    error,
                })
            }
            IngotDescriptor::RemoteByName { base, .. } => {
                self.report_error(IngotInitDiagnostics::UnresolvableRemoteDependency {
                    target: base.clone(),
                    error,
                })
            }
        };
    }

    fn handle_resolution(
        &mut self,
        descriptor: &IngotDescriptor,
        resource: IngotResource,
    ) -> Self::Item {
        let IngotResource {
            ingot_url,
            origin,
            workspace_root,
            config_probe,
            files_error,
        } = resource;

        if let IngotOrigin::Remote {
            description,
            checkout_path,
            ..
        } = &origin
        {
            if let Some(ws) = &workspace_root
                && ws != &ingot_url
                && description.path.is_some()
            {
                self.ensure_remote_workspace_materialized(ws, description, checkout_path);
            }
            self.invalidate_remote_checkout_caches(checkout_path);
        }

        // Validate the disk-derived workspace owner against the effective
        // manifest (which may contain unsaved editor edits).
        let workspace_root = match workspace_root {
            Some(ws) if ws == ingot_url || self.workspace_lists_member(&ws, &ingot_url) => Some(ws),
            Some(_) => self.current_owning_workspace(&ingot_url),
            None => None,
        };

        if let (
            Some(ws),
            IngotOrigin::Remote {
                description,
                checkout_path,
                ..
            },
        ) = (&workspace_root, &origin)
        {
            self.remote_workspace_origins
                .entry(ws.clone())
                .or_insert_with(|| (description.clone(), checkout_path.clone()));
        }

        let previous_workspace_root = self
            .db
            .dependency_graph()
            .workspace_root_for_member(self.db, &ingot_url);
        if let Some(workspace_root) = &workspace_root {
            if workspace_root != &ingot_url {
                self.db.dependency_graph().register_workspace_member_root(
                    self.db,
                    workspace_root,
                    &ingot_url,
                );
            }
            if let Some(previous_ws) = previous_workspace_root.as_ref()
                && previous_ws != workspace_root
            {
                self.reconcile_previous_workspace_membership(previous_ws, &ingot_url, false);
                self.revalidate_workspace_builtins(previous_ws);
            }
            self.revalidate_workspace_builtins(workspace_root);
        } else if let Some(previous_ws) = previous_workspace_root
            && !self.workspace_lists_member(&previous_ws, &ingot_url)
        {
            self.reconcile_previous_workspace_membership(&previous_ws, &ingot_url, true);
            self.revalidate_workspace_builtins(&previous_ws);
        }

        self.register_remote_mapping(&ingot_url, &origin);

        if let Some(error) = files_error {
            self.resolution_error_count += 1;
            self.failed_ingots.insert(ingot_url.clone());
            match &origin {
                IngotOrigin::Local => {
                    self.report_error(IngotInitDiagnostics::UnresolvableIngotDependency {
                        target: ingot_url.clone(),
                        error: resolver::ingot::IngotResolutionError::Files(error),
                    });
                }
                IngotOrigin::Remote { .. } => {
                    self.report_error(IngotInitDiagnostics::RemoteFileError {
                        ingot_url: ingot_url.clone(),
                        error: error.to_string(),
                    });
                }
            }
            self.db
                .dependency_graph()
                .unregister_workspace_builtin_member(
                    self.db,
                    workspace_root.as_ref(),
                    None,
                    &ingot_url,
                );
            self.db
                .dependency_graph()
                .clear_resolved_manifest_snapshot(self.db, &ingot_url);
            self.ingot_urls
                .insert(descriptor.clone(), ingot_url.clone());
            return Ok(GraphNodeOutcome {
                canonical_description: descriptor.clone(),
                aliases: Vec::new(),
                forward_nodes: Vec::new(),
            });
        }

        if !config_probe.has_config() {
            self.db
                .workspace()
                .reconcile_assets(self.db, &ingot_url, &[]);
            self.resolution_error_count += 1;
            self.failed_ingots.insert(ingot_url.clone());
            if matches!(&origin, IngotOrigin::Remote { .. }) {
                self.report_error(IngotInitDiagnostics::RemoteFileError {
                    ingot_url: ingot_url.clone(),
                    error: "Remote ingot is missing fe.toml".into(),
                });
            }
            self.db
                .dependency_graph()
                .remove_workspace_root(self.db, &ingot_url);
            self.db
                .dependency_graph()
                .unregister_workspace_builtin_member(
                    self.db,
                    workspace_root.as_ref(),
                    None,
                    &ingot_url,
                );
            self.db
                .dependency_graph()
                .clear_resolved_manifest_snapshot(self.db, &ingot_url);
            self.ingot_urls
                .insert(descriptor.clone(), ingot_url.clone());
            return Ok(GraphNodeOutcome {
                canonical_description: descriptor.clone(),
                aliases: Vec::new(),
                forward_nodes: Vec::new(),
            });
        }

        let config = match self.config_from_db_or_disk(&ingot_url) {
            Ok(config) => config,
            Err(error) => {
                self.db
                    .workspace()
                    .reconcile_assets(self.db, &ingot_url, &[]);
                self.resolution_error_count += 1;
                self.failed_ingots.insert(ingot_url.clone());
                match &origin {
                    IngotOrigin::Local => {
                        if config_probe.kind_hint() == Some(ConfigKind::Workspace) {
                            self.db
                                .dependency_graph()
                                .clear_workspace_members(self.db, &ingot_url);
                            self.db.dependency_graph().reconcile_workspace_member_roots(
                                self.db,
                                &ingot_url,
                                &HashSet::new(),
                            );
                            self.report_error(IngotInitDiagnostics::WorkspaceConfigParseError {
                                workspace_url: ingot_url.clone(),
                                error,
                            });
                        } else {
                            self.db
                                .dependency_graph()
                                .remove_workspace_root(self.db, &ingot_url);
                            self.report_error(IngotInitDiagnostics::ConfigParseError {
                                ingot_url: ingot_url.clone(),
                                error,
                            });
                        }
                    }
                    IngotOrigin::Remote { .. } => {
                        self.db
                            .dependency_graph()
                            .remove_workspace_root(self.db, &ingot_url);
                        self.report_error(IngotInitDiagnostics::RemoteConfigParseError {
                            ingot_url: ingot_url.clone(),
                            error,
                        });
                    }
                }
                self.db
                    .dependency_graph()
                    .unregister_workspace_builtin_member(
                        self.db,
                        workspace_root.as_ref(),
                        None,
                        &ingot_url,
                    );
                self.db
                    .dependency_graph()
                    .clear_resolved_manifest_snapshot(self.db, &ingot_url);
                self.ingot_urls
                    .insert(descriptor.clone(), ingot_url.clone());
                return Ok(GraphNodeOutcome {
                    canonical_description: descriptor.clone(),
                    aliases: Vec::new(),
                    forward_nodes: Vec::new(),
                });
            }
        };

        let declarations = match &config {
            Config::Ingot(config) => config.assets.as_slice(),
            _ => &[],
        };
        self.db
            .workspace()
            .reconcile_assets(self.db, &ingot_url, declarations);

        if let Config::Workspace(workspace_config) = config {
            if self.dependency_contexts.contains_key(descriptor) {
                return Err(resolver::ingot::IngotResolutionError::Selection(Box::new(
                    resolver::ingot::IngotSelectionError::WorkspacePathRequiresSelection {
                        workspace_url: ingot_url.clone(),
                    },
                )));
            }

            self.ingot_urls
                .insert(descriptor.clone(), ingot_url.clone());
            return Ok(GraphNodeOutcome {
                canonical_description: descriptor.clone(),
                aliases: Vec::new(),
                forward_nodes: self.handle_workspace_config(
                    &IngotResource {
                        ingot_url,
                        origin,
                        workspace_root,
                        config_probe,
                        files_error: None,
                    },
                    *workspace_config,
                ),
            });
        }

        let Config::Ingot(mut config) = config else {
            self.ingot_urls
                .insert(descriptor.clone(), ingot_url.clone());
            return Ok(GraphNodeOutcome {
                canonical_description: descriptor.clone(),
                aliases: Vec::new(),
                forward_nodes: Vec::new(),
            });
        };

        self.db
            .dependency_graph()
            .remove_workspace_root(self.db, &ingot_url);

        let mut diagnostics = config.diagnostics.clone();
        let raw_version = config.metadata.version.clone();

        if config.metadata.version.is_none()
            && let Some(version) = workspace_version_for_member(self.db, &ingot_url)
        {
            config.metadata.version = Some(version);
            diagnostics.retain(|diag| !matches!(diag, ConfigDiagnostic::MissingVersion));
        }

        let (config_dependencies, dependency_diagnostics) = config.dependencies(&ingot_url);
        diagnostics.extend(dependency_diagnostics);

        if !diagnostics.is_empty() {
            let (asset_errors, other_diagnostics): (Vec<_>, Vec<_>) =
                diagnostics.into_iter().partition(|diag| match diag {
                    ConfigDiagnostic::InvalidAssetPath { .. }
                    | ConfigDiagnostic::DuplicateAssetPath { .. }
                    | ConfigDiagnostic::DuplicateAssetsField => true,
                    ConfigDiagnostic::UnexpectedTomlData { field, .. } => {
                        field == "assets" || field == "ingot.assets"
                    }
                    _ => false,
                });
            if !asset_errors.is_empty() {
                let diag = match &origin {
                    IngotOrigin::Local => IngotInitDiagnostics::ConfigDiagnostics {
                        ingot_url: ingot_url.clone(),
                        diagnostics: asset_errors,
                    },
                    IngotOrigin::Remote { .. } => IngotInitDiagnostics::RemoteConfigDiagnostics {
                        ingot_url: ingot_url.clone(),
                        diagnostics: asset_errors,
                    },
                };
                self.report_error(diag);
            }
            if !other_diagnostics.is_empty() {
                let diag = match &origin {
                    IngotOrigin::Local => IngotInitDiagnostics::ConfigDiagnostics {
                        ingot_url: ingot_url.clone(),
                        diagnostics: other_diagnostics,
                    },
                    IngotOrigin::Remote { .. } => IngotInitDiagnostics::RemoteConfigDiagnostics {
                        ingot_url: ingot_url.clone(),
                        diagnostics: other_diagnostics,
                    },
                };
                self.report_warn(diag);
            }
        }

        for asset_path in &config.assets {
            match common::config::join_asset_url(&ingot_url, asset_path.as_str()) {
                Some(asset_url) => {
                    if let Err(err) =
                        crate::files::refresh_asset(self.db, &ingot_url, asset_path, asset_url)
                    {
                        self.report_error(IngotInitDiagnostics::AssetLoadError {
                            ingot_url: ingot_url.clone(),
                            path: asset_path.clone(),
                            reason: err.to_string(),
                        });
                    }
                }
                None => {
                    self.report_error(IngotInitDiagnostics::AssetLoadError {
                        ingot_url: ingot_url.clone(),
                        path: asset_path.clone(),
                        reason: "invalid asset URL".to_string(),
                    });
                }
            }
        }

        self.ensure_phantom_lib_file(&ingot_url);

        self.db.dependency_graph().ensure_node(self.db, &ingot_url);

        if let Some((expected_name, expected_version)) = self
            .db
            .dependency_graph()
            .expected_member_metadata_for(self.db, &ingot_url)
            && (config.metadata.name.as_ref() != Some(&expected_name)
                || config.metadata.version.as_ref() != Some(&expected_version))
        {
            self.resolution_error_count += 1;
            self.failed_ingots.insert(ingot_url.clone());
            self.report_error(IngotInitDiagnostics::WorkspaceMemberMetadataMismatch {
                ingot_url: ingot_url.clone(),
                expected_name: expected_name.clone(),
                expected_version,
                found_name: config.metadata.name.clone(),
                found_version: config.metadata.version.clone(),
            });
            self.db
                .dependency_graph()
                .unregister_workspace_builtin_member(
                    self.db,
                    workspace_root.as_ref(),
                    Some(expected_name.as_str()),
                    &ingot_url,
                );
            if config.metadata.name.as_deref() != Some(expected_name.as_str()) {
                self.db
                    .dependency_graph()
                    .unregister_workspace_builtin_member(
                        self.db,
                        workspace_root.as_ref(),
                        config.metadata.name.as_deref(),
                        &ingot_url,
                    );
            }
            self.db
                .dependency_graph()
                .clear_resolved_manifest_snapshot(self.db, &ingot_url);
            self.ingot_urls
                .insert(descriptor.clone(), ingot_url.clone());
            return Ok(GraphNodeOutcome {
                canonical_description: descriptor.clone(),
                aliases: Vec::new(),
                forward_nodes: Vec::new(),
            });
        }

        self.loaded_ingots.insert(ingot_url.clone());

        let mut aliases = Vec::new();
        if let (Some(name), Some(version)) = (
            config.metadata.name.clone(),
            config.metadata.version.clone(),
        ) {
            self.db.dependency_graph().register_ingot_metadata(
                self.db,
                &ingot_url,
                name.clone(),
                version.clone(),
            );
            aliases.push(IngotDescriptor::ByNameVersion { name, version });
        }

        if let Some(workspace_root) = workspace_root.as_ref()
            && let Some(name) = config.metadata.name.as_ref()
            && self.is_unique_workspace_builtin_member(
                workspace_root,
                &ingot_url,
                name,
                raw_version.as_ref(),
            )
        {
            if let Ok((ingot_manifest, _)) = self.manifest_from_db_or_disk(&ingot_url) {
                let ws_manifest = self
                    .manifest_from_db_or_disk(workspace_root)
                    .ok()
                    .map(|(text, _)| text);
                self.pending_builtin_snapshots.push((
                    ingot_url.clone(),
                    ingot_manifest,
                    ws_manifest,
                ));
            }
            self.db
                .dependency_graph()
                .register_workspace_builtin_member(
                    self.db,
                    workspace_root,
                    name.clone(),
                    &ingot_url,
                );
        } else {
            self.db
                .dependency_graph()
                .clear_resolved_manifest_snapshot(self.db, &ingot_url);
            self.db
                .dependency_graph()
                .unregister_workspace_builtin_member(
                    self.db,
                    workspace_root.as_ref(),
                    config.metadata.name.as_deref(),
                    &ingot_url,
                );
        }

        let workspace_member_alias = workspace_root.as_ref().and_then(|workspace_root| {
            config.metadata.name.clone().map(|name| match &origin {
                IngotOrigin::Local => IngotDescriptor::LocalByName {
                    base: workspace_root.clone(),
                    name,
                },
                IngotOrigin::Remote {
                    description,
                    checkout_path,
                    ..
                } => {
                    let mut base =
                        GitDescription::new(description.source.clone(), description.rev.clone());
                    if let Ok(relative) =
                        relative_path_within_checkout(checkout_path.as_path(), workspace_root)
                        && let Some(path) = relative
                    {
                        base = base.with_path(path);
                    }
                    IngotDescriptor::RemoteByName { base, name }
                }
            })
        });

        let canonical_description = workspace_member_alias.unwrap_or_else(|| descriptor.clone());

        let concrete_description = match &origin {
            IngotOrigin::Local => IngotDescriptor::Local(ingot_url.clone()),
            IngotOrigin::Remote { description, .. } => IngotDescriptor::Remote(description.clone()),
        };
        if concrete_description != canonical_description {
            aliases.push(concrete_description);
        }

        if let Some(request) = self.requested_dependency_arithmetic(descriptor) {
            self.register_forced_dependency_arithmetic(&ingot_url, request);
        }

        let dependency_policy = self.outbound_dependency_policy_for_ingot(
            descriptor,
            &ingot_url,
            workspace_root.as_ref(),
            &config,
        );
        let mut dependencies = Vec::new();
        for dependency in config_dependencies {
            let is_external = self.is_external_dependency(workspace_root.as_ref(), &dependency);
            if let Some(converted) =
                self.convert_dependency(&ingot_url, &origin, workspace_root.as_ref(), dependency)
            {
                if is_external && let Some(mode) = dependency_arithmetic_mode(dependency_policy) {
                    self.record_dependency_arithmetic_request(
                        &converted.0,
                        &ingot_url,
                        &converted.1.0,
                        mode,
                    );
                }
                let priority = match &converted.0 {
                    IngotDescriptor::Local(_) | IngotDescriptor::LocalByName { .. } => {
                        IngotPriority::local()
                    }
                    IngotDescriptor::Remote(_)
                    | IngotDescriptor::RemoteByName { .. }
                    | IngotDescriptor::ByNameVersion { .. } => IngotPriority::remote(),
                };
                dependencies.push(UnresolvedNode {
                    priority,
                    description: converted.0,
                    edge: converted.1,
                });
            } else {
                self.failed_ingots.insert(ingot_url.clone());
            }
        }

        self.ingot_urls
            .insert(canonical_description.clone(), ingot_url.clone());

        Ok(GraphNodeOutcome {
            canonical_description,
            aliases,
            forward_nodes: dependencies,
        })
    }
}

impl<'a> ResolutionHandler<resolver::files::FilesResolver> for IngotHandler<'a> {
    type Item = resolver::files::FilesResource;

    fn on_resolution_diagnostic(&mut self, diagnostic: resolver::files::FilesResolutionDiagnostic) {
        self.record_files_diagnostic(diagnostic);
    }

    fn handle_resolution(
        &mut self,
        _description: &Url,
        resource: resolver::files::FilesResource,
    ) -> Self::Item {
        self.record_files(&resource.files);
        resource
    }
}

impl<'a>
    GraphResolutionHandler<
        IngotDescriptor,
        DiGraph<IngotDescriptor, (DependencyAlias, DependencyArguments)>,
    > for IngotHandler<'a>
{
    type Item = ();

    fn handle_graph_resolution(
        &mut self,
        _descriptor: &IngotDescriptor,
        graph: DiGraph<IngotDescriptor, (DependencyAlias, DependencyArguments)>,
    ) -> Self::Item {
        let mut registered_nodes = HashSet::new();
        for node_idx in graph.node_indices() {
            if let Some(url) = self.ingot_urls.get(&graph[node_idx]) {
                registered_nodes.insert(url.clone());
            }
        }

        let mut outgoing_by_source: HashMap<Url, Vec<OutgoingDependencyEdge>> = registered_nodes
            .into_iter()
            .map(|url| (url, Vec::new()))
            .collect();
        let mut registered_edges = HashSet::new();
        for edge in graph.edge_references() {
            if let (Some(from_url), Some(to_url)) = (
                self.ingot_urls.get(&graph[edge.source()]),
                self.ingot_urls.get(&graph[edge.target()]),
            ) {
                let from_url = from_url.clone();
                let to_url = to_url.clone();
                let (alias, arguments) = edge.weight();
                if registered_edges.insert((
                    from_url.clone(),
                    to_url.clone(),
                    alias.clone(),
                    arguments.clone(),
                )) {
                    if let Some(expected_version) = arguments.version.clone()
                        && let Some((found_name, found_version)) =
                            self.effective_metadata_for_ingot(&to_url)
                        && found_version.as_ref() != Some(&expected_version)
                    {
                        let expected_name = arguments
                            .name
                            .clone()
                            .or_else(|| found_name.clone())
                            .unwrap_or_else(|| alias.clone());
                        self.failed_ingots.insert(from_url.clone());
                        self.report_error(IngotInitDiagnostics::DependencyMetadataMismatch {
                            ingot_url: from_url.clone(),
                            dependency: alias.clone(),
                            dependency_url: to_url.clone(),
                            expected_name,
                            expected_version: Some(expected_version),
                            found_name,
                            found_version,
                        });
                    }
                    if self.is_external_dependency_url(&from_url, &to_url)
                        && let Some(mode) = dependency_arithmetic_mode(
                            self.outbound_dependency_policy_for_url(&from_url),
                        )
                    {
                        self.register_forced_dependency_arithmetic(
                            &to_url,
                            DependencyArithmeticRequest {
                                from_ingot_url: from_url.clone(),
                                dependency: alias.clone(),
                                mode,
                            },
                        );
                    }
                    outgoing_by_source.entry(from_url).or_default().push((
                        to_url,
                        alias.clone(),
                        arguments.clone(),
                    ));
                }
            }
        }
        let updates: Vec<(Url, Vec<OutgoingDependencyEdge>)> =
            outgoing_by_source.into_iter().collect();
        self.db
            .dependency_graph()
            .reconcile_outgoing_dependencies(self.db, &updates);

        if !self.failed_file_paths.is_empty() {
            for (from_url, _) in &updates {
                if let Ok(path) = from_url.to_file_path()
                    && let Ok(ingot_dir) = Utf8PathBuf::from_path_buf(path)
                    && self
                        .failed_file_paths
                        .iter()
                        .any(|failed_path| failed_path.starts_with(&ingot_dir))
                {
                    self.failed_ingots.insert(from_url.clone());
                }
            }
        }

        let mut incoming: HashMap<Url, Vec<Url>> = HashMap::new();
        for (from_url, edges) in &updates {
            if self
                .db
                .dependency_graph()
                .is_workspace_root(self.db, from_url)
            {
                continue;
            }
            for (to_url, _, _) in edges {
                incoming
                    .entry(to_url.clone())
                    .or_default()
                    .push(from_url.clone());
            }
        }
        let mut worklist: Vec<Url> = self.failed_ingots.iter().cloned().collect();
        while let Some(failed_url) = worklist.pop() {
            if let Some(dependents) = incoming.get(&failed_url) {
                for dependent in dependents {
                    if self.failed_ingots.insert(dependent.clone()) {
                        worklist.push(dependent.clone());
                    }
                }
            }
        }
        let pending_snapshots = std::mem::take(&mut self.pending_builtin_snapshots);
        let snapshot_urls: HashSet<Url> = pending_snapshots
            .iter()
            .map(|(url, _, _)| url.clone())
            .collect();
        let failed_urls: Vec<Url> = self.failed_ingots.iter().cloned().collect();
        for failed_url in failed_urls {
            let is_builtin_candidate = snapshot_urls.contains(&failed_url)
                || self
                    .db
                    .dependency_graph()
                    .workspace_root_for_member(self.db, &failed_url)
                    .is_some_and(|ws_root| {
                        ["core", "std"].into_iter().any(|name| {
                            self.db
                                .dependency_graph()
                                .workspace_builtin_member(self.db, &ws_root, name)
                                .as_ref()
                                == Some(&failed_url)
                                || self
                                    .db
                                    .dependency_graph()
                                    .workspace_members_by_name(
                                        self.db,
                                        &ws_root,
                                        &SmolStr::new_inline(name),
                                    )
                                    .iter()
                                    .any(|record| record.url == failed_url)
                        })
                    });
            if is_builtin_candidate {
                self.invalidate_failed_builtin(&failed_url);
            }
        }
        for (url, ingot_manifest, ws_manifest) in pending_snapshots {
            if !self.failed_ingots.contains(&url) {
                self.db
                    .dependency_graph()
                    .record_resolved_manifest_snapshot(self.db, &url, ingot_manifest, ws_manifest);
            }
        }
    }
}

/// A remote descriptor, named when the dependency declared a `name`.
fn remote_descriptor(base: GitDescription, name: Option<SmolStr>) -> IngotDescriptor {
    match name {
        Some(name) => IngotDescriptor::RemoteByName { base, name },
        None => IngotDescriptor::Remote(base),
    }
}

fn relative_path_within_checkout(
    checkout_path: &Utf8Path,
    target_url: &Url,
) -> Result<Option<Utf8PathBuf>, String> {
    let path_buf = target_url
        .to_file_path()
        .map_err(|_| "target URL is not a file URL".to_string())?;
    let utf8_path = Utf8PathBuf::from_path_buf(path_buf)
        .map_err(|_| "non UTF-8 path encountered in remote dependency".to_string())?;
    let relative = utf8_path
        .strip_prefix(checkout_path)
        .map_err(|_| "path escapes the checked-out repository".to_string())?;
    if relative.as_str().is_empty() {
        Ok(None)
    } else {
        Ok(Some(relative.to_owned()))
    }
}
