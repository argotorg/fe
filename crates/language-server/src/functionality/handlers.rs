use crate::backend::Backend;

use async_lsp::lsp_types::FileChangeType;
use async_lsp::{
    ErrorCode, LanguageClient, ResponseError,
    lsp_types::{
        DocumentFormattingParams, Hover, HoverParams, InitializeParams, InitializeResult,
        InitializedParams, LogMessageParams, MessageType, Position, Range, ShowMessageParams,
        TextEdit, WorkspaceFolder,
    },
};

use common::{InputDb, compilation::Target, stdlib::is_embedded_builtin};
use driver::{
    init_ingot,
    project_target::{ingots_target, set_target},
};
use resolver::{
    ResolutionHandler, Resolver,
    files::{FilesResolver, FilesResource},
};
use rustc_hash::{FxHashMap, FxHashSet};
use url::Url;

use super::{capabilities::server_capabilities, hover::hover_helper};

use tracing::{debug, error, info, warn};

#[derive(Debug)]
pub struct FilesNeedDiagnostics(pub Vec<NeedsDiagnostics>);

#[derive(Debug)]
pub struct NeedsDiagnostics(pub url::Url);

impl std::fmt::Display for FilesNeedDiagnostics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "FilesNeedDiagnostics({:?})", self.0)
    }
}

impl std::fmt::Display for NeedsDiagnostics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "FileNeedsDiagnostics({})", self.0)
    }
}

#[derive(Debug)]
pub enum ChangeKind {
    Open(String),
    Create,
    Edit(Option<String>),
    Delete,
}

/// Emitted after a file change to request doc regeneration (debounced).
#[derive(Debug)]
pub struct DocReloadRequest;

impl std::fmt::Display for DocReloadRequest {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DocReloadRequest")
    }
}

/// Emitted after the debounce window to trigger actual doc regeneration.
#[derive(Debug)]
pub struct DocReloadExecute;

impl std::fmt::Display for DocReloadExecute {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DocReloadExecute")
    }
}

// Implementation moved to backend/mod.rs

async fn discover_and_load_ingots(
    backend: &mut Backend,
    root_path: &std::path::Path,
) -> Result<(), ResponseError> {
    let root_url = Url::from_directory_path(root_path).map_err(|_| {
        ResponseError::new(
            ErrorCode::INTERNAL_ERROR,
            format!("Invalid workspace root path: {root_path:?}"),
        )
    })?;

    // Wrap discovery in a timing + outcome log so that "slow initial load"
    // reports have a single line to grep for. The DiscoveredProject return
    // value exposes the ingot URLs and standalone files the discovery
    // actually found — if the list looks wrong, you're looking at a
    // workspace root detection bug.
    let t_start = std::time::Instant::now();
    let discovered = driver::discover_and_init(&mut backend.db, &root_url);
    let elapsed = t_start.elapsed();

    info!(
        target: "fe::lsp::workspace",
        workspace_root = %root_path.display(),
        ingot_count = discovered.ingot_urls.len(),
        standalone_files = discovered.standalone_files.len(),
        elapsed_ms = elapsed.as_millis() as u64,
        "workspace discovery complete"
    );

    // At debug level, dump the full ingot list. This is verbose enough
    // that we don't want it at info by default, but it's the first thing
    // to look at when a root-detection bug is suspected.
    for url in &discovered.ingot_urls {
        debug!(
            target: "fe::lsp::workspace",
            ingot = %url,
            "discovered ingot"
        );
    }
    for url in &discovered.standalone_files {
        debug!(
            target: "fe::lsp::workspace",
            file = %url,
            "discovered standalone file"
        );
    }

    backend.project_ingots = discovered.ingot_urls;
    sync_project_target(backend);

    Ok(())
}

/// Sets the database's target from `fe.toml`. A database has one target, so a
/// project that sets different ones is checked for the default.
fn sync_project_target(backend: &mut Backend) {
    let (target, conflict) = match ingots_target(&backend.project_ingots) {
        Ok(target) => (target.unwrap_or_default(), None),
        Err(conflict) => (Target::default(), Some(conflict.to_string())),
    };
    if let Some(conflict) = &conflict
        && backend.target_conflict.as_ref() != Some(conflict)
    {
        let _ = backend.client.clone().show_message(ShowMessageParams {
            typ: MessageType::WARNING,
            message: format!(
                "Fe projects here target different machines ({conflict}), so the language server \
                 checks them all for `{}`.",
                target.name(),
            ),
        });
    }
    backend.target_conflict = conflict;
    if set_target(&mut backend.db, target) {
        info!(target: "fe::lsp::workspace", target = target.name(), "project target changed");
    }
}

fn read_file_text_optional(path: &std::path::Path) -> Option<String> {
    // Synchronous I/O is fine here: this runs on the dedicated actor thread
    // (act_locally), NOT inside a Tokio runtime. Using tokio::spawn_blocking
    // would panic with "no reactor running".
    struct FileContent;

    impl ResolutionHandler<FilesResolver> for FileContent {
        type Item = Option<String>;

        fn handle_resolution(&mut self, _description: &Url, resource: FilesResource) -> Self::Item {
            resource.files.into_iter().next().map(|file| file.content)
        }
    }

    let file_url = Url::from_file_path(path).ok()?;
    let mut resolver = FilesResolver::new();
    let mut handler = FileContent;
    resolver.resolve(&mut handler, &file_url).ok().flatten()
}

/// The folder to analyze: the first workspace folder, or the current directory if
/// there is no workspace folder or the first one is not a local path.
fn workspace_root(
    workspace_folders: Option<Vec<WorkspaceFolder>>,
    current_dir: impl FnOnce() -> std::io::Result<std::path::PathBuf>,
) -> Result<std::path::PathBuf, ResponseError> {
    let folder = workspace_folders
        .and_then(|folders| folders.into_iter().next())
        .and_then(|folder| folder.uri.to_file_path().ok());
    match folder {
        Some(root) => Ok(root),
        None => current_dir().map_err(|e| {
            ResponseError::new(
                ErrorCode::INVALID_PARAMS,
                format!(
                    "The client sent no usable workspace folder and the current directory is \
                     not available: {e}"
                ),
            )
        }),
    }
}

pub async fn initialize(
    backend: &mut Backend,
    message: InitializeParams,
) -> Result<InitializeResult, ResponseError> {
    info!("initializing language server!");

    backend.relative_watch_patterns = message
        .capabilities
        .workspace
        .as_ref()
        .and_then(|ws| ws.did_change_watched_files.as_ref())
        .and_then(|watch| watch.relative_pattern_support)
        .unwrap_or(false);
    backend.definition_link_support = message
        .capabilities
        .text_document
        .as_ref()
        .and_then(|text| text.definition.as_ref())
        .and_then(|def| def.link_support)
        .unwrap_or(false);

    // Log the workspace folders and root URI the client actually sent
    // us. When the "multiple fe lsp instances for the same workspace"
    // problem hits, comparing these across processes is how you tell
    // whether Zed is feeding them different workspace roots (a Zed bug)
    // or identical ones (our workspace-root detection picking different
    // answers from the same input — a Fe bug).
    let workspace_folders_summary: Vec<String> = message
        .workspace_folders
        .as_ref()
        .map(|folders| {
            folders
                .iter()
                .map(|f| format!("{} ({})", f.name, f.uri))
                .collect()
        })
        .unwrap_or_default();
    // Capture the deprecated `root_uri` / `root_path` fields too — some
    // older clients still send those and not `workspace_folders`, and
    // knowing which shape the client used is load-bearing for workspace
    // root bugs. Behind an `allow(deprecated)` because `lsp-types` warns.
    #[allow(deprecated)]
    let root_uri_summary = message.root_uri.as_ref().map(|u| u.to_string());
    #[allow(deprecated)]
    let root_path_summary = message.root_path.clone();
    info!(
        target: "fe::lsp::workspace",
        process_id = ?message.process_id,
        client_name = ?message.client_info.as_ref().map(|c| c.name.as_str()),
        client_version = ?message.client_info.as_ref().and_then(|c| c.version.as_deref()),
        workspace_folders = ?workspace_folders_summary,
        root_uri = ?root_uri_summary,
        root_path = ?root_path_summary,
        "initialize params received"
    );

    let root = workspace_root(message.workspace_folders, std::env::current_dir)?;

    info!(
        target: "fe::lsp::workspace",
        chosen_root = %root.display(),
        "chose workspace root"
    );

    backend.lsp_workspace_root = Some(root.clone());

    // Discover and load all ingots in the workspace
    discover_and_load_ingots(backend, &root).await?;

    Ok(initialize_result())
}

/// Read-only initialize for secondary connections (e.g. browser WS clients).
///
/// Returns server capabilities without mutating backend state, so that
/// browser doc-page LSP sessions don't overwrite the editor's workspace_root
/// or definition_link_support.
pub async fn initialize_readonly(
    _backend: &Backend,
    _message: InitializeParams,
) -> Result<InitializeResult, ResponseError> {
    info!("initializing language server (read-only, WS client)");
    Ok(initialize_result())
}

fn initialize_result() -> InitializeResult {
    let capabilities = server_capabilities();
    InitializeResult {
        capabilities,
        server_info: Some(async_lsp::lsp_types::ServerInfo {
            name: String::from("fe-language-server"),
            version: Some(String::from(env!("CARGO_PKG_VERSION"))),
        }),
    }
}

pub async fn initialized(
    backend: &Backend,
    _message: InitializedParams,
) -> Result<(), ResponseError> {
    info!("language server initialized! recieved notification!");

    // Register file watchers so the client notifies us when .fe or fe.toml
    // files are created, changed, or deleted on disk (e.g. `fe new counter`).
    {
        use async_lsp::lsp_types::{
            DidChangeWatchedFilesRegistrationOptions, FileSystemWatcher, GlobPattern, Registration,
            RegistrationParams,
        };

        let watchers = vec![
            FileSystemWatcher {
                glob_pattern: GlobPattern::String("**/*.fe".to_string()),
                kind: None, // Create | Change | Delete
            },
            FileSystemWatcher {
                glob_pattern: GlobPattern::String("**/fe.toml".to_string()),
                kind: None,
            },
        ];

        let registration = Registration {
            id: "fe-file-watchers".to_string(),
            method: "workspace/didChangeWatchedFiles".to_string(),
            register_options: Some(
                serde_json::to_value(DidChangeWatchedFilesRegistrationOptions { watchers })
                    .expect("serialization should not fail"),
            ),
        };

        let mut client = backend.client.clone();
        if let Err(e) = client
            .register_capability(RegistrationParams {
                registrations: vec![registration],
            })
            .await
        {
            warn!("Failed to register file watchers: {:?}", e);
        } else {
            info!("Registered file watchers for *.fe and fe.toml");
        }
    }

    sync_asset_watchers(backend, FxHashSet::default()).await;

    // Get all files from the workspace and emit diagnostics requests for one
    // representative `.fe` file per ingot in the opened workspace root.
    //
    // This avoids scheduling work for built-in core/std files on startup (which
    // can be large and delay workspace diagnostics).
    let mut seen_ingots = FxHashSet::default();
    let mut emitted_any = false;
    for (url, _file) in backend.db.workspace().all_files(&backend.db) {
        if url.scheme() != "file" || !url.path().ends_with(".fe") {
            continue;
        }

        if let Some(root) = backend.lsp_workspace_root.as_ref() {
            let Ok(path) = url.to_file_path() else {
                continue;
            };
            if !path.starts_with(root) {
                continue;
            }
        }

        let Some(ingot) = backend
            .db
            .workspace()
            .containing_ingot(&backend.db, url.clone())
        else {
            continue;
        };

        if seen_ingots.insert(ingot) {
            emitted_any = true;
            let _ = backend.client.emit(NeedsDiagnostics(url.clone()));
        }
    }

    if !emitted_any {
        for (url, _file) in backend.db.workspace().all_files(&backend.db) {
            let _ = backend.client.emit(NeedsDiagnostics(url.clone()));
        }
    }

    let _ = backend.client.clone().log_message(LogMessageParams {
        typ: async_lsp::lsp_types::MessageType::INFO,
        message: "language server initialized!".to_string(),
    });
    Ok(())
}

pub async fn handle_exit(_backend: &Backend, _message: ()) -> Result<(), ResponseError> {
    info!("shutting down language server");
    Ok(())
}

fn asset_urls(backend: &Backend) -> FxHashSet<Url> {
    backend
        .db
        .workspace()
        .asset_locations(&backend.db)
        .map(|(url, _, _)| url)
        .collect()
}

/// Watch the manifest entries, including missing files so creation recovers
/// their inputs. Keep the normal source watchers active across manifest edits.
async fn sync_asset_watchers(backend: &Backend, previous: FxHashSet<Url>) {
    use async_lsp::lsp_types::{
        DidChangeWatchedFilesRegistrationOptions, FileSystemWatcher, GlobPattern, OneOf,
        Registration, RegistrationParams, RelativePattern, Unregistration, UnregistrationParams,
    };
    const METHOD: &str = "workspace/didChangeWatchedFiles";
    let current = asset_urls(backend);
    let mut client = backend.client.clone();
    let id = |url: &Url| format!("fe-asset-{url}");
    let removed: Vec<_> = previous
        .difference(&current)
        .map(|url| Unregistration {
            id: id(url),
            method: METHOD.into(),
        })
        .collect();
    if !removed.is_empty()
        && let Err(err) = client
            .unregister_capability(UnregistrationParams {
                unregisterations: removed,
            })
            .await
    {
        warn!("Failed to remove asset watchers: {err:?}");
    }
    let registrations: Vec<_> = current
        .difference(&previous)
        .filter_map(|url| {
            let path = url.to_file_path().ok()?;
            let base = Url::from_directory_path(path.parent()?).ok()?;
            let mut pattern = String::new();
            for ch in path.file_name()?.to_str()?.chars() {
                if matches!(ch, '*' | '?' | '[' | ']' | '{' | '}') {
                    pattern.extend(['[', ch, ']']);
                } else {
                    pattern.push(ch);
                }
            }
            let watcher = FileSystemWatcher {
                glob_pattern: if backend.relative_watch_patterns {
                    GlobPattern::Relative(RelativePattern {
                        base_uri: OneOf::Right(base),
                        pattern,
                    })
                } else {
                    // Older clients accept only workspace-wide glob strings.
                    // Filter matches against exact declared paths on receipt.
                    GlobPattern::String(format!("**/{pattern}"))
                },
                kind: None,
            };
            Some(Registration {
                id: id(url),
                method: METHOD.into(),
                register_options: Some(
                    serde_json::to_value(DidChangeWatchedFilesRegistrationOptions {
                        watchers: vec![watcher],
                    })
                    .expect("serializable watcher"),
                ),
            })
        })
        .collect();
    if !registrations.is_empty()
        && let Err(err) = client
            .register_capability(RegistrationParams { registrations })
            .await
    {
        warn!("Failed to register asset watchers: {err:?}");
    }
}

fn refresh_watched_assets<'a>(backend: &mut Backend, uris: impl Iterator<Item = &'a Url>) -> bool {
    // URI spellings can differ (for example "+" and "%2B"). Match by
    // local path but always use the manifest URL as the Salsa key.
    let changed: FxHashSet<_> = uris.filter_map(|uri| uri.to_file_path().ok()).collect();
    let sources: Vec<_> = backend
        .db
        .workspace()
        .asset_locations(&backend.db)
        .filter(|(url, _, _)| url.to_file_path().is_ok_and(|path| changed.contains(&path)))
        .map(|(url, root, path)| (url, root.clone(), path.to_owned()))
        .collect();
    if sources.is_empty() {
        return false;
    }
    let mut failed = FxHashSet::default();
    for (uri, root, path) in sources {
        if !failed.contains(&uri)
            && let Err(err) =
                driver::files::refresh_asset(&mut backend.db, &root, &path, uri.clone())
        {
            warn!("Failed to refresh asset {uri}: {err}");
            failed.insert(uri);
        }
    }
    emit_workspace_diagnostics(backend);
    true
}

pub async fn handle_did_change_watched_files(
    backend: &mut Backend,
    message: async_lsp::lsp_types::DidChangeWatchedFilesParams,
) -> Result<(), ResponseError> {
    if refresh_watched_assets(backend, message.changes.iter().map(|event| &event.uri))
        && backend.doc_reload_tx.is_some()
    {
        let _ = backend.client.emit(DocReloadRequest);
    }
    for event in message.changes {
        let kind = match event.typ {
            FileChangeType::CHANGED => ChangeKind::Edit(None),
            FileChangeType::CREATED => ChangeKind::Create,
            FileChangeType::DELETED => ChangeKind::Delete,
            _ => {
                warn!("unknown FileChangeType {:?}, skipping", event.typ);
                continue;
            }
        };
        if !event.uri.path().ends_with(".fe") && !event.uri.path().ends_with("/fe.toml") {
            continue;
        }
        if let Err(error) = apply_file_change(backend, event.uri, kind).await {
            warn!("could not apply a watched file change: {}", error.message);
        }
    }
    Ok(())
}

pub async fn handle_did_open_text_document(
    backend: &mut Backend,
    message: async_lsp::lsp_types::DidOpenTextDocumentParams,
) -> Result<(), ResponseError> {
    debug!("file opened: {:?}", message.text_document.uri);
    apply_file_change(
        backend,
        message.text_document.uri,
        ChangeKind::Open(message.text_document.text),
    )
    .await
}

pub async fn handle_did_change_text_document(
    backend: &mut Backend,
    message: async_lsp::lsp_types::DidChangeTextDocumentParams,
) -> Result<(), ResponseError> {
    debug!("file changed: {:?}", message.text_document.uri);
    if message.content_changes.is_empty() {
        warn!(
            "didChange with no content changes for {:?}",
            message.text_document.uri
        );
        return Ok(());
    }
    let last = message.content_changes.last().expect("checked non-empty");
    if last.range.is_some() {
        warn!(
            "client sent incremental change while server advertises FULL sync; uri={:?}",
            message.text_document.uri
        );
    }
    apply_file_change(
        backend,
        message.text_document.uri,
        ChangeKind::Edit(Some(last.text.clone())),
    )
    .await
}

pub async fn handle_did_save_text_document(
    backend: &mut Backend,
    message: async_lsp::lsp_types::DidSaveTextDocumentParams,
) -> Result<(), ResponseError> {
    debug!("file saved: {:?}", message.text_document.uri);
    refresh_watched_assets(backend, std::iter::once(&message.text_document.uri));
    let applied = if message.text_document.uri.path().ends_with("/fe.toml") {
        apply_file_change(backend, message.text_document.uri, ChangeKind::Edit(None)).await
    } else {
        Ok(())
    };
    if backend.doc_reload_tx.is_some() {
        let _ = backend.client.clone().emit(DocReloadRequest);
    }
    applied
}

async fn apply_file_change(
    backend: &mut Backend,
    uri: Url,
    kind: ChangeKind,
) -> Result<(), ResponseError> {
    let previous = uri
        .path()
        .ends_with("/fe.toml")
        .then(|| asset_urls(backend));
    let result = update_source(backend, uri, kind);
    if let Some(previous) = previous {
        sync_asset_watchers(backend, previous).await;
    }
    result
}

fn update_source(backend: &mut Backend, uri: Url, kind: ChangeKind) -> Result<(), ResponseError> {
    if backend.is_virtual_uri(&uri) {
        if matches!(kind, ChangeKind::Edit(_)) && backend.readonly_warnings.insert(uri.clone()) {
            let _ = backend.client.clone().show_message(ShowMessageParams {
                typ: MessageType::ERROR,
                message: "Built-in library files are read-only in the editor; edits are ignored."
                    .to_string(),
            });
        }
        return Ok(());
    }

    let Ok(path) = uri.to_file_path() else {
        error!("Failed to convert URI to path: {:?}", uri);
        return Err(ResponseError::new(
            ErrorCode::INVALID_PARAMS,
            format!("Invalid file URI: {}", uri),
        ));
    };

    let Some(path_str) = path.to_str() else {
        error!("Path contains invalid UTF-8: {:?}", path);
        return Err(ResponseError::new(
            ErrorCode::INVALID_PARAMS,
            "Path contains invalid UTF-8".to_string(),
        ));
    };

    // Every file of the database has a name, which becomes the name of its module.
    if path.file_name().is_none() {
        error!("URI has no file name: {:?}", uri);
        return Err(ResponseError::new(
            ErrorCode::INVALID_PARAMS,
            format!("Not a file: {}", uri),
        ));
    }

    // Check if this is a fe.toml file
    let is_fe_toml = path
        .file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| name == "fe.toml");

    match kind {
        ChangeKind::Open(contents) => {
            debug!("file opened: {:?}", &path_str);
            if let Ok(url) = url::Url::from_file_path(&path) {
                backend
                    .db
                    .workspace()
                    .update(&mut backend.db, url, contents);
            }
        }
        ChangeKind::Create => {
            debug!("file created: {:?}", &path_str);
            let Some(contents) = read_file_text_optional(&path) else {
                error!("Failed to read file {}", path_str);
                return Ok(());
            };
            if let Ok(url) = url::Url::from_file_path(&path) {
                backend
                    .db
                    .workspace()
                    .update(&mut backend.db, url, contents);

                // If a fe.toml was created, discover and load all files in the new ingot
                if is_fe_toml && let Some(ingot_dir) = path.parent() {
                    load_ingot_files(backend, ingot_dir)?;
                }
            }
        }
        ChangeKind::Edit(contents) => {
            debug!("file edited: {:?}", &path_str);
            let contents = if let Some(text) = contents {
                text
            } else {
                let Some(contents) = read_file_text_optional(&path) else {
                    error!("Failed to read file {}", path_str);
                    return Ok(());
                };
                contents
            };
            if let Ok(url) = url::Url::from_file_path(&path) {
                backend
                    .db
                    .workspace()
                    .update(&mut backend.db, url, contents);

                // If fe.toml was modified, re-scan the ingot for any new files
                if is_fe_toml && let Some(ingot_dir) = path.parent() {
                    load_ingot_files(backend, ingot_dir)?;
                }
            }
        }
        ChangeKind::Delete => {
            debug!("file deleted: {:?}", path_str);
            if let Ok(url) = url::Url::from_file_path(&path) {
                backend.db.workspace().remove(&mut backend.db, &url);
            }

            // When a fe.toml is deleted, re-init the parent workspace so that
            // dependents get their diagnostics recomputed (the removed ingot's
            // imports will now fail in other members).
            if is_fe_toml {
                if let Ok(ingot_url) = Url::from_directory_path(path.parent().unwrap_or(&path)) {
                    backend
                        .db
                        .workspace()
                        .reconcile_assets(&mut backend.db, &ingot_url, &[]);
                    let workspace_root = backend
                        .db
                        .dependency_graph()
                        .workspace_roots(&backend.db)
                        .into_iter()
                        .filter(|root| {
                            ingot_url.as_str().starts_with(root.as_str()) && *root != ingot_url
                        })
                        .max_by_key(|root| root.as_str().len());

                    if let Some(ref workspace_root) = workspace_root {
                        info!(
                            "Re-initializing workspace {:?} after ingot deletion",
                            workspace_root
                        );
                        let _ = init_ingot(&mut backend.db, workspace_root);
                    }
                }

                sync_project_target(backend);

                emit_workspace_diagnostics(backend);
                return Ok(());
            }
        }
    }

    let _ = backend.client.emit(NeedsDiagnostics(uri));

    if backend.doc_reload_tx.is_some() {
        let _ = backend.client.emit(DocReloadRequest);
    }

    Ok(())
}

fn load_ingot_files(
    backend: &mut Backend,
    ingot_dir: &std::path::Path,
) -> Result<(), ResponseError> {
    debug!("Loading ingot files from: {:?}", ingot_dir);

    let ingot_url = Url::from_directory_path(ingot_dir).map_err(|_| {
        ResponseError::new(
            ErrorCode::INTERNAL_ERROR,
            format!("Invalid ingot path: {ingot_dir:?}"),
        )
    })?;

    // If this ingot is under a known workspace root, re-init the workspace so
    // that the new member gets registered and dependency edges from other
    // members (e.g. counter_test → counter) are established.
    let workspace_root = backend
        .db
        .dependency_graph()
        .workspace_roots(&backend.db)
        .into_iter()
        .filter(|root| ingot_url.as_str().starts_with(root.as_str()) && *root != ingot_url)
        .max_by_key(|root| root.as_str().len());

    if let Some(ref workspace_root) = workspace_root {
        info!(
            "Re-initializing workspace {:?} after new member ingot {:?}",
            workspace_root, ingot_dir
        );
        let had_diagnostics = init_ingot(&mut backend.db, workspace_root);
        if had_diagnostics {
            warn!(
                "Workspace re-initialization produced diagnostics for {:?}",
                workspace_root
            );
        }
    }

    let had_diagnostics = init_ingot(&mut backend.db, &ingot_url);
    if had_diagnostics {
        warn!(
            "Ingot initialization produced diagnostics for {:?}",
            ingot_dir
        );
    }

    if !backend.project_ingots.contains(&ingot_url) {
        backend.project_ingots.push(ingot_url);
    }
    sync_project_target(backend);

    emit_workspace_diagnostics(backend);

    Ok(())
}

fn emit_workspace_diagnostics(backend: &Backend) {
    // Embedded libraries are compiler-owned; source replacements still need checks.
    for (url, _) in backend.db.workspace().all_files(&backend.db) {
        if !is_embedded_builtin(&url) {
            let _ = backend.client.emit(NeedsDiagnostics(url));
        }
    }
}

pub async fn handle_files_need_diagnostics(
    backend: &Backend,
    message: FilesNeedDiagnostics,
) -> Result<(), ResponseError> {
    let t_handler = std::time::Instant::now();
    let FilesNeedDiagnostics(need_diagnostics) = message;
    let mut client = backend.client.clone();

    // Track all requested URIs so we can clear stale diagnostics for any that
    // don't appear in the computed diagnostics (e.g. deleted files, fixed errors)
    let mut pending_clear: FxHashMap<Url, Url> = need_diagnostics
        .iter()
        .map(|NeedsDiagnostics(uri)| {
            (
                backend.map_client_uri_to_internal(uri.clone()),
                backend.map_internal_uri_to_client(uri.clone()),
            )
        })
        .collect();

    let ingots_need_diagnostics: FxHashSet<_> = pending_clear
        .keys()
        .filter_map(|url| {
            backend
                .db
                .workspace()
                .containing_ingot(&backend.db, url.clone())
        })
        .collect();

    tracing::debug!(
        "[fe:timing] handle_files_need_diagnostics: {} URIs -> {} ingots",
        need_diagnostics.len(),
        ingots_need_diagnostics.len()
    );

    for ingot in ingots_need_diagnostics {
        // Test-only: trigger an induced panic to verify the catch_unwind
        // recovery path. This lives here (not in diagnostics_for_ingot) so
        // that unit tests calling diagnostics_for_ingot directly never
        // interact with the latch — only the full LSP handler path does.
        #[cfg(test)]
        if crate::lsp_diagnostics::FORCE_DIAGNOSTIC_PANIC
            .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            panic!("__test_induced_diagnostic_panic__");
        }

        // Wrap diagnostics computation in catch_unwind: analysis passes
        // (parsing, type checking, etc.) can panic on malformed intermediate
        // text during editing. Without this, a panic kills the Backend actor
        // and all subsequent LSP requests fail with SendError.
        use crate::lsp_diagnostics::LspDiagnostics;
        let diagnostics_map = match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            backend.db.diagnostics_for_ingot(ingot)
        })) {
            Ok(map) => map,
            Err(panic_info) => {
                // Salsa uses panics for query cancellation — never swallow them.
                if panic_info.is::<salsa::Cancelled>() {
                    std::panic::resume_unwind(panic_info);
                }
                let msg = panic_info
                    .downcast_ref::<&str>()
                    .copied()
                    .or_else(|| panic_info.downcast_ref::<String>().map(|s| s.as_str()))
                    .unwrap_or("<non-string panic>");
                error!("diagnostics_for_ingot panicked (skipping): {msg}");
                continue;
            }
        };

        for (internal_uri, diags) in diagnostics_map.iter() {
            pending_clear.remove(internal_uri);
            let uri = backend.map_internal_uri_to_client(internal_uri.clone());
            let mut diagnostic = diags.clone();
            map_related_info_uris(backend, &mut diagnostic);
            let diagnostics_params = async_lsp::lsp_types::PublishDiagnosticsParams {
                uri: uri.clone(),
                diagnostics: diagnostic,
                version: None,
            };
            if let Err(e) = client.publish_diagnostics(diagnostics_params) {
                error!("Failed to publish diagnostics for {}: {:?}", uri, e);
            }
        }
    }

    // Clear diagnostics for any requested URIs that weren't covered above
    for uri in pending_clear.into_values() {
        let diagnostics_params = async_lsp::lsp_types::PublishDiagnosticsParams {
            uri: uri.clone(),
            diagnostics: Vec::new(),
            version: None,
        };
        debug!("Clearing stale diagnostics for {:?}", uri);
        if let Err(e) = client.publish_diagnostics(diagnostics_params) {
            error!("Failed to clear diagnostics for {}: {:?}", uri, e);
        }
    }

    tracing::debug!(
        "[fe:timing] handle_files_need_diagnostics total: {:?}",
        t_handler.elapsed()
    );
    Ok(())
}

fn map_related_info_uris(backend: &Backend, diagnostics: &mut [async_lsp::lsp_types::Diagnostic]) {
    for diagnostic in diagnostics.iter_mut() {
        let Some(related) = diagnostic.related_information.as_mut() else {
            continue;
        };
        for info in related.iter_mut() {
            info.location.uri = backend.map_internal_uri_to_client(info.location.uri.clone());
        }
    }
}

pub async fn handle_doc_reload(
    backend: &Backend,
    _message: DocReloadExecute,
) -> Result<(), ResponseError> {
    if backend.doc_reload_tx.is_none() {
        return Ok(());
    }

    debug!("regenerating doc data for live reload");
    let t_start = std::time::Instant::now();

    // Bump generation so concurrent/stale regens get discarded
    let generation = backend
        .doc_reload_generation
        .fetch_add(1, std::sync::atomic::Ordering::Relaxed)
        + 1;
    let generation_ref = std::sync::Arc::clone(&backend.doc_reload_generation);

    // Run on the worker pool with a salsa snapshot — read-only, shares cached
    // query results with the Backend's db, no mutation needed.
    let outcome = backend
        .spawn_on_workers(move |db| {
            let result = semantic_indexing::doc::regenerate(db);
            (result, generation)
        })
        .await;

    match outcome {
        Ok(((doc_json, scip_json), completed_gen)) => {
            if completed_gen == generation_ref.load(std::sync::atomic::Ordering::Relaxed) {
                tracing::debug!(
                    "[fe:timing] doc reload regeneration: {:?}",
                    t_start.elapsed()
                );
                backend.notify_doc_reload(doc_json, scip_json);
            } else {
                debug!("doc reload: discarding stale result");
            }
        }
        Err(crate::backend::WorkerError::Panicked(msg)) => {
            error!("doc reload worker panicked: {msg}");
        }
        Err(crate::backend::WorkerError::Cancelled) => {
            debug!("doc reload: worker cancelled");
        }
    }
    Ok(())
}

pub async fn handle_hover_request(
    backend: &Backend,
    message: HoverParams,
) -> Result<Option<Hover>, ResponseError> {
    let url = backend.map_client_uri_to_internal(
        message
            .text_document_position_params
            .text_document
            .uri
            .clone(),
    );
    let Some(file) = backend.db.workspace().get(&backend.db, &url) else {
        warn!("handle_hover_request failed to get file for url: `{url}`");
        return Ok(None);
    };

    debug!("handling hover request in file: {:?}", file);
    let (response, doc_path) = hover_helper(&backend.db, file, message).unwrap_or_else(|e| {
        error!("Error handling hover: {:?}", e);
        (None, None)
    });

    if let Some(path) = doc_path {
        backend.notify_doc_navigate(path);
    }
    debug!("sending hover response: {:?}", response);
    Ok(response)
}

pub async fn handle_shutdown(_backend: &Backend, _message: ()) -> Result<(), ResponseError> {
    info!("received shutdown request");
    Ok(())
}

pub async fn handle_formatting(
    backend: &Backend,
    params: DocumentFormattingParams,
) -> Result<Option<Vec<TextEdit>>, ResponseError> {
    if backend.is_virtual_uri(&params.text_document.uri) {
        return Ok(None);
    }

    let url = backend.map_client_uri_to_internal(params.text_document.uri);

    let Some(file) = backend.db.workspace().get(&backend.db, &url) else {
        warn!("handle_formatting: file not found `{url}`");
        return Ok(None);
    };

    let source = file.text(&backend.db);

    match fmt::format_str(source, &fmt::Config::default()) {
        Ok(formatted) => {
            let end_line = source.split('\n').count().saturating_sub(1) as u32;
            let end_character = source.rsplit('\n').next().map_or(0, |l| l.len()) as u32;
            let range = Range {
                start: Position {
                    line: 0,
                    character: 0,
                },
                end: Position {
                    line: end_line,
                    character: end_character,
                },
            };
            Ok(Some(vec![TextEdit {
                range,
                new_text: formatted,
            }]))
        }
        Err(fmt::FormatError::ParseErrors(errs)) => {
            info!("formatting skipped: {} parse error(s)", errs.len());
            Ok(None)
        }
        Err(fmt::FormatError::Io(_)) => Ok(None),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    fn folder(path: &std::path::Path) -> WorkspaceFolder {
        WorkspaceFolder {
            uri: Url::from_directory_path(path).unwrap(),
            name: "workspace".to_string(),
        }
    }

    fn missing_current_dir() -> std::io::Result<PathBuf> {
        Err(std::io::Error::new(
            std::io::ErrorKind::NotFound,
            "the directory was removed",
        ))
    }

    #[test]
    fn the_first_workspace_folder_is_the_root() {
        let first = std::env::temp_dir().join("first");
        let second = std::env::temp_dir().join("second");
        let root = workspace_root(
            Some(vec![folder(&first), folder(&second)]),
            missing_current_dir,
        )
        .unwrap();
        assert_eq!(root, first);
    }

    #[test]
    fn the_current_directory_is_the_root_without_a_usable_workspace_folder() {
        let current = std::env::temp_dir().join("current");
        let current_dir = || Ok(current.clone());
        assert_eq!(workspace_root(None, current_dir).unwrap(), current);
        // A folder that is not a local path cannot be analyzed.
        let remote = WorkspaceFolder {
            uri: Url::parse("https://example.com/workspace").unwrap(),
            name: "workspace".to_string(),
        };
        assert_eq!(
            workspace_root(Some(vec![remote]), current_dir).unwrap(),
            current
        );
    }

    #[test]
    fn a_missing_current_directory_is_an_error() {
        let error = workspace_root(None, missing_current_dir).unwrap_err();
        assert_eq!(error.code, ErrorCode::INVALID_PARAMS);
        assert!(error.message.contains("the directory was removed"));
    }
}
