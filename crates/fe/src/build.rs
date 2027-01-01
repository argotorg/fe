#[cfg(feature = "cranelift")]
use crate::native::{archive_objects, link_executable};
use std::{
    collections::{BTreeMap, BTreeSet, HashMap, HashSet},
    fs,
};

use camino::{Utf8Path, Utf8PathBuf};
use codegen::{OptLevel, Optimization, RunsTarget, SonatinaContractBytecode};
#[cfg(feature = "sp1")]
use common::cache::cache_dir;
#[cfg(feature = "cranelift")]
use common::compilation::Platform;
use common::{
    InputDb,
    config::{
        ArithmeticMode, Config, DependencyArithmeticMode, resolve_dependency_arithmetic_mode,
    },
    dependencies::WorkspaceMemberRecord,
    file::IngotFileKind,
    ingot::{IngotBaseUrl, IngotKind},
};
use driver::DriverDataBase;
use driver::cli_target::{CliTarget, resolve_cli_target};
use driver::project_target::dependency_target_mismatch;
use hir::hir_def::{HirIngot, TopLevelMod};
use hir::lower::map_file_to_mod;
use mir::build_runtime_package;
use smol_str::SmolStr;
#[cfg(feature = "sp1")]
use sonatina_sp1::{Sp1Runtime, Sp1Toolchain};
use tiny_keccak::{Hasher, Keccak};
use url::Url;

#[cfg(any(feature = "sp1", feature = "wasm"))]
use crate::dependency_diagnostics::CompileError;
use crate::{
    BuildBackend, BuildEmit,
    dependency_diagnostics::{CompilationDiagnostics, DependencyIssues, emit_lowering_error},
    report::{
        ReportStaging, copy_input_into_report, create_dir_all_utf8, create_report_staging_root,
        enable_panic_report, normalize_report_out_path, tar_gz_dir, write_report_meta,
    },
    workspace_ingot::{
        INGOT_REQUIRES_WORKSPACE_ROOT, WorkspaceMemberRef, ingot_has_source_files,
        select_workspace_member_paths,
    },
};

#[derive(Debug, Default, Clone, Copy)]
struct BuildSummary {
    had_errors: bool,
}

#[derive(Debug, Clone)]
struct BuildReportContext {
    root_dir: Utf8PathBuf,
}

#[derive(Debug, Default)]
struct IngotBuildAnalysis {
    contract_names: Vec<String>,
    /// The names written in the source, which `--contract` also accepts.
    source_names: Vec<String>,
    abi_artifact_names: Vec<String>,
}

#[derive(Debug, Clone, Copy)]
struct EmitSelection {
    bytecode: bool,
    runtime_bytecode: bool,
    ir: bool,
    abi: bool,
    metadata: bool,
    sizes: bool,
    executable: bool,
    object: bool,
    staticlib: bool,
    elf: bool,
    wasm: bool,
}

impl EmitSelection {
    fn from_requested(requested: &[BuildEmit]) -> Self {
        let mut selection = Self {
            bytecode: false,
            runtime_bytecode: false,
            ir: false,
            abi: false,
            metadata: false,
            sizes: false,
            executable: false,
            object: false,
            staticlib: false,
            elf: false,
            wasm: false,
        };
        for emit in requested {
            match emit {
                BuildEmit::Bytecode => selection.bytecode = true,
                BuildEmit::RuntimeBytecode => selection.runtime_bytecode = true,
                BuildEmit::Ir => selection.ir = true,
                BuildEmit::Abi => selection.abi = true,
                BuildEmit::Metadata => selection.metadata = true,
                BuildEmit::Sizes => selection.sizes = true,
                BuildEmit::Executable => selection.executable = true,
                BuildEmit::Object => selection.object = true,
                BuildEmit::Staticlib => selection.staticlib = true,
                BuildEmit::Elf => selection.elf = true,
                BuildEmit::Wasm => selection.wasm = true,
            }
        }
        selection
    }

    fn writes_any_bytecode(self) -> bool {
        self.bytecode || self.runtime_bytecode || self.sizes
    }

    /// Native library output, of the `#[unsafe(export)]` functions only.
    fn library(self) -> bool {
        self.object || self.staticlib
    }
}

/// Host code linked into native executables: object files and archives by
/// path, and libraries by name, as the C compiler's `-l<name>`.
#[derive(Debug, Default, Clone, Copy)]
pub struct NativeLink<'a> {
    pub paths: &'a [Utf8PathBuf],
    pub libraries: &'a [String],
}

impl NativeLink<'_> {
    fn is_empty(self) -> bool {
        self.paths.is_empty() && self.libraries.is_empty()
    }
}

pub(crate) fn optimization_settings(
    backend: BuildBackend,
    level: Option<&str>,
    runs: Option<RunsTarget>,
) -> Result<Optimization, String> {
    let Some(runs) = runs else {
        return crate::effective_opt_level(level).map(Into::into);
    };
    if !matches!(backend, BuildBackend::Sonatina) {
        return Err("`--optimize-runs` requires the Sonatina EVM backend".into());
    }
    let level = level.unwrap_or("2").parse()?;
    match level {
        OptLevel::O0 => Err("--optimize-runs cannot be used with -O 0".into()),
        OptLevel::Os => Err(
            "--optimize-runs cannot be used with -O s; use --optimize-runs 0 to favor size".into(),
        ),
        OptLevel::O1 | OptLevel::O2 => Ok(Optimization {
            level,
            runs: Some(runs),
        }),
    }
}

fn optimizer_metadata(optimization: Optimization) -> serde_json::Value {
    let mut settings = serde_json::json!({ "level": optimization.level.to_string() });
    if let Some(runs) = optimization.runs {
        settings["runs"] = match runs {
            RunsTarget::Finite(n) => n.into(),
            RunsTarget::MaxRuntime => "max".into(),
        };
    }
    settings
}

fn create_build_report_staging() -> Result<ReportStaging, String> {
    create_report_staging_root("target/fe-build-report-staging", "fe-build-report")
}

fn validate_build_request(
    backend: BuildBackend,
    ingot: Option<&str>,
    contract: Option<&str>,
    emit: EmitSelection,
    link: NativeLink<'_>,
    wasm_stack_size: Option<u32>,
) -> Result<(), String> {
    #[cfg(not(feature = "sp1"))]
    let _ = ingot;
    #[cfg(not(feature = "cranelift"))]
    let _ = contract;

    if emit.elf && backend.name() != "sp1" {
        return Err("`--emit elf` requires `--backend sp1`".to_string());
    }
    if !link.is_empty() && !(backend.is_native() && emit.executable) {
        return Err(
            "`--link` and `--link-lib` require `--backend native` and `--emit executable`"
                .to_string(),
        );
    }
    if emit.wasm && backend.name() != "wasm" {
        return Err("`--emit wasm` requires `--backend wasm`".to_string());
    }
    if wasm_stack_size.is_some() && !backend.is_wasm() {
        return Err("`--wasm-stack-size` requires `--backend wasm`".to_string());
    }

    match backend {
        BuildBackend::Sonatina if emit.executable => {
            Err("`--emit executable` requires `--backend native`".to_string())
        }
        BuildBackend::Sonatina if emit.library() => {
            Err("`--emit object` and `--emit staticlib` require `--backend native`".to_string())
        }
        BuildBackend::Sonatina => Ok(()),
        #[cfg(feature = "cranelift")]
        BuildBackend::Native if contract.is_some() => {
            Err("native output does not support `--contract`".to_string())
        }
        #[cfg(feature = "cranelift")]
        BuildBackend::Native if emit.writes_any_bytecode() || emit.abi || emit.metadata => Err(
            "native backend only supports `--emit executable`, `--emit object`, `--emit staticlib` and `--emit ir`"
                .to_string(),
        ),
        #[cfg(feature = "cranelift")]
        BuildBackend::Native if emit.executable && emit.library() => Err(
            "`--emit executable` cannot be combined with `--emit object` or `--emit staticlib`, which build a library without `main`"
                .to_string(),
        ),
        #[cfg(feature = "cranelift")]
        BuildBackend::Native
            if (emit.executable || emit.library()) && Platform::host().is_none() =>
        {
            Err(format!(
                "native executable and library output requires one of these hosts: {}",
                Platform::supported_hosts()
            ))
        }
        #[cfg(feature = "cranelift")]
        BuildBackend::Native => Ok(()),
        #[cfg(feature = "sp1")]
        BuildBackend::Sp1 if ingot.is_some() || contract.is_some() => {
            Err("SP1 output does not support `--ingot` or `--contract`".to_string())
        }
        #[cfg(feature = "sp1")]
        BuildBackend::Sp1
            if emit.writes_any_bytecode()
                || emit.abi
                || emit.metadata
                || emit.executable
                || emit.library() =>
        {
            Err("SP1 backend only supports `--emit elf` and `--emit ir`".to_string())
        }
        #[cfg(feature = "sp1")]
        BuildBackend::Sp1 => Ok(()),
        #[cfg(feature = "wasm")]
        BuildBackend::Wasm if contract.is_some() => {
            Err("WebAssembly output does not support `--contract`".to_string())
        }
        #[cfg(feature = "wasm")]
        BuildBackend::Wasm
            if emit.writes_any_bytecode()
                || emit.abi
                || emit.metadata
                || emit.executable
                || emit.library() =>
        {
            Err("WebAssembly backend only supports `--emit wasm` and `--emit ir`".to_string())
        }
        #[cfg(feature = "wasm")]
        BuildBackend::Wasm => Ok(()),
    }
}

fn write_report_file(report: &BuildReportContext, rel: &str, contents: &str) {
    let path = report.root_dir.join(rel);
    if let Some(parent) = path.parent() {
        let _ = std::fs::create_dir_all(parent.as_std_path());
    }
    let _ = std::fs::write(path.as_std_path(), contents);
}

#[allow(clippy::too_many_arguments)]
fn write_build_manifest(
    report: &BuildReportContext,
    path: &Utf8PathBuf,
    ingot: Option<&str>,
    force_standalone: bool,
    contract: Option<&str>,
    backend: BuildBackend,
    optimization: Optimization,
    emit: EmitSelection,
    out_dir: Option<&Utf8PathBuf>,
    has_errors: bool,
) {
    let mut out = String::new();
    out.push_str("fe build report\n");
    out.push_str(&format!("path: {path}\n"));
    out.push_str(&format!("ingot: {}\n", ingot.unwrap_or("<all>")));
    out.push_str(&format!("standalone: {force_standalone}\n"));
    out.push_str(&format!("contract: {}\n", contract.unwrap_or("<all>")));
    out.push_str(&format!("backend: {}\n", backend.name()));
    out.push_str(&format!("opt_level: {}\n", optimization.level));
    if let Some(runs) = optimization.runs {
        out.push_str(&format!("optimize_runs: {runs}\n"));
    }
    out.push_str(&format!("emit: {}\n", describe_emit_selection(emit)));
    out.push_str(&format!(
        "out_dir: {}\n",
        out_dir.map_or("<default>", |p| p.as_str())
    ));
    out.push_str(&format!(
        "status: {}\n",
        if has_errors { "failed" } else { "ok" }
    ));
    out.push_str(&format!("fe_version: {}\n", env!("CARGO_PKG_VERSION")));
    write_report_file(report, "manifest.txt", &out);
}

fn report_scope_dir(report: Option<&BuildReportContext>, scope: &str) -> Option<Utf8PathBuf> {
    let report = report?;
    let dir = report
        .root_dir
        .join("artifacts")
        .join(sanitize_filename(scope));
    let _ = create_dir_all_utf8(&dir);
    Some(dir)
}

/// Evaluates and atomically writes one or more `--emit-artifact ROOT=FILE`
/// compile-time constant roots without invoking any codegen backend or
/// external tool.
pub(crate) fn build_artifacts(
    path: &Utf8PathBuf,
    ingot: Option<&str>,
    force_standalone: bool,
    specs: &[String],
    out_dir: Option<&Utf8PathBuf>,
    profile: &str,
    recovery_mode: bool,
) -> Result<(), String> {
    let mut parsed = Vec::with_capacity(specs.len());
    let mut seen_leaves = HashSet::new();
    for spec in specs {
        let Some((root_path, leaf_name)) = spec.split_once('=') else {
            return Err(format!(
                "Error: invalid `--emit-artifact` value `{spec}`; expected `ROOT=FILE`"
            ));
        };
        if root_path.is_empty() {
            return Err(format!(
                "Error: empty constant root path in `--emit-artifact {spec}`"
            ));
        }
        driver::artifact::validate_leaf_name(leaf_name).map_err(|e| format!("Error: {e}"))?;
        if !seen_leaves.insert(leaf_name.to_ascii_lowercase()) {
            return Err(format!(
                "Error: duplicate or case-colliding `--emit-artifact` output file `{leaf_name}`"
            ));
        }
        parsed.push((root_path.to_string(), leaf_name.to_string()));
    }

    let (target, platform) = crate::check_target(None, path, ingot, force_standalone);
    let mut db = DriverDataBase::default();
    crate::configure_database(&mut db, profile, recovery_mode, target, platform);

    let cli_target = resolve_cli_target(&mut db, path, force_standalone)
        .map_err(|message| format!("Error: {message}"))?;

    let (top_mod, default_out_dir, source_files) = match cli_target {
        CliTarget::StandaloneFile(file_path) => {
            if ingot.is_some() {
                return Err(format!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}"));
            }
            let canonical = file_path
                .canonicalize_utf8()
                .map_err(|e| format!("Error: Cannot canonicalize {file_path}: {e}"))?;
            let url = Url::from_file_path(&canonical)
                .map_err(|()| format!("Error: Invalid file path: {file_path}"))?;
            let content = fs::read_to_string(&file_path)
                .map_err(|e| format!("Error: Failed to read file {file_path}: {e}"))?;
            db.workspace().touch(&mut db, url.clone(), Some(content));
            let file = db
                .workspace()
                .get(&db, &url)
                .ok_or_else(|| format!("Error: Could not process file {file_path}"))?;
            let top_mod = db.top_mod(file);
            let default_out = canonical
                .parent()
                .map_or_else(|| Utf8PathBuf::from("out"), |p| p.join("out"));
            (top_mod, default_out, vec![canonical])
        }
        CliTarget::Directory(dir_path) => {
            let canonical = dir_path.canonicalize_utf8().map_err(|e| {
                format!("Error: Invalid or non-existent directory path: {dir_path}: {e}")
            })?;
            if !canonical.join("fe.toml").is_file() {
                if ingot.is_some() {
                    return Err(format!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}"));
                }
                return Err(format!(
                    "Error: No fe.toml file found in the provided directory: {canonical}"
                ));
            }
            let url = Url::from_directory_path(canonical.as_str())
                .map_err(|()| format!("Error: Invalid directory path: {dir_path}"))?;
            if driver::init_ingot(&mut db, &url) {
                return Err(format!("Error: Failed to initialize ingot at {canonical}"));
            }
            let config_text = fs::read_to_string(canonical.join("fe.toml"))
                .map_err(|e| format!("Error: Failed to read {canonical}/fe.toml: {e}"))?;
            let config = Config::parse(&config_text)
                .map_err(|e| format!("Error: Failed to parse {canonical}/fe.toml: {e}"))?;

            let (ingot_url, target_dir) = match config {
                Config::Ingot(_) => {
                    if ingot.is_some() {
                        return Err(format!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}"));
                    }
                    (url, canonical.clone())
                }
                Config::Workspace(_) => {
                    let mut members = db.dependency_graph().workspace_member_records(&db, &url);
                    members.sort_by(|a, b| a.path.cmp(&b.path));
                    let selected = select_workspace_member_paths(
                        &canonical,
                        &canonical,
                        members.iter().map(|m| {
                            WorkspaceMemberRef::new(m.path.as_path(), Some(m.name.as_str()))
                        }),
                        ingot,
                    )
                    .map_err(|e| format!("Error: {e}"))?;
                    if selected.len() != 1 {
                        return Err(
                            "Error: `--emit-artifact` on a workspace requires `-i <ingot>` to select one member"
                                .to_string(),
                        );
                    }
                    let member_dir = selected[0].clone();
                    let member_url = Url::from_directory_path(member_dir.as_str())
                        .map_err(|()| format!("Error: Invalid member path: {member_dir}"))?;
                    (member_url, member_dir)
                }
            };

            if let Some(mismatch) = dependency_target_mismatch(&db, &ingot_url) {
                return Err(format!("Error: {mismatch}"));
            }
            let resolved_ingot = db
                .workspace()
                .containing_ingot(&db, ingot_url.clone())
                .ok_or_else(|| "Error: Could not resolve ingot from directory".to_string())?;
            if !ingot_has_source_files(&db, resolved_ingot) {
                return Err(format!(
                    "Error: Could not find source files for ingot {ingot_url}"
                ));
            }
            let source_files = collect_artifact_source_files(&db, resolved_ingot, &canonical);
            (
                resolved_ingot.root_mod(&db),
                target_dir.join("out"),
                source_files,
            )
        }
    };

    // Evaluate all requested roots and preflight all destination paths before
    // writing any file. Each file is replaced atomically; an OS I/O error
    // during a later file write can still leave earlier files updated.
    let mut produced = Vec::with_capacity(parsed.len());
    for (root_path, leaf_name) in &parsed {
        let artifact = driver::artifact::produce_const_artifact(&db, top_mod, root_path)
            .map_err(|err| err.format(&db).trim_end().to_string())?;
        produced.push((leaf_name, artifact));
    }

    let final_out_dir = out_dir.cloned().unwrap_or(default_out_dir);
    for (leaf_name, _) in &produced {
        driver::artifact::preflight_materialize_artifact(&final_out_dir, leaf_name, &source_files)
            .map_err(|err| format!("Error: {err}"))?;
    }
    for (leaf_name, artifact) in &produced {
        driver::artifact::materialize_artifact(artifact, &final_out_dir, leaf_name, &source_files)
            .map_err(|err| format!("Error: {err}"))?;
    }

    Ok(())
}

fn collect_artifact_source_files(
    db: &DriverDataBase,
    root_ingot: hir::Ingot<'_>,
    fallback_dir: &Utf8Path,
) -> Vec<Utf8PathBuf> {
    let mut files = Vec::new();
    let fallback_manifest = fallback_dir.join("fe.toml");
    if fallback_manifest.exists() {
        files.push(fallback_manifest);
    }
    let mut seen = HashSet::new();
    let mut pending = std::collections::VecDeque::new();
    pending.push_back(root_ingot.base(db).clone());
    while let Some(url) = pending.pop_front() {
        if !seen.insert(url.clone()) || common::stdlib::is_embedded_builtin(&url) {
            continue;
        }
        let Some(ingot) = db.workspace().containing_ingot(db, url.clone()) else {
            continue;
        };
        if let Ok(path) = url.to_file_path()
            && let Ok(utf8) = Utf8PathBuf::from_path_buf(path)
        {
            let manifest = utf8.join("fe.toml");
            if manifest.exists() {
                files.push(manifest);
            }
        }
        for (file_url, file) in ingot.files(db).iter() {
            if let Ok(path) = file_url.to_file_path()
                && let Ok(utf8) = Utf8PathBuf::from_path_buf(path)
            {
                files.push(utf8);
            } else if let Some(path) = file.path(db) {
                files.push(path.clone());
            }
        }
        pending.extend(ingot.dependencies(db).iter().map(|(_, dep)| dep.clone()));
    }
    files
}

/// Evaluates and runs a single `fe build` request. Exits the process on error.
#[allow(clippy::too_many_arguments)]
pub fn build(
    path: &Utf8PathBuf,
    ingot: Option<&str>,
    force_standalone: bool,
    contract: Option<&str>,
    backend: BuildBackend,
    optimization: Optimization,
    emit: &[BuildEmit],
    link: NativeLink<'_>,
    wasm_stack_size: Option<u32>,
    out_dir: Option<&Utf8PathBuf>,
    profile: &str,
    report_out: Option<&Utf8PathBuf>,
    report_failed_only: bool,
    use_recovery_mode: bool,
) {
    let emit = EmitSelection::from_requested(emit);
    if let Err(err) = validate_build_request(backend, ingot, contract, emit, link, wasm_stack_size)
    {
        eprintln!("Error: {err}");
        std::process::exit(1);
    }
    let mut db = backend.database(profile, use_recovery_mode);

    let report_root = match report_out
        .map(|out| -> Result<_, String> {
            let staging = create_build_report_staging()?;
            let out = normalize_report_out_path(out)?;
            Ok((out, staging))
        })
        .transpose()
    {
        Ok(v) => v,
        Err(err) => {
            eprintln!("Error: {err}");
            std::process::exit(1);
        }
    };

    let report_ctx = match report_root
        .as_ref()
        .map(|(_, staging)| -> Result<_, String> {
            let root = &staging.root_dir;
            create_dir_all_utf8(&root.join("inputs"))?;
            create_dir_all_utf8(&root.join("artifacts"))?;
            create_dir_all_utf8(&root.join("errors"))?;
            write_report_meta(root, "fe build report", None);
            Ok(BuildReportContext {
                root_dir: root.clone(),
            })
        })
        .transpose()
    {
        Ok(v) => v,
        Err(err) => {
            eprintln!("Error: {err}");
            std::process::exit(1);
        }
    };

    let _panic_guard = report_ctx
        .as_ref()
        .map(|report| enable_panic_report(report.root_dir.join("errors/panic_full.txt")));

    let target = match resolve_cli_target(&mut db, path, force_standalone) {
        Ok(target) => target,
        Err(message) => {
            eprintln!("Error: {message}");
            if let Some(report) = report_ctx.as_ref() {
                write_report_file(report, "errors/cli_target.txt", &format!("{message}\n"));
            }
            if let Some((out, staging)) = report_root {
                let has_errors = true;
                if report_ctx.as_ref().is_some() && (!report_failed_only || has_errors) {
                    write_build_manifest(
                        report_ctx.as_ref().expect("report ctx"),
                        path,
                        ingot,
                        force_standalone,
                        contract,
                        backend,
                        optimization,
                        emit,
                        out_dir,
                        has_errors,
                    );
                    if let Err(err) = tar_gz_dir(&staging.root_dir, &out) {
                        eprintln!("Error: failed to write report `{out}`: {err}");
                        eprintln!("Report staging directory left at `{}`", staging.temp_dir);
                    } else {
                        let _ = std::fs::remove_dir_all(&staging.temp_dir);
                        println!("wrote report: {out}");
                    }
                } else {
                    let _ = std::fs::remove_dir_all(&staging.temp_dir);
                }
            }
            std::process::exit(1);
        }
    };

    if let Some(report) = report_ctx.as_ref() {
        let inputs_dir = report.root_dir.join("inputs");
        let source = match &target {
            CliTarget::StandaloneFile(file) => file,
            CliTarget::Directory(dir) => dir,
        };
        if let Err(err) = copy_input_into_report(source, &inputs_dir) {
            write_report_file(report, "errors/report_inputs.txt", &format!("{err}\n"));
        }
    }

    let had_errors = match target {
        CliTarget::StandaloneFile(file_path) => build_file(
            &mut db,
            &file_path,
            ingot,
            contract,
            backend,
            optimization,
            emit,
            link,
            wasm_stack_size,
            out_dir,
            report_ctx.as_ref(),
        ),
        #[cfg(feature = "sp1")]
        CliTarget::Directory(_) if matches!(backend, BuildBackend::Sp1) => {
            eprintln!("Error: sp1 executable output only supports standalone `.fe` files");
            true
        }
        CliTarget::Directory(dir_path) => build_directory(
            &mut db,
            &dir_path,
            ingot,
            contract,
            None,
            backend,
            optimization,
            emit,
            link,
            wasm_stack_size,
            out_dir,
            report_ctx.as_ref(),
        ),
    };

    if let Some((out, staging)) = report_root {
        let should_write = !report_failed_only || had_errors;
        if should_write {
            write_build_manifest(
                report_ctx.as_ref().expect("report ctx"),
                path,
                ingot,
                force_standalone,
                contract,
                backend,
                optimization,
                emit,
                out_dir,
                had_errors,
            );
            if let Err(err) = tar_gz_dir(&staging.root_dir, &out) {
                eprintln!("Error: failed to write report `{out}`: {err}");
                eprintln!("Report staging directory left at `{}`", staging.temp_dir);
            } else {
                // Best-effort cleanup.
                let _ = std::fs::remove_dir_all(&staging.temp_dir);
                println!("wrote report: {out}");
            }
        } else {
            let _ = std::fs::remove_dir_all(&staging.temp_dir);
        }
    }

    if had_errors {
        std::process::exit(1);
    }
}

/// `fe build --from-metadata`: rebuild from a `metadata.json` recompilation
/// input instead of a source tree. Reads the metadata (from a file, or stdin
/// for `-`), materializes the recorded project into a temporary directory,
/// and runs the normal ingot build on it. Exits the process on failure.
#[allow(clippy::too_many_arguments)]
pub fn build_from_metadata(
    input: &Utf8Path,
    contract: Option<&str>,
    optimize: Option<&str>,
    optimize_runs: Option<RunsTarget>,
    emit: &[BuildEmit],
    out_dir: Option<&Utf8PathBuf>,
    profile: &str,
    use_recovery_mode: bool,
) {
    let backend = BuildBackend::Sonatina;
    let emit = EmitSelection::from_requested(emit);
    if let Err(err) =
        validate_build_request(backend, None, contract, emit, NativeLink::default(), None)
    {
        eprintln!("Error: {err}");
        std::process::exit(1);
    }
    let metadata = match crate::metadata_input::read_metadata(input) {
        Ok(metadata) => metadata,
        Err(err) => {
            eprintln!("Error: {err}");
            std::process::exit(1);
        }
    };
    if let Err(err) = crate::metadata_input::validate_metadata(&metadata) {
        eprintln!("Error: {err}");
        std::process::exit(1);
    }

    // Exact reproduction is only guaranteed with the same compiler version.
    if let Some(version) = metadata["compiler"]["version"].as_str() {
        let running = env!("CARGO_PKG_VERSION");
        if version != running {
            eprintln!(
                "Warning: metadata was produced by fe {version}, but this is fe {running}; \
                 the rebuilt bytecode may differ from the original"
            );
        }
    }
    // Non-release builds share a package version; the recorded commit pins the
    // exact source revision.
    if let (Some(recorded), Some(running)) = (
        metadata["compiler"]["commit"].as_str(),
        option_env!("FE_GIT_HASH").filter(|hash| !hash.is_empty()),
    ) && recorded != running
    {
        eprintln!(
            "Warning: metadata was produced by fe commit {recorded}, but this is fe commit \
             {running}; the rebuilt bytecode may differ from the original"
        );
    }

    // The metadata's optimizer level is the default; an explicit `-O` wins.
    let recorded_level = metadata["settings"]["optimizer"]["level"].as_str();
    let level = match (optimize, recorded_level) {
        (Some(flag), Some(recorded)) if flag != recorded => {
            eprintln!(
                "Warning: -O {flag} overrides optimizer level {recorded} recorded in the \
                 metadata; the rebuilt bytecode will not match the verified artifact"
            );
            flag
        }
        (Some(flag), _) => flag,
        (None, Some(recorded)) => recorded,
        (None, None) => "1",
    };
    let recorded_runs = match metadata["settings"]["optimizer"].get("runs") {
        None => None,
        Some(value) if value == "max" => Some(RunsTarget::MaxRuntime),
        Some(value) => Some(RunsTarget::Finite(value.as_u64().unwrap_or_else(|| {
            eprintln!("Error: metadata optimizer runs must be a non-negative integer or `max`");
            std::process::exit(1);
        }))),
    };
    let runs = match (optimize_runs, recorded_runs) {
        (Some(flag), Some(recorded)) if flag != recorded => {
            eprintln!(
                "Warning: --optimize-runs {flag} overrides optimizer runs {recorded} recorded in the metadata"
            );
            Some(flag)
        }
        (Some(flag), None) => {
            eprintln!(
                "Warning: --optimize-runs {flag} overrides the default optimizer policy used by the metadata"
            );
            Some(flag)
        }
        (None, Some(_)) if matches!(optimize, Some("0" | "s")) => {
            eprintln!("Warning: -O {level} disables the optimizer runs recorded in the metadata");
            None
        }
        _ => optimize_runs.or(recorded_runs),
    };
    let optimization = match optimization_settings(backend, Some(level), runs) {
        Ok(level) => level,
        Err(err) => {
            eprintln!("Error: {err}");
            std::process::exit(1);
        }
    };

    // Default target: the contract recorded in `compilationTarget`; an
    // explicit `--contract` overrides it.
    let compilation_target = &metadata["settings"]["compilationTarget"];
    let recorded_target = if compilation_target.is_null() {
        None
    } else {
        let target = compilation_target
            .as_object()
            .filter(|target| target.len() == 1)
            .and_then(|target| {
                let (path, name) = target.iter().next()?;
                Some((path.clone(), name.as_str()?.to_string()))
            });
        if target.is_none() {
            eprintln!(
                "Error: `settings.compilationTarget` must contain exactly one \
                 source-path/contract-name pair"
            );
            std::process::exit(1);
        }
        target
    };
    let contract = contract
        .map(str::to_string)
        .or_else(|| recorded_target.as_ref().map(|(_, name)| name.clone()));
    // The recorded source path and the contract's path in that file identify
    // the target; they only apply while building the recorded contract.
    // Standalone-target metadata keys its source by bare file basename, which
    // `reconstruct_project` materializes under `src/`; mirror that so the path
    // resolves in the rebuilt ingot.
    let target_source = recorded_target
        .filter(|(_, name)| contract.as_deref() == Some(name))
        .map(|(path, _)| {
            if path.contains('/') {
                path
            } else {
                format!("src/{path}")
            }
        });

    let temp = match tempfile::Builder::new()
        .prefix("fe-from-metadata")
        .tempdir()
    {
        Ok(temp) => temp,
        Err(err) => {
            eprintln!("Error: Failed to create temporary project directory: {err}");
            std::process::exit(1);
        }
    };
    let Some(temp_root) = Utf8Path::from_path(temp.path()) else {
        eprintln!("Error: temporary project directory path is not valid UTF-8");
        std::process::exit(1);
    };
    let root_dir = match crate::metadata_input::reconstruct_project(&metadata, temp_root) {
        Ok(dir) => dir,
        Err(err) => {
            eprintln!("Error: {err}");
            std::process::exit(1);
        }
    };

    let out_dir = out_dir.cloned().unwrap_or_else(|| Utf8PathBuf::from("out"));

    let mut db = backend.database(profile, use_recovery_mode);

    let had_errors = build_directory(
        &mut db,
        &root_dir,
        None,
        contract.as_deref(),
        target_source.as_deref(),
        backend,
        optimization,
        emit,
        NativeLink::default(),
        None,
        Some(&out_dir),
        None,
    );

    drop(temp);
    if had_errors {
        std::process::exit(1);
    }
}

#[allow(clippy::too_many_arguments)]
fn build_file(
    db: &mut DriverDataBase,
    file_path: &Utf8PathBuf,
    ingot: Option<&str>,
    contract: Option<&str>,
    backend: BuildBackend,
    optimization: Optimization,
    emit: EmitSelection,
    link: NativeLink<'_>,
    wasm_stack_size: Option<u32>,
    out_dir: Option<&Utf8PathBuf>,
    report: Option<&BuildReportContext>,
) -> bool {
    if ingot.is_some() {
        eprintln!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}");
        return true;
    }

    let Ok(canonical) = file_path.canonicalize_utf8() else {
        eprintln!("Error: Invalid file path: {file_path}");
        return true;
    };

    let Ok(url) = Url::from_file_path(canonical.as_std_path()) else {
        eprintln!("Error: Invalid file path: {file_path}");
        return true;
    };

    let content = match fs::read_to_string(&canonical) {
        Ok(content) => content,
        Err(err) => {
            eprintln!("Error: Failed to read file {file_path}: {err}");
            return true;
        }
    };

    db.workspace().touch(db, url.clone(), Some(content));

    let Some(file) = db.workspace().get(db, &url) else {
        eprintln!("Error: Could not process file {file_path}");
        return true;
    };

    let top_mod = db.top_mod(file);
    let diagnostics = CompilationDiagnostics::for_top_mod(db, top_mod, &url);
    let mut has_errors = false;
    if !diagnostics.hir.is_empty() {
        diagnostics.hir.emit(db);
        has_errors = diagnostics.hir.has_errors(db);
    }
    let dependency_has_errors = emit_dependency_diagnostics(db, &diagnostics.dependencies);
    has_errors |= dependency_has_errors;
    if !diagnostics.mir.is_empty() {
        db.emit_complete_diagnostics(&diagnostics.mir);
        has_errors |= diagnostics.mir_has_errors();
    }
    if has_errors {
        return true;
    }

    let default_out_dir = canonical
        .parent()
        .map_or_else(|| Utf8PathBuf::from("out"), |parent| parent.join("out"));
    let out_dir = out_dir.cloned().unwrap_or(default_out_dir);
    let ir_file_stem = canonical.file_stem().map_or_else(
        || "module".to_string(),
        |stem| sanitize_name_with_default(stem, "module"),
    );
    let report_dir = report_scope_dir(
        report,
        &format!(
            "file-{}",
            canonical
                .file_stem()
                .map_or_else(|| "build".to_string(), |s| s.to_string())
        ),
    );
    build_top_mod(
        db,
        top_mod,
        contract,
        backend,
        optimization,
        emit,
        link,
        wasm_stack_size,
        &out_dir,
        &out_dir,
        ir_file_stem.as_str(),
        true,
        report_dir.as_ref(),
    )
    .had_errors
}

#[allow(clippy::too_many_arguments)]
fn build_directory(
    db: &mut DriverDataBase,
    dir_path: &Utf8PathBuf,
    ingot: Option<&str>,
    contract: Option<&str>,
    target_source: Option<&str>,
    backend: BuildBackend,
    optimization: Optimization,
    emit: EmitSelection,
    link: NativeLink<'_>,
    wasm_stack_size: Option<u32>,
    out_dir: Option<&Utf8PathBuf>,
    report: Option<&BuildReportContext>,
) -> bool {
    let Ok(canonical) = dir_path.canonicalize_utf8() else {
        eprintln!("Error: Invalid or non-existent directory path: {dir_path}");
        return true;
    };

    if !canonical.join("fe.toml").is_file() {
        if ingot.is_some() {
            eprintln!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}");
            return true;
        }
        eprintln!("Error: No fe.toml file found in the provided directory: {canonical}");
        return true;
    }

    let Ok(url) = Url::from_directory_path(canonical.as_str()) else {
        eprintln!("Error: Invalid directory path: {dir_path}");
        return true;
    };

    if driver::init_ingot(db, &url) {
        return true;
    }

    let config = match fs::read_to_string(canonical.join("fe.toml")) {
        Ok(content) => match Config::parse(&content) {
            Ok(config) => config,
            Err(err) => {
                eprintln!("Error: Failed to parse {canonical}/fe.toml: {err}");
                return true;
            }
        },
        Err(err) => {
            eprintln!("Error: Failed to read {canonical}/fe.toml: {err}");
            return true;
        }
    };

    match config {
        Config::Workspace(_) => build_workspace(
            db,
            &canonical,
            url,
            ingot,
            contract,
            backend,
            optimization,
            emit,
            link,
            wasm_stack_size,
            out_dir,
            report,
        ),
        Config::Ingot(_) => {
            if ingot.is_some() {
                eprintln!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}");
                return true;
            }
            if let Some(mismatch) = dependency_target_mismatch(db, &url) {
                eprintln!("Error: {mismatch}");
                return true;
            }
            let default_out_dir = canonical.join("out");
            let out_dir = out_dir.cloned().unwrap_or(default_out_dir);
            let report_dir = report_scope_dir(
                report,
                &format!(
                    "ingot-{}",
                    canonical
                        .file_name()
                        .map_or_else(|| "build".to_string(), |s| s.to_string())
                ),
            );
            build_ingot_url(
                db,
                &url,
                contract,
                target_source,
                backend,
                optimization,
                emit,
                link,
                wasm_stack_size,
                &out_dir,
                None,
                None,
                true,
                report_dir.as_ref(),
            )
            .had_errors
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn build_workspace(
    db: &mut DriverDataBase,
    workspace_root: &Utf8PathBuf,
    workspace_url: Url,
    ingot: Option<&str>,
    contract: Option<&str>,
    backend: BuildBackend,
    optimization: Optimization,
    emit: EmitSelection,
    link: NativeLink<'_>,
    wasm_stack_size: Option<u32>,
    out_dir: Option<&Utf8PathBuf>,
    report: Option<&BuildReportContext>,
) -> bool {
    let mut members = db
        .dependency_graph()
        .workspace_member_records(db, &workspace_url);
    members.sort_by(|a, b| a.path.cmp(&b.path));

    if members.is_empty() {
        eprintln!(
            "Warning: No workspace members found. Check that member paths in fe.toml exist on disk."
        );
        return false;
    }

    let selected_member_paths = match select_workspace_member_paths(
        workspace_root,
        workspace_root,
        members.iter().map(|member| {
            WorkspaceMemberRef::new(member.path.as_path(), Some(member.name.as_str()))
        }),
        ingot,
    ) {
        Ok(paths) => paths,
        Err(err) => {
            eprintln!("Error: {err}");
            return true;
        }
    };
    let selected_member_paths: HashSet<Utf8PathBuf> = selected_member_paths.into_iter().collect();

    let out_dir = out_dir
        .cloned()
        .unwrap_or_else(|| workspace_root.join("out"));

    // Native and WebAssembly output is one artifact for each member, named
    // after it.
    if backend.is_native() || backend.is_wasm() {
        let mut built = Vec::new();
        let mut artifact_names = BTreeSet::new();
        for member in members {
            if !selected_member_paths.contains(&workspace_root.join(member.path.as_str())) {
                continue;
            }
            if analyze_ingot_build_artifacts(db, &member.url, false).is_err() {
                return true;
            }
            let root_mod = db
                .workspace()
                .containing_ingot(db, member.url.clone())
                .expect("analyzed member must resolve")
                .root_mod(db);
            // A WebAssembly module and a library are made of exports, and an
            // executable starts at `main`.
            let has_roots = if backend.is_wasm() || emit.library() {
                !mir::exported_funcs(db, root_mod).is_empty()
            } else {
                root_mod.main_entry(db).is_some()
            };
            if ingot.is_none() && !has_roots {
                continue;
            }
            let artifact = sanitize_name_with_default(member.name.as_str(), "main");
            if !artifact_names.insert(artifact.to_ascii_lowercase()) {
                let output = if backend.is_wasm() {
                    "WebAssembly module"
                } else {
                    "Native artifact"
                };
                eprintln!("Error: {output} names collide: {artifact}");
                return true;
            }
            built.push(member);
        }
        if built.is_empty() {
            if backend.is_wasm() {
                eprintln!("Error: No `#[unsafe(export)]` functions found to build");
            } else if emit.library() {
                eprintln!("Error: No native `#[unsafe(export)]` functions found to build");
            } else {
                eprintln!("Error: No native executable entry points found to build");
            }
            return true;
        }
        let mut had_errors = false;
        for member in built {
            let report_dir = report_scope_dir(report, &format!("member-{}", member.name));
            had_errors |= build_ingot_url(
                db,
                &member.url,
                None,
                None,
                backend,
                optimization,
                emit,
                link,
                wasm_stack_size,
                &out_dir,
                None,
                Some(member.name.as_str()),
                true,
                report_dir.as_ref(),
            )
            .had_errors;
        }
        return had_errors;
    }

    let abi_collision_check_needs_filtering =
        emit.abi && !emit.writes_any_bytecode() && contract.is_none();
    let mut contract_names_by_member = Vec::with_capacity(selected_member_paths.len());
    let mut source_names_by_member = Vec::with_capacity(selected_member_paths.len());
    let mut abi_artifact_names_by_member = Vec::with_capacity(selected_member_paths.len());
    for member in members {
        let member_path = workspace_root.join(member.path.as_str());
        if !selected_member_paths.contains(&member_path) {
            continue;
        }
        let analysis = match analyze_ingot_build_artifacts(
            db,
            &member.url,
            abi_collision_check_needs_filtering,
        ) {
            Ok(analysis) => analysis,
            Err(()) => return true,
        };
        contract_names_by_member.push((member.clone(), analysis.contract_names));
        source_names_by_member.push((member.clone(), analysis.source_names));
        if abi_collision_check_needs_filtering {
            abi_artifact_names_by_member.push((member, analysis.abi_artifact_names));
        }
    }

    if let Some(contract) = contract {
        // A member matches when one of its contracts has `contract` as its
        // artifact or source name. A single matching member then resolves the
        // name among its own contracts.
        let matches: Vec<_> = contract_names_by_member
            .iter()
            .zip(&source_names_by_member)
            .filter(|((_, names), (_, source_names))| {
                names
                    .iter()
                    .chain(source_names)
                    .any(|name| name == contract)
            })
            .map(|((member, _), _)| member)
            .collect();

        match matches.len() {
            0 => {
                eprintln!("Error: Contract \"{contract}\" not found in any workspace member");
                let mut available: Vec<String> = contract_names_by_member
                    .iter()
                    .flat_map(|(_, names)| names.iter().cloned())
                    .collect();
                available.sort();
                available.dedup();
                if !available.is_empty() {
                    eprintln!("Available contracts:");
                    const MAX: usize = 50;
                    for name in available.iter().take(MAX) {
                        eprintln!("  - {name}");
                    }
                    if available.len() > MAX {
                        eprintln!("  ... and {} more", available.len() - MAX);
                    }
                }
                return true;
            }
            1 => {
                let report_dir =
                    report_scope_dir(report, &format!("member-{}", matches[0].name.as_str()));
                let summary = build_ingot_url(
                    db,
                    &matches[0].url,
                    Some(contract),
                    None,
                    backend,
                    optimization,
                    emit,
                    link,
                    wasm_stack_size,
                    &out_dir,
                    workspace_member_ir_out_dir(emit, &out_dir, matches[0].name.as_str()),
                    Some(matches[0].name.as_str()),
                    true,
                    report_dir.as_ref(),
                );
                return summary.had_errors;
            }
            _ => {
                eprintln!(
                    "Error: Contract \"{contract}\" is defined in multiple workspace members"
                );
                eprintln!("Matches:");
                for member in matches {
                    eprintln!("  - {} ({})", member.name, member.path);
                }
                eprintln!("Hint: build a specific member by name or path instead.");
                return true;
            }
        }
    }

    if (emit.writes_any_bytecode() || emit.metadata)
        && let Err(()) = check_workspace_artifact_name_collisions(&contract_names_by_member)
    {
        return true;
    }
    if abi_collision_check_needs_filtering
        && let Err(()) = check_workspace_artifact_name_collisions(&abi_artifact_names_by_member)
    {
        return true;
    }
    if emit.ir
        && let Err(()) = check_workspace_ir_output_name_collisions(&contract_names_by_member)
    {
        return true;
    }

    let mut had_errors = false;
    let mut any_contracts = false;
    for (member, contract_names) in contract_names_by_member {
        if contract_names.is_empty() {
            continue;
        }
        any_contracts = true;
        let report_dir = report_scope_dir(report, &format!("member-{}", member.name.as_str()));
        let summary = build_ingot_url(
            db,
            &member.url,
            None,
            None,
            backend,
            optimization,
            emit,
            link,
            wasm_stack_size,
            &out_dir,
            workspace_member_ir_out_dir(emit, &out_dir, member.name.as_str()),
            Some(member.name.as_str()),
            true,
            report_dir.as_ref(),
        );
        had_errors |= summary.had_errors;
    }

    if !any_contracts {
        eprintln!("Error: No contracts found to build");
        return true;
    }

    had_errors
}

fn analyze_ingot_build_artifacts(
    db: &mut DriverDataBase,
    ingot_url: &Url,
    include_abi_artifact_names: bool,
) -> Result<IngotBuildAnalysis, ()> {
    if let Some(mismatch) = dependency_target_mismatch(db, ingot_url) {
        eprintln!("Error: {mismatch}");
        return Err(());
    }
    let Some(ingot) = db.workspace().containing_ingot(db, ingot_url.clone()) else {
        eprintln!("Error: Could not resolve ingot from directory");
        return Err(());
    };

    if !ingot_has_source_files(db, ingot) {
        eprintln!("Error: Could not find source files for ingot {ingot_url}");
        return Err(());
    }

    let diagnostics = CompilationDiagnostics::for_ingot(db, ingot);
    let mut has_errors = false;
    if !diagnostics.hir.is_empty() {
        diagnostics.hir.emit(db);
        has_errors = diagnostics.hir.has_errors(db);
    }
    let dependency_has_errors = emit_dependency_diagnostics(db, &diagnostics.dependencies);
    has_errors |= dependency_has_errors;
    if !diagnostics.mir.is_empty() {
        db.emit_complete_diagnostics(&diagnostics.mir);
        has_errors |= diagnostics.mir_has_errors();
    }
    if has_errors {
        return Err(());
    }

    let contract_names = collect_workspace_contract_names(db, ingot);
    let source_names = mir::ingot_contracts(db, ingot)
        .iter()
        .map(|contract| contract.source_name.clone())
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect();

    let abi_artifact_names = if include_abi_artifact_names {
        collect_ingot_abi_artifact_names(db, ingot).map_err(|err| {
            eprintln!("Error: Failed to analyze ABI artifacts: {err}");
        })?
    } else {
        Vec::new()
    };

    Ok(IngotBuildAnalysis {
        contract_names,
        source_names,
        abi_artifact_names,
    })
}

fn emit_dependency_diagnostics(db: &DriverDataBase, issues: &DependencyIssues<'_>) -> bool {
    if issues.is_empty() {
        return false;
    }
    eprint!("{}", issues.format(db));
    true
}

fn check_workspace_artifact_name_collisions(
    contract_names_by_member: &[(WorkspaceMemberRecord, Vec<String>)],
) -> Result<(), ()> {
    struct CollisionEntry {
        member_name: SmolStr,
        member_path: Utf8PathBuf,
        contract_name: String,
        artifact: String,
    }

    // Use a case-insensitive key to avoid filesystem-dependent artifact collisions
    // (e.g. macOS default case-insensitive APFS).
    let mut collisions: BTreeMap<String, Vec<CollisionEntry>> = BTreeMap::new();
    for (member, contract_names) in contract_names_by_member {
        for name in contract_names {
            let artifact = sanitize_filename(name);
            let key = artifact.to_ascii_lowercase();
            collisions.entry(key).or_default().push(CollisionEntry {
                member_name: member.name.clone(),
                member_path: member.path.clone(),
                contract_name: name.clone(),
                artifact,
            });
        }
    }

    let duplicates: Vec<_> = collisions
        .into_iter()
        .filter(|(_, entries)| entries.len() > 1)
        .collect();

    if duplicates.is_empty() {
        return Ok(());
    }

    eprintln!("Error: Contract names collide in a flat workspace output directory");
    eprintln!("Conflicts:");
    for (key, entries) in duplicates {
        let mut artifacts: Vec<String> = entries.iter().map(|e| e.artifact.clone()).collect();
        artifacts.sort();
        artifacts.dedup();
        let header = if artifacts.len() == 1 {
            artifacts[0].clone()
        } else {
            format!("{key} (case-insensitive)")
        };
        let mut labels: Vec<String> = entries
            .into_iter()
            .map(|entry| {
                format!(
                    "{} in {} ({})",
                    entry.contract_name, entry.member_name, entry.member_path
                )
            })
            .collect();
        labels.sort();
        eprintln!("  - {header}");
        for label in labels {
            eprintln!("    - {label}");
        }
    }
    eprintln!("Hint: build a specific member by name or path instead.");
    Err(())
}

fn check_workspace_ir_output_name_collisions(
    contract_names_by_member: &[(WorkspaceMemberRecord, Vec<String>)],
) -> Result<(), ()> {
    struct CollisionEntry {
        member_name: SmolStr,
        member_path: Utf8PathBuf,
        artifact: String,
    }

    // Use a case-insensitive key to avoid filesystem-dependent artifact collisions
    // (e.g. macOS default case-insensitive APFS).
    let mut collisions: BTreeMap<String, Vec<CollisionEntry>> = BTreeMap::new();
    for (member, contract_names) in contract_names_by_member {
        if contract_names.is_empty() {
            continue;
        }
        let artifact = sanitize_filename(member.name.as_str());
        let key = artifact.to_ascii_lowercase();
        collisions.entry(key).or_default().push(CollisionEntry {
            member_name: member.name.clone(),
            member_path: member.path.clone(),
            artifact,
        });
    }

    let duplicates: Vec<_> = collisions
        .into_iter()
        .filter(|(_, entries)| entries.len() > 1)
        .collect();

    if duplicates.is_empty() {
        return Ok(());
    }

    eprintln!("Error: Workspace member names collide in IR output directories");
    eprintln!("Conflicts:");
    for (key, entries) in duplicates {
        let mut artifacts: Vec<String> = entries.iter().map(|e| e.artifact.clone()).collect();
        artifacts.sort();
        artifacts.dedup();
        let header = if artifacts.len() == 1 {
            artifacts[0].clone()
        } else {
            format!("{key} (case-insensitive)")
        };
        let mut labels: Vec<String> = entries
            .into_iter()
            .map(|entry| format!("{} ({})", entry.member_name, entry.member_path))
            .collect();
        labels.sort();
        eprintln!("  - {header}");
        for label in labels {
            eprintln!("    - {label}");
        }
    }
    eprintln!("Hint: build a specific member by name or path instead.");
    Err(())
}

#[allow(clippy::too_many_arguments)]
fn build_ingot_url(
    db: &mut DriverDataBase,
    ingot_url: &Url,
    contract: Option<&str>,
    target_source: Option<&str>,
    backend: BuildBackend,
    optimization: Optimization,
    emit: EmitSelection,
    link: NativeLink<'_>,
    wasm_stack_size: Option<u32>,
    out_dir: &Utf8Path,
    ir_out_dir: Option<Utf8PathBuf>,
    ir_file_stem: Option<&str>,
    missing_contract_is_error: bool,
    report_dir: Option<&Utf8PathBuf>,
) -> BuildSummary {
    let Some(ingot) = db.workspace().containing_ingot(db, ingot_url.clone()) else {
        eprintln!("Error: Could not resolve ingot from directory");
        return BuildSummary { had_errors: true };
    };

    if !ingot_has_source_files(db, ingot) {
        eprintln!("Error: Could not find source files for ingot {ingot_url}");
        return BuildSummary { had_errors: true };
    }

    let diagnostics = CompilationDiagnostics::for_ingot(db, ingot);
    let mut has_errors = false;
    if !diagnostics.hir.is_empty() {
        diagnostics.hir.emit(db);
        has_errors = diagnostics.hir.has_errors(db);
    }
    let dependency_has_errors = emit_dependency_diagnostics(db, &diagnostics.dependencies);
    has_errors |= dependency_has_errors;
    if !diagnostics.mir.is_empty() {
        db.emit_complete_diagnostics(&diagnostics.mir);
        has_errors |= diagnostics.mir_has_errors();
    }
    if has_errors {
        return BuildSummary { had_errors: true };
    }

    let ir_file_stem = ir_file_stem.map_or_else(
        || derive_ingot_ir_file_stem(db, ingot),
        |name| sanitize_name_with_default(name, "module"),
    );

    // Native and WebAssembly output is built from the root module and what it
    // reaches in the ingot and its dependencies.
    if backend.is_native() || backend.is_wasm() {
        return build_top_mod(
            db,
            ingot.root_mod(db),
            None,
            backend,
            optimization,
            emit,
            link,
            wasm_stack_size,
            out_dir,
            out_dir,
            &ir_file_stem,
            true,
            report_dir,
        );
    }

    if report_evm_exports(db, ingot.root_mod(db)) {
        return BuildSummary { had_errors: true };
    }
    build_ingot(
        db,
        ingot,
        contract,
        target_source,
        optimization,
        emit,
        out_dir,
        ir_out_dir.as_ref().map_or(out_dir, Utf8PathBuf::as_path),
        ir_file_stem.as_str(),
        missing_contract_is_error,
        report_dir,
    )
}

#[allow(clippy::too_many_arguments)]
fn build_ingot(
    db: &DriverDataBase,
    ingot: hir::Ingot<'_>,
    contract: Option<&str>,
    target_source: Option<&str>,
    optimization: Optimization,
    emit: EmitSelection,
    out_dir: &Utf8Path,
    ir_out_dir: &Utf8Path,
    ir_file_stem: &str,
    missing_contract_is_error: bool,
    report_dir: Option<&Utf8PathBuf>,
) -> BuildSummary {
    let contract_names = match collect_ingot_contract_names(db, ingot) {
        Ok(names) => names,
        Err(err) => {
            emit_lowering_error(db, ingot, "Failed to analyze contracts", &err.into());
            return BuildSummary { had_errors: true };
        }
    };

    // `--from-metadata` records the contract as its source file and its path in
    // that file (`settings.compilationTarget`). Neither depends on the other
    // contracts or on how the file was built, so they find the contract in the
    // rebuilt ingot. Scope emission to that module and build the contract's
    // artifact. A recorded target that doesn't resolve is an error, never a
    // fallback to ingot-wide resolution: that could silently rebuild the wrong
    // source.
    let (target_mod, contract) = match (target_source, contract) {
        (Some(key), Some(path)) => {
            let mut sources = BTreeMap::new();
            collect_ingot_sources_prefixed(db, ingot, None, &mut sources);
            let Some((top_mod, _)) = sources.get(key) else {
                eprintln!(
                    "Error: the source path `{key}` recorded in \
                     `settings.compilationTarget` does not exist in the sources"
                );
                return BuildSummary { had_errors: true };
            };
            let Some(declared) = mir::ingot_contracts(db, ingot)
                .iter()
                .find(|declared| declared.top_mod == *top_mod && declared.path_in_file == path)
            else {
                eprintln!(
                    "Error: `{key}` does not define the contract `{path}` recorded in \
                     `settings.compilationTarget`"
                );
                return BuildSummary { had_errors: true };
            };
            (Some(*top_mod), Some(declared.name.as_str()))
        }
        _ => (None, contract),
    };

    if contract_names.is_empty() {
        eprintln!("Error: No contracts found to build");
        return BuildSummary { had_errors: true };
    }

    let names_to_build = match resolve_names_to_build(
        db,
        ingot,
        contract_names,
        contract,
        missing_contract_is_error,
    ) {
        Ok(names) => names,
        Err(summary) => return summary,
    };
    // `--contract` may give a source name; codegen selects by artifact name.
    let contract = contract.and_then(|_| names_to_build.first().map(String::as_str));
    if let Err(err) = ensure_output_dirs(emit, out_dir, ir_out_dir) {
        eprintln!("Error: {err}");
        return BuildSummary { had_errors: true };
    }
    let report_dir = report_dir.map(Utf8PathBuf::as_path);

    let mut had_errors = false;
    if emit.ir || emit.writes_any_bytecode() {
        if emit.ir {
            let ir = match target_mod {
                Some(top_mod) => {
                    codegen::emit_module_sonatina_ir_optimized(db, top_mod, optimization, contract)
                }
                None => {
                    codegen::emit_ingot_sonatina_ir_optimized(db, ingot, optimization, contract)
                }
            };
            let ir = match ir {
                Ok(ir) => ir,
                Err(err) => {
                    emit_lowering_error(db, ingot, "Failed to compile Sonatina IR", &err);
                    return BuildSummary { had_errors: true };
                }
            };
            if let Err(err) =
                write_named_ir_artifact(ir_out_dir, report_dir, ir_file_stem, "sona", &ir)
            {
                eprintln!("Error: {err}");
                had_errors = true;
            }
        }
        if emit.writes_any_bytecode() {
            let bytecode = match (target_mod, emit.sizes) {
                (Some(top_mod), false) => {
                    codegen::emit_module_sonatina_bytecode(db, top_mod, optimization, contract)
                }
                (Some(top_mod), true) => codegen::emit_module_sonatina_bytecode_with_observability(
                    db,
                    top_mod,
                    optimization,
                    contract,
                ),
                (None, false) => {
                    codegen::emit_ingot_sonatina_bytecode(db, ingot, optimization, contract)
                }
                (None, true) => codegen::emit_ingot_sonatina_bytecode_with_observability(
                    db,
                    ingot,
                    optimization,
                    contract,
                ),
            };
            let bytecode = match bytecode {
                Ok(bytecode) => bytecode,
                Err(err) => {
                    emit_lowering_error(db, ingot, "Failed to compile Sonatina bytecode", &err);
                    return BuildSummary { had_errors: true };
                }
            };
            had_errors |= write_sonatina_bytecode_artifacts(
                &names_to_build,
                &bytecode,
                out_dir,
                report_dir,
                emit,
            );
        }
    }

    if emit.abi {
        had_errors |= write_abi_artifacts(db, ingot, &names_to_build, out_dir, report_dir);
    }

    if emit.metadata {
        had_errors |= write_metadata_artifacts(
            db,
            ingot,
            &names_to_build,
            optimization,
            out_dir,
            report_dir,
        );
    }

    BuildSummary { had_errors }
}

#[allow(clippy::too_many_arguments)]
fn build_top_mod(
    db: &DriverDataBase,
    top_mod: TopLevelMod<'_>,
    contract: Option<&str>,
    backend: BuildBackend,
    optimization: Optimization,
    emit: EmitSelection,
    link: NativeLink<'_>,
    wasm_stack_size: Option<u32>,
    out_dir: &Utf8Path,
    ir_out_dir: &Utf8Path,
    ir_file_stem: &str,
    missing_contract_is_error: bool,
    report_dir: Option<&Utf8PathBuf>,
) -> BuildSummary {
    #[cfg(not(feature = "cranelift"))]
    let _ = (backend, link);
    #[cfg(not(feature = "wasm"))]
    let _ = wasm_stack_size;

    #[cfg(feature = "cranelift")]
    if matches!(backend, BuildBackend::Native) {
        return build_native_top_mod(
            db,
            top_mod,
            optimization.level,
            emit,
            link,
            out_dir,
            ir_file_stem,
            report_dir,
        );
    }

    #[cfg(feature = "sp1")]
    if matches!(backend, BuildBackend::Sp1) {
        let result = build_sp1_top_mod(
            db,
            top_mod,
            optimization.level,
            emit,
            out_dir,
            ir_file_stem,
            report_dir.map(Utf8PathBuf::as_path),
        );
        if let Err(err) = &result {
            err.emit(db, top_mod.ingot(db), "Failed to compile SP1 output");
        }
        return BuildSummary {
            had_errors: result.is_err(),
        };
    }

    #[cfg(feature = "wasm")]
    if matches!(backend, BuildBackend::Wasm) {
        let result = build_wasm_top_mod(
            db,
            top_mod,
            optimization.level,
            emit,
            wasm_stack_size,
            out_dir,
            ir_file_stem,
            report_dir.map(Utf8PathBuf::as_path),
        );
        if let Err(err) = &result {
            err.emit(
                db,
                top_mod.ingot(db),
                "Failed to compile WebAssembly output",
            );
        }
        return BuildSummary {
            had_errors: result.is_err(),
        };
    }

    if report_evm_exports(db, top_mod) {
        return BuildSummary { had_errors: true };
    }
    let contract_names = match collect_contract_names(db, top_mod) {
        Ok(names) => names,
        Err(err) => {
            let context = "Failed to analyze contracts";
            emit_lowering_error(db, top_mod.ingot(db), context, &err.into());
            return BuildSummary { had_errors: true };
        }
    };

    if contract_names.is_empty() {
        eprintln!("Error: No contracts found to build");
        return BuildSummary { had_errors: true };
    }

    let names_to_build = match resolve_names_to_build(
        db,
        top_mod.ingot(db),
        contract_names,
        contract,
        missing_contract_is_error,
    ) {
        Ok(names) => names,
        Err(summary) => return summary,
    };
    // `--contract` may give a source name; codegen selects by artifact name.
    let contract = contract.and_then(|_| names_to_build.first().map(String::as_str));
    if let Err(err) = ensure_output_dirs(emit, out_dir, ir_out_dir) {
        eprintln!("Error: {err}");
        return BuildSummary { had_errors: true };
    }
    let report_dir = report_dir.map(Utf8PathBuf::as_path);

    let mut had_errors = false;
    if emit.ir || emit.writes_any_bytecode() {
        if emit.ir {
            let ir = match codegen::emit_module_sonatina_ir_optimized(
                db,
                top_mod,
                optimization,
                contract,
            ) {
                Ok(ir) => ir,
                Err(err) => {
                    let context = "Failed to compile Sonatina IR";
                    emit_lowering_error(db, top_mod.ingot(db), context, &err);
                    return BuildSummary { had_errors: true };
                }
            };
            if let Err(err) =
                write_named_ir_artifact(ir_out_dir, report_dir, ir_file_stem, "sona", &ir)
            {
                eprintln!("Error: {err}");
                had_errors = true;
            }
        }
        if emit.writes_any_bytecode() {
            let bytecode = if emit.sizes {
                codegen::emit_module_sonatina_bytecode_with_observability(
                    db,
                    top_mod,
                    optimization,
                    contract,
                )
            } else {
                codegen::emit_module_sonatina_bytecode(db, top_mod, optimization, contract)
            };
            let bytecode = match bytecode {
                Ok(bytecode) => bytecode,
                Err(err) => {
                    let context = "Failed to compile Sonatina bytecode";
                    emit_lowering_error(db, top_mod.ingot(db), context, &err);
                    return BuildSummary { had_errors: true };
                }
            };
            had_errors |= write_sonatina_bytecode_artifacts(
                &names_to_build,
                &bytecode,
                out_dir,
                report_dir,
                emit,
            );
        }
    }

    if emit.abi {
        had_errors |=
            write_abi_artifacts(db, top_mod.ingot(db), &names_to_build, out_dir, report_dir);
    }

    if emit.metadata {
        let ingot = top_mod.ingot(db);
        had_errors |= write_metadata_artifacts(
            db,
            ingot,
            &names_to_build,
            optimization,
            out_dir,
            report_dir,
        );
    }

    BuildSummary { had_errors }
}

/// Reports `top_mod`'s ingot's `#[unsafe(export)]` functions, which only native
/// objects define, rather than dropping them from an EVM build.
fn report_evm_exports(db: &DriverDataBase, top_mod: TopLevelMod<'_>) -> bool {
    let exports = mir::exported_funcs(db, top_mod);
    for func in &exports {
        eprintln!(
            "Error: `#[unsafe(export)]` requires `--backend native`, but `{}` is exported",
            func.scope().pretty_path(db).unwrap_or_default()
        );
    }
    !exports.is_empty()
}

#[cfg(feature = "cranelift")]
#[allow(clippy::too_many_arguments)]
fn build_native_top_mod(
    db: &DriverDataBase,
    top_mod: TopLevelMod<'_>,
    opt_level: OptLevel,
    emit: EmitSelection,
    link: NativeLink<'_>,
    out_dir: &Utf8Path,
    ir_file_stem: &str,
    report_dir: Option<&Utf8PathBuf>,
) -> BuildSummary {
    if let Err(err) = ensure_output_dirs(emit, out_dir, out_dir) {
        eprintln!("Error: {err}");
        return BuildSummary { had_errors: true };
    }
    let report_dir = report_dir.map(Utf8PathBuf::as_path);
    let kind = if emit.library() {
        codegen::NativeOutputKind::Library
    } else {
        codegen::NativeOutputKind::Executable
    };
    let artifacts = match codegen::emit_module_native_artifacts(
        db,
        top_mod,
        codegen::NativeTarget::Host,
        kind,
        opt_level,
        codegen::NativeOutputSelection {
            ir: emit.ir,
            object: emit.executable || emit.library(),
        },
    ) {
        Ok(artifacts) => artifacts,
        Err(err) => {
            let context = "Failed to compile native output";
            emit_lowering_error(db, top_mod.ingot(db), context, &err);
            return BuildSummary { had_errors: true };
        }
    };
    if let Some(ir) = artifacts.ir
        && let Err(err) =
            write_named_ir_artifact(out_dir, report_dir, ir_file_stem, "native.sona", &ir)
    {
        eprintln!("Error: {err}");
        return BuildSummary { had_errors: true };
    }
    if let Some(object) = artifacts.object
        && let Err(err) = if emit.executable {
            link_native_executable_artifact(out_dir, report_dir, ir_file_stem, &object, link)
        } else {
            write_native_library_artifacts(out_dir, report_dir, ir_file_stem, &object, emit)
        }
    {
        eprintln!("Error: {err}");
        return BuildSummary { had_errors: true };
    }
    BuildSummary { had_errors: false }
}

#[cfg(feature = "sp1")]
fn build_sp1_top_mod(
    db: &DriverDataBase,
    top_mod: TopLevelMod<'_>,
    opt_level: OptLevel,
    emit: EmitSelection,
    out_dir: &Utf8Path,
    ir_file_stem: &str,
    report_dir: Option<&Utf8Path>,
) -> Result<(), CompileError> {
    // Locate the toolchain before compiling, and write nothing unless linking succeeds.
    let toolchain = emit
        .elf
        .then(Sp1Toolchain::from_env)
        .transpose()
        .map_err(|err| err.to_string())?;
    let artifacts = codegen::emit_module_native_artifacts(
        db,
        top_mod,
        codegen::NativeTarget::Sp1,
        codegen::NativeOutputKind::Executable,
        opt_level,
        codegen::NativeOutputSelection {
            ir: emit.ir,
            object: emit.elf,
        },
    )?;
    let elf = toolchain
        .map(|toolchain| {
            let cache = cache_dir("sp1-runtime")
                .ok_or("no cache directory for the SP1 runtime; set FE_CACHE_DIR")?;
            let object = artifacts.object.as_deref().expect("SP1 object requested");
            Sp1Runtime::build(toolchain, cache)
                .and_then(|runtime| runtime.link_objects(&[object]))
                .map_err(|err| err.to_string())
        })
        .transpose()?;
    ensure_output_dirs(emit, out_dir, out_dir)?;
    if let Some(ir) = artifacts.ir {
        write_named_ir_artifact(out_dir, report_dir, ir_file_stem, "sp1.sona", &ir)?;
    }
    if let Some(elf) = elf {
        let name = format!("{}.elf", sanitize_name_with_default(ir_file_stem, "main"));
        let file = out_dir.join(&name);
        fs::write(&file, &elf).map_err(|err| format!("Failed to write SP1 ELF {file}: {err}"))?;
        if let Some(report_dir) = report_dir {
            let _ = fs::write(report_dir.join(&name), &elf);
        }
        println!("Wrote {file}");
    }
    Ok(())
}

#[cfg(feature = "wasm")]
#[allow(clippy::too_many_arguments)]
fn build_wasm_top_mod(
    db: &DriverDataBase,
    top_mod: TopLevelMod<'_>,
    opt_level: OptLevel,
    emit: EmitSelection,
    stack_size: Option<u32>,
    out_dir: &Utf8Path,
    ir_file_stem: &str,
    report_dir: Option<&Utf8Path>,
) -> Result<(), CompileError> {
    let artifacts = codegen::emit_module_wasm_artifacts(
        db,
        top_mod,
        opt_level,
        codegen::WasmOutputSelection {
            ir: emit.ir,
            wasm: emit.wasm,
        },
        stack_size,
    )?;
    // Nothing is written unless compilation succeeded.
    ensure_output_dirs(emit, out_dir, out_dir)?;
    if let Some(ir) = artifacts.ir {
        write_named_ir_artifact(out_dir, report_dir, ir_file_stem, "wasm.sona", &ir)?;
    }
    if let Some(wasm) = artifacts.wasm {
        let stem = sanitize_name_with_default(ir_file_stem, "main");
        let name = format!("{stem}.wasm");
        let manifest = crate::wasm_manifest::render(&crate::wasm_manifest::ManifestInput {
            module_file: &name,
            module: &wasm,
            optimization: &opt_level.to_string(),
            compiler: &format!("fe {}", crate::cli_version()),
            exports: &artifacts.exports,
        })
        .map_err(|err| format!("Failed to describe the WebAssembly module: {err}"))?;
        let file = out_dir.join(&name);
        fs::write(&file, &wasm)
            .map_err(|err| format!("Failed to write WebAssembly module {file}: {err}"))?;
        if let Some(report_dir) = report_dir {
            let _ = fs::write(report_dir.join(&name), &wasm);
        }
        println!("Wrote {file}");
        let manifest_name = format!("{stem}.manifest.json");
        let manifest_file = out_dir.join(&manifest_name);
        fs::write(&manifest_file, &manifest)
            .map_err(|err| format!("Failed to write build manifest {manifest_file}: {err}"))?;
        if let Some(report_dir) = report_dir {
            let _ = fs::write(report_dir.join(&manifest_name), &manifest);
        }
        println!("Wrote {manifest_file}");
    }
    Ok(())
}

fn collect_contract_names(
    db: &DriverDataBase,
    top_mod: TopLevelMod<'_>,
) -> Result<Vec<String>, mir::LowerError> {
    let package = build_runtime_package(db, top_mod)?;
    let mut names: Vec<_> = package
        .root_objects(db)
        .iter()
        .map(|object| object.name(db).clone())
        .collect();
    names.sort();
    names.dedup();
    Ok(names)
}

fn collect_ingot_contract_names(
    db: &DriverDataBase,
    ingot: hir::Ingot<'_>,
) -> Result<Vec<String>, mir::LowerError> {
    let mut names = BTreeSet::new();
    for &top_mod in ingot.all_modules(db) {
        // Library/re-export modules contribute nothing deployable; only contracts
        // (and the root module's `main`) yield artifacts.
        let Some(package) = mir::build_ingot_module_runtime_package(db, top_mod)? else {
            continue;
        };
        for object in package.root_objects(db) {
            names.insert(object.name(db).clone());
        }
    }
    let mut names: Vec<_> = names.into_iter().collect();
    names.sort();
    Ok(names)
}

/// The artifact names of the contracts `ingot` declares.
fn collect_workspace_contract_names(db: &DriverDataBase, ingot: hir::Ingot<'_>) -> Vec<String> {
    mir::ingot_contracts(db, ingot)
        .iter()
        .map(|contract| contract.name.clone())
        .collect()
}

fn collect_ingot_abi_artifact_names(
    db: &DriverDataBase,
    ingot: hir::Ingot<'_>,
) -> Result<Vec<String>, String> {
    let mut names = BTreeSet::new();
    for declared in mir::ingot_contracts(db, ingot) {
        let Some(contract) = declared.contract() else {
            continue;
        };
        if crate::abi::generate_contract_abi(db, contract)?.entry_count > 0 {
            names.insert(declared.name.clone());
        }
    }

    Ok(names.into_iter().collect())
}

fn workspace_member_ir_out_dir(
    emit: EmitSelection,
    out_dir: &Utf8Path,
    member_name: &str,
) -> Option<Utf8PathBuf> {
    emit.ir
        .then(|| out_dir.join(sanitize_filename(member_name)))
}

/// The artifact names to build for `--contract`, or all of `contract_names`
/// without it.
///
/// `--contract` selects the contracts whose artifact name or source name it
/// is, and must select exactly one. A source name several contracts share is
/// ambiguous: the contracts are listed so one can be picked by artifact name.
fn resolve_names_to_build(
    db: &DriverDataBase,
    ingot: hir::Ingot<'_>,
    contract_names: Vec<String>,
    contract: Option<&str>,
    missing_contract_is_error: bool,
) -> Result<Vec<String>, BuildSummary> {
    let Some(name) = contract else {
        return Ok(contract_names);
    };

    let contracts = mir::ingot_contracts(db, ingot);
    let declaration =
        |candidate: &str| contracts.iter().find(|declared| declared.name == candidate);
    let matches: Vec<_> = contract_names
        .iter()
        .filter(|candidate| {
            *candidate == name
                || declaration(candidate).is_some_and(|declared| declared.source_name == name)
        })
        .collect();
    match matches.as_slice() {
        [] => {}
        [only] => return Ok(vec![only.to_string()]),
        several => {
            eprintln!("Error: Contract \"{name}\" is defined more than once");
            eprintln!("Select one by its artifact name:");
            let mut sources = BTreeMap::new();
            collect_ingot_sources_prefixed(db, ingot, None, &mut sources);
            for candidate in several {
                match declaration(candidate).and_then(|declared| {
                    sources
                        .iter()
                        .find(|(_, (top_mod, _))| *top_mod == declared.top_mod)
                }) {
                    Some((path, _)) => eprintln!("  - {candidate} ({path})"),
                    None => eprintln!("  - {candidate}"),
                }
            }
            return Err(BuildSummary { had_errors: true });
        }
    }
    if missing_contract_is_error {
        eprintln!("Error: Contract \"{name}\" not found");
        eprintln!("Available contracts:");
        for candidate in &contract_names {
            eprintln!("  - {candidate}");
        }
        Err(BuildSummary { had_errors: true })
    } else {
        Err(BuildSummary { had_errors: false })
    }
}

fn ensure_output_dirs(
    emit: EmitSelection,
    out_dir: &Utf8Path,
    ir_out_dir: &Utf8Path,
) -> Result<(), String> {
    if emit.writes_any_bytecode()
        || emit.abi
        || emit.metadata
        || emit.executable
        || emit.library()
        || emit.elf
        || emit.wasm
    {
        fs::create_dir_all(out_dir.as_std_path())
            .map_err(|err| format!("Failed to create output directory {out_dir}: {err}"))?;
    }
    if emit.ir {
        fs::create_dir_all(ir_out_dir.as_std_path())
            .map_err(|err| format!("Failed to create output directory {ir_out_dir}: {err}"))?;
    }
    Ok(())
}

fn write_abi_artifacts(
    db: &DriverDataBase,
    ingot: hir::Ingot<'_>,
    names_to_build: &[String],
    out_dir: &Utf8Path,
    report_dir: Option<&Utf8Path>,
) -> bool {
    let mut had_errors = false;
    let contracts = mir::ingot_contracts(db, ingot);
    for name in names_to_build {
        // Manual contract roots and `main` have no ABI.
        let Some(contract) = contracts
            .iter()
            .find(|candidate| candidate.name == *name)
            .and_then(|candidate| candidate.contract())
        else {
            continue;
        };
        match crate::abi::generate_contract_abi(db, contract) {
            Ok(result) => {
                for warning in &result.warnings {
                    eprintln!("Warning: {warning}");
                }
                let base = sanitize_filename(name);
                let abi_path = out_dir.join(format!("{base}.abi.json"));
                let report_path = report_dir.map(|dir| dir.join(format!("{base}.abi.json")));
                if result.entry_count == 0 {
                    if let Err(err) = remove_file_if_exists(&abi_path) {
                        eprintln!("Error: Failed to remove stale ABI: {err}");
                        had_errors = true;
                    }
                    if let Some(path) = report_path.as_ref()
                        && let Err(err) = remove_file_if_exists(path)
                    {
                        eprintln!("Error: Failed to remove stale ABI from report dir: {err}");
                        had_errors = true;
                    }
                    continue;
                }
                if let Err(err) = fs::write(abi_path.as_std_path(), &result.json) {
                    eprintln!("Error: Failed to write ABI: {err}");
                    had_errors = true;
                } else {
                    if let Some(path) = report_path.as_ref() {
                        let _ = fs::write(path.as_std_path(), &result.json);
                    }
                    println!("Wrote {out_dir}/{base}.abi.json");
                }
            }
            Err(err) => {
                eprintln!("Error: Failed to generate ABI for {name}: {err}");
                had_errors = true;
            }
        }
    }
    had_errors
}

/// keccak256 of `bytes` as a `0x`-prefixed lowercase hex string (matches Solidity's
/// `sources[].keccak256`).
fn keccak256_hex(bytes: &[u8]) -> String {
    let mut hasher = Keccak::v256();
    hasher.update(bytes);
    let mut out = [0u8; 32];
    hasher.finalize(&mut out);
    let mut s = String::with_capacity(2 + 64);
    s.push_str("0x");
    for byte in out {
        s.push_str(&format!("{byte:02x}"));
    }
    s
}

fn arithmetic_str(mode: Option<ArithmeticMode>) -> &'static str {
    match mode {
        Some(ArithmeticMode::Unchecked) => "unchecked",
        // `checked` is the default when unset.
        Some(ArithmeticMode::Checked) | None => "checked",
    }
}

fn dependency_arithmetic_str(mode: DependencyArithmeticMode) -> &'static str {
    match mode {
        DependencyArithmeticMode::Defer => "defer",
        DependencyArithmeticMode::Checked => "checked",
        DependencyArithmeticMode::Unchecked => "unchecked",
    }
}

/// The ingot's declared name (falling back to the last segment of its base URL). This is the
/// human-facing `name` and the *candidate* namespace; see [`assign_namespaces`] for the unique
/// namespace actually used as a path prefix and dependency-map target.
fn ingot_namespace(db: &DriverDataBase, ingot: hir::Ingot<'_>) -> String {
    if let Some(name) = ingot
        .config(db)
        .as_ref()
        .and_then(|config| config.metadata.name.as_ref())
    {
        return name.to_string();
    }
    ingot
        .base(db)
        .path()
        .trim_end_matches('/')
        .rsplit('/')
        .next()
        .filter(|segment| !segment.is_empty())
        .unwrap_or("dep")
        .to_string()
}

/// Collect one ingot's `.fe` source files keyed by ingot-relative path (basename for standalone),
/// optionally namespaced with `prefix`, into `out`.
fn collect_ingot_sources_prefixed<'db>(
    db: &'db DriverDataBase,
    ingot: hir::Ingot<'db>,
    prefix: Option<&str>,
    out: &mut BTreeMap<String, (TopLevelMod<'db>, String)>,
) {
    let standalone = ingot.standalone_file(db).is_some();
    for (url, file) in ingot.files(db).iter() {
        if file.kind(db) != Some(IngotFileKind::Source) {
            continue;
        }
        let rel = if standalone {
            url.path()
                .rsplit('/')
                .next()
                .filter(|s| !s.is_empty())
                .unwrap_or("input.fe")
                .to_string()
        } else {
            match file.path(db).clone() {
                Some(p) if !p.as_str().is_empty() => p.into_string(),
                _ => continue,
            }
        };
        let key = match prefix {
            Some(ns) => format!("{ns}/{rel}"),
            None => rel,
        };
        let top_mod = map_file_to_mod(db, file);
        out.insert(key, (top_mod, file.text(db).clone()));
    }
}

/// The non-builtin ingots needed to reproduce a build: the root ingot followed by its transitive
/// dependencies, excluding the bundled `std`/`core` (pinned to `compiler.version`).
fn non_builtin_closure<'db>(
    db: &'db DriverDataBase,
    root: hir::Ingot<'db>,
) -> Vec<hir::Ingot<'db>> {
    let mut closure = vec![root];
    for dep_url in db.dependency_graph().dependency_urls(db, root.base(db)) {
        let Some(dep) = dep_url.ingot(db) else {
            continue;
        };
        if matches!(dep.kind(db), IngotKind::Core | IngotKind::Std) {
            continue;
        }
        closure.push(dep);
    }
    closure
}

/// Assign each non-builtin ingot in the closure a unique, deterministic namespace, used
/// consistently for source-key prefixes, `settings.ingots[].namespace`, and the dependency map.
/// The root ingot gets the empty namespace; others use their name, qualified by version (then an
/// index) when two *distinct* ingots share a name (e.g. two versions of the same package).
/// Dependency namespaces also avoid every root-source path prefix so a metadata reader can
/// distinguish unprefixed root sources from namespace-prefixed dependency sources.
fn assign_namespaces(
    db: &DriverDataBase,
    root: hir::Ingot<'_>,
    closure: &[hir::Ingot<'_>],
    root_source_keys: &BTreeSet<String>,
) -> HashMap<Url, String> {
    let root_base = root.base(db);

    // How many non-root ingots share each bare name?
    let mut name_counts: HashMap<String, usize> = HashMap::new();
    for &ing in closure {
        if ing.base(db) == root_base {
            continue;
        }
        *name_counts.entry(ingot_namespace(db, ing)).or_default() += 1;
    }

    let mut map: HashMap<Url, String> = HashMap::new();
    map.insert(root_base.clone(), String::new());

    // Reserve the root namespace and the builtin markers so a user ingot can never shadow them.
    let mut used: HashSet<String> =
        HashSet::from([String::new(), "std".to_string(), "core".to_string()]);

    // Deterministic assignment order, independent of graph traversal.
    let mut others: Vec<hir::Ingot<'_>> = closure
        .iter()
        .copied()
        .filter(|ing| ing.base(db) != root_base)
        .collect();
    others.sort_by_key(|ing| ing.base(db).to_string());

    for ing in others {
        let name = ingot_namespace(db, ing);
        // Bare name when unique; otherwise qualify by version (then index) for stable uniqueness.
        let mut candidate = if name_counts.get(&name).copied().unwrap_or(0) > 1 {
            match ing.version(db) {
                Some(version) => format!("{name}-{}", sanitize_filename(&version.to_string())),
                None => name.clone(),
            }
        } else {
            name.clone()
        };
        let stem = candidate.clone();
        let mut n = 2;
        while used.contains(&candidate)
            || root_source_keys.iter().any(|key| {
                key.strip_prefix(candidate.as_str())
                    .is_some_and(|rest| rest.starts_with('/'))
            })
        {
            candidate = format!("{stem}-{n}");
            n += 1;
        }
        used.insert(candidate.clone());
        map.insert(ing.base(db).clone(), candidate);
    }
    map
}

/// `{ alias: namespace }` for an ingot's direct dependencies; builtin `std`/`core` map to the
/// literal markers `"std"`/`"core"` (the verifier's compiler provides them). Non-builtin targets
/// resolve to the same unique namespace assigned in [`assign_namespaces`].
fn ingot_dependencies_json(
    db: &DriverDataBase,
    ingot: hir::Ingot<'_>,
    namespaces: &HashMap<Url, String>,
) -> serde_json::Map<String, serde_json::Value> {
    let mut map = serde_json::Map::new();
    for (alias, url) in ingot.dependencies(db) {
        let value = match url.ingot(db) {
            Some(dep) if matches!(dep.kind(db), IngotKind::Std) => "std".to_string(),
            Some(dep) if matches!(dep.kind(db), IngotKind::Core) => "core".to_string(),
            Some(dep) => namespaces
                .get(dep.base(db))
                .cloned()
                .unwrap_or_else(|| ingot_namespace(db, dep)),
            None => alias.to_string(),
        };
        map.insert(alias.to_string(), serde_json::Value::String(value));
    }
    map
}

/// Write one `<out>/<Contract>.metadata.json` per built contract, conforming to the Solidity
/// Contract Metadata schema (`version: 1`) adapted to Fe. The artifact is a sufficient,
/// deterministic recompilation input (see `openspec/changes/add-fe-metadata-json`).
fn write_metadata_artifacts(
    db: &DriverDataBase,
    ingot: hir::Ingot<'_>,
    names_to_build: &[String],
    optimization: Optimization,
    out_dir: &Utf8Path,
    report_dir: Option<&Utf8Path>,
) -> bool {
    let mut had_errors = false;
    let profile = db.compilation_settings().profile(db);
    let profile = profile.as_str();

    // Root sources (unprefixed) drive contract -> path/top_mod resolution.
    let mut root_sources: BTreeMap<String, (TopLevelMod<'_>, String)> = BTreeMap::new();
    collect_ingot_sources_prefixed(db, ingot, None, &mut root_sources);

    // Full source set = root + transitive non-builtin dependencies, each under its unique namespace.
    let closure = non_builtin_closure(db, ingot);
    let root_source_keys = root_sources.keys().cloned().collect();
    let namespaces = assign_namespaces(db, ingot, &closure, &root_source_keys);
    let mut all_sources = root_sources.clone();
    for &dep in &closure {
        if dep.base(db) == ingot.base(db) {
            continue;
        }
        let ns = namespaces.get(dep.base(db)).cloned().unwrap_or_default();
        collect_ingot_sources_prefixed(db, dep, Some(&ns), &mut all_sources);
    }

    // Map each root contract's artifact name to its source path and declaration.
    let mut name_to_loc: BTreeMap<&str, (&str, &mir::IngotContract<'_>)> = BTreeMap::new();
    for declared in mir::ingot_contracts(db, ingot) {
        let Some((path_key, _)) = root_sources
            .iter()
            .find(|(_, (top_mod, _))| *top_mod == declared.top_mod)
        else {
            continue;
        };
        name_to_loc.insert(&declared.name, (path_key, declared));
    }

    // `sources` object (shared across this ingot's contracts), with keccak256 + content.
    let mut sources_obj = serde_json::Map::new();
    for (key, (_, contents)) in &all_sources {
        sources_obj.insert(
            key.clone(),
            serde_json::json!({
                "keccak256": keccak256_hex(contents.as_bytes()),
                "content": contents,
            }),
        );
    }

    // `settings.ingots` (shared): one entry per non-builtin ingot, with resolved effective values.
    //
    // `arithmetic` is the *effective* per-ingot value from `Ingot::arithmetic_mode`, which already
    // folds in `dependency-arithmetic` forcing (forcing is applied only to external/workspace
    // edges; see `forced_dependency_arithmetic_for`). Because the post-forcing result is recorded
    // here, the `dependencies` map deliberately keeps only alias -> namespace and drops the
    // internal-vs-external edge type: a verifier reproduces the bytecode by pinning each ingot's
    // `arithmetic` and reconstructing dependencies as plain path edges WITHOUT re-applying
    // `dependency-arithmetic`. Restoring faithful workspace edges + re-forcing would re-derive the
    // same values, but only the pin-and-don't-force procedure is guaranteed sufficient. See
    // `test_cli_build_emit_metadata_preserves_dependency_arithmetic_across_edge_types`.
    let ingots_arr: Vec<serde_json::Value> = closure
        .iter()
        .map(|&ing| {
            let namespace = namespaces.get(ing.base(db)).cloned().unwrap_or_default();
            let dep_arith = resolve_dependency_arithmetic_mode(
                ing.config(db).as_ref(),
                ing.workspace_config(db).as_ref(),
                profile,
            );
            serde_json::json!({
                "name": ingot_namespace(db, ing),
                "version": ing.version(db).as_ref().map(|v| v.to_string()),
                "namespace": namespace,
                "arithmetic": arithmetic_str(ing.arithmetic_mode(db)),
                "dependencyArithmetic": dependency_arithmetic_str(dep_arith),
                "dependencies": serde_json::Value::Object(ingot_dependencies_json(db, ing, &namespaces)),
            })
        })
        .collect();

    let root_arithmetic = arithmetic_str(ingot.arithmetic_mode(db));
    let root_dep_arithmetic = dependency_arithmetic_str(resolve_dependency_arithmetic_mode(
        ingot.config(db).as_ref(),
        ingot.workspace_config(db).as_ref(),
        profile,
    ));

    // Compiler identity (shared across contracts). `version` is the release SemVer; `commit` pins
    // the exact source revision when available, disambiguating non-release builds that still carry
    // the previous release's version number.
    let mut compiler = serde_json::Map::new();
    compiler.insert(
        "version".to_string(),
        serde_json::Value::String(env!("CARGO_PKG_VERSION").to_string()),
    );
    if let Some(hash) = option_env!("FE_GIT_HASH").filter(|hash| !hash.is_empty()) {
        compiler.insert(
            "commit".to_string(),
            serde_json::Value::String(hash.to_string()),
        );
    }
    let compiler = serde_json::Value::Object(compiler);

    for name in names_to_build {
        let Some(&(source_path, declared)) = name_to_loc.get(name.as_str()) else {
            continue;
        };

        let abi_value = match declared
            .contract()
            .map(|contract| crate::abi::generate_contract_abi(db, contract))
        {
            Some(Ok(result)) => {
                for warning in &result.warnings {
                    eprintln!("Warning: {warning}");
                }
                serde_json::from_str::<serde_json::Value>(&result.json)
                    .unwrap_or_else(|_| serde_json::json!([]))
            }
            None => serde_json::json!([]),
            Some(Err(err)) => {
                eprintln!("Error: Failed to generate ABI for {name}: {err}");
                had_errors = true;
                serde_json::json!([])
            }
        };

        // The source file and the contract's path in it, which identify the
        // contract wherever the file is built.
        let mut compilation_target = serde_json::Map::new();
        compilation_target.insert(
            source_path.to_string(),
            serde_json::Value::String(declared.path_in_file.clone()),
        );

        let value = serde_json::json!({
            "version": 1,
            "language": "Fe",
            "compiler": compiler.clone(),
            "sources": serde_json::Value::Object(sources_obj.clone()),
            "settings": {
                "compilationTarget": serde_json::Value::Object(compilation_target),
                "optimizer": optimizer_metadata(optimization),
                "arithmetic": root_arithmetic,
                "dependencyArithmetic": root_dep_arithmetic,
                "evmVersion": "osaka",
                "ingots": ingots_arr.clone(),
            },
            "output": { "abi": abi_value },
        });

        let serialized = match serde_json::to_string_pretty(&value) {
            Ok(s) => s,
            Err(err) => {
                eprintln!("Error: Failed to serialize metadata for {name}: {err}");
                had_errors = true;
                continue;
            }
        };
        let base = sanitize_filename(name);
        let path = out_dir.join(format!("{base}.metadata.json"));
        let report_path = report_dir.map(|dir| dir.join(format!("{base}.metadata.json")));
        if let Err(err) = fs::write(path.as_std_path(), &serialized) {
            eprintln!("Error: Failed to write metadata: {err}");
            had_errors = true;
            continue;
        }
        if let Some(p) = report_path.as_ref() {
            let _ = fs::write(p.as_std_path(), &serialized);
        }
        println!("Wrote {out_dir}/{base}.metadata.json");
    }
    had_errors
}

fn remove_file_if_exists(path: &Utf8Path) -> std::io::Result<()> {
    match fs::remove_file(path.as_std_path()) {
        Ok(()) => Ok(()),
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => Ok(()),
        Err(err) => Err(err),
    }
}

fn write_named_ir_artifact(
    out_dir: &Utf8Path,
    report_dir: Option<&Utf8Path>,
    ir_file_stem: &str,
    extension: &str,
    ir: &str,
) -> Result<(), String> {
    let file_name = format!("{ir_file_stem}.{extension}");
    let path = out_dir.join(&file_name);
    let ir_with_newline = if ir.ends_with('\n') {
        ir.to_string()
    } else {
        format!("{ir}\n")
    };
    fs::write(path.as_std_path(), &ir_with_newline)
        .map_err(|err| format!("Failed to write {path}: {err}"))?;
    if let Some(dir) = report_dir {
        let _ = fs::write(dir.join(&file_name).as_std_path(), ir_with_newline);
    }
    println!("Wrote {out_dir}/{file_name}");
    Ok(())
}

fn write_sonatina_bytecode_artifacts(
    names_to_build: &[String],
    bytecode: &BTreeMap<String, SonatinaContractBytecode>,
    out_dir: &Utf8Path,
    report_dir: Option<&Utf8Path>,
    emit: EmitSelection,
) -> bool {
    let mut had_errors = false;
    for name in names_to_build {
        let Some(contract_bytecode) = bytecode.get(name) else {
            eprintln!("Error: Sonatina did not emit bytecode for contract \"{name}\"");
            had_errors = true;
            continue;
        };
        for warning in contract_size_warnings(
            name,
            contract_bytecode.runtime.len(),
            contract_bytecode.deploy.len(),
        ) {
            eprintln!("Warning: {warning}");
        }
        let deploy_hex = hex::encode(&contract_bytecode.deploy);
        let runtime_hex = hex::encode(&contract_bytecode.runtime);
        let sizes = contract_bytecode.size_report();
        if emit.sizes && sizes.is_none() {
            eprintln!("Error: Sonatina did not emit code sizes for contract \"{name}\"");
            had_errors = true;
            continue;
        }
        if let Err(err) = write_contract_artifacts(
            out_dir,
            report_dir,
            name,
            &deploy_hex,
            &runtime_hex,
            sizes.as_deref(),
            emit,
        ) {
            eprintln!("Error: {err}");
            had_errors = true;
        } else {
            print_contract_artifact_paths(out_dir, name, emit);
        }
    }
    had_errors
}

fn derive_ingot_ir_file_stem(db: &DriverDataBase, ingot: hir::Ingot<'_>) -> String {
    if let Some(name) = ingot
        .config(db)
        .as_ref()
        .and_then(|config| config.metadata.name.as_ref())
        .map(|name| name.to_string())
    {
        return sanitize_name_with_default(&name, "module");
    }

    let ingot_base = ingot.base(db);
    let fallback = ingot_base
        .path_segments()
        .and_then(|mut segments| segments.rfind(|segment| !segment.is_empty()))
        .unwrap_or("module");
    sanitize_name_with_default(fallback, "module")
}

fn describe_emit_selection(emit: EmitSelection) -> String {
    let mut parts = Vec::new();
    if emit.bytecode {
        parts.push("bytecode");
    }
    if emit.runtime_bytecode {
        parts.push("runtime-bytecode");
    }
    if emit.ir {
        parts.push("ir");
    }
    if emit.abi {
        parts.push("abi");
    }
    if emit.metadata {
        parts.push("metadata");
    }
    if emit.sizes {
        parts.push("sizes");
    }
    if emit.executable {
        parts.push("executable");
    }
    if emit.object {
        parts.push("object");
    }
    if emit.staticlib {
        parts.push("staticlib");
    }
    if emit.elf {
        parts.push("elf");
    }
    if emit.wasm {
        parts.push("wasm");
    }
    parts.join(",")
}

#[cfg(feature = "cranelift")]
fn link_native_executable_artifact(
    out_dir: &Utf8Path,
    report_dir: Option<&Utf8Path>,
    file_stem: &str,
    object: &[u8],
    link: NativeLink<'_>,
) -> Result<(), String> {
    let base = sanitize_name_with_default(file_stem, "main");
    let executable_name = base.clone();
    let temp = tempfile::tempdir()
        .map_err(|err| format!("Failed to create temporary native linker directory: {err}"))?;
    let object_path = temp.path().join(format!("{base}.o"));
    let linked_path = temp.path().join(&executable_name);
    fs::write(&object_path, object)
        .map_err(|err| format!("Failed to write temporary native object: {err}"))?;
    // The host code follows the Fe object, whose calls into it an archive
    // resolves.
    let inputs = [object_path.as_path()]
        .into_iter()
        .chain(link.paths.iter().map(|path| path.as_std_path()))
        .collect::<Vec<_>>();
    link_executable(&inputs, link.libraries, &linked_path)?;

    let executable_path = out_dir.join(&executable_name);
    fs::copy(&linked_path, executable_path.as_std_path())
        .map_err(|err| format!("Failed to write native executable {executable_path}: {err}"))?;
    if let Some(report_dir) = report_dir {
        let _ = fs::write(report_dir.join(format!("{base}.o")).as_std_path(), object);
        let _ = fs::copy(
            &linked_path,
            report_dir.join(&executable_name).as_std_path(),
        );
    }
    println!("Wrote {executable_path}");
    Ok(())
}

/// Writes `object`, the native object of a library's `#[unsafe(export)]` functions,
/// as `<name>.o` and as the static library `lib<name>.a`, as `emit` asks.
#[cfg(feature = "cranelift")]
fn write_native_library_artifacts(
    out_dir: &Utf8Path,
    report_dir: Option<&Utf8Path>,
    file_stem: &str,
    object: &[u8],
    emit: EmitSelection,
) -> Result<(), String> {
    let base = sanitize_name_with_default(file_stem, "main");
    let object_name = format!("{base}.o");
    if let Some(report_dir) = report_dir {
        let _ = fs::write(report_dir.join(&object_name).as_std_path(), object);
    }
    if emit.object {
        let object_path = out_dir.join(&object_name);
        fs::write(object_path.as_std_path(), object)
            .map_err(|err| format!("Failed to write native object {object_path}: {err}"))?;
        println!("Wrote {object_path}");
    }
    if emit.staticlib {
        // `ar` adds to an archive that exists, so build a fresh one apart.
        let temp = tempfile::tempdir()
            .map_err(|err| format!("Failed to create temporary native archive directory: {err}"))?;
        let temp_object = temp.path().join(&object_name);
        fs::write(&temp_object, object)
            .map_err(|err| format!("Failed to write temporary native object: {err}"))?;
        let archive_name = format!("lib{base}.a");
        let temp_archive = temp.path().join(&archive_name);
        archive_objects(&[&temp_object], &temp_archive)?;
        let archive_path = out_dir.join(&archive_name);
        fs::copy(&temp_archive, archive_path.as_std_path()).map_err(|err| {
            format!("Failed to write native static library {archive_path}: {err}")
        })?;
        if let Some(report_dir) = report_dir {
            let _ = fs::copy(&temp_archive, report_dir.join(&archive_name).as_std_path());
        }
        println!("Wrote {archive_path}");
    }
    Ok(())
}

// https://eips.ethereum.org/EIPS/eip-170
// https://eips.ethereum.org/EIPS/eip-3860
fn contract_size_warnings(name: &str, runtime_size: usize, init_size: usize) -> Vec<String> {
    let mut warnings = Vec::new();
    for (kind, size, limit, eip) in [
        ("runtime code", runtime_size, 24_576, "EIP-170"),
        (
            "initcode (before constructor arguments)",
            init_size,
            49_152,
            "EIP-3860",
        ),
    ] {
        if size > limit {
            warnings.push(format!(
                "contract `{name}` has {size} bytes of {kind}, exceeding the {eip} limit of {limit} bytes; deployment will fail on chains enforcing this limit"
            ));
        }
    }
    warnings
}

fn write_contract_artifacts(
    out_dir: &Utf8Path,
    report_dir: Option<&Utf8Path>,
    contract_name: &str,
    bytecode: &str,
    runtime_bytecode: &str,
    sizes: Option<&str>,
    emit: EmitSelection,
) -> Result<(), String> {
    let base = sanitize_filename(contract_name);
    if emit.bytecode {
        let deploy_path = out_dir.join(format!("{base}.bin"));
        fs::write(deploy_path.as_std_path(), bytecode)
            .map_err(|err| format!("Failed to write {deploy_path}: {err}"))?;
        if let Some(dir) = report_dir {
            let deploy_path = dir.join(format!("{base}.bin"));
            let _ = fs::write(deploy_path.as_std_path(), bytecode);
        }
    }
    if emit.runtime_bytecode {
        let runtime_path = out_dir.join(format!("{base}.runtime.bin"));
        fs::write(runtime_path.as_std_path(), runtime_bytecode)
            .map_err(|err| format!("Failed to write {runtime_path}: {err}"))?;
        if let Some(dir) = report_dir {
            let runtime_path = dir.join(format!("{base}.runtime.bin"));
            let _ = fs::write(runtime_path.as_std_path(), runtime_bytecode);
        }
    }
    if let Some(sizes) = sizes {
        let sizes_path = out_dir.join(format!("{base}.sizes.txt"));
        fs::write(sizes_path.as_std_path(), sizes)
            .map_err(|err| format!("Failed to write {sizes_path}: {err}"))?;
        if let Some(dir) = report_dir {
            let sizes_path = dir.join(format!("{base}.sizes.txt"));
            let _ = fs::write(sizes_path.as_std_path(), sizes);
        }
    }
    Ok(())
}

fn print_contract_artifact_paths(out_dir: &Utf8Path, contract_name: &str, emit: EmitSelection) {
    let base = sanitize_filename(contract_name);
    if emit.bytecode {
        println!("Wrote {out_dir}/{base}.bin");
    }
    if emit.runtime_bytecode {
        println!("Wrote {out_dir}/{base}.runtime.bin");
    }
    if emit.sizes {
        println!("Wrote {out_dir}/{base}.sizes.txt");
    }
}

fn sanitize_filename(name: &str) -> String {
    sanitize_name_with_default(name, "contract")
}

fn sanitize_name_with_default(name: &str, default_name: &str) -> String {
    let sanitized: String = name
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '_' || c == '-' {
                c
            } else {
                '_'
            }
        })
        .collect();

    if sanitized.is_empty() {
        default_name.into()
    } else {
        sanitized
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::Value;
    use tempfile::tempdir;

    #[test]
    fn contract_size_warnings_respect_inclusive_byte_limits() {
        assert!(contract_size_warnings("Small", 0, 0).is_empty());
        assert!(contract_size_warnings("AtLimit", 24_576, 49_152).is_empty());
        let runtime = contract_size_warnings("Big", 24_577, 49_152);
        assert_eq!(runtime.len(), 1);
        assert!(runtime[0].contains("`Big` has 24577 bytes of runtime code"));
        assert!(runtime[0].contains("EIP-170 limit of 24576 bytes"));
        let init = contract_size_warnings("LargeInit", 24_576, 49_153);
        assert_eq!(init.len(), 1);
        assert!(init[0].contains("49153 bytes of initcode"));
        assert!(init[0].contains("EIP-3860 limit of 49152 bytes"));
        assert_eq!(contract_size_warnings("Both", 24_577, 49_153).len(), 2);
    }

    #[test]
    fn describe_emit_selection_lists_abi() {
        let emit = EmitSelection {
            bytecode: false,
            runtime_bytecode: false,
            ir: false,
            abi: true,
            metadata: false,
            sizes: false,
            executable: false,
            object: false,
            staticlib: false,
            elf: false,
            wasm: false,
        };
        assert_eq!(describe_emit_selection(emit), "abi");
    }

    #[test]
    fn write_abi_artifacts_copies_into_report_dir() {
        let code = include_str!("../tests/fixtures/cli_output/emit_abi/abi_contract.fe");

        let temp_input = tempdir().expect("tempdir");
        let file_path = temp_input.path().join("test.fe");
        let url = Url::from_file_path(&file_path).expect("file path to url");
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(&mut db, url, Some(code.to_string()));
        let top_mod = db.top_mod(file);
        let temp = tempdir().expect("tempdir");
        let out_dir =
            Utf8PathBuf::from_path_buf(temp.path().join("out")).expect("utf8 output path");
        let report_dir =
            Utf8PathBuf::from_path_buf(temp.path().join("report")).expect("utf8 report path");
        fs::create_dir_all(out_dir.as_std_path()).expect("create output dir");
        fs::create_dir_all(report_dir.as_std_path()).expect("create report dir");

        let names = vec!["Foo".to_string()];
        let had_errors =
            write_abi_artifacts(&db, top_mod.ingot(&db), &names, &out_dir, Some(&report_dir));
        assert!(!had_errors, "unexpected ABI write error");

        let out_abi = out_dir.join("Foo.abi.json");
        let report_abi = report_dir.join("Foo.abi.json");
        assert!(out_abi.exists(), "missing output ABI");
        assert!(report_abi.exists(), "missing report ABI");

        let out_json = fs::read_to_string(out_abi.as_std_path()).expect("read output ABI");
        let report_json = fs::read_to_string(report_abi.as_std_path()).expect("read report ABI");
        assert_eq!(out_json, report_json);

        let abi: Value = serde_json::from_str(&out_json).expect("parse output ABI");
        let function = abi
            .as_array()
            .expect("abi array")
            .iter()
            .find(|entry| entry["type"] == "function")
            .expect("function entry");
        assert_eq!(function["name"], "ping");
    }

    #[test]
    fn write_abi_artifacts_removes_stale_empty_outputs() {
        let temp_input = tempdir().expect("tempdir");
        let file_path = temp_input.path().join("test.fe");
        let url = Url::from_file_path(&file_path).expect("file path to url");
        let temp = tempdir().expect("tempdir");
        let out_dir =
            Utf8PathBuf::from_path_buf(temp.path().join("out")).expect("utf8 output path");
        let report_dir =
            Utf8PathBuf::from_path_buf(temp.path().join("report")).expect("utf8 report path");
        fs::create_dir_all(out_dir.as_std_path()).expect("create output dir");
        fs::create_dir_all(report_dir.as_std_path()).expect("create report dir");

        let mut first_db = DriverDataBase::default();
        let first_code = include_str!("../tests/fixtures/cli_output/emit_abi/abi_contract.fe");
        let first_file =
            first_db
                .workspace()
                .touch(&mut first_db, url.clone(), Some(first_code.to_string()));
        let first_top_mod = first_db.top_mod(first_file);
        let names = vec!["Foo".to_string()];
        let had_errors = write_abi_artifacts(
            &first_db,
            first_top_mod.ingot(&first_db),
            &names,
            &out_dir,
            Some(&report_dir),
        );
        assert!(!had_errors, "unexpected ABI write error");
        assert!(out_dir.join("Foo.abi.json").exists(), "missing output ABI");
        assert!(
            report_dir.join("Foo.abi.json").exists(),
            "missing report ABI"
        );

        let mut second_db = DriverDataBase::default();
        let second_code = r#"
msg FooMsg {
    #[selector = 0x12345678]
    Ping -> u256,
}

pub contract Foo {
    recv FooMsg {
        Ping -> u256 {
            return 1
        }
    }
}
"#;
        let second_file =
            second_db
                .workspace()
                .touch(&mut second_db, url, Some(second_code.to_string()));
        let second_top_mod = second_db.top_mod(second_file);
        let had_errors = write_abi_artifacts(
            &second_db,
            second_top_mod.ingot(&second_db),
            &names,
            &out_dir,
            Some(&report_dir),
        );
        assert!(!had_errors, "unexpected ABI cleanup error");
        assert!(
            !out_dir.join("Foo.abi.json").exists(),
            "stale output ABI should be removed"
        );
        assert!(
            !report_dir.join("Foo.abi.json").exists(),
            "stale report ABI should be removed"
        );
    }
}
