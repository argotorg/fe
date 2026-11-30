use std::collections::HashSet;

use camino::Utf8PathBuf;
use common::{
    InputDb,
    config::{Config, WorkspaceConfig},
};
use driver::DriverDataBase;
use driver::cli_target::{CliTarget, resolve_cli_target};
use driver::project_target::dependency_target_mismatch;
use hir::hir_def::{HirIngot, TopLevelMod};
use mir::build_runtime_package;
use url::Url;

use crate::BuildBackend;
use crate::dependency_diagnostics::CompilationDiagnostics;
use crate::report::{
    copy_input_into_report, create_dir_all_utf8, create_report_staging_dir, enable_panic_report,
    normalize_report_out_path, tar_gz_dir, write_report_meta,
};
use crate::workspace_ingot::{
    INGOT_REQUIRES_WORKSPACE_ROOT, WorkspaceMemberRef, ingot_has_source_files,
    select_workspace_member_paths,
};

#[derive(Debug, Clone)]
struct ReportContext {
    root_dir: Utf8PathBuf,
}

fn write_report_file(report: &ReportContext, rel: &str, contents: &str) {
    let path = report.root_dir.join(rel);
    if let Some(parent) = path.parent() {
        let _ = std::fs::create_dir_all(parent);
    }
    let _ = std::fs::write(path, contents);
}

#[allow(clippy::too_many_arguments)]
pub fn check(
    path: &Utf8PathBuf,
    ingot: Option<&str>,
    force_standalone: bool,
    backend: BuildBackend,
    profile: &str,
    dump_mir: bool,
    report_out: Option<&Utf8PathBuf>,
    report_failed_only: bool,
    recovery_mode: bool,
) -> Result<bool, String> {
    let mut db = backend.database(profile, recovery_mode);

    let report_root = report_out
        .map(|out| -> Result<_, String> {
            let staging = create_report_staging_dir("target/fe-check-report-staging")?;
            let out = normalize_report_out_path(out)?;
            Ok((out, staging))
        })
        .transpose()?;

    let report_ctx = report_root
        .as_ref()
        .map(|(_, staging)| -> Result<_, String> {
            let inputs_dir = staging.join("inputs");
            create_dir_all_utf8(&inputs_dir)?;
            create_dir_all_utf8(&staging.join("artifacts"))?;
            create_dir_all_utf8(&staging.join("errors"))?;
            write_report_meta(staging, "fe check report", None);
            Ok(ReportContext {
                root_dir: staging.clone(),
            })
        })
        .transpose()?;

    let target = match resolve_cli_target(&mut db, path, force_standalone) {
        Ok(target) => target,
        Err(message) => {
            if let Some(report) = report_ctx.as_ref() {
                write_report_file(report, "errors/cli_target.txt", &format!("{message}\n"));
            }

            if let Some((out, staging)) = report_root {
                let has_errors = true;
                let should_write = !report_failed_only || has_errors;
                if should_write {
                    write_check_manifest(&staging, path, dump_mir, has_errors);
                    if let Err(err) = tar_gz_dir(&staging, &out) {
                        eprintln!("Error: failed to write report `{out}`: {err}");
                        eprintln!("Report staging directory left at `{staging}`");
                    } else {
                        let _ = std::fs::remove_dir_all(&staging);
                        println!("wrote report: {out}");
                    }
                } else {
                    let _ = std::fs::remove_dir_all(&staging);
                }
            }

            return Err(message);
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

    let _panic_guard = report_ctx
        .as_ref()
        .map(|report| enable_panic_report(report.root_dir.join("errors/panic_full.txt")));

    let has_errors = match target {
        CliTarget::StandaloneFile(file_path) => {
            if ingot.is_some() {
                eprintln!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}");
                true
            } else {
                check_single_file(&mut db, &file_path, dump_mir, report_ctx.as_ref())
            }
        }
        CliTarget::Directory(dir_path) => {
            check_directory(&mut db, &dir_path, ingot, dump_mir, report_ctx.as_ref())
        }
    };

    if let Some((out, staging)) = report_root {
        let should_write = !report_failed_only || has_errors;
        if should_write {
            write_check_manifest(&staging, path, dump_mir, has_errors);
            if let Err(err) = tar_gz_dir(&staging, &out) {
                eprintln!("Error: failed to write report `{out}`: {err}");
                eprintln!("Report staging directory left at `{staging}`");
            } else {
                let _ = std::fs::remove_dir_all(&staging);
                println!("wrote report: {out}");
            }
        } else {
            let _ = std::fs::remove_dir_all(&staging);
        }
    }

    Ok(has_errors)
}

#[allow(clippy::too_many_arguments)]
fn check_directory(
    db: &mut DriverDataBase,
    dir_path: &Utf8PathBuf,
    ingot: Option<&str>,
    dump_mir: bool,
    report: Option<&ReportContext>,
) -> bool {
    let ingot_url = match dir_url(dir_path) {
        Ok(url) => url,
        Err(message) => {
            eprintln!("{message}");
            return true;
        }
    };

    let had_init_diagnostics = driver::init_ingot(db, &ingot_url);
    if had_init_diagnostics {
        if let Some(report) = report {
            write_report_file(
                report,
                "errors/diagnostics.txt",
                "compilation errors while initializing ingot",
            );
        }
        return true;
    }

    let config = match config_from_db(db, &ingot_url) {
        Ok(Some(config)) => config,
        Ok(None) => {
            if ingot.is_some() {
                eprintln!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}");
                return true;
            }
            eprintln!("Error: No fe.toml file found in the root directory");
            return true;
        }
        Err(err) => {
            eprintln!("Error: {err}");
            return true;
        }
    };

    match config {
        Config::Workspace(workspace) => {
            check_workspace(db, dir_path, *workspace, ingot, dump_mir, report)
        }
        Config::Ingot(_) => {
            if ingot.is_some() {
                eprintln!("Error: {INGOT_REQUIRES_WORKSPACE_ROOT}");
                return true;
            }
            if let Some(mismatch) = dependency_target_mismatch(db, &ingot_url) {
                eprintln!("Error: {mismatch}");
                return true;
            }
            check_ingot_url(db, &ingot_url, dump_mir, report)
        }
    }
}

fn config_from_db(db: &DriverDataBase, ingot_url: &Url) -> Result<Option<Config>, String> {
    let config_url = ingot_url
        .join("fe.toml")
        .map_err(|_| format!("Failed to locate fe.toml for {ingot_url}"))?;
    let Some(file) = db.workspace().get(db, &config_url) else {
        return Ok(None);
    };
    let config = Config::parse(file.text(db))
        .map_err(|err| format!("Failed to parse {config_url}: {err}"))?;
    Ok(Some(config))
}

fn dir_url(path: &Utf8PathBuf) -> Result<Url, String> {
    let canonical_path = match path.canonicalize_utf8() {
        Ok(path) => path,
        Err(_) => {
            let cwd = std::env::current_dir()
                .map_err(|err| format!("Failed to read current directory: {err}"))?;
            let cwd = Utf8PathBuf::from_path_buf(cwd)
                .map_err(|_| "Current directory is not valid UTF-8".to_string())?;
            cwd.join(path)
        }
    };
    Url::from_directory_path(canonical_path.as_str())
        .map_err(|_| format!("Error: invalid or non-existent directory path: {path}"))
}

#[allow(clippy::too_many_arguments)]
fn check_ingot_url(
    db: &mut DriverDataBase,
    ingot_url: &Url,
    dump_mir: bool,
    report: Option<&ReportContext>,
) -> bool {
    if db
        .workspace()
        .containing_ingot(db, ingot_url.clone())
        .is_none()
    {
        // Check if the issue is a missing fe.toml file
        let Ok(config_url) = ingot_url.join("fe.toml") else {
            eprintln!("Error: Invalid ingot directory path");
            return true;
        };

        if db.workspace().get(db, &config_url).is_none() {
            eprintln!("Error: No fe.toml file found in the root directory");
            eprintln!("       Expected fe.toml at: {config_url}");
            eprintln!(
                "       Make sure you're in an fe project directory or create a fe.toml file"
            );
        } else {
            eprintln!("Error: Could not resolve ingot from directory");
        }
        return true;
    }

    if prepare_generation(db, std::slice::from_ref(ingot_url), report) {
        return true;
    }
    let mut seen = HashSet::new();
    check_ingot_and_dependencies(db, ingot_url, dump_mir, report, &mut seen)
}

/// Check the program the selected ingots generate: replace the authored
/// database with their one prepared view when they request generation.
/// Returns whether preparation failed.
fn prepare_generation(
    db: &mut DriverDataBase,
    roots: &[Url],
    report: Option<&ReportContext>,
) -> bool {
    match driver::generation::prepare_ingots_in_place(db, roots) {
        Ok(()) => false,
        Err(error) => {
            report_generation_error(db, &error, report);
            true
        }
    }
}

/// Print a generation error where it is placed, and record it in the report.
fn report_generation_error(
    db: &DriverDataBase,
    error: &driver::generation::GenerationError,
    report: Option<&ReportContext>,
) {
    let text = error.located(db);
    eprintln!("{text}");
    if let Some(report) = report {
        write_report_file(report, "errors/generation.txt", &format!("{text}\n"));
    }
}

#[allow(clippy::too_many_arguments)]
fn check_workspace(
    db: &mut DriverDataBase,
    dir_path: &Utf8PathBuf,
    workspace_config: WorkspaceConfig,
    ingot: Option<&str>,
    dump_mir: bool,
    report: Option<&ReportContext>,
) -> bool {
    let workspace_url = match dir_url(dir_path) {
        Ok(url) => url,
        Err(message) => {
            eprintln!("{message}");
            return true;
        }
    };

    let members = match driver::workspace_members(&workspace_config.workspace, &workspace_url) {
        Ok(members) => members,
        Err(err) => {
            eprintln!("Error: Failed to resolve workspace members: {err}");
            return true;
        }
    };

    if members.is_empty() {
        let paths: Vec<&str> = workspace_config
            .workspace
            .members
            .iter()
            .map(|m| m.path.as_str())
            .collect();
        if paths.is_empty() {
            eprintln!("Warning: No workspace members configured in fe.toml");
        } else {
            eprintln!(
                "Warning: No workspace members found. The configured member paths do not exist:\n  {}",
                paths.join("\n  ")
            );
        }
        return false;
    }

    let selected_member_paths = match select_workspace_member_paths(
        dir_path,
        dir_path,
        members
            .iter()
            .map(|member| WorkspaceMemberRef::new(member.path.as_path(), member.name.as_deref())),
        ingot,
    ) {
        Ok(paths) => paths,
        Err(err) => {
            eprintln!("Error: {err}");
            return true;
        }
    };
    let selected_member_paths: HashSet<Utf8PathBuf> = selected_member_paths.into_iter().collect();
    let members = members
        .into_iter()
        .filter(|member| selected_member_paths.contains(&dir_path.join(member.path.as_str())))
        .collect::<Vec<_>>();

    // A dependency of another target is reported before any provider runs, as
    // for a single ingot; the member is not prepared or checked.
    let mut has_errors = false;
    let mut members_to_check = Vec::new();
    for member in members {
        if let Some(mismatch) = dependency_target_mismatch(db, &member.url) {
            eprintln!("Error: {mismatch}");
            has_errors = true;
        } else {
            members_to_check.push(member);
        }
    }
    let members = members_to_check;

    // One prepared view serves every selected member; a prepared view refuses
    // a second preparation.
    let roots = members
        .iter()
        .map(|member| member.url.clone())
        .collect::<Vec<_>>();
    if let Err(error) = driver::generation::prepare_ingots_in_place(db, &roots) {
        // The combined preparation stops at its first error, so the members
        // are prepared and checked one by one to report what each has.
        report_generation_error(db, &error, report);
        let first = error.located(db);
        let urls = members
            .into_iter()
            .map(|member| member.url)
            .collect::<Vec<_>>();
        check_members_separately(db, &urls, first, dump_mir, report);
        return true;
    }

    let mut seen = HashSet::new();
    for member in members {
        let member_url = member.url;
        let member_has_errors =
            check_ingot_and_dependencies(db, &member_url, dump_mir, report, &mut seen);
        has_errors |= member_has_errors;
    }

    has_errors
}

/// Check each member of a workspace on its own after the preparation of all of
/// them failed with `first`, which is already reported. A member whose own
/// preparation fails reports its error and is not checked, as a single ingot is
/// not; so does a member that depends on one. Another member is checked in its
/// own prepared view, or in the authored one when it generates nothing. An
/// error that several members share, such as one of a common dependency, is
/// reported once.
fn check_members_separately(
    db: &mut DriverDataBase,
    members: &[Url],
    first: String,
    dump_mir: bool,
    report: Option<&ReportContext>,
) {
    let mut reported = vec![first];
    let mut seen = HashSet::new();
    for member in members {
        match driver::generation::prepare_ingots(db, std::slice::from_ref(member)) {
            Err(error) => {
                let text = error.located(db);
                if !reported.contains(&text) {
                    eprintln!("{text}");
                    reported.push(text);
                }
            }
            Ok(Some(mut view)) => {
                check_ingot_and_dependencies(&mut view, member, dump_mir, report, &mut seen);
            }
            Ok(None) => {
                check_ingot_and_dependencies(db, member, dump_mir, report, &mut seen);
            }
        }
    }
    if let Some(report) = report {
        let text = reported
            .iter()
            .map(|text| format!("{text}\n"))
            .collect::<String>();
        write_report_file(report, "errors/generation.txt", &text);
    }
}

#[allow(clippy::too_many_arguments)]
fn check_ingot_and_dependencies(
    db: &mut DriverDataBase,
    ingot_url: &Url,
    dump_mir: bool,
    report: Option<&ReportContext>,
    seen: &mut HashSet<Url>,
) -> bool {
    if !seen.insert(ingot_url.clone()) {
        return false;
    }

    let Some(ingot) = db.workspace().containing_ingot(db, ingot_url.clone()) else {
        eprintln!("Error: Could not resolve ingot {ingot_url}");
        return true;
    };

    if !ingot_has_source_files(db, ingot) {
        eprintln!("Error: Could not find source files for ingot {ingot_url}");
        return true;
    }

    let diagnostics = CompilationDiagnostics::for_ingot_with_seen(db, ingot, seen);
    let mut has_errors = false;

    if !diagnostics.hir.is_empty() {
        diagnostics.hir.emit(db);
        if let Some(report) = report {
            let formatted = diagnostics.hir.format_diags(db);
            write_report_file(report, "errors/diagnostics.txt", &formatted);
        }
        has_errors = diagnostics.hir.has_errors(db);
    }

    if !diagnostics.mir.is_empty() {
        db.emit_complete_diagnostics(&diagnostics.mir);
        has_errors |= diagnostics.mir_has_errors();
    }

    if !diagnostics.dependencies.is_empty() {
        has_errors = true;
        let formatted = diagnostics.dependencies.format(db);
        eprint!("{formatted}");

        if let Some(report) = report {
            write_report_file(report, "errors/dependency_diagnostics.txt", &formatted);
        }
    }

    if !has_errors {
        let root_mod = ingot.root_mod(db);
        if dump_mir {
            dump_module_mir(db, root_mod);
        }
        if let Some(report) = report {
            write_check_artifacts(db, root_mod, report);
        }
    }

    has_errors
}

#[allow(clippy::too_many_arguments)]
fn check_single_file(
    db: &mut DriverDataBase,
    file_path: &Utf8PathBuf,
    dump_mir: bool,
    report: Option<&ReportContext>,
) -> bool {
    // Create a file URL for the single .fe file
    let canonical = match file_path.canonicalize_utf8() {
        Ok(p) => p,
        Err(e) => {
            eprintln!("Error: Cannot canonicalize {file_path}: {e}");
            return true;
        }
    };
    let Ok(file_url) = Url::from_file_path(&canonical) else {
        eprintln!("Error: Invalid file path: {file_path}");
        return true;
    };

    // Read the file content
    let content = match std::fs::read_to_string(file_path) {
        Ok(content) => content,
        Err(err) => {
            eprintln!("Error: Failed to read file {file_path}: {err}");
            return true;
        }
    };

    // Add the file to the workspace
    db.workspace().touch(db, file_url.clone(), Some(content));

    // Try to get the file and check it for errors
    if let Some(file) = db.workspace().get(db, &file_url) {
        match driver::generation::prepare_file(db, file) {
            Ok(Some(prepared)) => {
                *db = prepared;
            }
            Ok(None) => {}
            Err(error) => {
                report_generation_error(db, &error, report);
                return true;
            }
        }
        let file = db
            .workspace()
            .get(db, &file_url)
            .expect("prepared source file");
        let top_mod = db.top_mod(file);
        let diagnostics = CompilationDiagnostics::for_top_mod(db, top_mod, &file_url);
        let mut has_errors = false;

        if !diagnostics.hir.is_empty() {
            has_errors = diagnostics.hir.has_errors(db);
            if has_errors {
                eprintln!("errors in {file_url}");
                eprintln!();
            }
            diagnostics.hir.emit(db);
            if let Some(report) = report {
                let formatted = diagnostics.hir.format_diags(db);
                write_report_file(report, "errors/diagnostics.txt", &formatted);
            }
        }

        if !diagnostics.mir.is_empty() {
            if !has_errors && diagnostics.mir_has_errors() {
                eprintln!("errors in {file_url}");
                eprintln!();
            }
            db.emit_complete_diagnostics(&diagnostics.mir);
            has_errors |= diagnostics.mir_has_errors();
        }
        if !diagnostics.dependencies.is_empty() {
            let formatted = diagnostics.dependencies.format(db);
            eprint!("{formatted}");
            if let Some(report) = report {
                write_report_file(report, "errors/dependency_diagnostics.txt", &formatted);
            }
            has_errors = true;
        }

        if has_errors {
            return true;
        }
        if dump_mir {
            dump_module_mir(db, top_mod);
        }
        if let Some(report) = report {
            write_check_artifacts(db, top_mod, report);
        }
    } else {
        eprintln!("Error: Could not process file {file_path}");
        return true;
    }

    false
}

fn dump_module_mir(db: &DriverDataBase, top_mod: TopLevelMod<'_>) {
    match build_runtime_package(db, top_mod) {
        Ok(package) => {
            println!("=== Runtime Package for module ===");
            print!("{package:#?}");
        }
        Err(err) => eprintln!("failed to build runtime package: {err}"),
    }
}

fn write_check_manifest(
    staging: &Utf8PathBuf,
    path: &Utf8PathBuf,
    dump_mir: bool,
    has_errors: bool,
) {
    let mut out = String::new();
    out.push_str("fe check report\n");
    out.push_str(&format!("path: {path}\n"));
    out.push_str(&format!("dump_mir: {dump_mir}\n"));
    out.push_str(&format!(
        "status: {}\n",
        if has_errors { "failed" } else { "ok" }
    ));
    out.push_str(&format!("fe_version: {}\n", env!("CARGO_PKG_VERSION")));
    let _ = std::fs::write(staging.join("manifest.txt"), out);
}

fn write_check_artifacts(db: &DriverDataBase, top_mod: TopLevelMod<'_>, report: &ReportContext) {
    match build_runtime_package(db, top_mod) {
        Ok(package) => {
            write_report_file(
                report,
                "artifacts/runtime_package.txt",
                &format!("{package:#?}"),
            );
        }
        Err(err) => {
            write_report_file(
                report,
                "artifacts/runtime_package_error.txt",
                &format!("{err}"),
            );
        }
    }
}
