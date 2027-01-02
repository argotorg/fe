//! Pure production and safe atomic materialization of compile-time byte artifacts.

use std::{
    collections::{HashSet, VecDeque},
    fs::{self, OpenOptions},
    io::Write,
    path::{Component, Path},
    sync::atomic::{AtomicU64, Ordering},
};

use camino::{Utf8Path, Utf8PathBuf};
use common::{
    InputDb,
    diagnostics::{CompleteDiagnostic, Severity},
    file::IngotFileKind,
    ingot::IngotKind,
    stdlib::is_embedded_builtin,
};
use hir::{
    analysis::{
        diagnostics::DiagnosticVoucher,
        semantic::{ConstArtifactError, evaluate_const_artifact_root},
    },
    core::generation::ingot_generation_diagnostics,
    hir_def::TopLevelMod,
};

use crate::DriverDataBase;

static TEMP_NONCE: AtomicU64 = AtomicU64::new(0);

/// Immutable bytes produced by a public constant artifact root.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Artifact {
    pub bytes: Vec<u8>,
}

/// Outcome of writing an artifact into a host-selected destination directory.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MaterializeOutcome {
    Written,
    Unchanged,
}

/// Failure produced while checking diagnostics or evaluating an artifact root.
#[derive(Clone, Debug)]
pub enum ArtifactError {
    Diagnostics(Vec<CompleteDiagnostic>),
    Message(String),
}

impl ArtifactError {
    pub fn format(&self, db: &DriverDataBase) -> String {
        match self {
            Self::Diagnostics(diags) => db.format_complete_diagnostics(diags),
            Self::Message(msg) => format!("Error: {msg}\n"),
        }
    }
}

/// Checks the module's ingot/HIR diagnostics and evaluates the requested
/// `pub const` root into immutable bytes without writing files or launching
/// external tools.
pub fn produce_const_artifact(
    db: &DriverDataBase,
    top_mod: TopLevelMod<'_>,
    root_path: &str,
) -> Result<Artifact, ArtifactError> {
    produce_const_artifact_with_steps(db, top_mod, root_path).map(|(artifact, _)| artifact)
}

/// Same as [`produce_const_artifact`], also returning the root CTFE budget
/// step count spent evaluating the requested root (nested `const` references
/// use isolated budgets by default and are not summed here).
pub fn produce_const_artifact_with_steps(
    db: &DriverDataBase,
    top_mod: TopLevelMod<'_>,
    root_path: &str,
) -> Result<(Artifact, usize), ArtifactError> {
    let mut diags: Vec<CompleteDiagnostic> = Vec::new();
    let mut has_errors = false;

    let ingot = top_mod.ingot(db);
    let mut seen = HashSet::new();
    seen.insert(ingot.base(db).clone());
    let mut pending: VecDeque<_> = ingot
        .dependencies(db)
        .iter()
        .map(|(_, url)| url.clone())
        .collect();
    while let Some(dep_url) = pending.pop_front() {
        if !seen.insert(dep_url.clone()) || is_embedded_builtin(&dep_url) {
            continue;
        }
        let Some(dep_ingot) = db.workspace().containing_ingot(db, dep_url.clone()) else {
            continue;
        };
        if !dep_ingot
            .files(db)
            .iter()
            .any(|(_, file)| matches!(file.kind(db), Some(IngotFileKind::Source)))
        {
            return Err(ArtifactError::Message(format!(
                "dependency ingot `{dep_url}` has no source files"
            )));
        }
        pending.extend(dep_ingot.dependencies(db).iter().map(|(_, u)| u.clone()));
        for d in ingot_generation_diagnostics(db, dep_ingot) {
            let complete = d.to_complete(db);
            if complete.severity == Severity::Error {
                has_errors = true;
            }
            diags.push(complete);
        }
        let dep_hir = db.run_on_ingot(dep_ingot);
        if dep_hir.has_errors(db) {
            has_errors = true;
        }
        diags.extend(dep_hir.finalize(db));
    }

    for d in ingot_generation_diagnostics(db, ingot) {
        let complete = d.to_complete(db);
        if complete.severity == Severity::Error {
            has_errors = true;
        }
        diags.push(complete);
    }

    let hir_diags = if ingot.kind(db) == IngotKind::StandAlone {
        db.run_on_top_mod(top_mod)
    } else {
        db.run_on_ingot(ingot)
    };
    if hir_diags.has_errors(db) {
        has_errors = true;
    }
    diags.extend(hir_diags.finalize(db));

    if has_errors {
        return Err(ArtifactError::Diagnostics(diags));
    }

    match evaluate_const_artifact_root(db, top_mod, root_path) {
        Ok(artifact) => Ok((
            Artifact {
                bytes: artifact.bytes,
            },
            artifact.eval_steps,
        )),
        Err(ConstArtifactError::Diagnostic(diag)) => Err(ArtifactError::Diagnostics(vec![*diag])),
        Err(ConstArtifactError::Message(msg)) => Err(ArtifactError::Message(msg)),
    }
}

/// Validates `out_dir/leaf_name` without creating directories or writing files.
///
/// Multi-file callers should preflight every destination before calling
/// [`materialize_artifact`]. Rejects path traversal, separators, symlinked
/// output directories or destinations, existing directories, and collisions
/// with any path in `source_files`.
pub fn preflight_materialize_artifact(
    out_dir: &Utf8Path,
    leaf_name: &str,
    source_files: &[Utf8PathBuf],
) -> Result<(), String> {
    validate_leaf_name(leaf_name)?;

    let out_std = out_dir.as_std_path();
    let dir_exists = match fs::symlink_metadata(out_std) {
        Ok(meta) => {
            if meta.file_type().is_symlink() {
                return Err(format!(
                    "artifact output directory `{out_dir}` must not be a symlink"
                ));
            }
            if !meta.is_dir() {
                return Err(format!(
                    "artifact output path `{out_dir}` is not a directory"
                ));
            }
            true
        }
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => false,
        Err(err) => {
            return Err(format!(
                "failed to inspect artifact output directory `{out_dir}`: {err}"
            ));
        }
    };

    if !dir_exists {
        return Ok(());
    }

    let canonical_out_dir = fs::canonicalize(out_std).map_err(|err| {
        format!("failed to canonicalize artifact output directory `{out_dir}`: {err}")
    })?;
    let dest = canonical_out_dir.join(leaf_name);

    for src in source_files {
        if let Ok(canonical_src) = fs::canonicalize(src.as_std_path())
            && canonical_src == dest
        {
            return Err(format!(
                "artifact output `{leaf_name}` collides with source file `{src}`"
            ));
        }
    }

    match fs::symlink_metadata(&dest) {
        Ok(meta) => {
            if meta.file_type().is_symlink() {
                return Err(format!(
                    "artifact destination `{}` must not be a symlink",
                    dest.display()
                ));
            }
            if meta.is_dir() {
                return Err(format!(
                    "artifact destination `{}` is a directory",
                    dest.display()
                ));
            }
        }
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => {}
        Err(err) => {
            return Err(format!(
                "failed to inspect artifact destination `{}`: {err}",
                dest.display()
            ));
        }
    }

    Ok(())
}

/// Atomically writes `artifact` to `out_dir/leaf_name` as a single leaf file.
///
/// Atomicity applies per file via a private temporary sibling and rename.
/// Multi-file callers should call [`preflight_materialize_artifact`] on all
/// destinations before writing; an OS I/O error while writing a later file may
/// leave earlier files already updated. Skips writing when the destination
/// already contains identical bytes.
pub fn materialize_artifact(
    artifact: &Artifact,
    out_dir: &Utf8Path,
    leaf_name: &str,
    source_files: &[Utf8PathBuf],
) -> Result<MaterializeOutcome, String> {
    preflight_materialize_artifact(out_dir, leaf_name, source_files)?;

    let out_std = out_dir.as_std_path();
    if let Err(err) = fs::symlink_metadata(out_std)
        && err.kind() == std::io::ErrorKind::NotFound
    {
        fs::create_dir_all(out_std).map_err(|create_err| {
            format!("failed to create artifact output directory `{out_dir}`: {create_err}")
        })?;
    }

    let canonical_out_dir = fs::canonicalize(out_std).map_err(|err| {
        format!("failed to canonicalize artifact output directory `{out_dir}`: {err}")
    })?;
    let dest = canonical_out_dir.join(leaf_name);

    if let Ok(meta) = fs::symlink_metadata(&dest)
        && meta.is_file()
        && let Ok(existing) = fs::read(&dest)
        && existing == artifact.bytes
    {
        return Ok(MaterializeOutcome::Unchanged);
    }

    let pid = std::process::id();
    let nonce = TEMP_NONCE.fetch_add(1, Ordering::Relaxed);
    let tmp_path = canonical_out_dir.join(format!(".fe-artifact-{pid}-{nonce}.tmp"));

    let write_res = (|| -> std::io::Result<()> {
        let mut opts = OpenOptions::new();
        opts.write(true).create_new(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt;
            opts.mode(0o600);
        }
        let mut file = opts.open(&tmp_path)?;
        file.write_all(&artifact.bytes)?;
        file.sync_all()?;
        drop(file);
        fs::rename(&tmp_path, &dest)?;
        Ok(())
    })();

    if let Err(err) = write_res {
        let _ = fs::remove_file(&tmp_path);
        return Err(format!(
            "failed to write artifact `{}`: {err}",
            dest.display()
        ));
    }

    Ok(MaterializeOutcome::Written)
}

/// Validates that `leaf_name` is a single safe portable ASCII filename without
/// traversal or directory separators.
pub fn validate_leaf_name(leaf_name: &str) -> Result<(), String> {
    if leaf_name.is_empty() {
        return Err("artifact output file name must not be empty".to_string());
    }
    if !leaf_name.is_ascii() {
        return Err(format!(
            "artifact output file name `{leaf_name}` must contain only ASCII characters"
        ));
    }
    if leaf_name.contains('/') || leaf_name.contains('\\') || leaf_name.contains('\0') {
        return Err(format!(
            "artifact output file name `{leaf_name}` must be a single file name without path separators"
        ));
    }
    let mut components = Path::new(leaf_name).components();
    match (components.next(), components.next()) {
        (Some(Component::Normal(_)), None) => Ok(()),
        _ => Err(format!(
            "artifact output file name `{leaf_name}` must be a single normal file name"
        )),
    }
}
