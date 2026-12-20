use std::{
    collections::{BTreeMap, HashSet, VecDeque, btree_map::Entry},
    fmt::Write as _,
};

use common::{
    InputDb,
    diagnostics::{CompleteDiagnostic, Severity},
    stdlib::is_embedded_builtin,
};
use driver::{DriverDataBase, db::DiagnosticsCollection};
use hir::{Ingot, analysis::semantic::collect_blocked_semantic_bodies, hir_def::TopLevelMod};
use url::Url;

use crate::workspace_ingot::ingot_has_source_files;

#[derive(Default)]
pub(crate) struct DependencyIssues<'db> {
    issues: Vec<DependencyIssue<'db>>,
}

pub(crate) struct CompilationDiagnostics<'db> {
    pub(crate) hir: DiagnosticsCollection<'db>,
    pub(crate) dependencies: DependencyIssues<'db>,
    /// The analysis of the roots' bodies, in the roots' ingot.
    pub(crate) mir: Vec<CompleteDiagnostic>,
}

enum DependencyIssue<'db> {
    MissingSourceFiles(Url),
    Diagnostics {
        url: Url,
        hir: DiagnosticsCollection<'db>,
    },
    /// The analysis of the dependency's bodies the roots reach.
    Reached {
        url: Url,
        mir: Vec<CompleteDiagnostic>,
    },
}

impl DependencyIssue<'_> {
    fn format(&self, db: &DriverDataBase, out: &mut String) {
        let url = match self {
            Self::MissingSourceFiles(url)
            | Self::Diagnostics { url, .. }
            | Self::Reached { url, .. } => url,
        };
        append_dependency_header(db, url, out);
        match self {
            DependencyIssue::MissingSourceFiles(url) => {
                let _ = writeln!(out, "Error: Could not find source files for ingot {url}");
            }
            DependencyIssue::Diagnostics { hir, .. } => out.push_str(&hir.format_diags(db)),
            DependencyIssue::Reached { mir, .. } => {
                out.push_str(&db.format_complete_diagnostics(mir));
            }
        }
        if !out.ends_with('\n') {
            out.push('\n');
        }
    }
}

impl<'db> DependencyIssues<'db> {
    pub(crate) fn collect_all(db: &'db DriverDataBase, ingot_url: &Url) -> Self {
        let mut seen = HashSet::new();
        Self::collect(db, ingot_url, &mut seen)
    }

    pub(crate) fn collect(
        db: &'db DriverDataBase,
        ingot_url: &Url,
        seen: &mut HashSet<Url>,
    ) -> Self {
        let Some(root) = db.workspace().containing_ingot(db, ingot_url.clone()) else {
            return Self { issues: Vec::new() };
        };
        seen.insert(root.base(db).clone());

        let mut pending = root
            .dependencies(db)
            .iter()
            .map(|(_, url)| url.clone())
            .collect::<VecDeque<_>>();
        let mut issues = Vec::new();
        while let Some(dependency_url) = pending.pop_front() {
            if !seen.insert(dependency_url.clone()) {
                continue;
            }
            let Some(ingot) = db.workspace().containing_ingot(db, dependency_url.clone()) else {
                continue;
            };
            pending.extend(ingot.dependencies(db).iter().map(|(_, url)| url.clone()));
            // Analyzing the whole embedded libraries is far too slow for every run. They are
            // validated by dedicated whole-library tests, and `collect_reached_builtins`
            // reports errors in the modules a compilation actually reaches. Source and
            // workspace replacements use ordinary URLs and remain in this validation closure.
            if is_embedded_builtin(&dependency_url) {
                continue;
            }
            if !ingot_has_source_files(db, ingot) {
                issues.push(DependencyIssue::MissingSourceFiles(dependency_url));
                continue;
            }
            // A dependency's bodies are analyzed where the compilation reaches them, by the
            // MIR analysis of the compilation's roots: analyzing every body of every dependency, tests
            // included, takes several times the memory and time of the rest of a build. A
            // body nothing reaches is analyzed when its own ingot is checked or built.
            let hir = db.run_on_ingot(ingot);
            // A warning in a dependency does not stop its dependents:
            // only an error does, as for the package itself.
            if hir.has_errors(db) {
                issues.push(DependencyIssue::Diagnostics {
                    url: dependency_url,
                    hir,
                });
            }
        }
        Self { issues }
    }

    /// Reports HIR diagnostics of the embedded core and std modules that the
    /// MIR analysis of `roots` reached despite errors.
    ///
    /// `collect` skips the embedded libraries, so an error in one of their
    /// bodies first shows up here: as a blocked body, which the borrow pass
    /// leaves silent, or as an internal error located in the library. Only the
    /// modules involved are analyzed, which keeps clean runs free of cost.
    fn collect_reached_builtins(
        db: &'db DriverDataBase,
        roots: &[TopLevelMod<'db>],
        mir: &[CompleteDiagnostic],
    ) -> Self {
        let blocked = roots
            .iter()
            .flat_map(|root| collect_blocked_semantic_bodies(db, *root))
            .map(|body| body.instance.key(db).owner(db).scope().top_mod(db));
        let mir_errors = mir
            .iter()
            .filter(|diag| diag.severity == Severity::Error)
            .filter_map(|diag| diag.primary_span())
            .map(|span| db.top_mod(span.file));

        let mut seen = HashSet::new();
        let mut by_ingot = BTreeMap::<Url, DiagnosticsCollection<'db>>::new();
        for module in blocked.chain(mir_errors) {
            let url = module.ingot(db).base(db);
            if !is_embedded_builtin(url) || !seen.insert(module) {
                continue;
            }
            let hir = db.run_on_top_mod(module);
            if !hir.has_errors(db) {
                continue;
            }
            match by_ingot.entry(url.clone()) {
                Entry::Vacant(entry) => {
                    entry.insert(hir);
                }
                Entry::Occupied(mut entry) => entry.get_mut().append(hir),
            }
        }
        let issues = by_ingot
            .into_iter()
            .map(|(url, hir)| DependencyIssue::Diagnostics { url, hir })
            .collect();
        Self { issues }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.issues.is_empty()
    }

    pub(crate) fn message(&self) -> &'static str {
        if self.issues.len() == 1 {
            "Errors in dependency"
        } else {
            "Errors in dependencies"
        }
    }

    pub(crate) fn format(&self, db: &DriverDataBase) -> String {
        let mut out = String::new();
        let _ = writeln!(out, "Error: {}", self.message());
        for issue in &self.issues {
            issue.format(db, &mut out);
            out.push('\n');
        }
        out
    }
}

impl<'db> CompilationDiagnostics<'db> {
    pub(crate) fn for_top_mod(
        db: &'db DriverDataBase,
        top_mod: TopLevelMod<'db>,
        ingot_url: &Url,
    ) -> Self {
        if hir::analysis::trust_oracle_enabled() {
            hir::analysis::set_trust_oracle_recording(true);
        }
        Self::finish(
            db,
            top_mod.ingot(db),
            db.run_on_top_mod(top_mod),
            || DependencyIssues::collect_all(db, ingot_url),
            || db.mir_diagnostics_for_top_mod(top_mod),
            || vec![top_mod],
        )
    }

    pub(crate) fn for_ingot(db: &'db DriverDataBase, ingot: Ingot<'db>) -> Self {
        if hir::analysis::trust_oracle_enabled() {
            hir::analysis::set_trust_oracle_recording(true);
        }
        let ingot_url = ingot.base(db);
        Self::finish(
            db,
            ingot,
            db.run_on_ingot(ingot),
            || DependencyIssues::collect_all(db, ingot_url),
            || db.mir_diagnostics_for_ingot(ingot),
            || ingot_modules(db, ingot),
        )
    }

    pub(crate) fn for_ingot_with_seen(
        db: &'db DriverDataBase,
        ingot: Ingot<'db>,
        seen: &mut HashSet<Url>,
    ) -> Self {
        if hir::analysis::trust_oracle_enabled() {
            hir::analysis::set_trust_oracle_recording(true);
        }
        let ingot_url = ingot.base(db);
        Self::finish(
            db,
            ingot,
            db.run_on_ingot(ingot),
            || DependencyIssues::collect(db, ingot_url, seen),
            || db.mir_diagnostics_for_ingot(ingot),
            || ingot_modules(db, ingot),
        )
    }

    pub(crate) fn mir_has_errors(&self) -> bool {
        self.mir.iter().any(|diag| diag.severity == Severity::Error)
    }

    fn finish(
        db: &'db DriverDataBase,
        ingot: Ingot<'db>,
        hir: DiagnosticsCollection<'db>,
        dependencies: impl FnOnce() -> DependencyIssues<'db>,
        mir: impl FnOnce() -> Vec<CompleteDiagnostic>,
        roots: impl FnOnce() -> Vec<TopLevelMod<'db>>,
    ) -> Self {
        if hir.has_errors(db) {
            return Self {
                hir,
                dependencies: DependencyIssues::default(),
                mir: Vec::new(),
            };
        }

        // With the trust completeness check on, the package's own check is
        // finished, with recording on, before its dependencies are checked, and
        // those run with recording off: a recorded evaluation is then one the
        // package's own check caused, and none was hidden by a dependency
        // check that ran first. The order of diagnostics changes under the
        // check only.
        let oracle = hir::analysis::trust_oracle_enabled();
        let mut mir = Some(mir);
        let early_mir = if oracle {
            mir.take().map(|run| run())
        } else {
            None
        };
        let dependencies = if oracle {
            hir::analysis::without_trust_oracle_recording(dependencies)
        } else {
            dependencies()
        };
        if !dependencies.is_empty() {
            return Self {
                hir,
                dependencies,
                mir: Vec::new(),
            };
        }

        let mir = match early_mir {
            Some(mir) => mir,
            None => (mir.take().expect("the MIR phase runs once"))(),
        };
        let roots = roots();
        let builtins = DependencyIssues::collect_reached_builtins(db, &roots, &mir);
        if !builtins.is_empty() {
            return Self {
                hir,
                dependencies: builtins,
                mir: Vec::new(),
            };
        }
        let (mir, dependencies) = split_reached(db, ingot, mir);
        Self {
            hir,
            dependencies,
            mir,
        }
    }
}

/// Splits the analysis diagnostics of a compilation of `root`'s code: an
/// error in a dependency body the compilation reaches is the dependency's,
/// and the rest are the root's own.
fn split_reached<'db>(
    db: &'db DriverDataBase,
    root: Ingot<'db>,
    mir: Vec<CompleteDiagnostic>,
) -> (Vec<CompleteDiagnostic>, DependencyIssues<'db>) {
    let mut own = Vec::new();
    let mut reached = BTreeMap::<Url, Vec<CompleteDiagnostic>>::new();
    for diag in mir {
        match diag
            .primary_span()
            .map(|span| db.top_mod(span.file).ingot(db))
        {
            Some(ingot) if ingot != root => {
                if diag.severity == Severity::Error {
                    reached
                        .entry(ingot.base(db).clone())
                        .or_default()
                        .push(diag);
                }
            }
            _ => own.push(diag),
        }
    }
    let issues = reached
        .into_iter()
        .map(|(url, mir)| DependencyIssue::Reached { url, mir })
        .collect();
    (own, DependencyIssues { issues })
}

/// Writes an error that lowering `root`'s code met to standard error. A body
/// that lowering refused because it fails its analysis is written as the
/// analysis's errors are, under its dependency if it is in one; any other
/// error follows `context`.
pub(crate) fn emit_lowering_error<'db>(
    db: &'db DriverDataBase,
    root: Ingot<'db>,
    context: &str,
    err: &codegen::LowerError,
) {
    let Some(diagnostic) = err.diagnostic() else {
        eprintln!("Error: {context}: {err}");
        return;
    };
    let (own, dependencies) = split_reached(db, root, vec![diagnostic.clone()]);
    db.emit_complete_diagnostics(&own);
    if !dependencies.is_empty() {
        eprint!("{}", dependencies.format(db));
    }
}

/// Formats an error that lowering `root`'s code met: a body that lowering
/// refused because it fails its analysis as the analysis's errors are
/// formatted, under its dependency if it is in one, and any other error as
/// it displays.
pub(crate) fn format_lowering_error<'db>(
    db: &'db DriverDataBase,
    root: Ingot<'db>,
    err: &codegen::LowerError,
) -> String {
    let Some(diagnostic) = err.diagnostic() else {
        return err.to_string();
    };
    let (own, dependencies) = split_reached(db, root, vec![diagnostic.clone()]);
    let mut out = db.format_complete_diagnostics(&own);
    if !dependencies.is_empty() {
        out.push_str(&dependencies.format(db));
    }
    out
}

/// Why a driver could not compile code: lowering failed, or a step after it.
pub(crate) enum CompileError {
    Lowering(codegen::LowerError),
    Other(String),
}

impl From<codegen::LowerError> for CompileError {
    fn from(err: codegen::LowerError) -> Self {
        Self::Lowering(err)
    }
}

impl From<mir::LowerError> for CompileError {
    fn from(err: mir::LowerError) -> Self {
        Self::Lowering(err.into())
    }
}

impl From<String> for CompileError {
    fn from(err: String) -> Self {
        Self::Other(err)
    }
}

impl CompileError {
    /// The error as `format_lowering_error` formats a body lowering
    /// refused, which needs no context, or else after `context`.
    pub(crate) fn format<'db>(
        &self,
        db: &'db DriverDataBase,
        root: Ingot<'db>,
        context: &str,
    ) -> String {
        match self {
            Self::Lowering(err) if err.diagnostic().is_some() => {
                format_lowering_error(db, root, err)
            }
            Self::Lowering(err) => format!("{context}: {err}"),
            Self::Other(err) => format!("{context}: {err}"),
        }
    }

    /// Writes the error to standard error, as `emit_lowering_error` does.
    #[cfg(any(feature = "sp1", feature = "wasm"))]
    pub(crate) fn emit<'db>(&self, db: &'db DriverDataBase, root: Ingot<'db>, context: &str) {
        match self {
            Self::Lowering(err) => emit_lowering_error(db, root, context, err),
            Self::Other(err) => eprintln!("Error: {context}: {err}"),
        }
    }
}

fn ingot_modules<'db>(db: &'db DriverDataBase, ingot: Ingot<'db>) -> Vec<TopLevelMod<'db>> {
    hir::lower::module_tree(db, ingot).all_modules().collect()
}

fn append_dependency_header(db: &DriverDataBase, dependency_url: &Url, out: &mut String) {
    let dependency = if let Some(ingot) =
        db.workspace().containing_ingot(db, dependency_url.clone())
        && let Some(config) = ingot.config(db)
    {
        let name = config.metadata.name.as_deref().unwrap_or("unknown");
        if let Some(version) = &config.metadata.version {
            format!("Dependency: {name} (version: {version})")
        } else {
            format!("Dependency: {name}")
        }
    } else {
        "Dependency: <unknown>".to_string()
    };
    let _ = writeln!(out, "\n{dependency}\nURL: {dependency_url}\n");
}

#[cfg(test)]
mod tests {
    use common::{InputDb, ingot::IngotBaseUrl, stdlib::BUILTIN_CORE_BASE_URL};
    use driver::DriverDataBase;
    use url::Url;

    use super::{CompilationDiagnostics, CompileError};

    /// An ingot's directory, name and files, each a path and its source.
    type IngotSources<'a> = (&'a str, &'a str, &'a [(&'a str, &'a str)]);

    /// A database of ingots, each under `file:///{directory}/`, where each
    /// depends on the next.
    fn db_with_ingots(ingots: &[IngotSources<'_>]) -> DriverDataBase {
        let mut db = DriverDataBase::default();
        for (index, (directory, name, files)) in ingots.iter().enumerate().rev() {
            let base = Url::parse(&format!("file:///{directory}/")).unwrap();
            let dependencies = ingots
                .get(index + 1)
                .map_or_else(String::new, |(next, name, _)| {
                    format!("\n[dependencies]\n{name} = {{ path = \"../{next}\" }}\n")
                });
            base.touch(
                &mut db,
                "fe.toml".into(),
                Some(format!(
                    "[ingot]\nname = \"{name}\"\nversion = \"1.0.0\"\n{dependencies}"
                )),
            );
            for (path, source) in *files {
                base.touch(&mut db, (*path).into(), Some(source.to_string()));
            }
        }
        db
    }

    fn db_with_source_dependency(
        root_source: &str,
        dependency_name: &str,
        dependency_source: &str,
    ) -> (DriverDataBase, Url) {
        let db = db_with_ingots(&[
            ("root", "root", &[("src/lib.fe", root_source)]),
            (
                "dependency",
                dependency_name,
                &[("src/lib.fe", dependency_source)],
            ),
        ]);
        (db, Url::parse("file:///root/src/lib.fe").unwrap())
    }

    fn collect<'db>(db: &'db DriverDataBase, root_url: &Url) -> CompilationDiagnostics<'db> {
        let root_file = db.workspace().get(db, root_url).unwrap();
        CompilationDiagnostics::for_top_mod(db, db.top_mod(root_file), root_url)
    }

    #[test]
    fn warm_database_rechecks_revoked_unsafe_grants() {
        use common::{dependencies::DependencyArguments, stdlib::is_embedded_builtin};
        use std::fs;

        let temp = tempfile::tempdir().expect("fixture directory");
        let fixture_root = temp.path().canonicalize().expect("fixture path");
        let ingot = |name: &str, manifest: &str, source: &str| {
            let dir = fixture_root.join(name);
            fs::create_dir_all(dir.join("src")).expect("ingot directory");
            fs::write(dir.join("fe.toml"), manifest).expect("ingot manifest");
            fs::write(dir.join("src/lib.fe"), source).expect("ingot source");
        };
        ingot(
            "u",
            r#"[ingot]
name = "u"
version = "0.1.0"
"#,
            r#"unsafe const fn raw() -> usize { 4 }
pub const fn peek() -> usize { unsafe { raw() } }
"#,
        );
        ingot(
            "d",
            r#"[ingot]
name = "d"
version = "0.1.0"
[dependencies]
u = { path = "../u", allow_unsafe = true }
"#,
            r#"pub struct Wrap<T> {}
pub struct End<T, const N: usize> {}
pub struct Key<T, const N: usize> {}
pub trait A {}
pub trait B<const M: usize> {}
impl<T> A for Wrap<T> where T: A {}
impl<T, const N: usize> A for End<T, N> where Key<T, N>: B<0> {}
impl<T> B<0> for Key<T, 3> {}
impl<T> B<{ u::peek() - 4 }> for Key<T, 9> {}
"#,
        );
        ingot(
            "genuine_grant",
            r#"[ingot]
name = "genuine_grant"
version = "0.1.0"
[dependencies]
d = { path = "../d", allow_unsafe = true }
"#,
            r#"use d::{A, End, Wrap}
pub fn probe<T>() where Wrap<Wrap<Wrap<Wrap<Wrap<Wrap<End<T, 9>>>>>>>: A {}
"#,
        );

        let url =
            |name: &str| Url::from_directory_path(fixture_root.join(name)).expect("ingot URL");
        let root = url("genuine_grant");
        let dependency = url("d");
        let author = url("u");
        let mut db = DriverDataBase::default();
        assert!(
            !driver::init_ingot(&mut db, &root),
            "fixture initialization"
        );

        let check = |db: &DriverDataBase, state: &str, expected_untrusted: &[&Url]| {
            let graph = db.dependency_graph();
            assert!(graph.is_trust_root(db, &root), "{state}: root");
            assert!(graph.contains_url(db, &dependency), "{state}: dependency");
            assert!(graph.contains_url(db, &author), "{state}: unsafe author");

            // Check the coverage condition on the actual graph. A granted
            // fixture that never enters the shortcut cannot test revocation.
            let trusted = graph.trusted_ingots_for(db, &root);
            let dependencies = graph.petgraph(db);
            let mut untrusted: Vec<_> = dependencies
                .node_weights()
                .filter(|url| !is_embedded_builtin(url) && !trusted.contains(*url))
                .collect();
            untrusted.sort_unstable();
            assert_eq!(untrusted, expected_untrusted, "{state}: graph coverage");

            let ingot = db
                .workspace()
                .containing_ingot(db, root.clone())
                .expect("checked ingot");
            let diagnostics = CompilationDiagnostics::for_ingot(db, ingot);
            assert!(
                !diagnostics.hir.has_errors(db),
                "{state}: {}",
                diagnostics.hir.format_diags(db),
            );
            let output = db.format_complete_diagnostics(&diagnostics.mir);
            let expected = usize::from(!expected_untrusted.is_empty());
            assert_eq!(
                output.matches("error[").count(),
                expected,
                "{state}: {output}"
            );
            assert_eq!(
                output.matches("error[16-0015]").count(),
                expected,
                "{state}: {output}"
            );
            assert!(diagnostics.dependencies.is_empty(), "{state}: {output}");
            if expected != 0 {
                let primary = output
                    .split_once("error[16-0015]")
                    .and_then(|(_, diagnostic)| diagnostic.lines().nth(1))
                    .expect("trust denial primary");
                assert!(primary.ends_with("src/lib.fe:2:25"), "{state}: {output}");
                assert!(
                    output.contains("this implementation in `d` is compared"),
                    "{state}: {output}"
                );
            }
            println!(
                "{state}: covers_dependency_graph={}, denials={expected}",
                untrusted.is_empty()
            );
        };

        check(&db, "initial transitive grant", &[]);
        for (alias, source, target, untrusted) in [
            ("d", &root, &dependency, vec![&dependency, &author]),
            ("u", &dependency, &author, vec![&author]),
        ] {
            let graph = db.dependency_graph();
            graph.add_dependency(
                &mut db,
                source,
                target,
                alias.into(),
                DependencyArguments::default(),
            );
            check(&db, &format!("revoked {alias}"), &untrusted);
            graph.add_dependency(
                &mut db,
                source,
                target,
                alias.into(),
                DependencyArguments {
                    allow_unsafe: true,
                    ..DependencyArguments::default()
                },
            );
            check(&db, &format!("restored {alias}"), &[]);
        }
    }

    #[test]
    fn warm_written_type_rechecks_candidate_evidence_after_edits() {
        use common::dependencies::DependencyArguments;

        let mut db = db_with_ingots(&[
            (
                "root",
                "root",
                &[("src/lib.fe", "pub type Written = Option<d::D<3>>")],
            ),
            (
                "d",
                "d",
                &[(
                    "src/lib.fe",
                    "use core::marker::Pinned\n\
                     pub struct D<const N: usize> {}\n\
                     impl Pinned for D<{ u::peek() }> { type Space = core::marker::Storage }",
                )],
            ),
            (
                "u",
                "u",
                &[("src/lib.fe", "pub const fn peek() -> usize { 4 }")],
            ),
        ]);
        let root = Url::parse("file:///root/").unwrap();
        let dependency = Url::parse("file:///d/").unwrap();
        let author = Url::parse("file:///u/").unwrap();
        let root_file = root.join("src/lib.fe").unwrap();
        let graph = db.dependency_graph();
        graph.register_root_ingot(&mut db, &root);
        let grant = |allow_unsafe| DependencyArguments {
            allow_unsafe,
            ..DependencyArguments::default()
        };
        graph.add_dependency(&mut db, &root, &dependency, "d".into(), grant(false));
        graph.add_dependency(&mut db, &dependency, &author, "u".into(), grant(true));

        let check = |db: &DriverDataBase, reason: &str, denied| {
            let diagnostics = collect(db, &root_file);
            let output = db.format_complete_diagnostics(&diagnostics.mir);
            assert!(
                diagnostics.hir.is_empty(),
                "{reason}: {}",
                diagnostics.hir.format_diags(db)
            );
            assert!(
                diagnostics.dependencies.is_empty(),
                "{reason}: {}",
                diagnostics.dependencies.format(db)
            );
            assert_eq!(diagnostics.mir_has_errors(), denied, "{reason}: {output}");
            assert_eq!(
                output.matches("error[").count(),
                output.matches("error[16-0015]").count(),
                "{reason}: {output}"
            );
            if denied {
                assert!(
                    output.contains("this implementation in `d` is compared"),
                    "{reason}: {output}"
                );
            }
        };

        check(&db, "safe header dependency", false);
        db.workspace().update(
            &mut db,
            author.join("src/lib.fe").unwrap(),
            "unsafe const fn raw() -> usize { 4 }\npub const fn peek() -> usize { unsafe { raw() } }".into(),
        );
        check(&db, "author source now uses unsafe code", true);
        graph.add_dependency(&mut db, &root, &dependency, "d".into(), grant(true));
        check(&db, "transitive grant", false);
        graph.add_dependency(&mut db, &dependency, &author, "u".into(), grant(false));
        check(&db, "revoked transitive grant", true);
    }

    #[test]
    fn invalid_root_stops_before_source_dependency_analysis() {
        let (db, root_url) = db_with_source_dependency(
            "fn root() { root_missing + }",
            "dep",
            "fn dep() { dep_missing + }",
        );
        let diagnostics = collect(&db, &root_url);

        assert!(diagnostics.hir.has_errors(&db));
        assert!(diagnostics.dependencies.is_empty());
        assert!(diagnostics.mir.is_empty());
    }

    #[test]
    fn source_dependency_errors_block_root_mir() {
        let (db, root_url) =
            db_with_source_dependency("fn root() {}", "dep", "fn dep() { dep_missing + }");
        let diagnostics = collect(&db, &root_url);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty());
        assert!(formatted.contains("Dependency: dep (version: 1.0.0)"));
        assert!(formatted.contains("expected expression"));
    }

    // A dependency whose `twice` passes type checking and moves a value twice.
    const MOVES_TWICE: &str = "pub struct Token { id: u256 }\nfn take(_ token: own Token) {}\npub fn twice() {\n    let token = Token { id: 1 }\n    take(token)\n    take(token)\n}\npub fn once() {\n    take(Token { id: 1 })\n}\n";

    #[test]
    fn unreached_dependency_body_is_not_analyzed() {
        let (db, root_url) =
            db_with_source_dependency("fn root() { dep::once() }", "dep", MOVES_TWICE);
        let diagnostics = collect(&db, &root_url);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.dependencies.is_empty());
        assert!(diagnostics.mir.is_empty());
    }

    #[test]
    fn reached_dependency_body_error_is_reported() {
        let (db, root_url) =
            db_with_source_dependency("fn root() { dep::twice() }", "dep", MOVES_TWICE);
        let diagnostics = collect(&db, &root_url);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty());
        // The diagnostic is the dependency's, presented under its name.
        assert!(formatted.contains("Dependency: dep (version: 1.0.0)\nURL: file:///dependency/\n"));
        assert!(formatted.contains("move conflict in `fn twice`"));
    }

    // The dependency is analyzed whole as the root of its own compilation.
    #[test]
    fn dependency_body_error_is_reported_from_its_own_ingot() {
        let (db, _) = db_with_source_dependency("fn root() {}", "dep", MOVES_TWICE);
        let dependency_url = Url::parse("file:///dependency/src/lib.fe").unwrap();
        let diagnostics = collect(&db, &dependency_url);
        let formatted = db.format_complete_diagnostics(&diagnostics.mir);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.dependencies.is_empty());
        assert!(diagnostics.mir_has_errors());
        assert!(formatted.contains("move conflict in `fn twice`"));
    }

    #[test]
    fn root_and_reached_dependency_errors_are_both_reported() {
        let (db, root_url) = db_with_source_dependency(
            "struct Coin { id: u256 }\nfn spend(_ coin: own Coin) {}\nfn root_twice() {\n    let coin = Coin { id: 1 }\n    spend(coin)\n    spend(coin)\n}\nfn root() { dep::twice() }\n",
            "dep",
            MOVES_TWICE,
        );
        let diagnostics = collect(&db, &root_url);
        let own = db.format_complete_diagnostics(&diagnostics.mir);
        let dependencies = diagnostics.dependencies.format(&db);

        assert!(own.contains("move conflict in `fn root_twice`"), "{own}");
        assert!(!own.contains("fn twice`"), "{own}");
        assert!(dependencies.contains("Dependency: dep"), "{dependencies}");
        assert!(
            dependencies.contains("move conflict in `fn twice`"),
            "{dependencies}"
        );
        assert!(!dependencies.contains("root_twice"), "{dependencies}");
    }

    /// `root` depends on `mid`, which depends on `leaf`.
    fn db_with_transitive_dependency(root: &str, leaf: &str) -> (DriverDataBase, Url) {
        let db = db_with_ingots(&[
            ("root", "root", &[("src/lib.fe", root)]),
            (
                "mid",
                "mid",
                &[(
                    "src/lib.fe",
                    "pub fn call_twice() { leaf::twice() }\npub fn call_once() { leaf::once() }\n",
                )],
            ),
            ("leaf", "leaf", &[("src/lib.fe", leaf)]),
        ]);
        (db, Url::parse("file:///root/src/lib.fe").unwrap())
    }

    #[test]
    fn unreached_transitive_dependency_body_is_not_analyzed() {
        let (db, root_url) =
            db_with_transitive_dependency("fn root() { mid::call_once() }", MOVES_TWICE);
        let diagnostics = collect(&db, &root_url);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.dependencies.is_empty());
        assert!(diagnostics.mir.is_empty());
    }

    #[test]
    fn reached_transitive_dependency_body_error_is_reported() {
        let (db, root_url) =
            db_with_transitive_dependency("fn root() { mid::call_twice() }", MOVES_TWICE);
        let diagnostics = collect(&db, &root_url);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty());
        assert!(
            formatted.contains("Dependency: leaf (version: 1.0.0)\nURL: file:///leaf/\n"),
            "{formatted}"
        );
        assert!(!formatted.contains("Dependency: mid"), "{formatted}");
        assert!(
            formatted.contains("move conflict in `fn twice`"),
            "{formatted}"
        );
    }

    #[test]
    fn transitive_dependency_type_error_is_reported() {
        let (db, root_url) = db_with_transitive_dependency(
            "fn root() { mid::call_once() }",
            &format!("{MOVES_TWICE}fn broken() {{ leaf_missing + }}\n"),
        );
        let diagnostics = collect(&db, &root_url);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty());
        assert!(formatted.contains("Dependency: leaf"), "{formatted}");
        assert!(formatted.contains("expected expression"), "{formatted}");
    }

    #[test]
    fn reached_dependency_errors_are_reported_across_modules() {
        let unreached = "struct Coin { id: u256 }\nfn spend(_ coin: own Coin) {}\npub fn unreached() {\n    let coin = Coin { id: 1 }\n    spend(coin)\n    spend(coin)\n}\n";
        let db = db_with_ingots(&[
            (
                "root",
                "root",
                &[
                    ("src/lib.fe", "fn root() {}\n"),
                    ("src/caller.fe", "fn caller() { dep::moves::twice() }\n"),
                    ("src/other.fe", "fn other() { dep::moves::once() }\n"),
                ],
            ),
            (
                "dependency",
                "dep",
                &[
                    ("src/lib.fe", ""),
                    ("src/moves.fe", MOVES_TWICE),
                    ("src/unreached.fe", unreached),
                ],
            ),
        ]);
        let root_url = Url::parse("file:///root/").unwrap();
        let ingot = db.workspace().containing_ingot(&db, root_url).unwrap();
        let diagnostics = CompilationDiagnostics::for_ingot(&db, ingot);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty());
        assert!(formatted.contains("Dependency: dep"), "{formatted}");
        assert!(formatted.contains("src/moves.fe"), "{formatted}");
        assert_eq!(formatted.matches("move conflict").count(), 1, "{formatted}");
    }

    #[test]
    fn a_warning_in_a_source_dependency_does_not_fail_its_dependents() {
        let (db, root_url) = db_with_source_dependency(
            "fn root() {}",
            "dep",
            "struct Cell { word: u256 }
impl Cell {
    fn get_mut(mut self) -> mut u256 {
        mut self.word
    }
}
fn var_of_mut(_ cell: mut Cell) {
    var w = cell.get_mut()
    w += 1
}
",
        );
        let dependency_url = Url::parse("file:///dependency/src/lib.fe").unwrap();
        let dependency_file = db.workspace().get(&db, &dependency_url).unwrap();
        let dependency = db.run_on_top_mod(db.top_mod(dependency_file));
        assert!(!dependency.is_empty());
        assert!(!dependency.has_errors(&db));
        let diagnostics = collect(&db, &root_url);
        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.dependencies.is_empty());
        assert!(diagnostics.mir.is_empty());
    }

    #[test]
    fn an_error_alongside_a_warning_in_a_source_dependency_still_fails_its_dependents() {
        let (db, root_url) = db_with_source_dependency(
            "fn root() {}",
            "dep",
            "struct Cell { word: u256 }
impl Cell {
    fn get_mut(mut self) -> mut u256 {
        mut self.word
    }
}
fn var_of_mut(_ cell: mut Cell) {
    var w = cell.get_mut()
    w += 1
}
fn broken() -> u256 { true }
",
        );
        let diagnostics = collect(&db, &root_url);
        assert!(diagnostics.hir.is_empty());
        assert!(!diagnostics.dependencies.is_empty());
        let formatted = diagnostics.dependencies.format(&db);
        assert!(formatted.contains("Dependency: dep"), "{formatted}");
        assert!(formatted.contains("type mismatch"), "{formatted}");
    }

    #[test]
    fn source_replacement_for_core_is_validated() {
        let (db, root_url) =
            db_with_source_dependency("fn root() {}", "core", "fn core() { core_missing + }");
        let diagnostics = collect(&db, &root_url);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty());
        assert!(formatted.contains("Dependency: core (version: 1.0.0)"));
        assert!(formatted.contains("expected expression"));
    }

    #[test]
    fn embedded_builtins_are_prevalidated() {
        let root_url = Url::parse("file:///dependency_diagnostics_root.fe").unwrap();
        let mut db = DriverDataBase::default();
        db.workspace()
            .touch(&mut db, root_url.clone(), Some("fn root() {}".to_string()));

        let core_url = Url::parse(BUILTIN_CORE_BASE_URL)
            .unwrap()
            .join("src/marker.fe")
            .unwrap();
        let core_file = db.workspace().get(&db, &core_url).unwrap();
        let mut core_source = core_file.text(&db).to_string();
        core_source.push_str("\nfn invalid_self_ingot_path() { core::marker::read(0) }\n");
        db.workspace().update(&mut db, core_url, core_source);

        let diagnostics = collect(&db, &root_url);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.dependencies.is_empty());
        assert!(diagnostics.mir.is_empty());
    }

    /// Appends `core_addition` to the embedded `core::text` module and returns a
    /// database whose standalone root file calls into it.
    fn db_with_embedded_core_addition(
        core_addition: &str,
        root_source: &str,
    ) -> (DriverDataBase, Url) {
        let root_url = Url::parse("file:///dependency_diagnostics_root.fe").unwrap();
        let mut db = DriverDataBase::default();
        db.workspace()
            .touch(&mut db, root_url.clone(), Some(root_source.to_string()));

        let core_url = Url::parse(BUILTIN_CORE_BASE_URL)
            .unwrap()
            .join("src/text.fe")
            .unwrap();
        let core_file = db.workspace().get(&db, &core_url).unwrap();
        let mut core_source = core_file.text(&db).to_string();
        core_source.push_str(core_addition);
        db.workspace().update(&mut db, core_url, core_source);
        (db, root_url)
    }

    #[test]
    fn reached_embedded_builtin_blocked_body_reports_type_error() {
        // An invalid cast blocks the body; the borrow pass alone reports nothing.
        let (db, root_url) = db_with_embedded_core_addition(
            "\npub fn injected_cast(_ p: *u8) -> u256 { *p as u256 }\n",
            "use core::text\nfn root(p: *u8) -> u256 { text::injected_cast(p) }\n",
        );
        let diagnostics = collect(&db, &root_url);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty(), "{formatted}");
        assert!(formatted.contains("Dependency: core"), "{formatted}");
        assert!(formatted.contains("URL: builtin-core:/"), "{formatted}");
        assert!(formatted.contains("invalid cast"), "{formatted}");
    }

    #[test]
    fn reached_embedded_builtin_internal_error_reports_type_error() {
        // Indexing with `u256` instead of `usize` otherwise surfaces as an
        // internal borrow checking error located in the builtin body.
        let (db, root_url) = db_with_embedded_core_addition(
            "\npub fn injected_index(_ len: u256) -> u256 {\n    let arr: ptr::MemArray<u256> = ptr::alloc_array(len)\n    arr[len]\n}\n",
            "use core::text\nfn root() -> u256 { text::injected_index(1) }\n",
        );
        let diagnostics = collect(&db, &root_url);
        let formatted = diagnostics.dependencies.format(&db);

        assert!(diagnostics.hir.is_empty());
        assert!(diagnostics.mir.is_empty(), "{formatted}");
        assert!(formatted.contains("URL: builtin-core:/"), "{formatted}");
        assert!(
            formatted.contains("expected `usize`, but `u256` is given"),
            "{formatted}"
        );
        assert!(!formatted.contains("internal"), "{formatted}");
    }

    /// The root's own analysis, which checks each dependency body it
    /// reaches, formatted.
    fn reached_diagnostics(db: &DriverDataBase, root_url: &Url) -> String {
        let root_file = db.workspace().get(db, root_url).unwrap();
        db.format_complete_diagnostics(&db.mir_diagnostics_for_top_mod(db.top_mod(root_file)))
    }

    /// Asserts that the analysis of each well-typed root, which reaches the
    /// dependency only through what the root is named after, reports
    /// `error`, which the dependency's own analysis reports.
    fn assert_reached(dependency: &str, error: &str, roots: &[(&str, &str)]) {
        let (db, _) = db_with_source_dependency("", "dep", dependency);
        let dependency_url = Url::parse("file:///dependency/src/lib.fe").unwrap();
        let own = reached_diagnostics(&db, &dependency_url);
        assert!(own.contains(error), "{own}");
        let missed: Vec<_> = roots
            .iter()
            .filter_map(|(through, root)| {
                let (db, root_url) = db_with_source_dependency(root, "dep", dependency);
                let root_file = db.workspace().get(&db, &root_url).unwrap();
                let hir = db.run_on_top_mod(db.top_mod(root_file));
                assert!(hir.is_empty(), "{through}: {}", hir.format_diags(&db));
                let diagnostics = reached_diagnostics(&db, &root_url);
                (!diagnostics.contains(error)).then(|| format!("{through}:\n{diagnostics}"))
            })
            .collect();
        assert!(missed.is_empty(), "not reached through {missed:#?}");
    }

    // A dependency whose `Drop::drop` passes type checking and moves a value
    // twice.
    const DROP_MOVES_TWICE: &str = "use core::ops::Drop\npub struct Token { id: u256 }\nfn take(_ token: own Token) {}\npub struct Bad { token: Token }\nimpl Drop for Bad {\n    fn drop(own self) {\n        take(self.token)\n        take(self.token)\n    }\n}\npub fn make() -> Bad { Bad { token: Token { id: 1 } } }\npub fn peek(_ bad: Bad) -> u256 { 0 }\n";

    #[test]
    fn reached_dependency_drop_is_analyzed() {
        assert_reached(
            DROP_MOVES_TWICE,
            "move conflict in `fn drop`",
            &[
                ("a binding", "fn root() { let bad = dep::make() }"),
                (
                    "a field",
                    "struct Holder { bad: dep::Bad }\nfn root() { let holder = Holder { bad: dep::make() } }",
                ),
                (
                    "a variant",
                    "enum Slot { Full(dep::Bad), Empty }\nfn root() { let slot = Slot::Full(dep::make()) }",
                ),
                (
                    "an element",
                    "fn root() { let bads = [dep::make(), dep::make()] }",
                ),
                (
                    "a tuple",
                    "fn root() { let pair: (dep::Bad, u256) = (dep::make(), 1) }",
                ),
                (
                    "a capture",
                    "fn root() {\n    let bad = dep::make()\n    let peek = || dep::peek(bad)\n}",
                ),
                // An array's elements are followed once, not once each: a
                // list of this array's elements would not fit in memory.
                (
                    "a long array",
                    "fn root(_ bads: own [dep::Bad; 576460752303423488]) {}",
                ),
            ],
        );
    }

    // A dependency whose `const fn` passes type checking and moves a value
    // twice, which compile-time evaluation runs without complaint.
    const CONST_MOVES_TWICE: &str = "pub struct Token { id: u256 }\nconst fn take(_ token: own Token) {}\nconst fn moves_twice() -> usize {\n    let token = Token { id: 1 }\n    take(token)\n    take(token)\n    1\n}\npub const BAD: usize = moves_twice()\npub struct Holder {}\nimpl Holder {\n    pub const BAD: usize = moves_twice()\n}\n";

    #[test]
    fn reached_dependency_const_is_analyzed() {
        assert_reached(
            CONST_MOVES_TWICE,
            "move conflict in `fn moves_twice`",
            &[
                ("a const", "fn root() -> usize { dep::BAD }"),
                (
                    "an associated const",
                    "fn root() -> usize { dep::Holder::BAD }",
                ),
            ],
        );
    }

    // A constant typed by a parameter, whose body moves a value twice only on
    // a path that a generic caller's own check cannot take.
    #[test]
    fn generic_dependency_const_is_analyzed() {
        assert_reached(
            "pub struct Token { id: usize }\nconst fn take(_ t: own Token) {}\nconst fn moves_twice() -> usize {\n    let t = Token { id: 1 }\n    take(t)\n    take(t)\n    1\n}\npub struct Wrap<const N: usize> {}\nimpl<const N: usize> Wrap<N> {\n    pub const BAD: [u8; N] = {\n        if N == 1 {\n            let _ = moves_twice()\n        }\n        [0; N]\n    }\n}\n",
            "move conflict in `fn moves_twice`",
            &[(
                "a generic root",
                "pub fn expose<const N: usize>() -> [u8; N] { dep::Wrap<N>::BAD }",
            )],
        );
    }

    /// Everything a compilation of the root reports, formatted.
    fn reported(db: &DriverDataBase, root_url: &Url) -> String {
        let diagnostics = collect(db, root_url);
        format!(
            "{}{}{}",
            diagnostics.hir.format_diags(db),
            diagnostics.dependencies.format(db),
            db.format_complete_diagnostics(&diagnostics.mir)
        )
    }

    // Compile-time evaluation runs only bodies that pass their analysis,
    // wherever the constant is used: each `const fn` here passes type
    // checking and moves a value twice, and the root reaches it only by
    // evaluating it.
    #[test]
    fn evaluated_const_fn_is_checked() {
        let token = "pub struct Token { id: usize }\nconst fn take(_ token: own Token) {}\nconst fn moves_twice() -> usize {\n    let token = Token { id: 1 }\n    take(token)\n    take(token)\n    1\n}\n";
        let uses = [
            (
                "a type",
                "pub const BAD: usize = moves_twice()\n",
                "use dep::BAD\n",
                "fn root() -> usize {\n    let a: [u256; BAD] = [7]\n    0\n}\n",
                "move conflict in `fn moves_twice`",
            ),
            (
                "a const predicate",
                "const fn holds(_ n: usize) -> bool { moves_twice() == n }\npub fn guarded<const N: usize>() -> usize where holds(N) { N }\n",
                "use dep::guarded\n",
                "fn root() -> usize { guarded<1>() }\n",
                "move conflict in `fn moves_twice`",
            ),
            (
                "a generic type",
                "const fn spend(_ token: own Token) -> usize { token.id }\nconst fn spends_twice(_ n: usize) -> usize {\n    let token = Token { id: n }\n    spend(token) + spend(token)\n}\npub fn len<const N: usize>(_ a: [u8; spends_twice(N)]) -> usize { N }\n",
                "use dep::len\n",
                "fn root() -> usize { len<1>([0, 0]) }\n",
                "move conflict in `fn spends_twice`",
            ),
            // A generic caller's use evaluates the predicate as far as the
            // caller's parameters allow, here to `moves_twice()`.
            (
                "a generic caller's const predicate",
                "pub fn guarded<const N: usize>() -> usize where { moves_twice() == 1 || N == 0 } { N }\n",
                "use dep::guarded\n",
                "fn root<const N: usize>() -> usize { guarded<N>() }\n",
                "move conflict in `fn moves_twice`",
            ),
            (
                "a selector",
                "pub const fn selector() -> u32 {\n    let token = Token { id: 1 }\n    take(token)\n    take(token)\n    1\n}\n",
                "use dep::selector\n",
                "msg ProbeMsg {\n    #[selector = selector()]\n    Ping {},\n}\npub contract Probed {\n    recv ProbeMsg {\n        Ping {} {}\n    }\n}\n",
                "move conflict in `fn selector`",
            ),
        ];
        let missed: Vec<_> = uses
            .iter()
            .flat_map(|(through, declaration, import, root, error)| {
                let in_dependency = db_with_source_dependency(
                    &format!("{import}{root}"),
                    "dep",
                    &format!("{token}{declaration}"),
                );
                let in_root =
                    db_with_source_dependency(&format!("{token}{declaration}{root}"), "dep", "");
                [
                    (format!("{through} in a dependency"), in_dependency, error),
                    (format!("{through} in the root"), in_root, error),
                ]
            })
            .filter_map(|(through, (db, root_url), error)| {
                let reported = reported(&db, &root_url);
                (!reported.contains(error)).then(|| format!("{through}:\n{reported}"))
            })
            .collect();
        assert!(missed.is_empty(), "not checked through {missed:#?}");
    }

    // A dependency whose implementation of its trait for the EVM root effect
    // passes type checking and moves a value twice.
    const ROOT_EFFECT_MOVES_TWICE: &str = "use std::evm::Evm\npub trait Probe {\n    fn probe(self) -> u256\n}\npub struct Token { id: u256 }\nfn take(_ token: own Token) {}\nimpl Probe for Evm {\n    fn probe(self) -> u256 {\n        let token = Token { id: 1 }\n        take(token)\n        take(token)\n        0\n    }\n}\n";

    #[test]
    fn reached_dependency_root_effect_is_analyzed() {
        assert_reached(
            ROOT_EFFECT_MOVES_TWICE,
            "move conflict in `fn probe`",
            &[
                (
                    "a test",
                    "#[test]\nfn root() uses (probe: dep::Probe) {\n    let _ = probe.probe()\n}",
                ),
                (
                    "main",
                    "pub fn main() uses (probe: dep::Probe) {\n    let _ = probe.probe()\n}",
                ),
                (
                    "a manual contract root",
                    "#[contract_runtime(Probed)]\nfn root() uses (probe: dep::Probe) {\n    let _ = probe.probe()\n}",
                ),
                (
                    "a contract",
                    "msg ProbeMsg {\n    #[selector = 0x01]\n    Probe {} -> u256,\n}\npub contract Probed {\n    recv ProbeMsg {\n        Probe {} -> u256 uses (probe: dep::Probe) {\n            probe.probe()\n        }\n    }\n}",
                ),
            ],
        );
    }

    // A dependency whose `Encode`s of its panic payloads, a zero-sized one
    // and one with a field, pass type checking and move a value twice.
    const ENCODE_MOVES_TWICE: &str = "use core::abi::{AbiFrame, AbiSize, Encode}\nuse std::abi::Sol\npub struct Token { id: u256 }\nfn take(_ token: own Token) {}\npub struct Oops {}\nimpl AbiSize for Oops {\n    const HEAD_SIZE: u256 = 32\n    const IS_DYNAMIC: bool = false\n}\nimpl Encode<Sol> for Oops {\n    fn encode(self, _ out: AbiFrame) {\n        let token = Token { id: 1 }\n        take(token)\n        take(token)\n        out.store_word(at: 0, value: 1)\n    }\n}\npub struct Coded { pub code: u256 }\nimpl AbiSize for Coded {\n    const HEAD_SIZE: u256 = 32\n    const IS_DYNAMIC: bool = false\n}\nimpl Encode<Sol> for Coded {\n    fn encode(self, _ out: AbiFrame) {\n        let token = Token { id: 1 }\n        take(token)\n        take(token)\n        out.store_word(at: 0, value: self.code)\n    }\n}\n";

    #[test]
    fn reached_dependency_panic_payload_is_analyzed() {
        assert_reached(
            ENCODE_MOVES_TWICE,
            "move conflict in `fn encode`",
            &[
                (
                    "a zero-sized panic payload",
                    "fn root() { core::panic_with_value(dep::Oops {}) }",
                ),
                (
                    "a panic payload",
                    "fn root() { core::panic_with_value(dep::Coded { code: 1 }) }",
                ),
            ],
        );
    }

    // A dependency whose ABI codecs pass type checking and move a value
    // twice.
    const CODECS_MOVE_TWICE: &str = "use core::abi::{AbiDecoder, AbiFrame, AbiSize, ByteInput, Decode, Encode}\nuse std::abi::Sol\npub struct Token { id: u256 }\nfn take(_ token: own Token) {}\npub struct Arg {}\nimpl AbiSize for Arg {\n    const HEAD_SIZE: u256 = 32\n    const IS_DYNAMIC: bool = false\n}\nimpl Decode<Sol> for Arg {\n    fn decode_payload<D: AbiDecoder<Sol>, I: ByteInput>(_ d: mut D, _ input: I) -> Self {\n        let token = Token { id: 1 }\n        take(token)\n        take(token)\n        Arg {}\n    }\n}\nimpl Encode<Sol> for Arg {\n    fn encode(self, _ out: AbiFrame) {\n        out.store_word(at: 0, value: 1)\n    }\n}\npub struct Ret {}\nimpl AbiSize for Ret {\n    const HEAD_SIZE: u256 = 32\n    const IS_DYNAMIC: bool = false\n}\nimpl Decode<Sol> for Ret {\n    fn decode_payload<D: AbiDecoder<Sol>, I: ByteInput>(_ d: mut D, _ input: I) -> Self {\n        Ret {}\n    }\n}\nimpl Encode<Sol> for Ret {\n    fn encode(self, _ out: AbiFrame) {\n        let token = Token { id: 1 }\n        take(token)\n        take(token)\n        out.store_word(at: 0, value: 1)\n    }\n}\n";

    #[test]
    fn reached_dependency_contract_codec_is_analyzed() {
        assert_reached(
            CODECS_MOVE_TWICE,
            "move conflict in `fn encode`",
            &[(
                "a recv result",
                "msg ProbeMsg {\n    #[selector = 0x01]\n    Get {} -> dep::Ret,\n}\npub contract Probed {\n    recv ProbeMsg {\n        Get {} -> dep::Ret {\n            dep::Ret {}\n        }\n    }\n}",
            )],
        );
        assert_reached(
            CODECS_MOVE_TWICE,
            "move conflict in `fn decode_payload`",
            &[
                (
                    "a recv argument",
                    "msg ProbeMsg {\n    #[selector = 0x01]\n    Put { arg: dep::Arg },\n}\npub contract Probed {\n    recv ProbeMsg {\n        Put { arg } {}\n    }\n}",
                ),
                (
                    "an init argument",
                    "pub contract Probed {\n    init(arg: dep::Arg) {}\n}",
                ),
            ],
        );
        // A message the dependency declares decodes its fields with the
        // dependency's `Decode`, which neither the root's own items nor its
        // recv arm's calls name.
        assert_reached(
            &format!(
                "{CODECS_MOVE_TWICE}pub msg ProbeMsg {{\n    #[selector = 0x01]\n    Put {{ arg: Arg }},\n}}\npub contract Probed {{\n    recv ProbeMsg {{\n        Put {{ arg }} {{}}\n    }}\n}}\n"
            ),
            "move conflict in `fn decode_payload`",
            &[
                (
                    "a recv argument of a dependency's message",
                    "pub contract Root {\n    recv dep::ProbeMsg {\n        Put { arg } {}\n    }\n}",
                ),
                (
                    "a recv argument of a dependency's contract",
                    "use std::evm::{Create, Evm}\nfn root() uses (evm: mut Evm) {\n    let _ = evm.create2<dep::Probed>(value: Wei::zero(), args: (), salt: 0)\n}",
                ),
            ],
        );
    }

    // A compilation reports an error in a body it reaches before lowering
    // anything. Lowering checks each body it lowers all the same, and
    // refuses one that fails: the refusal is printed as the body's error,
    // under its dependency, with no other context.
    #[test]
    fn refused_dependency_body_is_formatted_under_its_dependency() {
        let (db, root_url) = db_with_source_dependency(
            "pub contract Probed {\n    init(arg: dep::Arg) {}\n}",
            "dep",
            CODECS_MOVE_TWICE,
        );
        let root_file = db.workspace().get(&db, &root_url).unwrap();
        let top_mod = db.top_mod(root_file);
        let err = codegen::emit_module_sonatina_ir(&db, top_mod)
            .expect_err("lowering refuses `Arg`'s `decode_payload`");
        let formatted =
            CompileError::from(err).format(&db, top_mod.ingot(&db), "Failed to compile");
        for expected in [
            "Dependency: dep (version: 1.0.0)",
            "move conflict in `fn decode_payload`",
            "src/lib.fe:14:14",
        ] {
            assert!(formatted.contains(expected), "{formatted}");
        }
        assert!(!formatted.contains("Failed to compile"), "{formatted}");
        assert!(!formatted.contains("MIR lowering failed"), "{formatted}");
    }
}
