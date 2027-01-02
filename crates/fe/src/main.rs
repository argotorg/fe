#![allow(clippy::print_stderr, clippy::print_stdout)]
mod abi;
mod build;
mod check;
mod cli;
mod debug_cli;
mod dependency_diagnostics;
mod doc;
#[cfg(feature = "doc-server")]
mod doc_serve;
mod metadata_input;
#[cfg(feature = "cranelift")]
mod native;
mod report;
mod test;
mod trace;
#[cfg(not(target_arch = "wasm32"))]
mod tree;
#[cfg(feature = "wasm")]
mod wasm_manifest;
mod workspace_ingot;

use std::fs;
use std::sync::OnceLock;

use build::{NativeLink, build};
use camino::Utf8PathBuf;
use check::check;
use clap::{Args, CommandFactory, Parser, Subcommand, ValueEnum, value_parser};
use colored::Colorize;
use common::InputDb;
use common::compilation::{Platform, Target};
use driver::DriverDataBase;
use driver::project_target::{TargetConflict, project_target};
use fmt as fe_fmt;
use salsa::Setter;
use similar::{ChangeTag, TextDiff};
use walkdir::WalkDir;

use crate::test::TestDebugOptions;

// mimalloc serves the compiler's many small allocations faster than the system
// allocator.
#[cfg(not(target_arch = "wasm32"))]
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum ColorChoice {
    Auto,
    Always,
    Never,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum BuildEmit {
    Bytecode,
    RuntimeBytecode,
    Ir,
    Abi,
    Metadata,
    /// Code bytes of each function in a contract (`<Contract>.sizes.txt`).
    Sizes,
    Executable,
    /// A native object of the `#[unsafe(export)]` functions (`<name>.o`).
    Object,
    /// A native static library of the `#[unsafe(export)]` functions (`lib<name>.a`).
    Staticlib,
    Elf,
    Wasm,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum BuildBackend {
    Sonatina,
    #[cfg(feature = "cranelift")]
    /// Host-native IR, or executables and libraries on x86-64 Linux,
    /// AArch64 Linux or AArch64 macOS.
    Native,
    #[cfg(feature = "sp1")]
    /// RV64IM SP1 guest IR or ELF executables.
    Sp1,
    #[cfg(feature = "wasm")]
    /// WebAssembly modules with a build manifest, or their wasm32 IR.
    Wasm,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum TestBackend {
    Sonatina,
    #[cfg(feature = "cranelift")]
    Native,
    #[cfg(feature = "wasm")]
    /// Each test is built into a WebAssembly module and run in Node.js.
    Wasm,
}

impl From<TestBackend> for BuildBackend {
    fn from(backend: TestBackend) -> Self {
        match backend {
            TestBackend::Sonatina => Self::Sonatina,
            #[cfg(feature = "cranelift")]
            TestBackend::Native => Self::Native,
            #[cfg(feature = "wasm")]
            TestBackend::Wasm => Self::Wasm,
        }
    }
}

impl BuildBackend {
    /// The backend that compiles for `target`, which `fe.toml` sets.
    fn for_target(target: Target) -> Result<Self, String> {
        match target {
            Target::Evm => Ok(Self::Sonatina),
            #[cfg(feature = "cranelift")]
            Target::Native => Ok(Self::Native),
            #[cfg(not(feature = "cranelift"))]
            Target::Native => Err(
                "`target = \"native\"` in `fe.toml` requires the `cranelift` feature".to_string(),
            ),
            #[cfg(feature = "wasm")]
            Target::Wasm => Ok(Self::Wasm),
            #[cfg(not(feature = "wasm"))]
            Target::Wasm => {
                Err("`target = \"wasm\"` in `fe.toml` requires the `wasm` feature".to_string())
            }
            Target::Gpu => {
                Err("`target = \"gpu\"` has no codegen backend yet; use `fe check`".to_string())
            }
        }
    }

    pub fn name(self) -> &'static str {
        match self {
            Self::Sonatina => "sonatina",
            #[cfg(feature = "cranelift")]
            Self::Native => "native",
            #[cfg(feature = "sp1")]
            Self::Sp1 => "sp1",
            #[cfg(feature = "wasm")]
            Self::Wasm => "wasm",
        }
    }

    /// The machine this backend compiles for. SP1 guests are native code.
    pub fn target(self) -> Target {
        match self {
            Self::Sonatina => Target::Evm,
            #[cfg(feature = "cranelift")]
            Self::Native => Target::Native,
            #[cfg(feature = "sp1")]
            Self::Sp1 => Target::Native,
            #[cfg(feature = "wasm")]
            Self::Wasm => Target::Wasm,
        }
    }

    /// The platform this backend's code runs on: the host's for native
    /// executables, none for EVM code, WebAssembly and SP1 guests.
    pub fn platform(self) -> Option<Platform> {
        if self.is_native() {
            Platform::host()
        } else {
            None
        }
    }

    /// Creates an empty compiler database that compiles for this backend's
    /// target and platform.
    pub fn database(self, profile: &str, recovery_mode: bool) -> DriverDataBase {
        let mut db = DriverDataBase::default();
        self.configure(&mut db, profile, recovery_mode);
        db
    }

    /// Sets up a new compiler database to compile for this backend's target
    /// and platform, as [`BuildBackend::database`] does.
    pub fn configure(self, db: &mut DriverDataBase, profile: &str, recovery_mode: bool) {
        configure_database(db, profile, recovery_mode, self.target(), self.platform());
    }

    pub fn is_native(self) -> bool {
        match self {
            #[cfg(feature = "cranelift")]
            Self::Native => true,
            _ => false,
        }
    }

    pub fn is_wasm(self) -> bool {
        match self {
            #[cfg(feature = "wasm")]
            Self::Wasm => true,
            _ => false,
        }
    }

    fn default_emit(self) -> Vec<BuildEmit> {
        match self {
            Self::Sonatina => vec![
                BuildEmit::Bytecode,
                BuildEmit::RuntimeBytecode,
                BuildEmit::Abi,
            ],
            #[cfg(feature = "cranelift")]
            Self::Native => vec![BuildEmit::Executable],
            #[cfg(feature = "sp1")]
            Self::Sp1 => vec![BuildEmit::Elf],
            #[cfg(feature = "wasm")]
            Self::Wasm => vec![BuildEmit::Wasm],
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum TestEmit {
    Ir,
    Rmir,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum TraceReportFormat {
    Text,
    Json,
}

fn cli_version() -> &'static str {
    static VERSION: OnceLock<String> = OnceLock::new();
    VERSION
        .get_or_init(|| match option_env!("FE_GIT_HASH") {
            Some(hash) if !hash.is_empty() => format!("{} ({hash})", env!("CARGO_PKG_VERSION")),
            _ => env!("CARGO_PKG_VERSION").to_string(),
        })
        .as_str()
}

#[derive(Debug, Clone, Parser)]
#[command(version = cli_version(), about, long_about = None)]
pub struct Options {
    /// Control colored output (auto, always, never).
    #[arg(long, global = true, value_enum, default_value = "auto")]
    pub color: ColorChoice,
    #[command(subcommand)]
    pub command: Command,
}

#[derive(Debug, Clone, Args)]
pub struct OptimizeArgs {
    /// Optimization level.
    ///
    /// 0 = none
    /// 1 = fast compilation, usually close to `2` gas and bytecode size with Sonatina
    /// 2 = optimizes heavily for runtime gas
    /// s = size-oriented (currently similar to `2`)
    ///
    /// Defaults to `1`
    ///
    #[arg(
        long = "optimize",
        short = 'O',
        value_name = "LEVEL",
        value_parser = ["0", "1", "2", "s"],
        verbatim_doc_comment
    )]
    optimize: Option<String>,
}

impl OptimizeArgs {
    fn as_deref(&self) -> Option<&str> {
        self.optimize.as_deref()
    }
}

#[derive(Debug, Clone, Subcommand)]
pub enum Command {
    /// Compile Fe code.
    Build {
        /// Path to an ingot/workspace directory (containing fe.toml), a workspace member name, or a .fe file.
        #[arg(default_value_t = default_project_path())]
        path: Utf8PathBuf,
        /// Build artifacts for a single workspace ingot by member name.
        ///
        /// This requires targeting a workspace root path.
        #[arg(short = 'i', long = "ingot", value_name = "INGOT")]
        ingot: Option<String>,
        /// Treat a `.fe` file target as standalone, even if it is inside an ingot.
        #[arg(long)]
        standalone: bool,
        /// Rebuild from a `<Contract>.metadata.json` recompilation input produced by
        /// `--emit metadata` (`-` reads the JSON from stdin).
        ///
        /// The recorded project is materialized into a temporary directory and built with
        /// the settings captured in the metadata. Artifacts default to `./out`.
        #[arg(
            long,
            value_name = "PATH",
            conflicts_with_all = [
                "path",
                "ingot",
                "standalone",
                "report",
                "link",
                "link_lib",
                "wasm_stack_size"
            ]
        )]
        from_metadata: Option<Utf8PathBuf>,
        /// Build a specific contract by name (defaults to all contracts in the target).
        #[arg(long)]
        contract: Option<String>,
        /// Backend to use for compilation. Defaults to the one for the `target`
        /// in `fe.toml`, or `sonatina`.
        #[arg(long, value_enum)]
        backend: Option<BuildBackend>,
        #[command(flatten)]
        optimize: OptimizeArgs,
        /// Expected executions per deployment for EVM gas and code size decisions.
        /// Use 0 to favor size or max to favor runtime gas. Defaults to -O 2
        /// when supplied without an optimization level on a source build.
        #[arg(long, value_name = "RUNS|max")]
        optimize_runs: Option<codegen::RunsTarget>,
        /// Output directory for artifacts.
        #[arg(long)]
        out_dir: Option<Utf8PathBuf>,
        /// Compilation profile to use when resolving profile-aware config.
        #[arg(long, default_value = "release", value_name = "PROFILE")]
        profile: String,
        /// Comma-delimited artifacts to emit.
        #[arg(long, short = 'e', value_enum, value_delimiter = ',')]
        emit: Vec<BuildEmit>,
        /// Emit a public compile-time constant `(usize, [u8; N])` as `OUT_FILE`
        /// (`ROOT=FILE`). Repeatable. Does not use a codegen backend.
        #[arg(long = "emit-artifact", value_name = "ROOT=FILE")]
        emit_artifact: Vec<String>,
        /// Link an object file or archive into a native executable, to
        /// implement `extern` functions. Repeatable.
        #[arg(long, value_name = "PATH")]
        link: Vec<Utf8PathBuf>,
        /// Link the library `NAME` into a native executable, as the C
        /// compiler's `-l<NAME>`. Repeatable.
        #[arg(long, value_name = "NAME")]
        link_lib: Vec<String>,
        /// Size in bytes of the stack of a WebAssembly module, which holds the
        /// frames of the calls in progress (default: 1048576, 1 MiB). A call
        /// whose frame does not fit traps, so deep recursion that does not end
        /// in tail calls may need more. It is rounded up so that the stack ends
        /// on a 64 KiB page boundary. Requires `--backend wasm`.
        #[arg(long, value_name = "BYTES", value_parser = value_parser!(u32).range(1..))]
        wasm_stack_size: Option<u32>,
        /// Write a debugging report as a `.tar.gz` file (includes sources, IR, backend output, and bytecode artifacts).
        #[arg(long)]
        report: bool,
        /// Output path for `--report` (must end with `.tar.gz`).
        #[arg(
            long,
            value_name = "OUT",
            default_value = "fe-build-report.tar.gz",
            requires = "report"
        )]
        report_out: Utf8PathBuf,
        /// Only write the report if `fe build` fails.
        #[arg(long, requires = "report")]
        report_failed_only: bool,
        /// Use recovery mode when parsing.
        #[arg(long, default_value = "false")]
        recovery_mode: bool,
    },
    Check {
        #[arg(default_value_t = default_project_path())]
        path: Utf8PathBuf,
        /// Check a single workspace ingot by member name.
        ///
        /// This requires targeting a workspace root path.
        #[arg(short = 'i', long = "ingot", value_name = "INGOT")]
        ingot: Option<String>,
        /// Treat a `.fe` file target as standalone, even if it is inside an ingot.
        #[arg(long)]
        standalone: bool,
        /// Backend whose target to check for: integer widths and layouts
        /// depend on it. Defaults to the one for the `target` in `fe.toml`, or
        /// `sonatina`.
        #[arg(long, value_enum)]
        backend: Option<BuildBackend>,
        /// Compilation profile to use when resolving profile-aware config.
        #[arg(long, default_value = "dev", value_name = "PROFILE")]
        profile: String,
        #[arg(long)]
        dump_mir: bool,
        /// Write a debugging report as a `.tar.gz` file (includes sources and diagnostics).
        #[arg(long)]
        report: bool,
        /// Output path for `--report` (must end with `.tar.gz`).
        #[arg(
            long,
            value_name = "OUT",
            default_value = "fe-check-report.tar.gz",
            requires = "report"
        )]
        report_out: Utf8PathBuf,
        /// Only write the report if `fe check` fails.
        #[arg(long, requires = "report")]
        report_failed_only: bool,
        /// Use recovery mode when parsing.
        #[arg(long, default_value = "false")]
        recovery_mode: bool,
    },
    /// Run unstable developer tooling.
    Dev {
        #[command(subcommand)]
        command: DevCommand,
    },
    /// Generate documentation for a Fe project
    Doc {
        /// Path to a .fe file or ingot directory
        #[arg(default_value_t = default_project_path())]
        path: Utf8PathBuf,
        /// Output directory for generated docs
        #[arg(short, long)]
        output: Option<Utf8PathBuf>,
        /// Include builtin ingots (core, std) in generated docs
        #[arg(long)]
        builtins: bool,
        /// Load core/std from a directory on disk instead of the embedded version.
        /// The directory should contain `core/` and `std/` subdirectories.
        #[arg(long)]
        stdlib_path: Option<Utf8PathBuf>,
        /// Include `#[test]` functions in generated docs.
        ///
        /// Off by default to keep sidebars focused on the public API surface;
        /// turn on for a test-centric overview of an ingot.
        #[arg(long)]
        include_tests: bool,
        #[command(subcommand)]
        action: Option<DocAction>,
    },
    #[cfg(not(target_arch = "wasm32"))]
    Tree {
        #[arg(default_value_t = default_project_path())]
        path: Utf8PathBuf,
    },
    /// Format Fe source code.
    Fmt {
        /// Path to a Fe source file or directory. If omitted, formats all .fe files in the current project.
        path: Option<Utf8PathBuf>,
        /// Check if files are formatted, but do not write changes.
        #[arg(long)]
        check: bool,
    },
    /// Run Fe tests in a file or directory.
    Test {
        /// Execution backend for tests. Defaults to the one for the `target` in
        /// `fe.toml`, or `sonatina`.
        #[arg(long, value_enum)]
        backend: Option<TestBackend>,
        /// Wall-time limit of a native or WebAssembly test in seconds (default:
        /// 60, maximum: 3600).
        #[arg(long, value_name = "SECONDS")]
        native_timeout_secs: Option<u64>,
        /// Combined stdout/stderr limit of a native or WebAssembly test in KiB
        /// (default: 1024, maximum: 16384).
        #[arg(long, value_name = "KIB")]
        native_output_limit_kib: Option<usize>,
        /// Path(s) to .fe files or directories containing ingots with tests.
        ///
        /// Supports glob patterns (e.g. `crates/fe/tests/fixtures/fe_test/*.fe`).
        ///
        /// When omitted, defaults to the current project root (like `cargo test`).
        #[arg(value_name = "PATH", num_args = 0..)]
        paths: Vec<Utf8PathBuf>,
        /// Run tests for a single workspace ingot by member name
        ///
        /// This requires targeting a workspace root path.
        #[arg(short = 'i', long = "ingot", value_name = "INGOT")]
        ingot: Option<String>,
        /// Optional filter pattern for test names.
        #[arg(short, long)]
        filter: Option<String>,
        /// Number of suites to run in parallel (0 = auto).
        #[arg(long, default_value_t = 8, value_name = "N")]
        jobs: usize,
        /// Run suites as grouped jobs instead of splitting into per-test jobs.
        #[arg(long)]
        grouped: bool,
        /// Show event logs from test execution.
        #[arg(long)]
        show_logs: bool,
        /// Write test-module IR artifacts (`ir`, `rmir`) to the suite `out/` directory.
        #[arg(long, value_enum, value_delimiter = ',')]
        emit: Vec<TestEmit>,
        /// Compilation profile to use when resolving profile-aware config.
        #[arg(long, default_value = "test", value_name = "PROFILE")]
        profile: String,
        #[command(flatten)]
        optimize: OptimizeArgs,
        /// Trace executed EVM opcodes while running tests.
        #[arg(long)]
        trace_evm: bool,
        /// How many EVM steps to keep in the trace ring buffer.
        #[arg(long, default_value_t = 200)]
        trace_evm_keep: usize,
        /// How many stack items to print per EVM step in traces.
        #[arg(long, default_value_t = 16)]
        trace_evm_stack_n: usize,
        /// Directory to write debug outputs (traces) into.
        #[arg(long)]
        debug_dir: Option<Utf8PathBuf>,
        /// Write a debugging report as a `.tar.gz` file (includes sources, IR, bytecode, traces).
        #[arg(long)]
        report: bool,
        /// Output path for `--report` (must end with `.tar.gz`).
        #[arg(
            long,
            value_name = "OUT",
            default_value = "fe-test-report.tar.gz",
            requires = "report"
        )]
        report_out: Utf8PathBuf,
        /// Write one `.tar.gz` report per input suite into this directory.
        ///
        /// Useful when running a glob over many fixtures: each failing suite can be shared as a
        /// standalone artifact.
        #[arg(long, value_name = "DIR", conflicts_with = "report")]
        report_dir: Option<Utf8PathBuf>,
        /// When used with `--report-dir`, only write reports for suites that failed.
        #[arg(long, requires = "report_dir")]
        report_failed_only: bool,
        /// Print a normalized call trace for each test.
        #[arg(long)]
        call_trace: bool,
        /// Use recovery mode when parsing.
        #[arg(long, default_value = "false")]
        recovery_mode: bool,
    },
    /// Run gas benchmarks comparing Fe (Sonatina) against Solidity.
    Bench {
        /// Path to benchmark fixtures directory.
        #[arg(value_name = "PATH", default_value = "bench_fixtures")]
        path: Utf8PathBuf,
        /// Filter benchmarks by name.
        #[arg(short, long)]
        filter: Option<String>,
        /// solc binary to use (overrides FE_SOLC_PATH).
        #[arg(long)]
        solc: Option<String>,
        /// Output directory for CSV reports.
        #[arg(long, short)]
        output: Option<Utf8PathBuf>,
    },
    /// Create a new ingot or workspace.
    New {
        /// Path to create the ingot or workspace in.
        path: Utf8PathBuf,
        /// Create a workspace instead of a single ingot.
        #[arg(long)]
        workspace: bool,
        /// Override the default inferred name.
        #[arg(long)]
        name: Option<String>,
        /// Override the default version (default: 0.1.0).
        #[arg(long)]
        version: Option<String>,
    },
    /// Generate shell completion scripts.
    Completion {
        /// Shell to generate completions for
        #[arg(value_name = "shell")]
        shell: clap_complete::Shell,
    },
    /// Generate LSIF index for code navigation.
    Lsif {
        /// Path to the ingot directory.
        #[arg(default_value_t = default_project_path())]
        path: Utf8PathBuf,
        /// Output file (defaults to stdout).
        #[arg(short, long)]
        output: Option<Utf8PathBuf>,
    },
    /// Find the workspace or ingot root for a given path.
    ///
    /// Walks up from the given path (or cwd) looking for fe.toml files.
    /// Prints the workspace root if found, otherwise the nearest ingot root.
    /// Useful for editor integrations that need to determine the project root.
    Root {
        /// Path to start searching from (default: current directory).
        path: Option<Utf8PathBuf>,
    },
    /// Start the Fe language server (LSP).
    #[cfg(feature = "lsp")]
    Lsp {
        /// Set the workspace root directory.
        ///
        /// Used as the server's working directory. When the LSP client doesn't
        /// send workspace folders, this directory is used as the fallback root
        /// for ingot/workspace discovery.
        #[arg(long)]
        root: Option<Utf8PathBuf>,
        /// Port for the combined doc+LSP server (default: auto-pick).
        #[arg(long)]
        port: Option<u16>,
        /// Communication mode (default: stdio).
        #[command(subcommand)]
        mode: Option<LspMode>,
    },
    /// Generate SCIP index for code navigation.
    Scip {
        /// Path to the ingot directory.
        #[arg(default_value_t = default_project_path())]
        path: Utf8PathBuf,
        /// Output file (defaults to index.scip).
        #[arg(short, long, default_value = "index.scip")]
        output: Utf8PathBuf,
    },
}

#[derive(Debug, Clone, Subcommand)]
pub enum DocAction {
    /// Generate a documentation site (separate files by default).
    ///
    /// Default output: docs.json, index.html, fe-web.js, fe-highlight.css.
    /// Use --self-contained for a single index.html with everything inlined.
    Static {
        /// Output a single self-contained index.html instead of separate files
        #[arg(long)]
        self_contained: bool,
    },
    /// Produce docs.json (DocIndex + SCIP data) for web components.
    ///
    /// The JSON can be consumed by <fe-code-block src="docs.json">,
    /// <fe-doc-item src="docs.json">, and <fe-doc-viewer src="docs.json">.
    Json {
        /// Merge into an existing docs.json (deduplicates items, symbols, and files)
        #[arg(long)]
        merge: Option<Utf8PathBuf>,
    },
    /// Write the fe-web.js component bundle and fe-highlight.css.
    ///
    /// Does not require compiling a project — just outputs the reusable assets.
    Bundle {
        /// Also write fe-highlight.css alongside the bundle
        #[arg(long)]
        with_css: bool,
    },
    /// Generate Starlight-compatible markdown pages
    Pages {
        /// Base URL prefix for generated links
        #[arg(long, default_value = "/api")]
        base_url: String,
    },
    /// Start a live documentation server with hot reload
    Serve {
        /// Port for HTTP server
        #[arg(long, default_value = "8080")]
        port: u16,
    },
}

#[cfg(feature = "lsp")]
#[derive(Debug, Clone, Subcommand)]
pub enum LspMode {
    /// Start with TCP transport instead of stdio.
    Tcp(language_server::cli::TcpArgs),
}

#[derive(Debug, Clone, Subcommand)]
pub enum DevCommand {
    /// Experimental debug export wrappers over validated trace bundles.
    Debug {
        #[command(subcommand)]
        command: DevDebugCommand,
    },
    /// Experimental trace emission and validation over compiler-derived JSONL.
    Trace {
        #[command(subcommand)]
        command: DevTraceCommand,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum DebugExportFormat {
    Ethdebug,
}

#[derive(Debug, Clone, Subcommand)]
pub enum DevDebugCommand {
    /// Emit an experimental debug artifact from a validated trace snapshot.
    Emit(DevDebugEmitArgs),
    /// Validate an experimental debug artifact.
    Validate(DevDebugValidateArgs),
}

#[derive(Debug, Clone, Args)]
pub struct DevDebugEmitArgs {
    /// Debug export format.
    #[arg(long, value_enum)]
    pub format: DebugExportFormat,
    /// Trace JSONL bundle to read.
    #[arg(long = "from", value_name = "TRACE_JSONL")]
    pub from: Utf8PathBuf,
    /// Output artifact path.
    #[arg(long)]
    pub out: Utf8PathBuf,
    /// Fe-specific ethdebug view schema; use `pinned` for the vendored schema.
    #[arg(long, default_value = "pinned")]
    pub schema_version: String,
    /// Fe-specific view phase; only `instruction-source` is emitted.
    #[arg(long)]
    pub phase: Option<String>,
    /// Write experimental Fe attribution details (no compatibility guarantee).
    #[arg(long)]
    pub attribution_details: Option<Utf8PathBuf>,
}

#[derive(Debug, Clone, Args)]
pub struct DevDebugValidateArgs {
    /// Debug export format.
    #[arg(long, value_enum)]
    pub format: DebugExportFormat,
    /// Input artifact path.
    #[arg(long)]
    pub input: Utf8PathBuf,
    /// Fe-specific ethdebug view schema; use `pinned` for the vendored schema.
    #[arg(long, default_value = "pinned")]
    pub schema_version: String,
    /// Validate experimental Fe attribution details alongside the Fe-specific view.
    #[arg(long)]
    pub attribution_details: Option<Utf8PathBuf>,
    /// Optional validation JSON output path.
    #[arg(long)]
    pub verify_json: Option<Utf8PathBuf>,
}

#[derive(Debug, Clone, Subcommand)]
pub enum DevTraceCommand {
    /// Emit compiler-derived trace JSONL for a Fe target.
    Emit(DevTraceEmitArgs),
    /// Validate a trace JSONL bundle before running reports.
    Validate(DevTraceInputArgs),
}

#[derive(Debug, Clone, Args)]
pub struct DevTraceEmitArgs {
    /// Path to a contract ingot/workspace directory, member name, or .fe file.
    /// Standalone main sections are not supported by the observable contract trace.
    #[arg(default_value_t = default_project_path())]
    pub path: Utf8PathBuf,
    /// Output trace JSONL bundle path.
    #[arg(long)]
    pub out: Utf8PathBuf,
    /// Treat a `.fe` file target as standalone, even if it is inside an ingot.
    #[arg(long)]
    pub standalone: bool,
    /// Compilation profile to use when resolving profile-aware config.
    #[arg(long, default_value = "dev", value_name = "PROFILE")]
    pub profile: String,
    /// Optimization level for emitted bytecode facts.
    #[arg(long = "optimize", short = 'O', default_value = "1", value_parser = ["0", "1", "2", "s"])]
    pub optimize: String,
}

#[derive(Debug, Clone, Args)]
pub struct DevTraceInputArgs {
    /// Trace JSONL bundle to read.
    #[arg(long = "from", value_name = "TRACE_JSONL")]
    pub from: Utf8PathBuf,
    /// Output format.
    #[arg(long, value_enum, default_value = "text")]
    pub format: TraceReportFormat,
}

fn workspace_target_error(conflict: TargetConflict) -> String {
    format!(
        "workspace members target different machines: {conflict}; select one with `--ingot`, or \
         pass `--backend`"
    )
}

fn configure_database(
    db: &mut DriverDataBase,
    profile: &str,
    recovery_mode: bool,
    target: Target,
    platform: Option<Platform>,
) {
    db.compiler_options()
        .set_recovery_mode(db)
        .to(recovery_mode);
    db.compilation_settings().set_profile(db).to(profile.into());
    db.compilation_settings().set_target(db).to(target);
    db.compilation_settings().set_platform(db).to(platform);
}

fn check_target(
    flag: Option<BuildBackend>,
    path: &Utf8PathBuf,
    ingot: Option<&str>,
    standalone: bool,
) -> (Target, Option<Platform>) {
    if let Some(backend) = flag {
        return (backend.target(), backend.platform());
    }
    let target = project_target(path, ingot, standalone)
        .unwrap_or_else(|err| exit_with_error(&workspace_target_error(err)))
        .unwrap_or_default();
    let platform = if target == Target::Native {
        Platform::host()
    } else {
        None
    };
    (target, platform)
}

/// The backend `--backend` names, or the one for the target in `fe.toml`.
fn resolve_backend(
    flag: Option<BuildBackend>,
    path: &Utf8PathBuf,
    ingot: Option<&str>,
    standalone: bool,
) -> BuildBackend {
    flag.map_or_else(
        || {
            project_target(path, ingot, standalone)
                .map_err(workspace_target_error)
                .and_then(|target| BuildBackend::for_target(target.unwrap_or_default()))
        },
        Ok,
    )
    .unwrap_or_else(|err| exit_with_error(&err))
}

/// As `resolve_backend`, for test paths, which can't set different targets.
fn resolve_test_backend(
    flag: Option<TestBackend>,
    paths: &[Utf8PathBuf],
    ingot: Option<&str>,
) -> BuildBackend {
    if let Some(flag) = flag {
        return flag.into();
    }
    // A path that doesn't expand is reported when the tests run.
    test::expand_test_paths(paths)
        .unwrap_or_else(|_| paths.to_vec())
        .iter()
        .try_fold(None, |first: Option<Target>, path| {
            match (
                first,
                project_target(path, ingot, false).map_err(workspace_target_error)?,
            ) {
                (Some(first), Some(other)) if first != other => Err(format!(
                    "test paths target both `{}` and `{}`; test them separately, or pass `--backend`",
                    first.name(),
                    other.name(),
                )),
                (first, other) => Ok(first.or(other)),
            }
        })
        .and_then(|target| BuildBackend::for_target(target.unwrap_or_default()))
        .unwrap_or_else(|err| exit_with_error(&err))
}

fn exit_with_error(message: &str) -> ! {
    eprintln!("Error: {message}");
    std::process::exit(1)
}

fn default_project_path() -> Utf8PathBuf {
    Utf8PathBuf::from(".")
}

fn main() {
    let opts = Options::parse();
    run(&opts);
}
pub fn run(opts: &Options) {
    let preference = match opts.color {
        ColorChoice::Auto => common::color::ColorPreference::Auto,
        ColorChoice::Always => common::color::ColorPreference::Always,
        ColorChoice::Never => common::color::ColorPreference::Never,
    };
    common::color::set_color_preference(preference);
    match preference {
        common::color::ColorPreference::Auto => colored::control::unset_override(),
        common::color::ColorPreference::Always => colored::control::set_override(true),
        common::color::ColorPreference::Never => colored::control::set_override(false),
    }

    match &opts.command {
        Command::Build {
            path,
            ingot,
            standalone,
            from_metadata,
            contract,
            backend,
            optimize,
            optimize_runs,
            out_dir,
            profile,
            emit,
            emit_artifact,
            link,
            link_lib,
            wasm_stack_size,
            report,
            report_out,
            report_failed_only,
            recovery_mode,
        } => {
            if !emit_artifact.is_empty() {
                let mut conflicts = Vec::new();
                if backend.is_some() {
                    conflicts.push("--backend");
                }
                if contract.is_some() {
                    conflicts.push("--contract");
                }
                if !emit.is_empty() {
                    conflicts.push("--emit");
                }
                if from_metadata.is_some() {
                    conflicts.push("--from-metadata");
                }
                if optimize.as_deref().is_some() {
                    conflicts.push("--optimize");
                }
                if optimize_runs.is_some() {
                    conflicts.push("--optimize-runs");
                }
                if !link.is_empty() {
                    conflicts.push("--link");
                }
                if !link_lib.is_empty() {
                    conflicts.push("--link-lib");
                }
                if wasm_stack_size.is_some() {
                    conflicts.push("--wasm-stack-size");
                }
                if *report {
                    conflicts.push("--report");
                }
                if !conflicts.is_empty() {
                    eprintln!(
                        "Error: `--emit-artifact` evaluates compile-time constants without a codegen backend and cannot be combined with {}",
                        conflicts.join(", ")
                    );
                    std::process::exit(1);
                }
                if let Err(err) = build::build_artifacts(
                    path,
                    ingot.as_deref(),
                    *standalone,
                    emit_artifact,
                    out_dir.as_ref(),
                    profile,
                    *recovery_mode,
                ) {
                    eprintln!("{err}");
                    std::process::exit(1);
                }
                return;
            }
            let backend = if from_metadata.is_some() {
                backend.unwrap_or(BuildBackend::Sonatina)
            } else {
                resolve_backend(*backend, path, ingot.as_deref(), *standalone)
            };
            let emit = if emit.is_empty() {
                backend.default_emit()
            } else {
                emit.clone()
            };
            if let Some(metadata_path) = from_metadata {
                if !matches!(backend, BuildBackend::Sonatina) {
                    eprintln!("Error: `--from-metadata` only supports `--backend sonatina`");
                    std::process::exit(1);
                }
                build::build_from_metadata(
                    metadata_path,
                    contract.as_deref(),
                    optimize.as_deref(),
                    *optimize_runs,
                    &emit,
                    out_dir.as_ref(),
                    profile,
                    *recovery_mode,
                );
                return;
            }
            let optimization =
                match build::optimization_settings(backend, optimize.as_deref(), *optimize_runs) {
                    Ok(level) => level,
                    Err(err) => {
                        eprintln!("Error: {err}");
                        std::process::exit(1);
                    }
                };
            build(
                path,
                ingot.as_deref(),
                *standalone,
                contract.as_deref(),
                backend,
                optimization,
                &emit,
                NativeLink {
                    paths: link,
                    libraries: link_lib,
                },
                *wasm_stack_size,
                out_dir.as_ref(),
                profile,
                (*report).then_some(report_out),
                *report_failed_only,
                *recovery_mode,
            )
        }
        Command::Check {
            path,
            ingot,
            standalone,
            backend,
            profile,
            dump_mir,
            report,
            report_out,
            report_failed_only,
            recovery_mode,
        } => {
            match check(
                path,
                ingot.as_deref(),
                *standalone,
                check_target(*backend, path, ingot.as_deref(), *standalone),
                profile,
                *dump_mir,
                (*report).then_some(report_out),
                *report_failed_only,
                *recovery_mode,
            ) {
                Ok(has_errors) => {
                    if has_errors {
                        std::process::exit(1);
                    }
                }
                Err(err) => {
                    eprintln!("Error: {err}");
                    std::process::exit(1);
                }
            }
        }
        Command::Dev { command } => match trace::run_dev_command(command) {
            Ok(output) => print!("{output}"),
            Err(err) => {
                eprintln!("Error: {err}");
                std::process::exit(1);
            }
        },
        Command::Doc {
            path,
            output,
            builtins,
            stdlib_path,
            include_tests,
            action,
        } => {
            if let Some(DocAction::Bundle { with_css }) = action {
                let output_dir = output.clone().unwrap_or_else(|| Utf8PathBuf::from("."));
                doc::write_bundle(&output_dir.join("fe-web.js"));
                if *with_css {
                    doc::write_highlight_css(&output_dir.join("fe-highlight.css"));
                    doc::write_styles_css(&output_dir.join("styles.css"));
                }
            } else {
                doc::generate_docs(
                    path,
                    output.as_ref(),
                    *builtins,
                    stdlib_path.as_ref(),
                    *include_tests,
                    action.as_ref(),
                );
            }
        }
        #[cfg(not(target_arch = "wasm32"))]
        Command::Tree { path } => {
            if tree::print_tree(path) {
                std::process::exit(1);
            }
        }
        Command::Fmt { path, check } => {
            run_fmt(path.as_ref(), *check);
        }
        Command::Test {
            backend,
            native_timeout_secs,
            native_output_limit_kib,
            paths,
            ingot,
            filter,
            jobs,
            grouped,
            show_logs,
            emit,
            profile,
            optimize,
            trace_evm,
            trace_evm_keep,
            trace_evm_stack_n,
            debug_dir,
            report,
            report_out,
            report_dir,
            report_failed_only,
            call_trace,
            recovery_mode,
        } => {
            let opt_level = match effective_opt_level(optimize.as_deref()) {
                Ok(level) => level,
                Err(err) => {
                    eprintln!("Error: {err}");
                    std::process::exit(1);
                }
            };
            let debug = TestDebugOptions {
                trace_evm: *trace_evm,
                trace_evm_keep: *trace_evm_keep,
                trace_evm_stack_n: *trace_evm_stack_n,
                debug_dir: debug_dir.clone(),
            };
            let paths = if paths.is_empty() {
                vec![default_project_path()]
            } else {
                paths.clone()
            };
            let backend = resolve_test_backend(*backend, &paths, ingot.as_deref());
            match test::run_tests(
                &paths,
                ingot.as_deref(),
                filter.as_deref(),
                *jobs,
                *grouped,
                *show_logs,
                profile,
                opt_level,
                backend,
                *native_timeout_secs,
                *native_output_limit_kib,
                emit,
                &debug,
                (*report).then_some(report_out),
                report_dir.as_ref(),
                *report_failed_only,
                *call_trace,
                *recovery_mode,
            ) {
                Ok(has_failures) => {
                    if has_failures {
                        std::process::exit(1);
                    }
                }
                Err(err) => {
                    eprintln!("Error: {err}");
                    std::process::exit(1);
                }
            }
        }
        Command::Bench {
            path,
            filter,
            solc,
            output,
        } => match fe::bench::run_benchmarks(
            path.as_path(),
            filter.as_deref(),
            solc.as_deref(),
            output.as_ref().map(|p| p.as_path()),
        ) {
            Ok(()) => {}
            Err(err) => {
                eprintln!("Error: {err}");
                std::process::exit(1);
            }
        },
        Command::New {
            path,
            workspace,
            name,
            version,
        } => {
            if let Err(err) = cli::new::run(path, *workspace, name.as_deref(), version.as_deref()) {
                eprintln!("Error: {err}");
                std::process::exit(1);
            }
        }
        Command::Completion { shell } => {
            clap_complete::generate(
                *shell,
                &mut Options::command(),
                "fe",
                &mut std::io::stdout(),
            );
        }
        Command::Root { path } => {
            run_root(path.as_ref());
        }
        #[cfg(feature = "lsp")]
        Command::Lsp { root, port, mode } => {
            // If --root is explicit, use it. Otherwise, auto-discover from cwd.
            let resolved_root = match root {
                Some(r) => Some(r.canonicalize_utf8().unwrap_or_else(|e| {
                    eprintln!("Error: invalid --root path {r}: {e}");
                    std::process::exit(1);
                })),
                None => driver::files::find_project_root(),
            };
            if let Some(root) = &resolved_root {
                std::env::set_current_dir(root.as_std_path()).unwrap_or_else(|e| {
                    eprintln!("Error: cannot chdir to {root}: {e}");
                    std::process::exit(1);
                });
            }

            let rt = tokio::runtime::Runtime::new().unwrap_or_else(|e| {
                eprintln!("Error creating async runtime: {e}");
                std::process::exit(1);
            });
            rt.block_on(async {
                unsafe {
                    std::env::set_var("RUST_BACKTRACE", "full");
                }
                language_server::setup_panic_hook();
                match mode {
                    Some(LspMode::Tcp(tcp)) => {
                        language_server::run_tcp_server(
                            tcp.host,
                            tcp.port,
                            std::time::Duration::from_secs(tcp.timeout),
                        )
                        .await;
                    }
                    None => {
                        run_lsp_with_combined_server(resolved_root, *port).await;
                    }
                }
            });
        }
        Command::Lsif { path, output } => {
            run_lsif(path, output.as_ref());
        }
        Command::Scip { path, output } => {
            run_scip(path, output);
        }
    }
}

#[cfg(feature = "lsp")]
async fn run_lsp_with_combined_server(resolved_root: Option<Utf8PathBuf>, port: Option<u16>) {
    use tokio::net::TcpListener;

    // Bind the combined server listener
    let addr = format!("127.0.0.1:{}", port.unwrap_or(0));
    let listener = match TcpListener::bind(&addr).await {
        Ok(l) => l,
        Err(e) => {
            eprintln!("Warning: could not bind combined server: {e}");
            language_server::run_stdio_server(None).await;
            return;
        }
    };
    let actual_port = listener.local_addr().unwrap().port();

    // Generate doc HTML for the workspace (best-effort)
    let doc_html = generate_lsp_doc_html(resolved_root.as_ref());

    eprintln!("Documentation: http://127.0.0.1:{actual_port}");

    // Write .fe-lsp.json for discovery
    let workspace_root_path = resolved_root.as_ref().map_or_else(
        || std::env::current_dir().unwrap(),
        |r| r.as_std_path().to_path_buf(),
    );

    // Inspect any existing .fe-lsp.json. This is purely diagnostic: we
    // always proceed with writing our own, since the file is a discovery
    // pointer, not a lock. The outcome is still important for triage:
    // stale files mean a previous crash, sibling-live means Zed respawned
    // us without shutting the old instance down, and a root-mismatch
    // means we're fighting with another instance over workspace root
    // detection.
    //
    // These diagnostics are emitted via `eprintln!` rather than `tracing`
    // because the tracing subscriber isn't installed until later, inside
    // `language_server::run_stdio_server` -> `setup_default_subscriber`.
    // Zed captures stderr for its LSP log panel, so users still see the
    // messages in the same place they'd see a `tracing::warn!`.
    let workspace_root_display = workspace_root_path.display();
    let our_pid = std::process::id();
    match doc::ExistingInstanceCheck::inspect(&workspace_root_path) {
        doc::ExistingInstanceCheck::None => {
            // Nothing to report in the common case; keep startup quiet.
        }
        doc::ExistingInstanceCheck::StaleFound {
            stale_pid,
            recorded_workspace_root,
        } => {
            eprintln!(
                "fe-language-server: removing stale .fe-lsp.json at {workspace_root_display} \
                 (previous pid {stale_pid} not alive; recorded workspace_root={recorded_workspace_root:?}). \
                 Previous instance likely crashed without cleanup."
            );
            doc::LspServerInfo::remove_from_workspace(&workspace_root_path);
        }
        doc::ExistingInstanceCheck::SiblingLive {
            sibling_pid,
            sibling_docs_url,
        } => {
            eprintln!(
                "fe-language-server: another fe lsp instance (pid {sibling_pid}) is already \
                 running for workspace {workspace_root_display} (sibling_docs_url={sibling_docs_url:?}); \
                 overwriting .fe-lsp.json with our info (pid {our_pid}). Zed may have respawned \
                 us before the previous instance finished shutting down."
            );
        }
        doc::ExistingInstanceCheck::RootMismatch {
            other_pid,
            other_workspace_root,
            our_workspace_root,
        } => {
            eprintln!(
                "fe-language-server: ROOT MISMATCH: existing .fe-lsp.json (pid {other_pid}) refers \
                 to workspace_root={other_workspace_root:?}, but we detected {our_workspace_root}. \
                 This usually means either a workspace-root detection bug or a pid-reuse false \
                 positive in is_alive(). To triage, check what the two processes think their \
                 workspace_folders are in the initialize params. Our pid is {our_pid}."
            );
        }
        doc::ExistingInstanceCheck::Malformed => {
            eprintln!(
                "fe-language-server: removing malformed .fe-lsp.json at {workspace_root_display} \
                 (parse failed; probably a leftover from an older fe version)."
            );
            doc::LspServerInfo::remove_from_workspace(&workspace_root_path);
        }
    }

    let server_info = doc::LspServerInfo {
        pid: our_pid,
        port: Some(actual_port),
        workspace_root: Some(workspace_root_path.display().to_string()),
        docs_url: Some(format!("http://127.0.0.1:{actual_port}")),
    };
    if let Err(e) = server_info.write_to_workspace(&workspace_root_path) {
        eprintln!(
            "fe-language-server: could not write .fe-lsp.json at {workspace_root_display}: {e}"
        );
    }

    let config = language_server::CombinedServerConfig {
        listener,
        doc_html,
        docs_url: Some(format!("http://127.0.0.1:{actual_port}")),
    };

    language_server::run_stdio_server(Some(config)).await;

    // Cleanup on exit
    doc::LspServerInfo::remove_from_workspace(&workspace_root_path);
}

/// Initial doc data generation from a workspace root.
///
/// Discovers ingots via `discover_and_init` (requires `&mut`), then delegates
/// Generate doc + SCIP data for a workspace. Used at LSP startup.
/// Regenerate doc + SCIP data via salsa-tracked functions.
#[cfg(feature = "lsp")]
fn regenerate_doc_data(
    db: &mut driver::DriverDataBase,
    workspace_root: &camino::Utf8Path,
) -> (String, Option<String>) {
    let root_path = workspace_root
        .canonicalize_utf8()
        .unwrap_or_else(|_| workspace_root.to_owned());

    if let Ok(root_url) = url::Url::from_directory_path(&root_path) {
        let _discovered = driver::discover_and_init(db, &root_url);
        semantic_indexing::doc::regenerate(db)
    } else {
        let json = serde_json::to_string(&fe_web::model::DocIndex::new()).unwrap();
        (json, None)
    }
}

/// Generate the doc HTML for the combined server.
///
/// Uses `discover_context` (same discovery the LS uses) to find all ingots
/// under the workspace root, so it works for:
/// - Single ingots (directory with fe.toml)
/// - Workspaces (fe.toml with [workspace] members)
/// - Directories containing multiple ingots without a root fe.toml
/// - Sentinel workspaces with members=[] (discovers child ingots)
#[cfg(feature = "lsp")]
fn generate_lsp_doc_html(resolved_root: Option<&Utf8PathBuf>) -> String {
    let root_path = resolved_root
        .cloned()
        .unwrap_or_else(|| Utf8PathBuf::from("."));

    let mut db = driver::DriverDataBase::default();
    let (json, scip_json) = regenerate_doc_data(&mut db, &root_path);

    // Parse back the index to get the title
    let index: fe_web::model::DocIndex =
        serde_json::from_str(&json).unwrap_or_else(|_| fe_web::model::DocIndex::new());
    let title = if let Some(root) = index.modules.first() {
        format!("{} — Fe Documentation", root.name)
    } else {
        "Fe Documentation".to_string()
    };
    let mut html = fe_web::assets::html_shell_full(&title, &json, scip_json.as_deref(), None);

    // Append auto-connect script
    let connect_script =
        r#"<script>window.FE_LSP = connectLsp(`${location.protocol==='https:'?'wss:':'ws:'}://${location.host}/lsp`);</script>"#.to_string();
    if let Some(pos) = html.rfind("</body>") {
        html.insert_str(pos, &connect_script);
    }

    html
}

fn effective_opt_level(optimize: Option<&str>) -> Result<codegen::OptLevel, String> {
    optimize.unwrap_or("1").parse()
}

fn run_lsif(path: &Utf8PathBuf, output: Option<&Utf8PathBuf>) {
    use driver::DriverDataBase;

    let mut db = DriverDataBase::default();

    let Ok(canonical_path) = path.canonicalize_utf8() else {
        eprintln!("Error: Invalid or non-existent directory path: {path}");
        std::process::exit(1);
    };

    let Ok(ingot_url) = url::Url::from_directory_path(canonical_path.as_str()) else {
        eprintln!("Error: Invalid directory path: {path}");
        std::process::exit(1);
    };

    let had_init_diagnostics = driver::init_ingot(&mut db, &ingot_url);
    if had_init_diagnostics {
        eprintln!("Warning: ingot had initialization diagnostics");
    }

    let result = if let Some(output_path) = output {
        let file = match std::fs::File::create(output_path.as_std_path()) {
            Ok(f) => f,
            Err(e) => {
                eprintln!("Error creating output file: {e}");
                std::process::exit(1);
            }
        };
        let writer = std::io::BufWriter::new(file);
        semantic_indexing::lsif::generate_lsif(&db, &ingot_url, writer)
    } else {
        let stdout = std::io::stdout().lock();
        let writer = std::io::BufWriter::new(stdout);
        semantic_indexing::lsif::generate_lsif(&db, &ingot_url, writer)
    };

    if let Err(e) = result {
        eprintln!("Error generating LSIF: {e}");
        std::process::exit(1);
    }
}

fn run_scip(path: &Utf8PathBuf, output: &Utf8PathBuf) {
    use driver::DriverDataBase;

    let mut db = DriverDataBase::default();

    let Ok(canonical_path) = path.canonicalize_utf8() else {
        eprintln!("Error: Invalid or non-existent directory path: {path}");
        std::process::exit(1);
    };

    let Ok(ingot_url) = url::Url::from_directory_path(canonical_path.as_str()) else {
        eprintln!("Error: Invalid directory path: {path}");
        std::process::exit(1);
    };

    let had_init_diagnostics = driver::init_ingot(&mut db, &ingot_url);
    if had_init_diagnostics {
        eprintln!("Warning: ingot had initialization diagnostics");
    }

    let result =
        semantic_indexing::scip_batch::generate_scip(&db, &ingot_url).unwrap_or_else(|e| {
            eprintln!("Error generating SCIP: {e}");
            std::process::exit(1);
        });

    if let Err(e) = scip::write_message_to_file(output.as_std_path(), result.index) {
        eprintln!("Error writing SCIP file: {e}");
        std::process::exit(1);
    }
}

fn run_root(path: Option<&Utf8PathBuf>) {
    use resolver::workspace::discover_context;

    let start = match path {
        Some(p) => p.canonicalize_utf8().unwrap_or_else(|e| {
            eprintln!("Error: invalid path {p}: {e}");
            std::process::exit(1);
        }),
        None => Utf8PathBuf::from_path_buf(
            std::env::current_dir().expect("Unable to get current directory"),
        )
        .expect("Expected utf8 path"),
    };

    let start_url = url::Url::from_directory_path(start.as_str()).unwrap_or_else(|_| {
        // Maybe it's a file, try the parent directory
        let parent = start.parent().unwrap_or(&start);
        url::Url::from_directory_path(parent.as_str()).unwrap_or_else(|_| {
            eprintln!("Error: invalid directory path: {start}");
            std::process::exit(1);
        })
    });

    match discover_context(&start_url, false) {
        Ok(discovery) => {
            if let Some(workspace_root) = &discovery.workspace_root
                && let Ok(path) = workspace_root.to_file_path()
            {
                println!("{}", path.display());
                return;
            }
            if let Some(ingot_root) = discovery.ingot_roots.first()
                && let Ok(path) = ingot_root.to_file_path()
            {
                println!("{}", path.display());
                return;
            }
            eprintln!("No fe.toml found in {start} or any parent directory");
            std::process::exit(1);
        }
        Err(e) => {
            eprintln!("Error discovering project root: {e}");
            std::process::exit(1);
        }
    }
}

fn run_fmt(path: Option<&Utf8PathBuf>, check: bool) {
    let config = fe_fmt::Config::default();

    // Collect files to format
    let files: Vec<Utf8PathBuf> = match path {
        Some(p) if p.is_file() => vec![p.clone()],
        Some(p) if p.is_dir() => collect_fe_files(p),
        Some(p) => {
            eprintln!("Error: Path does not exist: {p}");
            std::process::exit(1);
        }
        None => {
            // Find project root and format all .fe files in src/
            if let Some(root) = driver::files::find_project_root() {
                collect_fe_files(&root.join("src"))
            } else {
                eprintln!(
                    "Error: No fe.toml found. Run from a Fe project directory or specify a path."
                );
                std::process::exit(1);
            }
        }
    };

    if files.is_empty() {
        eprintln!("Error: No .fe files found");
        std::process::exit(1);
    }

    let mut unformatted_files = Vec::new();
    let mut error_count = 0;

    for file in &files {
        match format_single_file(file, &config, check) {
            FormatResult::Unchanged => {}
            FormatResult::Formatted {
                original,
                formatted,
            } => {
                if check {
                    print_diff(file, &original, &formatted);
                    unformatted_files.push(file.clone());
                }
            }
            FormatResult::ParseError(errs) => {
                eprintln!("Warning: Skipping {file} (parse errors):");
                for err in errs {
                    eprintln!("  {}", err.msg());
                }
            }
            FormatResult::IoError(err) => {
                eprintln!("Error: Failed to process {file}: {err}");
                error_count += 1;
            }
        }
    }

    if check && !unformatted_files.is_empty() {
        std::process::exit(1);
    }

    if error_count > 0 {
        std::process::exit(1);
    }
}

fn print_diff(path: &Utf8PathBuf, original: &str, formatted: &str) {
    let diff = TextDiff::from_lines(original, formatted);

    println!("{}", format!("Diff {path}:").bold());
    for hunk in diff.unified_diff().context_radius(3).iter_hunks() {
        // Print hunk header
        println!("{}", format!("{}", hunk.header()).cyan());
        for change in hunk.iter_changes() {
            match change.tag() {
                ChangeTag::Delete => print!("{}", format!("-{change}").red()),
                ChangeTag::Insert => print!("{}", format!("+{change}").green()),
                ChangeTag::Equal => print!(" {change}"),
            };
        }
    }
    println!();
}

fn collect_fe_files(dir: &Utf8PathBuf) -> Vec<Utf8PathBuf> {
    if !dir.exists() {
        return Vec::new();
    }

    WalkDir::new(dir)
        .into_iter()
        .filter_map(|e| e.ok())
        .filter(|e| e.file_type().is_file())
        .filter(|e| e.path().extension().is_some_and(|ext| ext == "fe"))
        .filter_map(|e| Utf8PathBuf::from_path_buf(e.into_path()).ok())
        .collect()
}

enum FormatResult {
    Unchanged,
    Formatted { original: String, formatted: String },
    ParseError(Vec<fe_fmt::ParseError>),
    IoError(std::io::Error),
}

fn format_single_file(path: &Utf8PathBuf, config: &fe_fmt::Config, check: bool) -> FormatResult {
    let original = match fs::read_to_string(path.as_std_path()) {
        Ok(s) => s,
        Err(e) => return FormatResult::IoError(e),
    };

    let formatted = match fe_fmt::format_str(&original, config) {
        Ok(f) => f,
        Err(fe_fmt::FormatError::ParseErrors(errs)) => return FormatResult::ParseError(errs),
        Err(fe_fmt::FormatError::Io(e)) => return FormatResult::IoError(e),
    };

    if formatted == original {
        return FormatResult::Unchanged;
    }

    if !check {
        if let Err(e) = fs::write(path.as_std_path(), &formatted) {
            return FormatResult::IoError(e);
        }
        println!("Formatted {path}");
    }

    FormatResult::Formatted {
        original,
        formatted,
    }
}

#[cfg(test)]
mod tests {
    use common::compilation::Platform;

    /// build.rs sets `native_host` from its own copy of `Platform::SUPPORTED`.
    #[test]
    fn native_host_cfg_matches_platform_host() {
        assert_eq!(cfg!(native_host), Platform::host().is_some());
    }
}
