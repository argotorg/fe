use std::{
    ffi::OsStr,
    fs,
    io::Read,
    path::{Path, PathBuf},
    process::{Command, Stdio},
    thread::{self, sleep},
    time::{Duration, Instant},
};

// This is a termination guard, not a performance assertion. The full release
// suite runs many compiler processes concurrently, so valid malformed-input
// checks need headroom above their loaded wall-clock time.
const FE_CHECK_TIMEOUT: Duration = Duration::from_secs(30);

struct FeCheckRun {
    code: i32,
    combined: String,
    elapsed: Duration,
    timed_out: bool,
}

fn fixtures_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/crash_regressions")
}

fn is_fe_file(path: &Path) -> bool {
    path.extension().and_then(OsStr::to_str) == Some("fe")
}

fn spawn_reader<R: Read + Send + 'static>(mut pipe: R) -> thread::JoinHandle<Vec<u8>> {
    thread::spawn(move || {
        let mut buf = Vec::new();
        pipe.read_to_end(&mut buf).unwrap_or_else(|err| {
            panic!("failed to read `fe check` output stream: {err}");
        });
        buf
    })
}

fn run_fe_check(path: &Path) -> FeCheckRun {
    run_fe_check_with(path, &[])
}

fn run_fe_check_with(path: &Path, extra_args: &[&str]) -> FeCheckRun {
    let mut args = vec![
        OsStr::new("check"),
        OsStr::new("--standalone"),
        OsStr::new("--color"),
        OsStr::new("never"),
    ];
    args.extend(extra_args.iter().map(OsStr::new));
    args.push(path.as_os_str());
    run_fe_cmd(&args)
}

fn run_fe_cmd(args: &[&OsStr]) -> FeCheckRun {
    let mut child = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(args)
        .env("NO_COLOR", "1")
        .env("RUST_BACKTRACE", "0")
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap_or_else(|err| panic!("failed to run `fe` with {args:?}: {err}"));

    // Drain both pipes concurrently to avoid deadlocking when diagnostics exceed pipe capacity.
    let stdout_handle = spawn_reader(
        child
            .stdout
            .take()
            .unwrap_or_else(|| panic!("missing stdout pipe for `fe` with {args:?}")),
    );
    let stderr_handle = spawn_reader(
        child
            .stderr
            .take()
            .unwrap_or_else(|| panic!("missing stderr pipe for `fe` with {args:?}")),
    );

    let start = Instant::now();
    let timed_out = loop {
        if child
            .try_wait()
            .unwrap_or_else(|err| panic!("failed to poll `fe` with {args:?}: {err}"))
            .is_some()
        {
            break false;
        }

        if start.elapsed() >= FE_CHECK_TIMEOUT {
            let _ = child.kill();
            break true;
        }

        sleep(Duration::from_millis(10));
    };

    let elapsed = start.elapsed();

    let status = child
        .wait()
        .unwrap_or_else(|err| panic!("failed to wait for `fe` with {args:?}: {err}"));

    let stdout = stdout_handle
        .join()
        .unwrap_or_else(|_| panic!("stdout reader thread panicked for `fe` with {args:?}"));
    let stderr = stderr_handle
        .join()
        .unwrap_or_else(|_| panic!("stderr reader thread panicked for `fe` with {args:?}"));

    let combined = format!(
        "{}{}",
        String::from_utf8_lossy(&stdout),
        String::from_utf8_lossy(&stderr)
    );

    let code = status.code().unwrap_or(-1);
    FeCheckRun {
        code,
        combined,
        elapsed,
        timed_out,
    }
}

#[test]
fn valid_generic_type_default_fixtures_pass_check() {
    let fixtures = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../uitest/fixtures/ty_check");
    // The uitest snapshots cover HIR diagnostics; these valid fixtures must
    // also pass the full `fe check` pipeline.
    for fixture in [
        "const_arg_in_param_projection.fe",
        "generic_type_default_environments.fe",
        "inherent_method_projection_target.fe",
    ] {
        let run = run_fe_check(&fixtures.join(fixture));
        assert!(!run.timed_out, "{fixture} timed out: {}", run.combined);
        assert_eq!(run.code, 0, "{fixture}: {}", run.combined);
    }
}

#[test]
fn selected_const_invocation_extents_reduce_before_structural_repacking() {
    let run = run_fe_check(&fixtures_dir().join("selected_const_invocation_extent.fe"));
    assert!(!run.timed_out, "timed out: {}", run.combined);
    assert_eq!(run.code, 0, "{}", run.combined);
}

#[test]
fn const_fn_extents_allow_storing_whole_array_rows() {
    let run = run_fe_check(&fixtures_dir().join("const_fn_nested_array_store.fe"));
    assert!(!run.timed_out, "timed out: {}", run.combined);
    assert_eq!(run.code, 0, "{}", run.combined);
}

#[test]
fn crash_regressions_do_not_panic() {
    assert_fixtures_check_cleanly(&fixtures_dir(), &[]);
}

// `fe check` recovers from syntax errors only when asked to, and recovery is
// where a parser that stops making progress loops without end.
#[test]
fn recovery_mode_crash_regressions_do_not_panic() {
    assert_fixtures_check_cleanly(&fixtures_dir().join("recovery_mode"), &["--recovery-mode"]);
}

fn assert_fixtures_check_cleanly(dir: &Path, extra_args: &[&str]) {
    let mut fixtures: Vec<PathBuf> = fs::read_dir(dir)
        .unwrap_or_else(|err| panic!("failed to read crash regressions dir {dir:?}: {err}"))
        .filter_map(|entry| entry.ok().map(|e| e.path()))
        .filter(|path| is_fe_file(path))
        .collect();
    fixtures.sort();

    assert!(
        !fixtures.is_empty(),
        "no crash regression fixtures found under {dir:?}"
    );

    let mut failures = Vec::new();

    for fixture in fixtures {
        let run = run_fe_check_with(&fixture, extra_args);
        let code = run.code;
        let combined = run.combined;
        let elapsed = run.elapsed;

        if run.timed_out {
            failures.push(format!(
                "`fe check` timed out after {FE_CHECK_TIMEOUT:?} (elapsed {elapsed:?}) on {fixture:?}\n{combined}"
            ));
            continue;
        }

        if code == 101 {
            failures.push(format!(
                "`fe check` panicked on {fixture:?} after {elapsed:?}\n{combined}"
            ));
            continue;
        }

        if combined.contains("panicked at")
            || combined.contains("thread 'main' panicked")
            || combined.contains("stack backtrace:")
        {
            failures.push(format!(
                "`fe check` produced panic output on {fixture:?} after {elapsed:?}\n{combined}"
            ));
            continue;
        }

        if code != 0 && code != 1 {
            failures.push(format!(
                "`fe check` returned unexpected exit code {code} on {fixture:?} after {elapsed:?}\n{combined}"
            ));
        }
    }

    assert!(
        failures.is_empty(),
        "crash regression failures:\n\n{}",
        failures.join("\n\n")
    );
}

#[test]
fn manual_contract_impls_beside_declared_contracts_work_and_diagnose_conflicts() {
    let dir = tempfile::TempDir::new().unwrap();
    let write_fixture = |name: &str, source: &str| {
        let file = dir.path().join(name);
        fs::write(&file, source).unwrap();
        file
    };
    let assert_no_panic = |name: &str, run: &FeCheckRun| {
        assert!(!run.timed_out, "{name} timed out: {}", run.combined);
        assert_ne!(run.code, 101, "{name} panicked: {}", run.combined);
        assert!(
            !run.combined.contains("panicked at") && !run.combined.contains("stack backtrace:"),
            "{name} emitted panic output: {}",
            run.combined
        );
    };

    let manual_cases = [
        (
            "manual_after_declared.fe",
            r#"
use std::evm::Contract

pub contract Declared {}

pub struct Image {}

impl Contract for Image {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}

pub fn both_offsets() -> u256 {
    <Declared as Contract>::init_code_offset() + <Image as Contract>::init_code_offset()
}
"#,
        ),
        (
            "manual_before_declared.fe",
            r#"
use std::evm::Contract

pub struct Image {}

impl Contract for Image {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}

pub contract Declared {}

pub fn both_offsets() -> u256 {
    <Declared as Contract>::init_code_offset() + <Image as Contract>::init_code_offset()
}
"#,
        ),
        (
            "sealed_marker_disjoint.fe",
            r#"
use std::evm::Contract

trait LocalMarker {}

pub struct Image {}
impl LocalMarker for Image {}

impl<T: LocalMarker> Contract for T {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}

pub contract Declared {}
"#,
        ),
    ];

    for (name, source) in manual_cases {
        let path = write_fixture(name, source);
        let run = run_fe_check(&path);
        assert_no_panic(name, &run);
        assert_eq!(run.code, 0, "{name}: {}", run.combined);
    }

    let abi_path = dir.path().join("manual_after_declared.fe");
    let out_dir = dir.path().join("abi_out");
    let build_run = run_fe_cmd(&[
        OsStr::new("build"),
        OsStr::new("--standalone"),
        OsStr::new("--emit"),
        OsStr::new("abi"),
        OsStr::new("--out-dir"),
        out_dir.as_os_str(),
        abi_path.as_os_str(),
    ]);
    assert_no_panic("manual_after_declared abi build", &build_run);
    assert_eq!(
        build_run.code, 0,
        "manual_after_declared abi build: {}",
        build_run.combined
    );

    let conflict_cases = [
        (
            "duplicate_after.fe",
            1,
            r#"
use std::evm::Contract

pub contract Declared {}

impl Contract for Declared {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}
"#,
        ),
        (
            "duplicate_before.fe",
            1,
            r#"
use std::evm::Contract

impl Contract for Declared {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}

pub contract Declared {}
"#,
        ),
        (
            "duplicate_via_alias.fe",
            1,
            r#"
use std::evm::Contract

pub contract Declared {}
type Alias = Declared

impl Contract for Alias {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}
"#,
        ),
        (
            "duplicate_via_submodule.fe",
            1,
            r#"
use std::evm::Contract

mod sub {
    pub contract Declared {}
}

impl Contract for sub::Declared {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}
"#,
        ),
        (
            "sealed_marker_overlap.fe",
            1,
            r#"
use std::evm::Contract

trait LocalMarker {}

impl<T: LocalMarker> Contract for T {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}

pub contract Declared {}
impl LocalMarker for Declared {}
"#,
        ),
        (
            "three_way_conflict.fe",
            2,
            r#"
use std::evm::Contract

pub contract Declared {}
type Alias = Declared

impl Contract for Declared {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}

impl Contract for Alias {
    type InitArgs = ()
    fn init_code_offset() -> u256 { 0 }
    fn init_code_len() -> u256 { 0 }
}
"#,
        ),
    ];

    for (name, expected_conflicts, source) in conflict_cases {
        let path = write_fixture(name, source);
        let run = run_fe_check(&path);
        assert_no_panic(name, &run);
        assert_eq!(run.code, 1, "{name}: {}", run.combined);
        assert_eq!(
            run.combined.matches("[5-0001]").count(),
            expected_conflicts,
            "{name}: {}",
            run.combined
        );
        assert_eq!(
            run.combined.matches("this trait implementation").count(),
            expected_conflicts,
            "{name}: {}",
            run.combined
        );
        assert_eq!(
            run.combined
                .matches("conflicts with the implicit `Contract` implementation for this contract")
                .count(),
            expected_conflicts,
            "{name}: {}",
            run.combined
        );
    }
}
