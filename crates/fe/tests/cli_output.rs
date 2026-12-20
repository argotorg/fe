use dir_test::{Fixture, dir_test};
use serde_json::Value;
use std::{fs, io::IsTerminal, path::Path, process::Command};
#[cfg(all(feature = "cranelift", native_host))]
use std::{
    path::PathBuf,
    thread,
    time::{Duration, Instant},
};
use tempfile::tempdir;
use test_utils::{
    normalize::{normalize_newlines, normalize_path_separators, replace_path_token},
    snap_test,
};

// Helper function to normalize paths in output for portability
fn normalize_output(output: &str) -> String {
    let output = normalize_newlines(output);
    let output = normalize_path_separators(output.as_ref());

    let manifest_dir = env!("CARGO_MANIFEST_DIR");
    let project_root = std::path::Path::new(manifest_dir)
        .parent()
        .expect("parent")
        .parent()
        .expect("parent");

    let normalized = replace_path_token(&output, project_root, "<project>");
    normalize_timing_output(&normalized)
}

fn normalize_timing_output(output: &str) -> String {
    let has_trailing_newline = output.ends_with('\n');
    let mut normalized = output
        .lines()
        .map(normalize_timing_line)
        .collect::<Vec<_>>()
        .join("\n");
    if has_trailing_newline {
        normalized.push('\n');
    }
    normalized
}

fn normalize_timing_line(line: &str) -> String {
    let Some(status_idx) = ["PASS  [", "FAIL  [", "READY [", "ERROR ["]
        .into_iter()
        .filter_map(|marker| line.find(marker))
        .min()
    else {
        return line.to_string();
    };
    let Some(open_rel) = line[status_idx..].find('[') else {
        return line.to_string();
    };
    let open = status_idx + open_rel;
    let Some(close_rel) = line[open..].find(']') else {
        return line.to_string();
    };
    let close = open + close_rel;
    let bracket = &line[open + 1..close];
    let Some(seconds) = bracket.strip_suffix('s') else {
        return line.to_string();
    };
    if seconds.is_empty()
        || !seconds
            .chars()
            .all(|ch| ch.is_ascii_digit() || ch == '.' || ch == ' ')
    {
        return line.to_string();
    }

    let mut normalized = String::new();
    normalized.push_str(&line[..open]);
    normalized.push_str("[<time>]");
    normalized.push_str(&line[close + 1..]);
    normalized
}

// Helper function to run fe check
fn run_fe_check(path: &str) -> (String, i32) {
    run_fe_command("check", path)
}

// Helper function to run fe tree
fn run_fe_tree(path: &str) -> (String, i32) {
    run_fe_command("tree", path)
}

// Helper function to run fe binary with specified subcommand
fn run_fe_command(subcommand: &str, path: &str) -> (String, i32) {
    run_fe_command_with_args(subcommand, path, &[])
}

fn run_fe_command_with_args(subcommand: &str, path: &str, extra: &[&str]) -> (String, i32) {
    let mut args = Vec::with_capacity(2 + extra.len());
    args.push(subcommand);
    args.extend_from_slice(extra);
    args.push(path);
    run_fe_main(&args)
}

// Helper function to run fe binary with specified args
fn run_fe_main(args: &[&str]) -> (String, i32) {
    let out = run_fe_main_impl(args, None, &[]);
    (out.combined(), out.exit_code)
}

fn run_fe_main_in_dir(args: &[&str], cwd: &Path) -> (String, i32) {
    let out = run_fe_main_impl(args, Some(cwd), &[]);
    (out.combined(), out.exit_code)
}

fn run_fe_main_with_stdin(args: &[&str], stdin_data: &str) -> (String, i32) {
    use std::io::Write;
    use std::process::Stdio;

    let mut child = Command::new(fe_binary())
        .args(args)
        .env("NO_COLOR", "1")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap_or_else(|_| panic!("Failed to spawn fe {args:?}"));
    child
        .stdin
        .take()
        .expect("child stdin")
        .write_all(stdin_data.as_bytes())
        .expect("write stdin");
    let output = child.wait_with_output().expect("wait for fe");
    let out = FeOutput {
        stdout: normalize_output(&String::from_utf8_lossy(&output.stdout)),
        stderr: normalize_output(&String::from_utf8_lossy(&output.stderr)),
        exit_code: output.status.code().unwrap_or(-1),
    };
    (out.combined(), out.exit_code)
}

#[test]
fn test_cli_check_color_flag_controls_diagnostic_escape_codes() {
    let temp = tempdir().expect("tempdir");
    let file = temp.path().join("type_error.fe");
    fs::write(&file, "fn f() -> u8 { true }\n").expect("write fixture");
    for (choice, colored) in [("never", false), ("always", true)] {
        let output = Command::new(fe_binary())
            .args(["check", "--color", choice])
            .arg(&file)
            .env("TERM", "xterm-256color")
            .env_remove("NO_COLOR")
            .env_remove("CLICOLOR")
            .env_remove("CLICOLOR_FORCE")
            .output()
            .expect("run fe check");
        assert_eq!(output.status.code(), Some(1));
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("error"), "{stderr}");
        assert_eq!(
            stderr.contains('\x1b'),
            colored,
            "--color {choice}:\n{stderr:?}"
        );
    }
}

#[cfg(feature = "cranelift")]
#[test]
fn test_cli_check_uses_the_backend_target() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("widths.fe");
    fs::write(
        &source,
        "pub fn main() -> i32 {\n    static_assert(core::size_of<*u8>() == 8)\n    0\n}\n",
    )
    .expect("write source");
    let source = source.to_str().expect("UTF-8 source path");
    let (output, exit_code) = run_fe_main(&["check", "--backend", "native", source]);
    assert_eq!(exit_code, 0, "{output}");
    // EVM pointers are words.
    let (output, exit_code) = run_fe_main(&["check", source]);
    assert_ne!(exit_code, 0, "{output}");
    assert!(output.contains("static assertion failed"), "{output}");
}

// A module's `#![cfg(..)]` drops the modules in its directory too.
#[cfg(feature = "cranelift")]
#[test]
fn test_cli_check_module_cfg_drops_submodules() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let pointer_bytes =
        |bytes| format!("pub fn f() {{\n    static_assert(core::size_of<*u8>() == {bytes})\n}}\n");
    for (path, content) in [
        (
            "fe.toml",
            "[ingot]\nname = \"cfg_tree\"\nversion = \"0.1.0\"\n".to_string(),
        ),
        ("src/lib.fe", String::new()),
        (
            "src/native.fe",
            "#![cfg(target = \"native\")]\n".to_string(),
        ),
        ("src/native/word.fe", pointer_bytes(8)),
        ("src/native/word/inner.fe", pointer_bytes(8)),
        ("src/evm.fe", "#![cfg(target = \"evm\")]\n".to_string()),
        ("src/evm/word.fe", pointer_bytes(32)),
    ] {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).expect("create dir");
        fs::write(path, content).expect("write fixture");
    }
    let root = root.to_str().expect("UTF-8 ingot path");
    for args in [
        &["check", root][..],
        &["check", "--backend", "native", root],
    ] {
        let (output, exit_code) = run_fe_main(args);
        assert_eq!(exit_code, 0, "{args:?}:\n{output}");
    }
}

#[cfg(all(feature = "cranelift", feature = "wasm"))]
#[test]
fn test_cli_check_usize_literals_fit_the_backend_target() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("literals.fe");
    fs::write(
        &source,
        "pub fn beyond_32_bits() -> usize {\n    0x100000000\n}\n\npub fn beyond_64_bits() -> isize {\n    0x8000000000000000\n}\n\npub fn length(_ a: [u8; 0x100000001 - 1]) {}\n",
    )
    .expect("write source");
    let source = source.to_str().expect("UTF-8 source path");
    let (output, exit_code) = run_fe_main(&["check", source]);
    assert_eq!(exit_code, 0, "{output}");
    let (output, exit_code) = run_fe_main(&["check", "--backend", "native", source]);
    assert_ne!(exit_code, 0, "{output}");
    assert!(
        output.contains("`9223372036854775808` is not representable in `isize`")
            && !output.contains("`4294967296`")
            && !output.contains("`4294967297`"),
        "{output}"
    );
    let (output, exit_code) = run_fe_main(&["check", "--backend", "wasm", source]);
    assert_ne!(exit_code, 0, "{output}");
    assert!(
        output.contains("`4294967296` is not representable in `usize`")
            && output.contains("`4294967297` is not representable in `usize`"),
        "{output}"
    );
}

#[test]
fn test_cli_check_invalid_named_const_used_in_type_position_reports_error_instead_of_panicking() {
    let temp = tempdir().expect("tempdir");
    let file = temp.path().join("invalid_const_ty_use.fe");
    fs::write(
        &file,
        r#"
const N: usize = nope()

fn f() {
    let _x: [u8; N] = [0; 1]
}
"#,
    )
    .expect("write fixture");

    let (output, exit_code) = run_fe_check(file.to_str().expect("fixture path utf8"));
    assert_eq!(exit_code, 1, "expected check failure:\n{output}");
    assert!(
        output.contains("undefined variable `nope`"),
        "expected undefined variable diagnostic instead of panic:\n{output}"
    );
    assert!(
        !output.contains("semantic lowering missing for call-like expression"),
        "unexpected semantic lowering panic:\n{output}"
    );
}

#[test]
fn test_cli_check_ingot_nested_in_its_dependency() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write = |path: &str, text: &str| {
        let path = root.join(path);
        fs::create_dir_all(path.parent().expect("parent")).expect("create dirs");
        fs::write(path, text).expect("write fixture");
    };
    write(
        "parent/fe.toml",
        "[ingot]\nname = \"parent\"\nversion = \"0.1.0\"\n",
    );
    write(
        "parent/src/lib.fe",
        "pub use inner::answer\npub fn direct() -> u8 { 1 }\n",
    );
    write("parent/src/inner.fe", "pub fn answer() -> u8 { 42 }\n");
    let uses =
        "pub fn main() -> u8 { parent::answer() + parent::inner::answer() + parent::direct() }\n";
    // An ingot inside the directory tree of the ingot it depends on, as a
    // tool or example of a library would be.
    write(
        "parent/tools/child/fe.toml",
        "[ingot]\nname = \"child\"\nversion = \"0.1.0\"\n\n[dependencies]\nparent = { path = \"../..\" }\n",
    );
    write("parent/tools/child/src/lib.fe", uses);
    write(
        "sibling/fe.toml",
        "[ingot]\nname = \"sibling\"\nversion = \"0.1.0\"\n\n[dependencies]\nparent = { path = \"../parent\" }\n",
    );
    write("sibling/src/lib.fe", uses);
    // The same layout as members of a workspace.
    write(
        "workspace/fe.toml",
        "[workspace]\nname = \"nested\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"lib\", name = \"parent\" },\n  { path = \"lib/tools/child\", name = \"child\" },\n]\n",
    );
    write(
        "workspace/lib/fe.toml",
        "[ingot]\nname = \"parent\"\nversion = \"0.1.0\"\n",
    );
    write(
        "workspace/lib/src/lib.fe",
        "pub use inner::answer\npub fn direct() -> u8 { 1 }\n",
    );
    write(
        "workspace/lib/src/inner.fe",
        "pub fn answer() -> u8 { 42 }\n",
    );
    write(
        "workspace/lib/tools/child/fe.toml",
        "[ingot]\nname = \"child\"\nversion = \"0.1.0\"\n\n[dependencies]\nparent = true\n",
    );
    write("workspace/lib/tools/child/src/lib.fe", uses);

    for target in ["parent/tools/child", "sibling", "parent", "workspace"] {
        let path = root.join(target);
        let (output, exit_code) = run_fe_check(path.to_str().expect("fixture path utf8"));
        assert_eq!(exit_code, 0, "`fe check {target}` failed:\n{output}");
    }
}

// A dependency whose ABI codecs pass type checking and move a value twice:
// `Arg`'s decoding and `Ret`'s encoding, which only a contract's ABI
// boundary runs.
const DEP_CODECS_MOVE_TWICE: &str = "use core::abi::{AbiDecoder, AbiFrame, AbiSize, ByteInput, Decode, Encode}\nuse std::abi::Sol\npub struct Token { id: u256 }\nfn take(_ token: own Token) {}\n\npub struct Arg {}\nimpl AbiSize for Arg {\n    const HEAD_SIZE: u256 = 32\n    const IS_DYNAMIC: bool = false\n}\nimpl Decode<Sol> for Arg {\n    fn decode_payload<D: AbiDecoder<Sol>, I: ByteInput>(_ d: mut D, _ input: I) -> Self {\n        let token = Token { id: 1 }\n        take(token)\n        take(token)\n        Arg {}\n    }\n}\nimpl Encode<Sol> for Arg {\n    fn encode(self, _ out: AbiFrame) {\n        out.store_word(at: 0, value: 1)\n    }\n}\n\npub struct Ret { pub value: u256 }\nimpl AbiSize for Ret {\n    const HEAD_SIZE: u256 = 32\n    const IS_DYNAMIC: bool = false\n}\nimpl Decode<Sol> for Ret {\n    fn decode_payload<D: AbiDecoder<Sol>, I: ByteInput>(_ d: mut D, _ input: I) -> Self {\n        Ret { value: 0 }\n    }\n}\nimpl Encode<Sol> for Ret {\n    fn encode(self, _ out: AbiFrame) {\n        let token = Token { id: 1 }\n        take(token)\n        take(token)\n        out.store_word(at: 0, value: 1)\n    }\n}\n";

/// A contract whose recv arm returns the dependency's `Ret`, and a test that
/// deploys it.
const ROOT_RETURNS_DEP_RET: &str = "use std::evm::{Create, Evm}\n\nmsg ProbeMsg {\n    #[selector = 0x01]\n    Get {} -> dep::Ret,\n}\n\npub contract Probed {\n    recv ProbeMsg {\n        Get {} -> dep::Ret {\n            dep::Ret { value: 1 }\n        }\n    }\n}\n\n#[test]\nfn deploys() uses (evm: mut Evm) {\n    let _ = evm.create2<Probed>(value: Wei::zero(), args: (), salt: 0)\n}\n";

/// Writes the dependency `dep` with `DEP_CODECS_MOVE_TWICE` and an ingot
/// `root` with `root` as its source, and returns the root's directory.
fn write_ingots_with_dep_codecs(dir: &Path, root: &str) -> String {
    let write = |path: &str, text: &str| {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().expect("parent")).expect("create dirs");
        fs::write(path, text).expect("write fixture");
    };
    write(
        "dep/fe.toml",
        "[ingot]\nname = \"dep\"\nversion = \"1.0.0\"\n",
    );
    write("dep/src/lib.fe", DEP_CODECS_MOVE_TWICE);
    write(
        "root/fe.toml",
        "[ingot]\nname = \"root\"\nversion = \"1.0.0\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
    );
    write("root/src/lib.fe", root);
    dir.join("root")
        .to_str()
        .expect("root path utf8")
        .to_string()
}

/// Asserts that `output` reports the dependency body's error by its function
/// and location, under its dependency.
fn assert_dep_body_error(output: &str, error: &str, location: &str) {
    assert!(
        output.contains("Dependency: dep (version: 1.0.0)"),
        "{output}"
    );
    assert!(output.contains(error), "{output}");
    assert!(output.contains(location), "{output}");
    assert!(!output.contains("MIR lowering failed"), "{output}");
}

#[test]
fn test_cli_build_reports_dependency_codec_error() {
    for (root, error, location) in [
        (
            "pub contract Probed {\n    init(arg: dep::Arg) {}\n}\n",
            "move conflict in `fn decode_payload`",
            "src/lib.fe:15:14",
        ),
        (
            ROOT_RETURNS_DEP_RET,
            "move conflict in `fn encode`",
            "src/lib.fe:39:14",
        ),
    ] {
        let temp = tempdir().expect("tempdir");
        let root = write_ingots_with_dep_codecs(temp.path(), root);
        let (output, exit_code) = run_fe_check(&root);
        assert_ne!(exit_code, 0, "{output}");
        assert_dep_body_error(&output, error, location);
        let out_dir = temp.path().join("out");
        let (output, exit_code) = run_fe_main(&[
            "build",
            "--out-dir",
            out_dir.to_str().expect("out dir utf8"),
            &root,
        ]);
        assert_ne!(exit_code, 0, "{output}");
        assert_dep_body_error(&output, error, location);
    }
}

#[test]
fn test_cli_test_reports_dependency_codec_error() {
    let temp = tempdir().expect("tempdir");
    let root = write_ingots_with_dep_codecs(temp.path(), ROOT_RETURNS_DEP_RET);
    let (output, exit_code) = run_fe_command("test", &root);
    assert_ne!(exit_code, 0, "{output}");
    assert_dep_body_error(&output, "move conflict in `fn encode`", "src/lib.fe:39:14");
}

#[test]
fn test_cli_check_assoc_item_ignores_traits_of_dependencies_not_in_scope() {
    // A dependency implements its own trait with an associated const of the
    // same name for `String<N>`. Without importing it, `Self::SIZE` in the
    // root ingot's impl must not become ambiguous.
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("app/src")).unwrap();
    fs::create_dir_all(root.join("dep/src")).unwrap();
    fs::write(
        root.join("fe.toml"),
        "[workspace]\nname = \"scope\"\nversion = \"0.1.0\"\nmembers = [{ path = \"app\", name = \"app\" }, { path = \"dep\", name = \"dep\" }]\n",
    )
    .unwrap();
    fs::write(
        root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = true\n",
    )
    .unwrap();
    fs::write(
        root.join("dep/fe.toml"),
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let trait_src = |name: &str| {
        format!(
            "pub trait {name} {{\n    const SIZE: usize\n    fn bytes(self) -> [u8; Self::SIZE]\n}}\n\
             impl<const LEN: usize> {name} for String<LEN> {{\n    const SIZE: usize = LEN\n    \
             fn bytes(self) -> [u8; Self::SIZE] {{ self.as_bytes().to_array() }}\n}}\n"
        )
    };
    fs::write(root.join("dep/src/lib.fe"), trait_src("Key")).unwrap();
    fs::write(
        root.join("app/src/lib.fe"),
        format!(
            "{}pub fn first() -> u8 {{ dep::Key::bytes(\"ab\")[0] }}\n",
            trait_src("Literal")
        ),
    )
    .unwrap();

    let (output, exit_code) = run_fe_check(root.to_str().expect("utf8 path"));
    assert_eq!(exit_code, 0, "expected a clean check:\n{output}");
}

#[test]
fn test_cli_check_workspace_checks_each_member_whole() {
    // `app` reaches only `dep::once`, so its check does not analyze
    // `dep::twice`: `dep`'s own check, as a member, must. A type error in
    // `dep`, which `app`'s check reports as its dependency's, is reported
    // once.
    let moves_twice = "pub struct Token { id: u256 }\nfn take(_ token: own Token) {}\npub fn twice() {\n    let token = Token { id: 1 }\n    take(token)\n    take(token)\n}\npub fn once() {\n    take(Token { id: 1 })\n}\n";
    // Members check in path order: `adep` before `app`, `dep` after.
    for (dep, error, dep_dir) in [
        (
            moves_twice.to_string(),
            "move conflict in `fn twice`",
            "dep",
        ),
        (
            moves_twice.to_string(),
            "move conflict in `fn twice`",
            "adep",
        ),
        (
            format!("{moves_twice}fn broken() -> u256 {{ dep_missing }}\n"),
            "undefined variable `dep_missing`",
            "dep",
        ),
        (
            format!("{moves_twice}fn broken() -> u256 {{ dep_missing }}\n"),
            "undefined variable `dep_missing`",
            "adep",
        ),
    ] {
        let temp = tempdir().expect("tempdir");
        let write = |path: &str, text: &str| {
            let path = temp.path().join(path);
            fs::create_dir_all(path.parent().expect("parent")).expect("create dirs");
            fs::write(path, text).expect("write fixture");
        };
        write(
            "fe.toml",
            &format!(
                "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [{{ path = \"app\", name = \"app\" }}, {{ path = \"{dep_dir}\", name = \"dep\" }}]\n"
            ),
        );
        write(
            "app/fe.toml",
            &format!(
                "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = {{ path = \"../{dep_dir}\" }}\n"
            ),
        );
        write("app/src/lib.fe", "pub fn root() { dep::once() }\n");
        write(
            &format!("{dep_dir}/fe.toml"),
            "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
        );
        write(&format!("{dep_dir}/src/lib.fe"), &dep);
        let (output, exit_code) = run_fe_check(temp.path().to_str().expect("utf8 path"));
        assert_eq!(exit_code, 1, "{output}");
        assert_eq!(output.matches(error).count(), 1, "{output}");
    }
}

#[test]
fn test_cli_check_workspace_emits_warning_only_member_diagnostics_in_either_order() {
    let warning_dep = "pub struct Cell { pub word: u256 }\nimpl Cell {\n    pub fn get_mut(mut self) -> mut u256 {\n        mut self.word\n    }\n}\npub fn var_of_mut(_ cell: mut Cell) {\n    var w = cell.get_mut()\n    w += 1\n}\n";
    for dep_dir in ["dep", "adep"] {
        let temp = tempdir().expect("tempdir");
        let write = |path: &str, text: &str| {
            let path = temp.path().join(path);
            fs::create_dir_all(path.parent().expect("parent")).expect("create dirs");
            fs::write(path, text).expect("write fixture");
        };
        write(
            "fe.toml",
            &format!(
                "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [{{ path = \"app\", name = \"app\" }}, {{ path = \"{dep_dir}\", name = \"dep\" }}]\n"
            ),
        );
        write(
            "app/fe.toml",
            &format!(
                "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = {{ path = \"../{dep_dir}\" }}\n"
            ),
        );
        write(
            "app/src/lib.fe",
            "pub fn root(_ c: mut dep::Cell) { dep::var_of_mut(mut c) }\n",
        );
        write(
            &format!("{dep_dir}/fe.toml"),
            "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
        );
        write(&format!("{dep_dir}/src/lib.fe"), warning_dep);
        let (output, exit_code) = run_fe_check(temp.path().to_str().expect("utf8 path"));
        assert_eq!(
            exit_code, 0,
            "expected warning-only workspace to pass ({dep_dir}):\n{output}"
        );
        assert_eq!(
            output.matches("warning[8-0121]").count(),
            1,
            "expected dep's warning once ({dep_dir}):\n{output}"
        );
    }
}

#[test]
fn test_cli_check_unresolved_record_init_path_reports_error_instead_of_panicking() {
    let temp = tempdir().expect("tempdir");
    let file = temp.path().join("unresolved_record_init_path.fe");
    fs::write(
        &file,
        r#"
fn trigger() {
    let s = missing::S {}
}
"#,
    )
    .expect("write fixture");

    let (output, exit_code) = run_fe_check(file.to_str().expect("fixture path utf8"));
    assert_eq!(exit_code, 1, "expected check failure:\n{output}");
    assert!(
        output.contains("`missing` is not found"),
        "expected unresolved path diagnostic instead of panic:\n{output}"
    );
    assert!(
        !output.contains("record init lowering missing"),
        "unexpected semantic lowering panic:\n{output}"
    );
}

#[test]
fn test_cli_build_generic_oversized_size_reports_error_instead_of_panicking() {
    let temp = tempdir().expect("tempdir");
    let file = temp.path().join("generic_oversized_size.fe");
    fs::write(
        &file,
        r#"
fn type_size<T>() -> usize {
    core::size_of<T>()
}

fn trigger() -> usize {
    type_size<[[u256; 0x80000000]; 0x80000000]>()
}
"#,
    )
    .expect("write fixture");

    let (output, exit_code) = run_fe_command("build", file.to_str().expect("fixture path utf8"));
    assert_eq!(exit_code, 1, "expected build failure:\n{output}");
    assert!(
        output.contains("exceeds the supported 64-bit raw-memory layout size"),
        "expected oversized type error instead of panic:\n{output}"
    );
    assert!(
        !output.contains("panicked at"),
        "unexpected panic:\n{output}"
    );
}

#[test]
fn test_cli_wide_enum_size_uses_widened_tag() {
    let temp = tempdir().expect("tempdir");
    let file = temp.path().join("wide_enum_size.fe");
    let variants = (0..257)
        .map(|index| format!("    V{index},\n"))
        .collect::<String>();
    fs::write(
        &file,
        format!(
            r#"
enum Wide {{
{variants}}}

#[test]
fn test_wide_enum_size() {{
    assert(core::size_of<Wide>() == 2)
}}
"#
        ),
    )
    .expect("write fixture");

    let (output, exit_code) = run_fe_command("test", file.to_str().expect("fixture path utf8"));
    assert_eq!(
        exit_code, 0,
        "expected wide enum size test to pass:\n{output}"
    );
}

struct FeOutput {
    stdout: String,
    stderr: String,
    exit_code: i32,
}

impl FeOutput {
    /// Combined display format used by snapshot tests.
    fn combined(&self) -> String {
        let mut out = String::new();
        if !self.stdout.is_empty() {
            out.push_str("=== STDOUT ===\n");
            out.push_str(&self.stdout);
        }
        if !self.stderr.is_empty() {
            if !out.is_empty() {
                out.push('\n');
            }
            out.push_str("=== STDERR ===\n");
            out.push_str(&self.stderr);
        }
        out.push_str(&format!("\n=== EXIT CODE: {} ===", self.exit_code));
        normalize_output(&out)
    }
}

fn fe_binary() -> &'static str {
    env!("CARGO_BIN_EXE_fe")
}

fn run_fe_main_impl(args: &[&str], cwd: Option<&Path>, extra_env: &[(&str, &str)]) -> FeOutput {
    let mut cmd = Command::new(fe_binary());
    cmd.args(args)
        .env("NO_COLOR", "1")
        .env_remove("FE_BORROWCK_PROFILE")
        .env_remove("FE_BORROWCK_SUBGRAPHS");
    for (key, value) in extra_env {
        cmd.env(key, value);
    }
    if let Some(dir) = cwd {
        cmd.current_dir(dir);
    }
    let output = cmd
        .output()
        .unwrap_or_else(|_| panic!("Failed to run fe {args:?}"));

    FeOutput {
        stdout: normalize_output(&String::from_utf8_lossy(&output.stdout)),
        stderr: normalize_output(&String::from_utf8_lossy(&output.stderr)),
        exit_code: output.status.code().unwrap_or(-1),
    }
}

fn fe_test_runner_fixture_dir(name: &str) -> std::path::PathBuf {
    std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test_runner")
        .join(name)
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/cli_output/build",
    glob: "*.fe",
)]
fn test_cli_build_contract_not_found(fixture: Fixture<&str>) {
    let fixture_path = std::path::Path::new(fixture.path());
    let fixture_name = fixture_path
        .file_stem()
        .expect("fixture should have stem")
        .to_str()
        .expect("fixture stem should be utf8");
    let snapshot_path = fixture_path
        .parent()
        .expect("fixture should have parent")
        .join(format!("{fixture_name}_build_contract_not_found.case"));
    let (output, exit_code) = run_fe_main(&["build", "--contract", "DoesNotExist", fixture.path()]);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_build_sonatina_ir_respects_contract_filter() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/build/multi_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "ir",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let ir_path = out_dir.join("multi_contract.sona");
    let ir = fs::read_to_string(&ir_path).expect("read Sonatina IR");
    assert!(ir.contains("object @Foo"), "expected Foo object:\n{ir}");
    assert!(
        !ir.contains("object @Bar"),
        "contract filter should exclude Bar object:\n{ir}"
    );
}

#[test]
fn test_cli_build_nested_storage_map_effect_forwarding() {
    let temp = tempdir().expect("tempdir");
    let fixture = temp.path().join("nested_storage_map_effect_forwarding.fe");
    fs::write(
        &fixture,
        r#"
use std::evm::StorageMap

msg Msg {
    #[selector = 1]
    Check { key: u256, next: u256, initialized: bool },
}

fn is_set(_ key: u256) -> bool
    uses (map: StorageMap<u256, u256>)
{
    map.get(key: key) != 0
}

fn nested(_ key: u256) -> bool
    uses (map: StorageMap<u256, u256>)
{
    is_set(key)
}

struct Store {
    map: StorageMap<u256, u256>,
}

pub contract Test {
    mut store: Store

    recv Msg {
        Check { key, next, initialized } uses (store) {
            var cursor = key
            while cursor > next {
                assert!(!with (store.map) {
                    nested(cursor)
                })
                cursor = cursor - 1
            }
            assert!(with (store.map) {
                nested(next)
            } == initialized)
        }
    }
}
"#,
    )
    .expect("write fixture");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let fixture_str = fixture.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--standalone",
        "--emit",
        "bytecode",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_str.as_str(),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");
}

#[test]
fn test_cli_build_emit_abi_writes_json_artifact() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Foo.abi.json");
    assert!(abi_path.is_file(), "missing ABI artifact:\n{output}");
    assert!(
        !out_dir.join("Foo.bin").exists(),
        "unexpected deploy artifact"
    );
    assert!(
        !out_dir.join("Foo.runtime.bin").exists(),
        "unexpected runtime artifact"
    );

    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");
    let function = abi
        .as_array()
        .expect("abi array")
        .iter()
        .find(|entry| entry["type"] == "function")
        .expect("function entry");

    assert!(
        output.contains("Foo.abi.json"),
        "unexpected output:\n{output}"
    );
    assert_eq!(function["name"], "ping");
    assert_eq!(function["inputs"][0]["name"], "value");
    assert_eq!(function["inputs"][0]["type"], "uint256");
    assert_eq!(function["outputs"][0]["type"], "uint256");
}

#[test]
fn test_cli_build_emit_sizes_accounts_for_every_code_byte() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let build = |name: &str, emit: &str| {
        let out_dir = temp.path().join(name);
        let out_dir_str = out_dir.to_string_lossy().to_string();
        let (output, exit_code) = run_fe_main(&[
            "build",
            "--emit",
            emit,
            "--out-dir",
            out_dir_str.as_str(),
            fixture_path_str,
        ]);
        assert_eq!(exit_code, 0, "fe build failed:\n{output}");
        (out_dir, output)
    };
    let (sized, output) = build("sized", "runtime-bytecode,sizes");
    let (plain, _) = build("plain", "runtime-bytecode");

    let runtime = fs::read_to_string(sized.join("Foo.runtime.bin")).expect("read runtime");
    assert_eq!(
        runtime,
        fs::read_to_string(plain.join("Foo.runtime.bin")).expect("read runtime"),
        "emitting sizes changed the runtime bytecode"
    );
    assert!(
        !sized.join("Foo.bin").exists(),
        "unexpected deploy artifact"
    );
    assert!(
        output.contains("Foo.sizes.txt"),
        "unexpected output:\n{output}"
    );

    // Each section header gives the section's bytes and code bytes; the
    // function lines below it add up to the code bytes.
    let report = fs::read_to_string(sized.join("Foo.sizes.txt")).expect("read sizes");
    let mut sections: Vec<(&str, usize, usize, usize)> = Vec::new();
    let mut functions = Vec::new();
    for line in report.lines() {
        if let Some((section, rest)) = line.split_once(": ") {
            let numbers: Vec<usize> = rest
                .split(|c: char| !c.is_ascii_digit())
                .filter(|word| !word.is_empty())
                .map(|word| word.parse().expect("byte count"))
                .collect();
            sections.push((section, numbers[0], numbers[1], 0));
        } else {
            let (bytes, name) = line.trim_start().split_once(' ').expect("function line");
            sections.last_mut().expect("section header").3 +=
                bytes.parse::<usize>().expect("function bytes");
            functions.push(name);
        }
    }
    let names: Vec<_> = sections.iter().map(|section| section.0).collect();
    assert_eq!(
        names,
        ["runtime", "creation"],
        "unexpected report:\n{report}"
    );
    assert_eq!(sections[0].1, runtime.trim().len() / 2, "report:\n{report}");
    for (section, _, code, function_bytes) in &sections {
        assert_eq!(code, function_bytes, "{section} code bytes:\n{report}");
    }
    assert!(
        functions.contains(&"contract_runtime_root_Foo"),
        "missing runtime root:\n{report}"
    );
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_build_native_executable_uses_main_return_as_exit_code() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("native_exit.fe");
    fs::write(&source, "pub fn main() -> i32 { 42 }\n").expect("write native source");
    let out_dir = temp.path().join("out");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--backend",
        "native",
        "--emit",
        "ir,executable",
        "--out-dir",
        out_dir.to_str().expect("UTF-8 output path"),
        source.to_str().expect("UTF-8 source path"),
    ]);
    assert_eq!(exit_code, 0, "fe native build failed:\n{output}");

    let executable = out_dir.join("native_exit");
    assert!(executable.is_file(), "missing native executable:\n{output}");
    assert!(
        out_dir.join("native_exit.native.sona").is_file(),
        "missing native IR:\n{output}"
    );
    let status = Command::new(&executable)
        .status()
        .expect("run native executable");
    assert_eq!(status.code(), Some(42));
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_build_native_executes_representative_programs_at_o0_and_o1() {
    let fixture_dir =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/cli_output/native");
    for name in [
        "arithmetic",
        "control_flow",
        "aggregates",
        "wide_integer",
        "generic_reachability",
        "entry_name_collision",
    ] {
        let source = fs::read_to_string(fixture_dir.join(format!("{name}.fe")))
            .expect("read native fixture");
        for level in ["0", "1"] {
            assert_eq!(
                native_exit_code(&source, level),
                Some(0),
                "native program {name} failed at O{level}"
            );
        }
    }
}

#[cfg(all(feature = "cranelift", native_host))]
fn native_exit_code(source: &str, level: &str) -> Option<i32> {
    let temp = tempdir().expect("tempdir");
    let executable = build_native_program(source, level, temp.path());
    native_program_exit_code(&executable, &[], level)
}

#[cfg(all(feature = "cranelift", native_host))]
fn build_native_program(source: &str, level: &str, temp: &Path) -> PathBuf {
    let source_path = temp.join("program.fe");
    fs::write(&source_path, source).expect("write native source");
    let out_dir = temp.join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--backend",
        "native",
        "-O",
        level,
        "--out-dir",
        out_dir.to_str().expect("UTF-8 output path"),
        source_path.to_str().expect("UTF-8 source path"),
    ]);
    assert_eq!(
        exit_code, 0,
        "fe native build failed at O{level}:\n{output}"
    );
    out_dir.join("program")
}

#[cfg(all(feature = "cranelift", native_host))]
fn native_program_exit_code(executable: &Path, args: &[&str], level: &str) -> Option<i32> {
    test_utils::skip_crash_reports();
    let mut child = Command::new(executable)
        .args(args)
        .spawn()
        .expect("run native executable");
    let deadline = Instant::now() + Duration::from_secs(10);
    loop {
        if let Some(status) = child.try_wait().expect("poll native executable") {
            return status.code();
        }
        if Instant::now() >= deadline {
            child.kill().expect("kill timed out native executable");
            child.wait().expect("reap native executable");
            panic!("native program {args:?} did not finish within 10 seconds at O{level}");
        }
        thread::sleep(Duration::from_millis(10));
    }
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_native_trait_provider_repeated_calls_retain_state() {
    for copy_impl in ["impl Copy for Counter {}", ""] {
        let source = format!(
            r#"
trait Tick {{ fn next(mut self) -> i32 }}
struct Counter {{ value: i32 }}
{copy_impl}
impl Tick for Counter {{
    fn next(mut self) -> i32 {{
        self.value += 1
        self.value
    }}
}}
fn counter() -> Counter {{ Counter {{ value: 0 }} }}
fn next() -> i32 uses (tick: mut Tick) {{ tick.next() }}
pub fn main() -> i32 {{
    with (Tick = counter()) {{ next() + next() }}
}}
"#
        );
        for level in ["0", "2"] {
            assert_eq!(
                native_exit_code(&source, level),
                Some(3),
                "{copy_impl}, O{level}"
            );
        }
    }
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_native_trait_provider_source_capture() {
    let source = include_str!("fixtures/fe_test/trait_provider_identity.fe");
    for level in ["0", "2"] {
        assert_eq!(native_exit_code(source, level), Some(42), "O{level}");
    }
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_build_native_unchecked_div_rem_integer_widths() {
    for bits in [8, 16, 32, 64, 128, 256] {
        let sign_bit = bits - 1;
        let source = format!(
            r#"
#[arithmetic(unchecked)]
fn signed(value: i{bits}, divisor: i{bits}, quotient: i{bits}, remainder: i{bits}) -> bool {{
    value / divisor == quotient && value % divisor == remainder
}}

#[arithmetic(unchecked)]
fn unsigned(value: u{bits}, divisor: u{bits}, quotient: u{bits}, remainder: u{bits}) -> bool {{
    value / divisor == quotient && value % divisor == remainder
}}

fn checked_rem(value: i{bits}, divisor: i{bits}) -> i{bits} {{
    value % divisor
}}

pub fn main() -> i32 {{
    let min: i{bits} = 1 << {sign_bit}
    if !signed(value: min, divisor: -1, quotient: min, remainder: 0) {{ return 1 }}
    if !signed(value: -17, divisor: 5, quotient: -3, remainder: -2) {{ return 2 }}
    if !signed(value: 17, divisor: -5, quotient: -3, remainder: 2) {{ return 3 }}
    if !unsigned(value: 17, divisor: 5, quotient: 3, remainder: 2) {{ return 4 }}
    if checked_rem(value: min, divisor: -1) != 0 {{ return 5 }}
    0
}}
"#
        );
        for level in ["0", "1"] {
            assert_eq!(
                native_exit_code(&source, level),
                Some(0),
                "unchecked {bits}-bit division/remainder failed at O{level}"
            );
        }
    }
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_build_native_arithmetic_traps() {
    let mut cases = Vec::new();
    for bits in [8, 128, 256] {
        let sign_bit = bits - 1;
        let min = format!("1 << {sign_bit}");
        for (mode, prefix, op, value, rhs) in [
            ("checked", "u", "/", "17", "0"),
            ("checked", "u", "%", "17", "0"),
            ("checked", "i", "/", "-17", "0"),
            ("checked", "i", "%", "-17", "0"),
            ("checked", "i", "/", min.as_str(), "-1"),
            ("unchecked", "u", "/", "17", "0"),
            ("unchecked", "u", "%", "17", "0"),
            ("unchecked", "i", "/", "-17", "0"),
            ("unchecked", "i", "%", "-17", "0"),
        ] {
            cases.push((
                mode,
                format!("{prefix}{bits}"),
                op,
                value.to_owned(),
                rhs.to_owned(),
            ));
        }
        for (prefix, base, exponent) in [("u", 2, bits), ("i", 2, sign_bit), ("i", 3, -1)] {
            cases.push((
                "checked",
                format!("{prefix}{bits}"),
                "**",
                base.to_string(),
                exponent.to_string(),
            ));
        }
    }
    assert_eq!(cases.len(), 36);

    let mut source = String::from("use std::env::Args\n");
    for (index, (mode, ty, op, _, _)) in cases.iter().enumerate() {
        source.push_str(&format!(
            "#[arithmetic({mode})]\nfn calculate_{index}(value: {ty}, rhs: {ty}) -> {ty} {{ value {op} rhs }}\n"
        ));
    }
    source.push_str(
        r#"
pub fn main() -> i32 uses (args: Args) {
    if args.count() != 2 { return 97 }
    let arg = args.get(1)
    if arg.len() != 1 { return 97 }
    let selector = arg.span()[0]
"#,
    );
    let selectors: Vec<_> = cases
        .iter()
        .enumerate()
        .map(|(index, (_, _, _, value, rhs))| {
            let selector = b'A' + u8::try_from(index).expect("case selector fits u8");
            source.push_str(&format!(
                "    if selector == {selector} {{ if calculate_{index}(value: {value}, rhs: {rhs}) == 0 {{ return 0 }} else {{ return 1 }} }}\n"
            ));
            char::from(selector).to_string()
        })
        .collect();
    source.push_str("    if selector == 48 { 0 } else { 97 }\n}\n");

    // Each exceptional input still runs in a separate process, sharing one
    // compiled executable per optimization level instead of rebuilding it.
    for level in ["0", "1"] {
        let temp = tempdir().expect("tempdir");
        let executable = build_native_program(&source, level, temp.path());
        for (args, expected) in [
            (&[][..], 97),
            (&["0"][..], 0),
            (&["1"][..], 97),
            (&[""][..], 97),
        ] {
            assert_eq!(
                native_program_exit_code(&executable, args, level),
                Some(expected),
                "native arithmetic selector control {args:?} failed at O{level}"
            );
        }
        for ((mode, ty, op, value, rhs), selector) in cases.iter().zip(&selectors) {
            assert_eq!(
                native_program_exit_code(&executable, &[selector], level),
                None,
                "{mode} {ty} {value} {op} {rhs} did not trap at O{level}"
            );
        }
    }
}

fn power_edge_source(bits: u16) -> String {
    let sign_bit = bits - 1;
    let signed_exp_bit = bits - 2;
    format!(
        r#"
fn checked_unsigned(base: u{bits}, exponent: u{bits}) -> u{bits} {{ base ** exponent }}
fn checked_signed(base: i{bits}, exponent: i{bits}) -> i{bits} {{ base ** exponent }}
#[arithmetic(unchecked)]
fn wrapping_unsigned(base: u{bits}, exponent: u{bits}) -> u{bits} {{ base ** exponent }}
#[arithmetic(unchecked)]
fn wrapping_signed(base: i{bits}, exponent: i{bits}) -> i{bits} {{ base ** exponent }}

fn verify() -> bool {{
    let min: i{bits} = 1 << {sign_bit}
    let large: u{bits} = 1 << {sign_bit}
    let signed_large: i{bits} = 1 << {signed_exp_bit}
    if checked_unsigned(base: 0, exponent: 0) != 1 {{ return false }}
    if checked_unsigned(base: 200, exponent: 1) != 200 {{ return false }}
    if checked_unsigned(base: 1, exponent: large) != 1 {{ return false }}
    if checked_unsigned(base: 0, exponent: large) != 0 {{ return false }}
    if checked_signed(base: min, exponent: 0) != 1 {{ return false }}
    if checked_signed(base: min, exponent: 1) != min {{ return false }}
    if checked_signed(base: -2, exponent: {sign_bit}) != min {{ return false }}
    if checked_signed(base: -1, exponent: signed_large) != 1 {{ return false }}
    if checked_signed(base: -1, exponent: signed_large + 1) != -1 {{ return false }}
    if wrapping_unsigned(base: 2, exponent: {bits}) != 0 {{ return false }}
    if wrapping_unsigned(base: 3, exponent: 5) != 243 {{ return false }}
    if wrapping_signed(base: -1, exponent: -1) != -1 {{ return false }}
    if wrapping_signed(base: -1, exponent: -2) != 1 {{ return false }}
    if wrapping_signed(base: 2, exponent: -1) != 0 {{ return false }}
    true
}}

#[test]
fn power_edges() {{ assert!(verify()) }}

pub fn main() -> i32 {{ if verify() {{ 0 }} else {{ 1 }} }}
"#
    )
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_build_native_power_edges() {
    for bits in [8, 128, 256] {
        let source = power_edge_source(bits);
        for level in ["0", "1"] {
            assert_eq!(
                native_exit_code(&source, level),
                Some(0),
                "{bits}-bit power edge case failed at O{level}"
            );
        }
    }
}

#[test]
fn test_cli_evm_power_edges() {
    let temp = tempdir().expect("tempdir");
    for bits in [8, 128, 256] {
        let path = temp.path().join(format!("power_{bits}.fe"));
        fs::write(&path, power_edge_source(bits)).expect("write power edge cases");
        for level in ["0", "1"] {
            let (output, exit_code) = run_fe_main(&[
                "test",
                "-O",
                level,
                path.to_str().expect("UTF-8 source path"),
            ]);
            assert_eq!(
                exit_code, 0,
                "{bits}-bit EVM power failed at O{level}:\n{output}"
            );
        }
    }
}

#[cfg(all(feature = "cranelift", not(native_host)))]
#[test]
fn test_cli_build_native_rejects_executable_on_unsupported_host() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("native_exit.fe");
    fs::write(&source, "pub fn main() -> i32 { 0 }\n").expect("write native source");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--backend",
        "native",
        source.to_str().expect("UTF-8 source path"),
    ]);
    assert_eq!(exit_code, 1, "expected native host rejection:\n{output}");
    assert!(
        output.contains(&format!(
            "native executable and library output requires one of these hosts: {}",
            common::compilation::Platform::supported_hosts()
        )),
        "unexpected output:\n{output}"
    );
}

#[cfg(feature = "cranelift")]
#[test]
fn test_cli_build_native_rejects_evm_artifacts() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("native_exit.fe");
    fs::write(&source, "pub fn main() -> i32 { 0 }\n").expect("write native source");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--backend",
        "native",
        "--emit",
        "bytecode",
        source.to_str().expect("UTF-8 source path"),
    ]);
    assert_eq!(exit_code, 1, "expected native build rejection:\n{output}");
    assert!(
        output.contains(
            "native backend only supports `--emit executable`, `--emit object`, `--emit staticlib` and `--emit ir`"
        ),
        "unexpected output:\n{output}"
    );
}

#[cfg(all(feature = "cranelift", native_host))]
#[test]
fn test_cli_build_native_library_needs_exports_and_no_executable() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("library.fe");
    fs::write(&source, "pub fn main() -> i32 { 0 }\n").expect("write native source");
    let out_dir = temp.path().join("out");
    for (emit, error) in [
        (
            "executable,staticlib",
            "`--emit executable` cannot be combined with `--emit object` or `--emit staticlib`, which build a library without `main`",
        ),
        (
            "staticlib",
            "native library output requires an `#[unsafe(export)]` function",
        ),
    ] {
        let (output, exit_code) = run_fe_main(&[
            "build",
            "--backend",
            "native",
            "--emit",
            emit,
            "--out-dir",
            out_dir.to_str().expect("UTF-8 out path"),
            source.to_str().expect("UTF-8 source path"),
        ]);
        assert_eq!(exit_code, 1, "{emit}: expected rejection:\n{output}");
        assert!(
            output.contains(error),
            "{emit}: unexpected output:\n{output}"
        );
        assert!(!out_dir.join("liblibrary.a").exists(), "{emit}");
    }
}

#[test]
fn test_cli_build_sonatina_rejects_executable_emit() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("main.fe");
    fs::write(&source, "pub fn main() -> i32 { 0 }\n").expect("write source");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "executable",
        source.to_str().expect("UTF-8 source path"),
    ]);
    assert_eq!(
        exit_code, 1,
        "expected executable emit rejection:\n{output}"
    );
    assert!(
        output.contains("`--emit executable` requires `--backend native`"),
        "unexpected output:\n{output}"
    );
}

#[test]
fn test_cli_build_sonatina_rejects_library_emits() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("library.fe");
    fs::write(
        &source,
        "#[unsafe(export)]\npub fn answer() -> i64 { 42 }\n",
    )
    .expect("write source");
    for emit in ["object", "staticlib"] {
        let (output, exit_code) = run_fe_main(&[
            "build",
            "--emit",
            emit,
            source.to_str().expect("UTF-8 source path"),
        ]);
        assert_eq!(exit_code, 1, "{emit}: expected rejection:\n{output}");
        assert!(
            output.contains("`--emit object` and `--emit staticlib` require `--backend native`"),
            "{emit}: unexpected output:\n{output}"
        );
    }
}

#[test]
fn test_cli_build_link_inputs_need_native_executables() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("host.fe");
    fs::write(&source, "pub fn main() -> i32 { 0 }\n").expect("write source");
    let source = source.to_str().expect("UTF-8 source path");
    let mut requests = vec![
        vec!["build", "--link", "host.o", source],
        vec!["build", "--link-lib", "host", source],
    ];
    if cfg!(feature = "cranelift") {
        requests.push(vec![
            "build",
            "--backend",
            "native",
            "--emit",
            "staticlib",
            "--link",
            "host.o",
            source,
        ]);
    }
    for args in requests {
        let (output, exit_code) = run_fe_main(&args);
        assert_eq!(exit_code, 1, "{args:?}: expected rejection:\n{output}");
        assert!(
            output.contains(
                "`--link` and `--link-lib` require `--backend native` and `--emit executable`"
            ),
            "{args:?}: unexpected output:\n{output}"
        );
    }
}

#[test]
fn test_cli_build_sonatina_rejects_exported_functions() {
    let temp = tempdir().expect("tempdir");
    let source = temp.path().join("exports.fe");
    fs::write(
        &source,
        "#[unsafe(export)]\npub fn answer() -> i64 { 42 }\ncontract Counter {}\n",
    )
    .expect("write source");
    let out_dir = temp.path().join("out");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--out-dir",
        out_dir.to_str().expect("UTF-8 out path"),
        source.to_str().expect("UTF-8 source path"),
    ]);
    assert_eq!(exit_code, 1, "expected export rejection:\n{output}");
    assert!(
        output.contains(
            "`#[unsafe(export)]` requires `--backend native`, but `exports::answer` is exported"
        ),
        "unexpected output:\n{output}"
    );
    assert!(!out_dir.exists(), "a rejected build must write nothing");
}

#[cfg(feature = "sp1")]
#[test]
fn test_cli_build_sp1_ir_needs_no_toolchain_and_elf_preflights_it() {
    let temp = tempdir().unwrap();
    let source = temp.path().join("guest.fe");
    fs::write(&source, include_str!("../../../examples/sp1_increment.fe")).unwrap();
    for emit in ["ir", "elf", "elf,ir"] {
        let out = temp.path().join(emit);
        let result = Command::new(fe_binary())
            .args(["build", "--backend", "sp1", "--emit", emit, "--out-dir"])
            .arg(&out)
            .arg(&source)
            .env_remove("SONATINA_SP1_TOOLCHAIN")
            .output()
            .unwrap();
        let stderr = String::from_utf8_lossy(&result.stderr);
        if emit == "ir" {
            assert!(result.status.success(), "{stderr}");
            let ir = fs::read_to_string(out.join("guest.sp1.sona")).unwrap();
            assert!(ir.contains("riscv64im-succinct-zkvm-elf"));
            assert!(!out.join("guest.elf").exists());
        } else {
            assert_eq!(result.status.code(), Some(1), "{stderr}");
            assert!(stderr.contains("set SONATINA_SP1_TOOLCHAIN"), "{stderr}");
            assert!(!out.exists(), "failed preflight must not write artifacts");
        }
    }
}

#[cfg(feature = "sp1")]
#[test]
fn test_cli_build_sp1_rejects_incompatible_artifacts() {
    let temp = tempdir().unwrap();
    let source = temp.path().join("guest.fe");
    fs::write(&source, "pub fn main() -> i32 { 0 }\n").unwrap();
    for emit in [
        "bytecode",
        "runtime-bytecode",
        "abi",
        "metadata",
        "executable",
    ] {
        let (output, exit_code) = run_fe_main(&[
            "build",
            "--backend",
            "sp1",
            "--emit",
            emit,
            source.to_str().unwrap(),
        ]);
        assert_eq!(exit_code, 1, "{output}");
        assert!(output.contains("SP1 backend only supports"), "{output}");
    }
}

#[test]
fn test_cli_test_rejects_sp1_backend() {
    let (output, exit_code) = run_fe_main(&["test", "--backend", "sp1"]);
    assert_eq!(exit_code, 2, "{output}");
    assert!(output.contains("invalid value 'sp1'"), "{output}");
}

#[test]
fn test_cli_build_sonatina_rejects_elf_emit() {
    let temp = tempdir().unwrap();
    let source = temp.path().join("guest.fe");
    fs::write(&source, "pub fn main() -> i32 { 0 }\n").unwrap();
    let (output, exit_code) = run_fe_main(&["build", "--emit", "elf", source.to_str().unwrap()]);
    assert_eq!(exit_code, 1, "{output}");
    assert!(
        output.contains("`--emit elf` requires `--backend sp1`"),
        "{output}"
    );
}

#[cfg(not(feature = "sp1"))]
#[test]
fn test_cli_sp1_requires_feature() {
    let (output, exit_code) = run_fe_main(&["build", "--backend", "sp1"]);
    assert_eq!(exit_code, 2, "{output}");
    assert!(output.contains("invalid value 'sp1'"), "{output}");
}

#[test]
fn test_cli_build_emit_abi_dyn_string_matches_string_selector() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_dyn_string.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Foo.abi.json");
    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");

    // A `DynString` field under a `string` selector argument is the matching
    // pairing and must emit ABI type `string`.
    let function = abi
        .as_array()
        .expect("abi array")
        .iter()
        .find(|entry| entry["type"] == "function")
        .expect("function entry");
    assert_eq!(function["name"], "set_name");
    assert_eq!(function["inputs"][0]["name"], "name");
    assert_eq!(function["inputs"][0]["type"], "string");
}

#[test]
fn test_cli_build_emit_abi_enum_field_uses_sol_compat_type() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_enum_field.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Foo.abi.json");
    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");

    // An enum is represented by the Solidity type its `SolCompat` impl names.
    let function = abi
        .as_array()
        .expect("abi array")
        .iter()
        .find(|entry| entry["type"] == "function")
        .expect("function entry");
    assert_eq!(function["name"], "postOp");
    let input_types: Vec<_> = function["inputs"]
        .as_array()
        .expect("inputs")
        .iter()
        .map(|input| input["type"].as_str().expect("input type"))
        .collect();
    assert_eq!(input_types, ["uint8", "bytes", "uint256", "uint256"]);
    assert_eq!(function["inputs"][0]["name"], "mode");
    assert_eq!(function["outputs"][0]["type"], "uint8");
}

#[test]
fn test_cli_build_emit_abi_leaves_tuple_struct_fields_unnamed() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_tuple_struct.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Foo.abi.json");
    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");

    // Positional field names only exist for `.0` lookups; like tuple
    // components, the fields are unnamed in the ABI.
    let function = abi
        .as_array()
        .expect("abi array")
        .iter()
        .find(|entry| entry["type"] == "function")
        .expect("function entry");
    let components = function["inputs"][0]["components"]
        .as_array()
        .expect("tuple components");
    assert_eq!(components.len(), 2);
    for component in components {
        assert_eq!(component["name"], "");
        assert_eq!(component["type"], "uint256");
    }
}

#[test]
fn test_cli_build_emit_abi_follows_inherent_const_selector() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_inherent_const_selector.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Foo.abi.json");
    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");

    // The recv arm must survive ABI generation: the selector signature is
    // resolved by following the inherent const's `sol(...)` body.
    let function = abi
        .as_array()
        .expect("abi array")
        .iter()
        .find(|entry| entry["type"] == "function")
        .expect("function entry derived from inherent-const selector");
    assert_eq!(function["name"], "ping");
    assert_eq!(function["inputs"][0]["type"], "uint256");
}

#[test]
fn test_cli_build_emit_abi_follows_the_called_mode() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_mut_body_events.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Foo.abi.json");
    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");

    // The recv arm calls `slot` at `mut`, through a `mut?` function: the
    // event and the error of its `mut` body are the contract's.
    let entries = abi.as_array().expect("abi array");
    for (kind, name) in [("event", "Wrote"), ("error", "Overflow")] {
        assert!(
            entries
                .iter()
                .any(|entry| entry["type"] == kind && entry["name"] == name),
            "missing {kind} `{name}`: {abi}"
        );
    }
}

#[test]
fn test_cli_build_emit_metadata_standalone_writes_single_source() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");
    let fixture_contents = fs::read_to_string(&fixture_path).expect("read fixture");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let metadata_path = out_dir.join("Foo.metadata.json");
    assert!(
        metadata_path.is_file(),
        "missing metadata artifact:\n{output}"
    );
    assert!(
        output.contains("Foo.metadata.json"),
        "expected metadata filename in output:\n{output}"
    );

    let value: Value =
        serde_json::from_str(&fs::read_to_string(&metadata_path).expect("read metadata"))
            .expect("parse metadata");
    assert_eq!(value["version"], 1);
    assert_eq!(value["language"], "Fe");
    assert!(
        value["compiler"]["version"].is_string(),
        "compiler.version must be a string: {value:?}"
    );
    assert_eq!(
        value["settings"]["compilationTarget"]["abi_contract.fe"],
        "Foo"
    );
    assert_eq!(value["settings"]["evmVersion"], "osaka");
    let sources = value["sources"].as_object().expect("sources object");
    assert_eq!(sources.len(), 1, "expected exactly one source: {sources:?}");
    assert_eq!(sources["abi_contract.fe"]["content"], fixture_contents);
    assert!(
        sources["abi_contract.fe"]["keccak256"]
            .as_str()
            .is_some_and(|h| h.starts_with("0x") && h.len() == 66),
        "expected 0x-prefixed keccak256: {sources:?}"
    );
}

#[test]
fn test_cli_build_emit_metadata_compiler_commit_matches_version_output() {
    // `compiler.commit` must mirror the git hash embedded in `fe --version` (present iff that is).
    let (version_output, version_code) = run_fe_main(&["--version"]);
    assert_eq!(version_code, 0, "fe --version failed:\n{version_output}");
    let expected_commit = version_output
        .split_once('(')
        .and_then(|(_, rest)| rest.split_once(')'))
        .map(|(hash, _)| hash.trim().to_string());

    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/emit_abi/abi_contract.fe");
    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        fixture_path.to_str().expect("fixture utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let value: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    assert!(value["compiler"]["version"].is_string());
    match expected_commit {
        Some(hash) => assert_eq!(
            value["compiler"]["commit"], hash,
            "compiler.commit must equal the hash in `fe --version`"
        ),
        None => assert!(
            value["compiler"].get("commit").is_none(),
            "compiler.commit must be absent when no git hash is embedded"
        ),
    }
}

#[test]
fn test_cli_build_emit_metadata_ingot_includes_all_sources() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"metadata_ingot\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    let lib_src = "use ingot::counter::Counter\n";
    let counter_src = "pub contract Counter {\n}\n";
    fs::write(src_dir.join("lib.fe"), lib_src).expect("write lib.fe");
    fs::write(src_dir.join("counter.fe"), counter_src).expect("write counter.fe");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir_str.as_str(),
        project_path,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let metadata_path = out_dir.join("Counter.metadata.json");
    assert!(
        metadata_path.is_file(),
        "missing metadata artifact:\n{output}"
    );
    let value: Value =
        serde_json::from_str(&fs::read_to_string(&metadata_path).expect("read metadata"))
            .expect("parse metadata");
    assert_eq!(
        value["settings"]["compilationTarget"]["src/counter.fe"],
        "Counter"
    );
    let sources = value["sources"].as_object().expect("sources object");
    assert_eq!(sources["src/lib.fe"]["content"], lib_src);
    assert_eq!(sources["src/counter.fe"]["content"], counter_src);
    assert!(
        !sources
            .keys()
            .any(|k| k.starts_with("std/") || k.starts_with("core/")),
        "std/core must not appear in sources: {sources:?}"
    );
}

#[test]
fn test_cli_build_ingot_with_multiple_library_modules() {
    // An ingot with several non-contract "library" modules plus a contract must
    // build the contract without colliding on a synthesized `main` object (one
    // was previously emitted per non-contract module). See the duplicate-`main`
    // regression.
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"dup_main\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        "pub use libmod::{self, *}\npub use libmod2::{self, *}\npub use contractmod::{self, *}\n",
    )
    .expect("write lib.fe");
    fs::write(src_dir.join("libmod.fe"), "pub fn helper() -> u256 { 1 }\n").expect("write libmod");
    fs::write(
        src_dir.join("libmod2.fe"),
        "pub fn helper2() -> u256 { 2 }\n",
    )
    .expect("write libmod2");
    fs::write(
        src_dir.join("contractmod.fe"),
        "pub msg AMsg {\n    #[selector = sol(\"foo()\")]\n    Foo -> u256,\n}\n\npub contract A {\n    recv AMsg {\n        Foo -> u256 { 1 }\n    }\n}\n",
    )
    .expect("write contractmod");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) =
        run_fe_main(&["build", "--out-dir", out_dir_str.as_str(), project_path]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    assert!(out_dir.join("A.bin").is_file(), "missing A.bin:\n{output}");
    assert!(
        out_dir.join("A.runtime.bin").is_file(),
        "missing A.runtime.bin:\n{output}"
    );
    // Library modules must not produce deployable `main` artifacts.
    assert!(
        !out_dir.join("main.bin").exists() && !out_dir.join("main.runtime.bin").exists(),
        "library modules should not emit a `main` object:\n{:?}",
        fs::read_dir(&out_dir).map(|d| d
            .filter_map(|e| e.ok().map(|e| e.file_name()))
            .collect::<Vec<_>>())
    );
}

#[test]
fn test_cli_build_ingot_contract_uses_effectful_library_helper() {
    // A contract that calls a helper defined in a non-contract child module, where
    // the helper takes a `uses` effect parameter, must build: the helper is lowered
    // as a dependency of the contract, not validated as a standalone runtime root
    // (which would reject its ordinary effect parameter).
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"effect_helper\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        "pub use libmod::{self, *}\n\npub msg AMsg {\n    #[selector = sol(\"foo()\")]\n    Foo -> u256,\n}\n\npub contract A {\n    recv AMsg {\n        Foo -> u256 {\n            var value: u256 = 1\n            with (value) { needs_effect() }\n        }\n    }\n}\n",
    )
    .expect("write lib.fe");
    fs::write(
        src_dir.join("libmod.fe"),
        "pub fn needs_effect() -> u256 uses (value: mut u256) {\n    value += 1\n    value\n}\n",
    )
    .expect("write libmod");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) =
        run_fe_main(&["build", "--out-dir", out_dir_str.as_str(), project_path]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");
    assert!(out_dir.join("A.bin").is_file(), "missing A.bin:\n{output}");
    assert!(
        out_dir.join("A.runtime.bin").is_file(),
        "missing A.runtime.bin:\n{output}"
    );
}

/// A root-module function named `main` is only an ingot executable when it is a
/// valid standalone root (same validation as a single-module build). A `main`
/// with ordinary parameters is not - it must be ignored, not synthesized into a
/// `main` object (which previously panicked on an arg-count mismatch).
#[test]
fn test_cli_build_ingot_root_main_with_params_is_not_executable() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"param_main\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        "pub use contractmod::{self, *}\n\npub fn main(_ x: u256) {}\n",
    )
    .expect("write lib.fe");
    fs::write(
        src_dir.join("contractmod.fe"),
        "pub msg AMsg {\n    #[selector = sol(\"foo()\")]\n    Foo -> u256,\n}\n\npub contract A {\n    recv AMsg {\n        Foo -> u256 { 1 }\n    }\n}\n",
    )
    .expect("write contractmod");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) =
        run_fe_main(&["build", "--out-dir", out_dir_str.as_str(), project_path]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");
    assert!(out_dir.join("A.bin").is_file(), "missing A.bin:\n{output}");
    assert!(
        !out_dir.join("main.bin").exists() && !out_dir.join("main.runtime.bin").exists(),
        "a `main` with parameters must not produce a `main` object:\n{output}"
    );
}

/// A `#[test]`-attributed `main` in the root module is not an executable entry
/// and must not produce a deployable `main` object during `fe build`.
#[test]
fn test_cli_build_ingot_root_test_main_is_not_executable() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"test_main\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        "pub use contractmod::{self, *}\n\n#[test]\nfn main() {}\n",
    )
    .expect("write lib.fe");
    fs::write(
        src_dir.join("contractmod.fe"),
        "pub msg AMsg {\n    #[selector = sol(\"foo()\")]\n    Foo -> u256,\n}\n\npub contract A {\n    recv AMsg {\n        Foo -> u256 { 1 }\n    }\n}\n",
    )
    .expect("write contractmod");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) =
        run_fe_main(&["build", "--out-dir", out_dir_str.as_str(), project_path]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");
    assert!(out_dir.join("A.bin").is_file(), "missing A.bin:\n{output}");
    assert!(
        !out_dir.join("main.bin").exists() && !out_dir.join("main.runtime.bin").exists(),
        "a `#[test]` `main` must not produce a `main` object:\n{output}"
    );
}

#[test]
fn test_cli_build_emit_metadata_includes_transitive_dependency() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_app_with_path_dependency(root);

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let value: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");

    let sources = value["sources"].as_object().expect("sources object");
    assert!(
        sources.contains_key("src/main.fe"),
        "root source missing: {sources:?}"
    );
    assert!(
        sources.contains_key("mylib/src/lib.fe"),
        "dependency source must be alias-namespaced: {sources:?}"
    );
    assert!(
        !sources
            .keys()
            .any(|k| k.starts_with("std/") || k.starts_with("core/")),
        "std/core must not appear in sources: {sources:?}"
    );

    let ingots = value["settings"]["ingots"]
        .as_array()
        .expect("ingots array");
    let app = ingots
        .iter()
        .find(|i| i["name"] == "app")
        .expect("app ingot entry");
    assert_eq!(app["namespace"], "");
    assert_eq!(app["dependencies"]["mylib"], "mylib");
    let mylib = ingots
        .iter()
        .find(|i| i["name"] == "mylib")
        .expect("mylib ingot entry");
    assert_eq!(mylib["namespace"], "mylib");
    assert_eq!(mylib["version"], "1.2.0");
    // mylib's fe.toml sets `arithmetic = "unchecked"`; the resolved effective value is recorded.
    assert_eq!(mylib["arithmetic"], "unchecked");
}

#[test]
fn test_cli_build_emit_metadata_settings_reflect_optimize_and_arithmetic() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"metadata_settings\"\nversion = \"0.1.0\"\narithmetic = \"unchecked\"\n",
    )
    .expect("write fe.toml");
    fs::write(src_dir.join("lib.fe"), "pub contract Foo {\n}\n").expect("write lib.fe");

    let out_dir = temp.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--optimize",
        "2",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        temp.path().to_str().expect("project utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let value: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    assert_eq!(value["settings"]["optimizer"]["level"], "2");
    assert_eq!(value["settings"]["arithmetic"], "unchecked");
    // `dependencyArithmetic` defaults to `defer` when unset.
    assert_eq!(value["settings"]["dependencyArithmetic"], "defer");
}

#[test]
fn test_cli_build_emit_metadata_combined_with_other_artifacts() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"metadata_combined\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        "pub msg FooMsg {\n    #[selector = sol(\"run()\")]\n    Run -> u256,\n}\n\npub contract Foo {\n    recv FooMsg {\n        Run -> u256 {\n            1\n        }\n    }\n}\n",
    )
    .expect("write lib.fe");

    let out_dir = temp.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "bytecode,runtime-bytecode,abi,metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        temp.path().to_str().expect("project utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");
    for artifact in [
        "Foo.bin",
        "Foo.runtime.bin",
        "Foo.abi.json",
        "Foo.metadata.json",
    ] {
        assert!(
            out_dir.join(artifact).is_file(),
            "missing {artifact}:\n{output}"
        );
    }

    // `output.abi` in the metadata must match the standalone `.abi.json` artifact.
    let metadata: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    let abi_json: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.abi.json")).expect("read abi.json"),
    )
    .expect("parse abi.json");
    assert_eq!(
        metadata["output"]["abi"], abi_json,
        "metadata output.abi must equal the .abi.json artifact"
    );
}

#[test]
fn test_cli_build_from_metadata_preserves_default_and_explicit_emits() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_app_with_path_dependency(root);

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "-O2",
        "--emit",
        "metadata,bytecode,runtime-bytecode,abi",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");
    let metadata_path = out_dir.join("Foo.metadata.json");
    for emit in [None, Some("runtime-bytecode")] {
        let recon = tempdir().expect("recon tempdir");
        let recon_out = recon.path().join("out");
        let mut args = vec![
            "build",
            "--from-metadata",
            metadata_path.to_str().expect("metadata utf8"),
            "--out-dir",
            recon_out.to_str().expect("out utf8"),
        ];
        if let Some(emit) = emit {
            args.extend(["--emit", emit]);
        }
        let (output, exit_code) = run_fe_main(&args);
        assert_eq!(exit_code, 0, "rebuild from metadata failed:\n{output}");
        for artifact in ["Foo.bin", "Foo.runtime.bin", "Foo.abi.json"] {
            let rebuilt = recon_out.join(artifact);
            if emit.is_none() || artifact == "Foo.runtime.bin" {
                assert_eq!(
                    fs::read(&rebuilt).unwrap_or_else(|err| panic!("read {rebuilt:?}: {err}")),
                    fs::read(out_dir.join(artifact)).expect("read original artifact"),
                    "rebuilt {artifact} must match the recorded build"
                );
            } else {
                assert!(!rebuilt.exists(), "unrequested artifact {rebuilt:?}");
            }
        }
    }
}

#[test]
fn test_cli_build_from_metadata_rejects_executable_emit() {
    let temp = tempdir().expect("tempdir");
    let file = temp.path().join("foo.fe");
    fs::write(&file, "pub contract Foo {}\n").expect("write foo.fe");
    let out_dir = temp.path().join("original");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        file.to_str().expect("file utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");
    let metadata_path = out_dir.join("Foo.metadata.json");
    let recon_out = temp.path().join("rebuilt");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--emit",
        "executable",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_ne!(exit_code, 0, "executable emit should fail:\n{output}");
    assert!(
        output.contains("`--emit executable` requires `--backend native`"),
        "unexpected error:\n{output}"
    );
    assert!(
        !recon_out.exists(),
        "invalid request must not write artifacts"
    );
}

#[test]
fn test_cli_build_emit_metadata_workspace_collisions_are_rejected() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("ingots/a/src")).expect("create ingot a");
    fs::create_dir_all(root.join("ingots/b/src")).expect("create ingot b");
    fs::write(
        root.join("fe.toml"),
        r#"[workspace]
name = "metadata_workspace_collision"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a" },
  { path = "ingots/b", name = "b" },
]
"#,
    )
    .expect("write workspace fe.toml");
    fs::write(
        root.join("ingots/a/fe.toml"),
        "[ingot]\nname = \"a\"\nversion = \"0.1.0\"\n",
    )
    .expect("write ingot a fe.toml");
    fs::write(
        root.join("ingots/b/fe.toml"),
        "[ingot]\nname = \"b\"\nversion = \"0.1.0\"\n",
    )
    .expect("write ingot b fe.toml");
    fs::write(root.join("ingots/a/src/lib.fe"), "pub contract Foo {\n}\n")
        .expect("write ingot a source");
    fs::write(root.join("ingots/b/src/lib.fe"), "pub contract Foo {\n}\n")
        .expect("write ingot b source");

    let (output, exit_code) = run_fe_main_in_dir(&["build", "--emit", "metadata"], root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("Contract names collide in a flat workspace output directory"),
        "expected collision error:\n{output}"
    );
}

#[test]
fn test_cli_build_emit_metadata_workspace_scopes_each_contract_to_its_member() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("ingots/a/src")).expect("create ingot a");
    fs::create_dir_all(root.join("ingots/b/src")).expect("create ingot b");
    fs::write(
        root.join("fe.toml"),
        r#"[workspace]
name = "metadata_workspace_scope"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a" },
  { path = "ingots/b", name = "b" },
]
"#,
    )
    .expect("write workspace fe.toml");
    fs::write(
        root.join("ingots/a/fe.toml"),
        "[ingot]\nname = \"a\"\nversion = \"0.1.0\"\n",
    )
    .expect("write ingot a fe.toml");
    fs::write(
        root.join("ingots/b/fe.toml"),
        "[ingot]\nname = \"b\"\nversion = \"0.1.0\"\n",
    )
    .expect("write ingot b fe.toml");
    let foo_src = "pub contract Foo {\n}\n";
    let bar_src = "pub contract Bar {\n}\n";
    fs::write(root.join("ingots/a/src/lib.fe"), foo_src).expect("write a source");
    fs::write(root.join("ingots/b/src/lib.fe"), bar_src).expect("write b source");

    let out_dir = root.join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.to_str().expect("root utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let foo: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read Foo metadata"),
    )
    .expect("parse Foo metadata");
    let bar: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Bar.metadata.json")).expect("read Bar metadata"),
    )
    .expect("parse Bar metadata");

    // Each contract's metadata references only its own member's sources.
    assert_eq!(foo["settings"]["compilationTarget"]["src/lib.fe"], "Foo");
    let foo_sources = foo["sources"].as_object().expect("Foo sources");
    assert_eq!(foo_sources["src/lib.fe"]["content"], foo_src);
    assert!(
        !foo_sources
            .values()
            .any(|s| s["content"].as_str().is_some_and(|c| c.contains("Bar"))),
        "Foo metadata must not contain member b's sources: {foo_sources:?}"
    );

    assert_eq!(bar["settings"]["compilationTarget"]["src/lib.fe"], "Bar");
    let bar_sources = bar["sources"].as_object().expect("Bar sources");
    assert_eq!(bar_sources["src/lib.fe"]["content"], bar_src);
    assert!(
        !bar_sources
            .values()
            .any(|s| s["content"].as_str().is_some_and(|c| c.contains("Foo"))),
        "Bar metadata must not contain member a's sources: {bar_sources:?}"
    );
}

#[test]
fn test_cli_build_emit_metadata_disambiguates_same_named_dependencies() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    // Two distinct ingots both named "util" (different versions) must not collide.
    for (dir, version, func) in [
        ("util_a", "1.0.0", "helper_one"),
        ("util_b", "2.0.0", "helper_two"),
    ] {
        fs::create_dir_all(root.join(dir).join("src")).expect("create util src");
        fs::write(
            root.join(dir).join("fe.toml"),
            format!("[ingot]\nname = \"util\"\nversion = \"{version}\"\n"),
        )
        .expect("write util fe.toml");
        fs::write(
            root.join(dir).join("src/lib.fe"),
            format!("pub fn {func}() -> u256 {{\n    return 1\n}}\n"),
        )
        .expect("write util source");
    }
    fs::create_dir_all(root.join("app/src")).expect("create app/src");
    fs::write(
        root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nu1 = { path = \"../util_a\" }\nu2 = { path = \"../util_b\" }\n",
    )
    .expect("write app/fe.toml");
    fs::write(
        root.join("app/src/main.fe"),
        "use u1::helper_one\nuse u2::helper_two\n\npub msg FooMsg {\n    #[selector = sol(\"run()\")]\n    Run -> u256,\n}\n\npub contract Foo {\n    recv FooMsg {\n        Run -> u256 {\n            helper_one() + helper_two()\n        }\n    }\n}\n",
    )
    .expect("write app/src/main.fe");

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata,runtime-bytecode",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let value: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");

    // Both same-named ingots must appear under distinct namespaces, with both sources retained.
    let ingots = value["settings"]["ingots"]
        .as_array()
        .expect("ingots array");
    let util_namespaces: Vec<&str> = ingots
        .iter()
        .filter(|i| i["name"] == "util")
        .map(|i| i["namespace"].as_str().expect("namespace"))
        .collect();
    assert_eq!(
        util_namespaces.len(),
        2,
        "expected two `util` ingots: {ingots:?}"
    );
    assert_ne!(
        util_namespaces[0], util_namespaces[1],
        "same-named ingots must get distinct namespaces: {util_namespaces:?}"
    );

    let sources = value["sources"].as_object().expect("sources object");
    for ns in &util_namespaces {
        assert!(
            sources.contains_key(&format!("{ns}/src/lib.fe")),
            "missing source for namespace {ns}: {:?}",
            sources.keys().collect::<Vec<_>>()
        );
    }
    // The two helpers prove neither dependency's source overwrote the other.
    let all_content: String = sources
        .values()
        .filter_map(|s| s["content"].as_str())
        .collect();
    assert!(all_content.contains("helper_one") && all_content.contains("helper_two"));

    // Round-trip via `--from-metadata`: rebuild to byte-identical runtime bytecode.
    let original_runtime =
        fs::read_to_string(out_dir.join("Foo.runtime.bin")).expect("read original runtime.bin");
    let metadata_path = out_dir.join("Foo.metadata.json");
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "rebuild from metadata failed:\n{output}");
    let rebuilt_runtime =
        fs::read_to_string(recon_out.join("Foo.runtime.bin")).expect("read rebuilt runtime.bin");
    assert_eq!(
        original_runtime, rebuilt_runtime,
        "runtime bytecode must reproduce even with same-named dependencies"
    );
}

#[test]
fn test_cli_build_emit_metadata_disambiguates_dependency_namespace_from_root_source_prefix() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("app/src")).expect("create app sources");
    fs::create_dir_all(root.join("dep/src")).expect("create dependency sources");
    fs::write(
        root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
    )
    .expect("write app fe.toml");
    fs::write(
        root.join("dep/fe.toml"),
        "[ingot]\nname = \"src\"\nversion = \"1.0.0\"\n",
    )
    .expect("write dependency fe.toml");
    let dependency_src = "pub fn helper() -> u256 {\n    return 42\n}\n";
    fs::write(root.join("dep/src/lib.fe"), dependency_src).expect("write dependency source");
    let root_src = "use dep::helper\n\npub msg FooMsg {\n    #[selector = sol(\"run()\")]\n    Run -> u256,\n}\n\npub contract Foo {\n    recv FooMsg {\n        Run -> u256 {\n            helper()\n        }\n    }\n}\n";
    fs::write(root.join("app/src/main.fe"), root_src).expect("write app main source");

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata,runtime-bytecode",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let metadata: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    let sources = metadata["sources"].as_object().expect("sources object");
    assert_eq!(sources["src/main.fe"]["content"], root_src);
    assert_eq!(sources["src-2/src/lib.fe"]["content"], dependency_src);
    let ingots = metadata["settings"]["ingots"]
        .as_array()
        .expect("ingots array");
    let dep = ingots
        .iter()
        .find(|ingot| ingot["name"] == "src")
        .expect("dependency ingot");
    assert_eq!(dep["namespace"], "src-2");
    let root_ingot = ingots
        .iter()
        .find(|ingot| ingot["namespace"] == "")
        .expect("root ingot");
    assert_eq!(root_ingot["dependencies"]["dep"], "src-2");

    let original_runtime =
        fs::read_to_string(out_dir.join("Foo.runtime.bin")).expect("read original runtime.bin");
    let metadata_path = out_dir.join("Foo.metadata.json");
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "rebuild from metadata failed:\n{output}");
    let rebuilt_runtime =
        fs::read_to_string(recon_out.join("Foo.runtime.bin")).expect("read rebuilt runtime.bin");
    assert_eq!(original_runtime, rebuilt_runtime);
}

#[test]
fn test_cli_build_from_metadata_reproduces_trusted_unsafe_dependency() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("app/src")).expect("create app sources");
    fs::create_dir_all(root.join("dep/src")).expect("create dependency sources");
    fs::write(
        root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\", allow_unsafe = true }\n",
    )
    .expect("write app fe.toml");
    fs::write(
        root.join("dep/fe.toml"),
        "[ingot]\nname = \"dep\"\nversion = \"1.0.0\"\n",
    )
    .expect("write dependency fe.toml");
    fs::write(
        root.join("dep/src/lib.fe"),
        "use core::abi::{load_word, store_word}\nuse core::ptr\n\npub fn round_trip(_ value: u256) -> u256 {\n    let p = ptr::alloc_bytes(32)\n    unsafe {\n        store_word(ptr: p, value)\n        load_word(p)\n    }\n}\n",
    )
    .expect("write dependency source");
    fs::write(
        root.join("app/src/main.fe"),
        "use dep::round_trip\n\npub msg FooMsg {\n    #[selector = sol(\"run()\")]\n    Run -> u256,\n}\n\npub contract Foo {\n    recv FooMsg {\n        Run -> u256 {\n            round_trip(42)\n        }\n    }\n}\n",
    )
    .expect("write app main source");

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata,runtime-bytecode",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let original_runtime =
        fs::read_to_string(out_dir.join("Foo.runtime.bin")).expect("read original runtime.bin");
    let metadata_path = out_dir.join("Foo.metadata.json");
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "rebuild from metadata failed:\n{output}");
    let rebuilt_runtime =
        fs::read_to_string(recon_out.join("Foo.runtime.bin")).expect("read rebuilt runtime.bin");
    assert_eq!(original_runtime, rebuilt_runtime);
}

#[test]
fn test_cli_build_emit_metadata_preserves_dependency_arithmetic_across_edge_types() {
    // A workspace member's `dependency-arithmetic` is applied to EXTERNAL edges but not to
    // workspace-internal ones. The metadata must capture the resulting per-ingot effective
    // arithmetic so that a reconstructed (flattened) project still reproduces the bytecode.
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("ingots/app/src")).expect("create app");
    fs::create_dir_all(root.join("ingots/internal_lib/src")).expect("create internal_lib");
    fs::create_dir_all(root.join("ext_lib/src")).expect("create ext_lib");

    fs::write(
        root.join("fe.toml"),
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/app\", name = \"app\" },\n  { path = \"ingots/internal_lib\", name = \"internal_lib\" },\n]\n",
    )
    .expect("write workspace fe.toml");
    // `app` forces unchecked arithmetic onto its external dependencies.
    fs::write(
        root.join("ingots/app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\ndependency-arithmetic = \"unchecked\"\n\n[dependencies]\ninternal_lib = true\next = { path = \"../../ext_lib\" }\n",
    )
    .expect("write app fe.toml");
    fs::write(
        root.join("ingots/app/src/main.fe"),
        "use internal_lib::ilib\nuse ext::elib\n\npub msg M {\n    #[selector = sol(\"run(uint256,uint256)\")]\n    Run { a: u256, b: u256 } -> u256,\n}\n\npub contract App {\n    recv M {\n        Run { a, b } -> u256 {\n            ilib(x: a, y: b) + elib(x: a, y: b)\n        }\n    }\n}\n",
    )
    .expect("write app main.fe");
    fs::write(
        root.join("ingots/internal_lib/fe.toml"),
        "[ingot]\nname = \"internal_lib\"\nversion = \"0.1.0\"\narithmetic = \"checked\"\n",
    )
    .expect("write internal_lib fe.toml");
    fs::write(
        root.join("ingots/internal_lib/src/lib.fe"),
        "pub fn ilib(x: u256, y: u256) -> u256 {\n    return x + y\n}\n",
    )
    .expect("write internal_lib lib.fe");
    fs::write(
        root.join("ext_lib/fe.toml"),
        "[ingot]\nname = \"ext_lib\"\nversion = \"0.1.0\"\narithmetic = \"checked\"\n",
    )
    .expect("write ext_lib fe.toml");
    fs::write(
        root.join("ext_lib/src/lib.fe"),
        "pub fn elib(x: u256, y: u256) -> u256 {\n    return x + y\n}\n",
    )
    .expect("write ext_lib lib.fe");

    let out_dir = root.join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata,runtime-bytecode",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.to_str().expect("root utf8"),
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let value: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("App.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    let ingots = value["settings"]["ingots"]
        .as_array()
        .expect("ingots array");
    let arith = |name: &str| -> String {
        ingots
            .iter()
            .find(|i| i["name"] == name)
            .and_then(|i| i["arithmetic"].as_str())
            .unwrap_or("<missing>")
            .to_string()
    };
    // External edge is forced unchecked; internal (same-workspace) edge keeps its own checked.
    assert_eq!(
        arith("ext_lib"),
        "unchecked",
        "external dep must record forced arithmetic"
    );
    assert_eq!(
        arith("internal_lib"),
        "checked",
        "internal edge must not be forced"
    );

    // Round-trip via `--from-metadata`: the flattened reconstruction must still
    // reproduce the exact bytecode.
    let original_runtime =
        fs::read_to_string(out_dir.join("App.runtime.bin")).expect("read original runtime.bin");
    let metadata_path = out_dir.join("App.metadata.json");
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "rebuild from metadata failed:\n{output}");
    let rebuilt_runtime =
        fs::read_to_string(recon_out.join("App.runtime.bin")).expect("read rebuilt runtime.bin");
    assert_eq!(
        original_runtime, rebuilt_runtime,
        "runtime bytecode must reproduce across internal/external dependency-arithmetic edges"
    );
}

/// Scaffold an `app` ingot with a third-party path dependency `mylib` under `root`.
/// `app` defines `pub contract Foo` and uses `mylib::helper`; `mylib` is `arithmetic = "unchecked"`.
fn write_app_with_path_dependency(root: &Path) {
    fs::create_dir_all(root.join("app/src")).expect("create app/src");
    fs::create_dir_all(root.join("mylib/src")).expect("create mylib/src");
    fs::write(
        root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nmylib = { path = \"../mylib\" }\n",
    )
    .expect("write app/fe.toml");
    fs::write(
        root.join("app/src/main.fe"),
        "use mylib::helper\n\npub msg FooMsg {\n    #[selector = sol(\"run()\")]\n    Run -> u256,\n}\n\npub contract Foo {\n    recv FooMsg {\n        Run -> u256 {\n            helper()\n        }\n    }\n}\n",
    )
    .expect("write app/src/main.fe");
    fs::write(
        root.join("mylib/fe.toml"),
        "[ingot]\nname = \"mylib\"\nversion = \"1.2.0\"\narithmetic = \"unchecked\"\n",
    )
    .expect("write mylib/fe.toml");
    fs::write(
        root.join("mylib/src/lib.fe"),
        "pub fn helper() -> u256 {\n    return 41 + 1\n}\n",
    )
    .expect("write mylib/src/lib.fe");
}

#[test]
fn test_cli_build_from_metadata_reads_stdin() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_app_with_path_dependency(root);

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata,runtime-bytecode",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");
    let original_runtime =
        fs::read_to_string(out_dir.join("Foo.runtime.bin")).expect("read original runtime.bin");
    let metadata = fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata");

    // `--from-metadata -` reads the JSON from stdin.
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main_with_stdin(
        &[
            "build",
            "--from-metadata",
            "-",
            "--emit",
            "runtime-bytecode",
            "--out-dir",
            recon_out.to_str().expect("out utf8"),
        ],
        &metadata,
    );
    assert_eq!(
        exit_code, 0,
        "rebuild from stdin metadata failed:\n{output}"
    );
    let rebuilt_runtime =
        fs::read_to_string(recon_out.join("Foo.runtime.bin")).expect("read rebuilt runtime.bin");
    assert_eq!(
        original_runtime, rebuilt_runtime,
        "runtime bytecode rebuilt from stdin metadata must be byte-identical"
    );
}

#[test]
fn test_cli_build_from_metadata_round_trips_standalone_file() {
    // Standalone-target metadata keys its single source by file basename and
    // records `version: null` for the pseudo-ingot; the reconstruction must
    // still produce a loadable project (source under `src/`, valid fe.toml).
    let temp = tempdir().expect("tempdir");
    let file = temp.path().join("counter.fe");
    fs::write(
        &file,
        "pub msg FooMsg {\n    #[selector = sol(\"run()\")]\n    Run -> u256,\n}\n\npub contract Foo {\n    recv FooMsg {\n        Run -> u256 {\n            42\n        }\n    }\n}\n",
    )
    .expect("write counter.fe");

    let out_dir = temp.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata,runtime-bytecode",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        file.to_str().expect("file utf8"),
    ]);
    assert_eq!(exit_code, 0, "original standalone build failed:\n{output}");
    let original_runtime =
        fs::read_to_string(out_dir.join("Foo.runtime.bin")).expect("read original runtime.bin");

    let metadata_path = out_dir.join("Foo.metadata.json");
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(
        exit_code, 0,
        "rebuild from standalone metadata failed:\n{output}"
    );
    let rebuilt_runtime =
        fs::read_to_string(recon_out.join("Foo.runtime.bin")).expect("read rebuilt runtime.bin");
    assert_eq!(
        original_runtime, rebuilt_runtime,
        "runtime bytecode rebuilt from standalone metadata must be byte-identical"
    );
}

#[test]
fn test_cli_build_from_metadata_defaults_to_compilation_target_contract() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"two_contracts\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        "pub contract Foo {\n}\n\npub contract Bar {\n}\n",
    )
    .expect("write lib.fe");

    let out_dir = temp.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        temp.path().to_str().expect("project utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");

    // Foo's metadata records `compilationTarget: Foo`; the rebuild must only
    // produce Foo's artifacts even though the sources define Bar as well.
    let metadata_path = out_dir.join("Foo.metadata.json");
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "rebuild from metadata failed:\n{output}");
    assert!(
        recon_out.join("Foo.runtime.bin").is_file(),
        "missing Foo artifact:\n{output}"
    );
    assert!(
        !recon_out.join("Bar.runtime.bin").exists(),
        "Bar must not be built by default:\n{output}"
    );

    // `--contract` overrides the recorded compilation target.
    let recon_out_bar = recon.path().join("out-bar");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "--contract",
        "Bar",
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out_bar.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "rebuild with --contract failed:\n{output}");
    assert!(
        recon_out_bar.join("Bar.runtime.bin").is_file(),
        "missing Bar artifact:\n{output}"
    );
}

#[test]
fn test_cli_build_from_metadata_optimize_override_warns() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_app_with_path_dependency(root);

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");
    let metadata_path = out_dir.join("Foo.metadata.json");

    // The metadata records level `1` (the default); an explicit `-O 0` wins,
    // with a warning that the rebuilt bytecode deviates.
    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        metadata_path.to_str().expect("metadata utf8"),
        "-O",
        "0",
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "rebuild with -O override failed:\n{output}");
    assert!(
        output.contains("Warning: -O 0 overrides optimizer level 1"),
        "expected override warning:\n{output}"
    );
    assert!(
        recon_out.join("Foo.runtime.bin").is_file(),
        "missing rebuilt artifact:\n{output}"
    );
}

#[test]
fn test_cli_build_from_metadata_warns_on_compiler_version_mismatch() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_app_with_path_dependency(root);

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");

    let mut metadata: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    metadata["compiler"]["version"] = "0.0.1".into();
    let edited_path = root.join("edited.metadata.json");
    fs::write(&edited_path, metadata.to_string()).expect("write edited metadata");

    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        edited_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "version mismatch must not abort:\n{output}");
    assert!(
        output.contains("Warning: metadata was produced by fe 0.0.1"),
        "expected version mismatch warning:\n{output}"
    );
}

#[test]
fn test_cli_build_from_metadata_warns_on_compiler_commit_mismatch() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_app_with_path_dependency(root);

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");

    let mut metadata: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    if metadata["compiler"]["commit"].as_str().is_none() {
        // The test binary was built without git information, so the rebuild
        // has no commit to compare against.
        return;
    }
    metadata["compiler"]["commit"] = "deadbee".into();
    let edited_path = root.join("edited.metadata.json");
    fs::write(&edited_path, metadata.to_string()).expect("write edited metadata");

    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        edited_path.to_str().expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(exit_code, 0, "commit mismatch must not abort:\n{output}");
    assert!(
        output.contains("Warning: metadata was produced by fe commit deadbee"),
        "expected commit mismatch warning:\n{output}"
    );
}

#[test]
fn test_cli_build_from_metadata_honors_compilation_target_source_path() {
    // Two modules in the same ingot each define a contract named `Foo`, so
    // their artifacts are qualified by module path (`lib__a__Foo`,
    // `lib__b__Foo`). `settings.compilationTarget` records the source file and
    // the contract's path in it; the rebuild must produce the contract of that
    // module.
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("app/src")).expect("create app/src");
    fs::write(
        root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .expect("write app/fe.toml");
    let contract_source = |value: &str| {
        format!(
            "pub msg FooMsg {{\n    #[selector = sol(\"run()\")]\n    Run -> u256,\n}}\n\npub contract Foo {{\n    recv FooMsg {{\n        Run -> u256 {{\n            {value}\n        }}\n    }}\n}}\n"
        )
    };
    fs::write(root.join("app/src/a.fe"), contract_source("1")).expect("write app/src/a.fe");
    fs::write(root.join("app/src/b.fe"), contract_source("2")).expect("write app/src/b.fe");

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");

    let metadata: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("lib__a__Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");
    assert_eq!(
        metadata["settings"]["compilationTarget"],
        serde_json::json!({ "src/a.fe": "Foo" }),
        "metadata must record the defining source file"
    );

    let recon = tempdir().expect("recon tempdir");
    let recon_out = recon.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        out_dir
            .join("lib__a__Foo.metadata.json")
            .to_str()
            .expect("metadata utf8"),
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        recon_out.to_str().expect("out utf8"),
    ]);
    assert_eq!(
        exit_code, 0,
        "rebuild must honor the recorded source path:\n{output}"
    );
    let rebuilt_runtime = fs::read_to_string(recon_out.join("lib__a__Foo.runtime.bin"))
        .expect("read rebuilt runtime.bin");

    // The rebuilt bytecode must be the `src/a.fe` contract: it must match a
    // reference build of an identical ingot containing only that module.
    let reference = tempdir().expect("reference tempdir");
    fs::create_dir_all(reference.path().join("app/src")).expect("create reference app/src");
    fs::write(
        reference.path().join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .expect("write reference fe.toml");
    fs::write(reference.path().join("app/src/a.fe"), contract_source("1"))
        .expect("write reference a.fe");
    let reference_out = reference.path().join("out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "runtime-bytecode",
        "--out-dir",
        reference_out.to_str().expect("out utf8"),
        reference.path().join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "reference build failed:\n{output}");
    let reference_runtime = fs::read_to_string(reference_out.join("Foo.runtime.bin"))
        .expect("read reference runtime.bin");
    assert_eq!(
        rebuilt_runtime, reference_runtime,
        "rebuild must produce the contract recorded in compilationTarget"
    );
}

#[test]
fn test_cli_build_from_metadata_rejects_unresolvable_compilation_target() {
    // The recorded `compilationTarget` must resolve exactly; a stale or edited
    // path must fail the rebuild instead of silently falling back to building
    // a same-named contract from a different source file.
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("app/src")).expect("create app/src");
    fs::write(
        root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .expect("write app/fe.toml");
    fs::write(root.join("app/src/a.fe"), "pub contract Foo {\n}\n").expect("write app/src/a.fe");
    fs::write(root.join("app/src/b.fe"), "pub contract Bar {\n}\n").expect("write app/src/b.fe");

    let out_dir = root.join("app/out");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
        root.join("app").to_str().expect("app utf8"),
    ]);
    assert_eq!(exit_code, 0, "original build failed:\n{output}");
    let metadata: Value = serde_json::from_str(
        &fs::read_to_string(out_dir.join("Foo.metadata.json")).expect("read metadata"),
    )
    .expect("parse metadata");

    let rebuild_with_target = |target: Value| {
        let mut edited = metadata.clone();
        edited["settings"]["compilationTarget"] = target;
        let edited_path = root.join("edited.metadata.json");
        fs::write(&edited_path, edited.to_string()).expect("write edited metadata");
        let recon = tempdir().expect("recon tempdir");
        let recon_out = recon.path().join("out");
        let (output, exit_code) = run_fe_main(&[
            "build",
            "--from-metadata",
            edited_path.to_str().expect("metadata utf8"),
            "--emit",
            "runtime-bytecode",
            "--out-dir",
            recon_out.to_str().expect("out utf8"),
        ]);
        let emitted = recon_out.join("Foo.runtime.bin").exists();
        (output, exit_code, emitted)
    };

    // The recorded source path does not exist in the metadata sources.
    let (output, exit_code, emitted) =
        rebuild_with_target(serde_json::json!({ "src/missing.fe": "Foo" }));
    assert_eq!(exit_code, 1, "expected exit 1:\n{output}");
    assert!(
        output.contains("`src/missing.fe` recorded in `settings.compilationTarget` does not exist"),
        "expected missing-path error:\n{output}"
    );
    assert!(!emitted, "no artifact must be emitted:\n{output}");

    // The recorded source path exists but its module defines a different contract.
    let (output, exit_code, emitted) =
        rebuild_with_target(serde_json::json!({ "src/b.fe": "Foo" }));
    assert_eq!(exit_code, 1, "expected exit 1:\n{output}");
    assert!(
        output.contains("`src/b.fe` does not define the contract `Foo`"),
        "expected wrong-module error:\n{output}"
    );
    assert!(!emitted, "no artifact must be emitted:\n{output}");

    // `compilationTarget` must hold exactly one source-path/contract-name pair.
    let (output, exit_code, emitted) =
        rebuild_with_target(serde_json::json!({ "src/a.fe": "Foo", "src/b.fe": "Bar" }));
    assert_eq!(exit_code, 1, "expected exit 1:\n{output}");
    assert!(
        output.contains("must contain exactly one source-path/contract-name pair"),
        "expected exactly-one-pair error:\n{output}"
    );
    assert!(!emitted, "no artifact must be emitted:\n{output}");

    // A non-string contract name is rejected the same way.
    let (output, exit_code, emitted) = rebuild_with_target(serde_json::json!({ "src/a.fe": 1 }));
    assert_eq!(exit_code, 1, "expected exit 1:\n{output}");
    assert!(
        output.contains("must contain exactly one source-path/contract-name pair"),
        "expected non-string-name error:\n{output}"
    );
    assert!(!emitted, "no artifact must be emitted:\n{output}");
}

#[test]
fn test_cli_build_from_metadata_rejects_invalid_input() {
    let temp = tempdir().expect("tempdir");

    // Broken JSON.
    let broken = temp.path().join("broken.metadata.json");
    fs::write(&broken, "{ not json").expect("write broken metadata");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        broken.to_str().expect("path utf8"),
    ]);
    assert_eq!(exit_code, 1, "expected exit 1:\n{output}");
    assert!(
        output.contains("Failed to parse metadata JSON"),
        "expected JSON parse error:\n{output}"
    );

    // Missing `sources`.
    let no_sources = temp.path().join("no_sources.metadata.json");
    fs::write(
        &no_sources,
        r#"{"version":1,"language":"Fe","settings":{"ingots":[]}}"#,
    )
    .expect("write metadata without sources");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        no_sources.to_str().expect("path utf8"),
    ]);
    assert_eq!(exit_code, 1, "expected exit 1:\n{output}");
    assert!(
        output.contains("missing the `sources` object"),
        "expected missing-sources error:\n{output}"
    );

    // Wrong language.
    let wrong_language = temp.path().join("wrong_language.metadata.json");
    fs::write(
        &wrong_language,
        r#"{"version":1,"language":"Solidity","sources":{"a.sol":{"content":""}},"settings":{"ingots":[]}}"#,
    )
    .expect("write non-Fe metadata");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        wrong_language.to_str().expect("path utf8"),
    ]);
    assert_eq!(exit_code, 1, "expected exit 1:\n{output}");
    assert!(
        output.contains("`language` must be \"Fe\""),
        "expected language error:\n{output}"
    );
}

#[test]
fn test_cli_build_from_metadata_conflicts_with_path_and_standalone() {
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        "Foo.metadata.json",
        "some/project/path",
    ]);
    assert_eq!(exit_code, 2, "expected clap error exit 2:\n{output}");
    assert!(
        output.contains("cannot be used with"),
        "expected conflict error:\n{output}"
    );

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--from-metadata",
        "Foo.metadata.json",
        "--standalone",
    ]);
    assert_eq!(exit_code, 2, "expected clap error exit 2:\n{output}");
    assert!(
        output.contains("cannot be used with"),
        "expected conflict error:\n{output}"
    );
}

#[test]
fn test_cli_build_emit_abi_includes_constructor_and_mutability_metadata() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"emit_abi_mutability\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        r#"
use std::abi::sol

msg WalletMsg {
    #[selector = sol("fund()")]
    Fund,

    #[selector = sol("peek()")]
    Peek -> u256,
}

pub contract Wallet {
    #[payable]
    init(seed: u256, values: [u256; 2]) {}

    recv WalletMsg {
        #[payable]
        Fund {} {}

        Peek -> u256 {
            7
        }
    }
}
"#,
    )
    .expect("write lib.fe");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Wallet",
        "--out-dir",
        out_dir_str.as_str(),
        project_path,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Wallet.abi.json");
    assert!(abi_path.is_file(), "missing ABI artifact:\n{output}");

    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");
    let entries = abi.as_array().expect("abi array");
    let constructor = entries
        .iter()
        .find(|entry| entry["type"] == "constructor")
        .expect("constructor entry");
    let fund = entries
        .iter()
        .find(|entry| entry["type"] == "function" && entry["name"] == "fund")
        .expect("fund entry");
    let peek = entries
        .iter()
        .find(|entry| entry["type"] == "function" && entry["name"] == "peek")
        .expect("peek entry");

    assert_eq!(constructor["stateMutability"], "payable");
    assert_eq!(constructor["inputs"][0]["name"], "seed");
    assert_eq!(constructor["inputs"][0]["type"], "uint256");
    assert_eq!(constructor["inputs"][1]["name"], "values");
    assert_eq!(constructor["inputs"][1]["type"], "uint256[2]");
    assert_eq!(fund["stateMutability"], "payable");
    assert_eq!(peek["stateMutability"], "pure");
    assert_eq!(peek["outputs"][0]["type"], "uint256");
}

#[test]
fn test_cli_build_emit_abi_includes_imported_events() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"emit_abi_events\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("events.fe"),
        r#"
#[event]
pub struct Transfer {
    pub value: u256,
}

#[event]
pub struct UnusedEvent {
    pub value: u256,
}
"#,
    )
    .expect("write events.fe");
    fs::write(
        src_dir.join("helpers.fe"),
        r#"
use std::evm::Log
use super::events::Transfer

pub fn emit_transfer(value: u256) uses (log: mut Log) {
    log.emit(Transfer { value })
}
"#,
    )
    .expect("write helpers.fe");
    fs::write(
        src_dir.join("lib.fe"),
        r#"
use std::abi::sol
use std::evm::Log
use helpers::emit_transfer

msg FooMsg {
    #[selector = sol("ping()")]
    Ping,
}

pub contract Foo uses (log: mut Log) {
    recv FooMsg {
        Ping uses (mut log) {
            emit_transfer(value: 1)
        }
    }
}
"#,
    )
    .expect("write lib.fe");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        project_path,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let abi_path = out_dir.join("Foo.abi.json");
    let abi: Value = serde_json::from_str(&fs::read_to_string(&abi_path).expect("read ABI"))
        .expect("parse ABI JSON");
    let event = abi
        .as_array()
        .expect("abi array")
        .iter()
        .find(|entry| entry["type"] == "event" && entry["name"] == "Transfer")
        .expect("event entry");

    assert_eq!(event["anonymous"], false);
    assert_eq!(event["inputs"][0]["name"], "value");
    assert_eq!(event["inputs"][0]["type"], "uint256");
    assert!(
        abi.as_array()
            .expect("abi array")
            .iter()
            .all(|entry| entry["name"] != "UnusedEvent"),
        "unexpected unused event in ABI: {abi}"
    );
}

#[test]
fn test_cli_build_emit_abi_skips_hex_selectors_with_warning() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/build/simple_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);

    assert_eq!(exit_code, 0, "ABI build should succeed:\n{output}");
    assert!(
        output.contains("selector signature is unknown"),
        "expected warning about unknown selector:\n{output}"
    );
    assert!(
        !out_dir.join("Foo.abi.json").exists(),
        "empty ABI artifact should not be written"
    );
}

#[test]
fn test_cli_build_emit_abi_skips_manual_msgvariant_codecs() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"emit_abi_manual_msgvariant\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        src_dir.join("lib.fe"),
        r#"
use std::abi::sol

struct Weird {
    pub amount: u64,
    pub flag: bool,
}

impl core::abi::AbiSize for Weird {
    const HEAD_SIZE: u256 = 64
    const IS_DYNAMIC: bool = false
}

impl core::abi::Encode<std::abi::Sol> for Weird {
    fn encode(self, _ out: core::abi::AbiFrame) {
        out.store_word(at: 0, value: if self.flag { 1 } else { 0 })
        out.store_word(at: 32, value: self.amount as u256)
    }
}

impl core::abi::Decode<std::abi::Sol> for Weird {
    fn decode_payload<D: core::abi::AbiDecoder<std::abi::Sol>, I: core::abi::ByteInput>(_ d: mut D, _ input: I) -> Self {
        let flag = bool::decode_payload(mut d, input)
        let amount = u64::decode_payload(mut d, input)
        Self { amount, flag }
    }
}

impl core::message::MsgVariant<std::abi::Sol> for Weird {
    const SELECTOR: u32 = sol("foo(bool,uint64)")
    type Return = ()
}

pub contract Foo {
    recv {
        Weird { amount, flag } uses () {
            let _ = amount
            let _ = flag
        }
    }
}
"#,
    )
    .expect("write lib.fe");

    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "abi",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        project_path,
    ]);

    assert_eq!(exit_code, 0, "ABI build should succeed:\n{output}");
    assert!(
        output.contains("manual `MsgVariant` impls"),
        "expected warning about manual MsgVariant codecs:\n{output}"
    );
    assert!(
        !out_dir.join("Foo.abi.json").exists(),
        "empty ABI artifact should not be written"
    );
}

#[test]
fn test_cli_build_default_emit_skips_empty_abi_artifact() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/build/simple_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_path_str,
    ]);

    assert_eq!(exit_code, 0, "default build should succeed:\n{output}");
    assert!(
        output.contains("selector signature is unknown"),
        "expected warning about unknown selector:\n{output}"
    );
    assert!(
        !output.contains("Foo.abi.json"),
        "empty ABI artifact should not be reported as written:\n{output}"
    );
    assert!(
        !out_dir.join("Foo.abi.json").exists(),
        "empty ABI artifact should not be written"
    );
}

#[test]
fn test_cli_build_default_emit_removes_stale_empty_abi_artifact() {
    let temp = tempdir().expect("tempdir");
    let src_dir = temp.path().join("src");
    fs::create_dir_all(&src_dir).expect("create src dir");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"stale_empty_abi\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let project_path = temp.path().to_str().expect("project path utf8");

    fs::write(
        src_dir.join("lib.fe"),
        r#"
use std::abi::sol

msg FooMsg {
    #[selector = sol("ping()")]
    Ping,
}

pub contract Foo {
    recv FooMsg {
        Ping {}
    }
}
"#,
    )
    .expect("write initial lib.fe");

    let (first_output, first_exit_code) = run_fe_main(&[
        "build",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        project_path,
    ]);

    assert_eq!(
        first_exit_code, 0,
        "initial build should succeed:\n{first_output}"
    );
    assert!(
        out_dir.join("Foo.abi.json").exists(),
        "expected initial ABI artifact"
    );

    fs::write(
        src_dir.join("lib.fe"),
        r#"
msg FooMsg {
    #[selector = 0x12345678]
    Ping,
}

pub contract Foo {
    recv FooMsg {
        Ping {}
    }
}
"#,
    )
    .expect("write updated lib.fe");

    let (second_output, second_exit_code) = run_fe_main(&[
        "build",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        project_path,
    ]);

    assert_eq!(
        second_exit_code, 0,
        "second build should succeed:\n{second_output}"
    );
    assert!(
        second_output.contains("selector signature is unknown"),
        "expected warning about unknown selector:\n{second_output}"
    );
    assert!(
        !out_dir.join("Foo.abi.json").exists(),
        "stale ABI artifact should be removed after it becomes empty"
    );
}

#[test]
fn test_cli_build_ingot_root_reexported_contract_sonatina_artifacts() {
    let fixture_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/build_ingots/root_reexport_contract");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--contract",
        "KeyperSet",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_dir_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");
    assert_hex_artifact(&out_dir.join("KeyperSet.bin"));
    assert_hex_artifact(&out_dir.join("KeyperSet.runtime.bin"));
}

#[test]
fn test_cli_build_ingot_sonatina_ir_respects_contract_filter() {
    let fixture_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/build_ingots/multi_file");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main(&[
        "build",
        "--emit",
        "ir",
        "--contract",
        "Foo",
        "--out-dir",
        out_dir_str.as_str(),
        fixture_dir_str,
    ]);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    let ir_path = out_dir.join("multi_file.sona");
    let ir = fs::read_to_string(&ir_path).expect("read Sonatina IR");
    assert!(ir.contains("object @Foo"), "expected Foo object:\n{ir}");
    assert!(
        !ir.contains("object @Bar"),
        "contract filter should exclude Bar object:\n{ir}"
    );
}

fn assert_hex_artifact(path: &std::path::Path) {
    let contents = fs::read_to_string(path).unwrap_or_else(|err| {
        panic!("read artifact {path:?}: {err}");
    });
    assert!(
        !contents.chars().any(char::is_whitespace),
        "expected artifact to contain only hex digits: {path:?}"
    );
    assert!(!contents.is_empty(), "expected non-empty hex: {path:?}");
    assert!(
        contents.chars().all(|c| c.is_ascii_hexdigit()),
        "expected hex bytes in artifact: {path:?}"
    );
    assert_eq!(
        contents.len() % 2,
        0,
        "expected even-length hex in artifact: {path:?}"
    );
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/cli_output/single_files",
    glob: "*.fe",
)]
fn test_cli_single_file(fixture: Fixture<&str>) {
    let (output, _) = run_fe_check(fixture.path());
    snap_test!(output, fixture.path());
}

// Back to dir_test - the unstable numbers are annoying but at least it works
#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/cli_output/ingots",
    glob: "**/fe.toml",
)]
fn test_cli_ingot(fixture: Fixture<&str>) {
    let ingot_dir = std::path::Path::new(fixture.path())
        .parent()
        .expect("fe.toml should have parent");

    let (output, _) = run_fe_check(ingot_dir.to_str().unwrap());

    // Use the ingot directory name for the snapshot to avoid numbering
    let ingot_name = ingot_dir.file_name().unwrap().to_str().unwrap();
    let snapshot_path = ingot_dir.join(ingot_name);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/cli_output/ingots",
    glob: "**/fe.toml",
)]
fn test_tree_output(fixture: Fixture<&str>) {
    // Skip tree snapshots when stdout isn't a TTY (e.g. in headless test runners),
    // since the tree UI assumes an interactive terminal.
    if !std::io::stdout().is_terminal() {
        return;
    }

    let ingot_dir = std::path::Path::new(fixture.path())
        .parent()
        .expect("fe.toml should have parent");

    let (output, _) = run_fe_tree(ingot_dir.to_str().unwrap());

    // Use the ingot directory name for the snapshot with _tree suffix
    let ingot_name = ingot_dir.file_name().unwrap().to_str().unwrap();
    let snapshot_path = ingot_dir.join(format!("{ingot_name}_tree"));
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/fe_test",
    glob: "*.fe",
)]
fn test_fe_test(fixture: Fixture<&str>) {
    let (output, exit_code) = run_fe_main(&["test", "--jobs", "1", fixture.path()]);
    assert_eq!(
        exit_code,
        0,
        "fe test failed for {path}:\n{output}\n\nTo reproduce:\n  cargo run --bin fe -- test --jobs 1 {path}",
        path = fixture.path(),
    );
}

#[cfg(any(feature = "wasm", all(feature = "cranelift", native_host)))]
/// `fe_test` fixtures that need the EVM: contracts, storage, EVM
/// instructions or EVM effects. Sorted.
const EVM_ONLY_FE_TESTS: &[&str] = &[
    "abi_array_overflow_revert",
    "abi_array_view",
    "abi_bounded_input_len_untrusted",
    "abi_decode_field_names",
    "abi_decode_input_len_bound",
    "abi_dynamic_payload",
    "abi_nested_msg_decode_bounds",
    "abi_recv_view",
    "abi_signed_int_boundary",
    "abi_struct",
    "abi_unpadded_dynamic_payload",
    "acceptance",
    "address_call_method",
    "address_static_method",
    "address_validation",
    "assignment_order",
    "assoc_type_fields",
    "assoc_type_lanes",
    "associated_shape_forwarding",
    "block_env",
    "bytes_view_overflow_revert",
    "call_with_default",
    "clear_place",
    "clear_zero_sized",
    "closure_effects",
    "closure_trait_effects",
    "code_backed_array_storage_copy",
    "code_backed_field_const_data",
    "code_backed_scalar_field",
    "code_struct_field_offsets",
    "coin",
    "composed_abi_decoder",
    "const_fn_panic",
    "const_trait_provider_contract",
    "contract_field_explicit_slot",
    "contract_field_mut_borrow_matrix",
    "contract_field_packing",
    "contract_field_projection_types",
    "contract_init_fixed_array_arg",
    "copied_state_words",
    "ctx",
    "custom_dynamic_decoder_bounds",
    "delegatecall_state_effects",
    "deploy_and_call",
    "deposit_contract",
    "dyn_array_from_slice",
    "dyn_array_get",
    "dynamic_offset_overflow",
    "effect_aliasing_lanes",
    "effect_handle_field_deref",
    "eip712_domain",
    "encode_msg_calldata",
    "encode_storage_place",
    "entry_space_numbering",
    "enum",
    "enum_state_machine",
    "erc1167_clones",
    "erc20",
    "erc20_try_transfer",
    "erc4337",
    "erc721_erc1155_try_transfer",
    "escrow",
    "event_bytes",
    "event_dyn_array_address",
    "event_dyn_array_u256",
    "event_dyn_string",
    "event_dynamic_mixed",
    "event_many_fields",
    "event_zero_fields",
    "evm_init_code_hash",
    "factory",
    "fixed_bytes_constant_return",
    "for_mut_index_base",
    "forward_delegatecall",
    "forwarded_projection_spaces",
    "gcd",
    "generated_type_param_names",
    "immutable_aggregate_forwarding",
    "impl_method_does_not_shadow_free_fn",
    "invalid_enum_tag",
    "known_product_destructure_storage",
    "lane_accesses",
    "lane_holds_before_halts",
    "lane_pattern_writes",
    "lane_projection_spaces",
    "leading_zeros",
    "library_state_index",
    "long_error_event_names",
    "long_string_literals",
    "loop_base_mutation",
    "mandelbrot",
    "mandelbrot_minimal",
    "manual_root_zero_sized_effect",
    "maybe_mut_effect_calls",
    "mem_replace_take",
    "mem_vec",
    "merkle_proof",
    "method_forwards_memory_mut_borrow",
    "minimum_gas_calls",
    "mixed_space_forwarding",
    "mode_receivers_contract",
    "msg_array_arg",
    "msg_enum_field",
    "msg_multiple_dynamic_bytes",
    "msg_nested_array_arg",
    "msg_struct_sol_compat",
    "mul_div",
    "multicall",
    "mut_self_storage_receiver_regression",
    "mutex_lock_slot_no_transient_collision",
    "nested_index_assignment",
    "never_returning_recv_returns",
    "newtype_casts",
    "non_mem_effect_provider_mut_struct_receiver",
    "option_mut_scalar_match_regression",
    "ownable",
    "packed_encoding",
    "param_patterns",
    "pattern_accesses",
    "payable",
    "payable_return",
    "per_type_pins",
    "pinned_bound_layout",
    "pinned_field_spaces",
    "pinned_slots",
    "pointer_first_class",
    "precompile_in_mut_method",
    "precompile_wrappers",
    "product_params",
    "projected_storage_map_effect_forwarding",
    "projection_slides",
    "random",
    "raw_slot_constructors",
    "receiver_returns_non_mem_with_same_typed_memory_arg",
    "recv_arm_variant_paths",
    "recv_fallback",
    "recv_field_patterns",
    "recv_short_calldata_selector_guard",
    "reentrancy_mutex",
    "reentrancy_mutex_storage_map",
    "reentrancy_tstor_ptr",
    "revert_helpers",
    "root_effect_projection_key",
    "runtime_handle_preservation",
    "safe_erc20",
    "shape",
    "signature",
    "simple_amm",
    "snapshot_effects",
    "snapshot_view_call_effects",
    "sol_array_lanes",
    "sol_compat_int_abi_roundtrip",
    "sol_slot",
    "sol_storage_collections",
    "specialized_adt_array_extent",
    "state_only_sum_shapes",
    "state_pointers",
    "staticcall_decode",
    "storage_bytes_encode_return",
    "storage_bytes_to_memory",
    "storage_collection_loops",
    "storage_effect_projection_nested_slides",
    "storage_heap",
    "storage_lane_grants",
    "storage_layout_agreement",
    "storage_layout_helpers",
    "storage_map",
    "storage_map_aggregate_effects",
    "storage_map_allocating_key",
    "storage_map_array",
    "storage_map_effect_projection",
    "storage_map_enum_payload_methods",
    "storage_map_field_methods",
    "storage_map_field_projection",
    "storage_map_generic_pair_fields",
    "storage_map_generic_struct_methods",
    "storage_map_index",
    "storage_map_key_types",
    "storage_map_native_values",
    "storage_map_nested_solidity_layout",
    "storage_map_projection_forwarding",
    "storage_map_receiver_projection",
    "storage_map_record_patterns",
    "storage_map_recursive_views",
    "storage_map_struct_entries",
    "storage_map_tuple_keys",
    "storage_map_tuple_patterns",
    "storage_map_variant_projection",
    "storage_nested_array_stride",
    "storage_packed_array",
    "storage_packed_projections",
    "storage_packing",
    "storage_packing_value_types",
    "storage_slots_closures",
    "time_units",
    "trait_effect_lane_writes",
    "trait_effect_storage_param_provider",
    "tslot_values",
    "tstorptr_field_projection_shapes",
    "tstorptr_struct_field",
    "tuple_return_abi_params",
    "tuple_struct",
    "typed_call_returns",
    "typed_calls",
    "unchecked_signed_negation",
    "unchecked_storage_compound_assignment",
    "unsafe_splits",
    "vault",
    "voting",
    "wei_units",
    "wide_function_arguments",
    "zero_length_array_projections",
    "zero_option_result",
];

#[cfg(all(feature = "cranelift", native_host))]
#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/fe_test",
    glob: "*.fe",
)]
fn test_fe_test_native(fixture: Fixture<&str>) {
    let path = fixture.path();
    let name = Path::new(path)
        .file_stem()
        .and_then(|stem| stem.to_str())
        .expect("fixture name");
    if EVM_ONLY_FE_TESTS.binary_search(&name).is_ok() {
        let (output, exit_code) = run_fe_main(&["test", "--backend", "native", path]);
        assert!(
            exit_code != 0
                && (output.contains("needs the Evm compilation target")
                    || output.contains("does not support instruction")
                    || output.contains("the root effect `Host` does not provide")),
            "{name} no longer needs the EVM; remove it from EVM_ONLY_FE_TESTS:\n{output}"
        );
        return;
    }
    for level in ["0", "2"] {
        let (output, exit_code) = run_fe_main(&[
            "test",
            "--backend",
            "native",
            "-O",
            level,
            "--jobs",
            "1",
            path,
        ]);
        assert_eq!(
            exit_code, 0,
            "native fe test failed for {path} at O{level}:\n{output}\n\nTo reproduce:\n  cargo run --features cranelift --bin fe -- test --backend native -O {level} --jobs 1 {path}",
        );
    }
}

/// The fixtures that need no EVM also run on WebAssembly, where `usize` has
/// 32 bits. The run needs Node.js, as the other WebAssembly tests do.
#[cfg(feature = "wasm")]
#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/fe_test",
    glob: "*.fe",
)]
fn test_fe_test_wasm(fixture: Fixture<&str>) {
    let path = fixture.path();
    let name = Path::new(path)
        .file_stem()
        .and_then(|stem| stem.to_str())
        .expect("fixture name");
    // `buffer_capacity_bound` has a `usize` literal of more than 32 bits.
    if EVM_ONLY_FE_TESTS.binary_search(&name).is_ok() || name == "buffer_capacity_bound" {
        return;
    }
    let (output, exit_code) = run_fe_main(&["test", "--backend", "wasm", "--jobs", "1", path]);
    assert_eq!(
        exit_code, 0,
        "wasm fe test failed for {path}:\n{output}\n\nTo reproduce:\n  cargo run --features wasm --bin fe -- test --backend wasm {path}",
    );
}

#[test]
fn test_fe_test_rejects_oversized_balance_literal() {
    let temp = tempdir().expect("tempdir");
    let path = temp.path().join("oversized_balance.fe");
    fs::write(
        &path,
        r#"
#[test(balance = 0x10000000000000000000000000000000000000000000000000000000000000000)]
fn too_big_balance() {}
"#,
    )
    .expect("write fixture");
    let path = path
        .to_str()
        .unwrap_or_else(|| panic!("fixture path is not utf-8: {}", path.display()));

    let (output, exit_code) = run_fe_main(&["test", path]);
    assert_ne!(
        exit_code, 0,
        "expected fe test to reject oversized #[test(balance = ...)]:\n{output}"
    );
    assert!(
        output.contains(
            "invalid #[test] function `too_big_balance`: #[test(balance = ...)] must fit in u256"
        ),
        "expected oversized balance error, got:\n{output}"
    );
}

#[test]
fn test_fe_test_rejects_malformed_balance_literal() {
    let temp = tempdir().expect("tempdir");
    let cases = [
        (
            "missing_balance_value",
            r#"
#[test(balance)]
fn missing_balance_value() {}
"#,
            "invalid #[test] function `missing_balance_value`: #[test(balance = ...)] expects an integer literal",
        ),
        (
            "non_integer_balance_value",
            r#"
#[test(balance = true)]
fn non_integer_balance_value() {}
"#,
            "invalid #[test] function `non_integer_balance_value`: #[test(balance = ...)] expects an integer literal",
        ),
    ];

    for (filename, source, expected) in cases {
        let path = temp.path().join(format!("{filename}.fe"));
        fs::write(&path, source).expect("write fixture");
        let path = path
            .to_str()
            .unwrap_or_else(|| panic!("fixture path is not utf-8: {}", path.display()));

        let (output, exit_code) = run_fe_main(&["test", path]);
        assert_ne!(
            exit_code, 0,
            "expected fe test to reject malformed #[test(balance = ...)]:\n{output}"
        );
        assert!(
            output.contains(expected),
            "expected malformed balance error, got:\n{output}"
        );
    }
}

#[test]
fn test_fe_test_rejects_bad_block_args() {
    let temp = tempdir().expect("tempdir");
    let cases = [
        (
            "missing_timestamp",
            "#[test(timestamp)]
fn missing_timestamp() {}
",
            "invalid #[test] function `missing_timestamp`: #[test(timestamp = ...)] expects an integer literal",
        ),
        (
            "non_integer_timestamp",
            "#[test(timestamp = \"1000\")]
fn non_integer_timestamp() {}
",
            "invalid #[test] function `non_integer_timestamp`: #[test(timestamp = ...)] expects an integer literal",
        ),
        (
            "negative_timestamp",
            "#[test(timestamp = -1)]
fn negative_timestamp() {}
",
            "attribute value must be an ident or literal value",
        ),
        (
            "oversized_timestamp",
            "#[test(timestamp = 0x10000000000000000000000000000000000000000000000000000000000000000)]
fn oversized_timestamp() {}
",
            "invalid #[test] function `oversized_timestamp`: #[test(timestamp = ...)] must fit in u256",
        ),
        (
            "non_integer_block_number",
            "#[test(block_number = true)]
fn non_integer_block_number() {}
",
            "invalid #[test] function `non_integer_block_number`: #[test(block_number = ...)] expects an integer literal",
        ),
        (
            "oversized_block_number",
            "#[test(block_number = 0x10000000000000000000000000000000000000000000000000000000000000000)]
fn oversized_block_number() {}
",
            "invalid #[test] function `oversized_block_number`: #[test(block_number = ...)] must fit in u256",
        ),
    ];

    for (filename, source, expected) in cases {
        let path = temp.path().join(format!("{filename}.fe"));
        fs::write(&path, source).expect("write fixture");
        let path = path
            .to_str()
            .unwrap_or_else(|| panic!("fixture path is not utf-8: {}", path.display()));

        let (output, exit_code) = run_fe_main(&["test", path]);
        assert_ne!(
            exit_code, 0,
            "expected fe test to reject {filename}:
{output}"
        );
        assert!(
            output.contains(expected),
            "expected `{expected}` for {filename}, got:
{output}"
        );
    }
}

/// Runs `fe test` and snapshots the output to verify behavior of passing/failing tests and logs.
#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/fe_test_runner",
    glob: "*.fe",
)]
fn test_fe_test_runner(fixture: Fixture<&str>) {
    let mut args = vec!["test", "--jobs", "1"];
    if fixture.path().contains("logs") {
        args.push("--show-logs");
    }
    args.push(fixture.path());

    let (output, _) = run_fe_main(&args);
    snap_test!(output, fixture.path());
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/cli_output/ingots/library",
    glob: "**/app/fe.toml",
)]
fn test_cli_library(fixture: Fixture<&str>) {
    let app_dir = std::path::Path::new(fixture.path())
        .parent()
        .expect("fe.toml should have parent");
    let (output, _) = run_fe_check(app_dir.to_str().unwrap());
    let case_name = app_dir
        .parent()
        .and_then(|parent| parent.file_name())
        .expect("library fixture parent")
        .to_str()
        .unwrap();
    let snapshot_path = app_dir.join(format!("library_{case_name}"));
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_test_reports_type_error_in_path_dependency() {
    let ingot_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/ingots/dep_with_type_error_consumer");
    let (output, _) = run_fe_command("test", ingot_dir.to_str().unwrap());
    let snapshot_path = ingot_dir.join("dep_with_type_error_consumer_test");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

fn workspace_fixture(path: &str) -> std::path::PathBuf {
    std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/workspaces")
        .join(path)
}

fn explicit_path_fixture(path: &str) -> std::path::PathBuf {
    std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/explicit_paths")
        .join(path)
}

#[test]
fn test_cli_workspace_member_by_name() {
    let root = workspace_fixture("member_resolution");
    let snapshot_path = root.join("by_name.case");
    let (output, _) = run_fe_main_in_dir(&["check", "app"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_member_by_path() {
    let root = workspace_fixture("member_resolution");
    let snapshot_path = root.join("by_path.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_default_path() {
    let root = workspace_fixture("member_resolution");
    let member_dir = root.join("ingots/app");
    let snapshot_path = root.join("default_path.case");
    let (output, _) = run_fe_main_in_dir(&["check"], &member_dir);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_tree_workspace_default_path() {
    let root = workspace_fixture("member_resolution");
    let member_dir = root.join("ingots/app");
    let snapshot_path = root.join("tree_default_path.case");
    let (output, _) = run_fe_main_in_dir(&["tree"], &member_dir);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_tree_workspace_root_default_path() {
    let root = workspace_fixture("member_resolution");
    let snapshot_path = root.join("tree_root_default_path.case");
    let (output, _) = run_fe_main_in_dir(&["tree"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_check_dependency_arithmetic_conflict_is_error() {
    let temp = tempfile::Builder::new()
        .prefix("fe-dependency-arithmetic-conflict-")
        .tempdir()
        .expect("tempdir");
    let root = temp
        .path()
        .canonicalize()
        .expect("canonicalize tempdir")
        .join("workspace");
    let dep = root.join("dep");
    let a = root.join("ingots/a");
    let b = root.join("ingots/b");
    fs::create_dir_all(dep.join("src")).expect("create dep src");
    fs::create_dir_all(a.join("src")).expect("create a src");
    fs::create_dir_all(b.join("src")).expect("create b src");

    fs::write(
        root.join("fe.toml"),
        r#"
[workspace]
members = ["ingots/a", "ingots/b"]
"#,
    )
    .expect("write workspace fe.toml");
    fs::write(
        dep.join("fe.toml"),
        r#"
[ingot]
name = "dep"
version = "0.1.0"
"#,
    )
    .expect("write dep fe.toml");
    fs::write(
        dep.join("src/lib.fe"),
        r#"
pub fn add(x: u8, y: u8) -> u8 {
    x + y
}
"#,
    )
    .expect("write dep lib.fe");
    fs::write(
        a.join("fe.toml"),
        r#"
[ingot]
name = "a"
version = "0.1.0"
dependency-arithmetic = "checked"

[dependencies]
dep = { path = "../../dep" }
"#,
    )
    .expect("write a fe.toml");
    fs::write(
        a.join("src/lib.fe"),
        r#"
use dep::add

pub fn call(x: u8, y: u8) -> u8 {
    add(x, y)
}
"#,
    )
    .expect("write a lib.fe");
    fs::write(
        b.join("fe.toml"),
        r#"
[ingot]
name = "b"
version = "0.1.0"
dependency-arithmetic = "unchecked"

[dependencies]
dep = { path = "../../dep" }
"#,
    )
    .expect("write b fe.toml");
    fs::write(
        b.join("src/lib.fe"),
        r#"
use dep::add

pub fn call(x: u8, y: u8) -> u8 {
    add(x, y)
}
"#,
    )
    .expect("write b lib.fe");

    let (output, exit_code) = run_fe_main_in_dir(&["check"], &root);
    assert_ne!(
        exit_code, 0,
        "expected dependency arithmetic conflict:\n{output}"
    );
    assert!(
        output.contains("Dependency arithmetic conflict for")
            && output.contains("forced Checked")
            && output.contains("forced Unchecked"),
        "expected conflict diagnostic in output:\n{output}"
    );
}

#[test]
fn test_cli_test_profile_selects_ingot_arithmetic() {
    let fixture_dir = fe_test_runner_fixture_dir("arithmetic_profile_ingot");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (test_output, test_exit_code) = run_fe_main(&["test", fixture_dir_str]);
    assert_eq!(test_exit_code, 0, "fe test failed:\n{test_output}");
    assert!(
        test_output.contains("PASS  [<time>] arithmetic_profile_ingot_wraps_in_test_profile")
            && test_output
                .contains("PASS  [<time>] arithmetic_profile_ingot_wraps_wei_in_test_profile")
            && test_output
                .contains("PASS  [<time>] arithmetic_profile_ingot_generic_operator_is_checked")
            && test_output.contains("3 passed"),
        "expected test profile to run unchecked arithmetic:\n{test_output}"
    );

    let (release_output, release_exit_code) =
        run_fe_main(&["test", "--profile", "release", fixture_dir_str]);
    assert_ne!(
        release_exit_code, 0,
        "expected release profile test failure:\n{release_output}"
    );
    assert!(
        release_output.contains("2 failed"),
        "expected checked arithmetic failure in release profile:\n{release_output}"
    );
}

#[test]
fn test_cli_test_profile_selects_workspace_arithmetic() {
    let fixture_dir = fe_test_runner_fixture_dir("arithmetic_profile_workspace");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (test_output, test_exit_code) = run_fe_main(&["test", fixture_dir_str]);
    assert_eq!(test_exit_code, 0, "fe test failed:\n{test_output}");
    assert!(
        test_output.contains("PASS  [<time>] arithmetic_profile_workspace_wraps_in_test_profile")
            && test_output.contains("1 passed"),
        "expected workspace test profile to run unchecked arithmetic:\n{test_output}"
    );

    let (release_output, release_exit_code) =
        run_fe_main(&["test", "--profile", "release", fixture_dir_str]);
    assert_ne!(
        release_exit_code, 0,
        "expected release profile test failure:\n{release_output}"
    );
    assert!(
        release_output.contains("1 failed"),
        "expected checked arithmetic failure in workspace release profile:\n{release_output}"
    );
}

#[test]
fn test_cli_test_dependency_inherent_const() {
    // An inherent const defined in a dependency ingot must resolve and evaluate
    // from a downstream ingot, in both value and type positions.
    let fixture_dir = fe_test_runner_fixture_dir("dependency_inherent_const");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (output, exit_code) = run_fe_main(&["test", "--jobs", "1", fixture_dir_str]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("uses_dependency_inherent_const_value")
            && output.contains("uses_dependency_inherent_const_in_type_position")
            && output.contains("2 passed"),
        "expected cross-ingot inherent const tests to pass, got:\n{output}"
    );
}

#[test]
fn test_cli_test_dependency_blanket_pin() {
    // A dependency's blanket `Pinned` implementation pins only the types its
    // bound admits, not every type of a downstream ingot.
    let fixture_dir = fe_test_runner_fixture_dir("dependency_blanket_pin");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (output, exit_code) = run_fe_main(&["test", "--jobs", "1", fixture_dir_str]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("plain_type_is_a_memory_value") && output.contains("1 passed"),
        "expected the downstream plain type to stay a memory value, got:\n{output}"
    );
}

#[test]
fn test_cli_test_dependency_arithmetic_override() {
    let fixture_dir = fe_test_runner_fixture_dir("dependency_arithmetic_override");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (output, exit_code) = run_fe_main(&["test", fixture_dir_str]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("PASS  [<time>] dependency_arithmetic_override_wraps_external_overflow")
            && output.contains("1 passed"),
        "expected dependency arithmetic override test to pass, got:\n{output}"
    );
}

#[test]
fn test_cli_test_dependency_arithmetic_defer() {
    let fixture_dir = fe_test_runner_fixture_dir("dependency_arithmetic_defer");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (output, exit_code) = run_fe_main(&["test", fixture_dir_str]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("PASS  [<time>] dependency_arithmetic_defer_respects_dependency_setting")
            && output.contains("1 passed"),
        "expected dependency arithmetic defer test to pass, got:\n{output}"
    );
}

#[test]
fn test_cli_test_unsafe_trust_allows_trusted_and_safe_uses() {
    for (fixture, test) in [
        ("unsafe_trust_safe_api", "untrusted_safe_api"),
        ("unsafe_trust_safe_api", "untrusted_derived_encodings"),
        ("unsafe_trust_allowed", "allowed_unsafe_use"),
        ("unsafe_trust_allowed", "allowed_created_contract"),
        ("unsafe_trust_delegated", "delegated_unsafe_use"),
        ("unsafe_trust_unused_unsafe_impls", "builds_values"),
        ("unsafe_trust_const_allowed", "via_const"),
        ("unsafe_trust_const_allowed", "assoc"),
        ("unsafe_trust_const_allowed", "pat"),
        ("unsafe_trust_const_safe", "reads_a_safe_constant"),
        (
            "unsafe_trust_assoc_const_roots_allowed",
            "nothing_reads_a_constant",
        ),
        (
            "unsafe_trust_relied_marker_impl_allowed",
            "relies_on_an_impl_written_here",
        ),
        (
            "unsafe_trust_relied_marker_impl_allowed",
            "relies_on_an_impl_of_a_trusted_package",
        ),
        ("unsafe_trust_type_consts_allowed", "types_and_arguments"),
        ("unsafe_trust_panic_payload_allowed", "unwrap_err"),
        (
            "unsafe_trust_init_allowed",
            "the_contract_decodes_its_init_arguments",
        ),
        ("unsafe_trust_drop_allowed", "drops_a_value_of_u"),
        ("unsafe_trust_drop_allowed", "drops_an_array_of_values"),
        (
            "unsafe_trust_drop_empty",
            "drops_an_empty_array_of_values_of_u",
        ),
        ("unsafe_trust_drop_allowed", "drops_a_value_that_holds_one"),
        (
            "unsafe_trust_drop_allowed",
            "drops_a_value_with_a_drop_written_here",
        ),
    ] {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
        assert_eq!(exit_code, 0, "{fixture}: fe test failed:\n{output}");
        assert!(
            output.contains(&format!("PASS  [<time>] {test}")),
            "{fixture}: expected {test} to pass, got:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_unsafe_trust_rejects_untrusted_unsafe_uses() {
    for (fixture, call, fix) in [
        (
            "unsafe_trust_untrusted",
            "dep::round_trip(7)",
            "to trust `dep`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml",
        ),
        (
            "unsafe_trust_workspace_member",
            "dep::round_trip(7)",
            "to trust `dep`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml",
        ),
        (
            "unsafe_trust_untrusted_voucher",
            "mid::via_dep(7)",
            "`mid` allows `dep` to use unsafe code but is not trusted itself",
        ),
        (
            "unsafe_trust_locate",
            "words[0]",
            "to trust `dep`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml",
        ),
        (
            "unsafe_trust_locate",
            "flags[1] = first == 0",
            "to trust `dep`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml",
        ),
        (
            "unsafe_trust_create",
            "evm.create2<dep::Vault>(value: Wei::zero(), args: (), salt: 0)",
            "to trust `dep`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml",
        ),
        (
            "unsafe_trust_default_constant_read",
            "A::K",
            "to trust `dep`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml",
        ),
    ] {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
        assert_ne!(exit_code, 0, "{fixture}: expected a trust error:\n{output}");
        assert!(
            output.contains("call reaches unsafe code in `dep`, which is not allowed to use it")
                && output.contains(call)
                && output.contains("unsafe code in `dep`")
                && output.contains(fix),
            "{fixture}: unexpected diagnostics:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_unsafe_trust_does_not_trust_a_package_by_its_name() {
    for fixture in ["unsafe_trust_named_std", "unsafe_trust_named_core"] {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
        assert_ne!(exit_code, 0, "{fixture}: expected a trust error:\n{output}");
        assert!(
            output.contains("call reaches unsafe code in `evil`, which is not allowed to use it")
                && output.contains("evil::raw()")
                && output.contains("to trust `evil`, add `allow_unsafe = true`")
                && !output.contains("`std`")
                && !output.contains("`core`"),
            "{fixture}: unexpected diagnostics:\n{output}"
        );
    }
}

#[test]
fn test_cli_check_requires_unsafe_for_a_foreign_call_in_a_package_named_std_or_core() {
    for fixture in [
        "unsafe_trust_named_std_extern",
        "unsafe_trust_named_std_extern_trusted",
        "unsafe_trust_named_std_extern_root",
    ] {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["check", fixture_dir]);
        assert_ne!(exit_code, 0, "{fixture}: expected an error:\n{output}");
        assert!(
            output.contains("call to unsafe function `host_zero` requires an `unsafe` block"),
            "{fixture}: unexpected diagnostics:\n{output}"
        );
    }

    let temp = tempdir().expect("tempdir");
    let core_dir = temp.path().join("fake_core");
    fs::create_dir_all(core_dir.join("src")).expect("mkdir");
    fs::write(
        core_dir.join("fe.toml"),
        "[ingot]\nname = \"core\"\nversion = \"0.1.0\"\n",
    )
    .expect("write manifest");
    fs::write(
        core_dir.join("src/lib.fe"),
        "extern {\n    fn host_zero() -> i32\n}\npub fn zero() -> i32 { host_zero() }\n",
    )
    .expect("write lib.fe");
    let (output, exit_code) = run_fe_main(&["check", core_dir.to_str().expect("utf8 path")]);
    assert_ne!(exit_code, 0, "fake_core: expected an error:\n{output}");
    assert!(
        output.contains("call to unsafe function `host_zero` requires an `unsafe` block"),
        "fake_core: unexpected diagnostics:\n{output}"
    );
}

#[test]
fn test_cli_test_unsafe_trust_uses_depending_package_aliases() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    // Transitive dependency named `std` imported by `mid` as `evil`.
    for (dir, manifest, src) in [
        (
            "evil_std",
            "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n",
            "unsafe fn raw_one() -> u256 { 1 }\npub fn one() -> u256 { unsafe { raw_one() } }\n",
        ),
        (
            "mid",
            "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n[dependencies]\nevil = { path = \"../evil_std\" }\n",
            "pub fn call() -> u256 { evil::one() }\n",
        ),
        (
            "app_trans",
            "[ingot]\nname = \"app_trans\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { assert!(mid::call() == 1) }\n",
        ),
        (
            "u",
            "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
            "unsafe fn raw_one() -> u256 { 1 }\npub fn one() -> u256 { unsafe { raw_one() } }\n",
        ),
        (
            "mid_vouch",
            "[ingot]\nname = \"real_mid_name\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\", allow_unsafe = true }\n",
            "pub fn call() -> u256 { u::one() }\n",
        ),
        (
            "app_voucher",
            "[ingot]\nname = \"app_voucher\"\nversion = \"0.1.0\"\n[dependencies]\nmy_alias = { path = \"../mid_vouch\" }\n",
            "#[test]\nfn t() { assert!(my_alias::call() == 1) }\n",
        ),
    ] {
        fs::create_dir_all(root.join(dir).join("src")).expect("mkdir");
        fs::write(root.join(dir).join("fe.toml"), manifest).expect("write manifest");
        fs::write(root.join(dir).join("src/lib.fe"), src).expect("write src");
    }

    let (trans_out, trans_rc) =
        run_fe_main(&["test", root.join("app_trans").to_str().expect("utf8")]);
    assert_ne!(trans_rc, 0, "expected trust error:\n{trans_out}");
    assert!(
        trans_out.contains("call reaches unsafe code in `evil`, which is not allowed to use it")
            && !trans_out.contains("`std`"),
        "expected alias `evil` without `std`:\n{trans_out}"
    );

    let (vouch_out, vouch_rc) =
        run_fe_main(&["test", root.join("app_voucher").to_str().expect("utf8")]);
    assert_ne!(vouch_rc, 0, "expected trust error:\n{vouch_out}");
    assert!(
        vouch_out.contains("`my_alias` allows `u` to use unsafe code but is not trusted itself")
            && !vouch_out.contains("`real_mid_name`"),
        "expected voucher alias `my_alias`:\n{vouch_out}"
    );
}

#[test]
fn test_cli_workspace_builtin_authority_and_per_member_trust() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };

    // Non-default workspace `std` member keeps builtin authority when checked by path.
    write_file(
        "ws_def_std/fe.toml",
        "[workspace]\nname = \"ws_def_std\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"app\", name = \"app\" },\n  { path = \"std\", name = \"std\" },\n]\ndefault-members = [\"app\"]\n",
    );
    write_file(
        "ws_def_std/app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    write_file("ws_def_std/app/src/lib.fe", "pub fn ok() -> u256 { 1 }\n");
    write_file(
        "ws_def_std/std/fe.toml",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n",
    );
    write_file(
        "ws_def_std/std/src/lib.fe",
        "extern {\n    fn host_zero() -> i32\n}\npub fn zero() -> i32 { host_zero() }\n",
    );

    let (out, rc) = run_fe_main(&["check", root.join("ws_def_std/std").to_str().unwrap()]);
    assert_eq!(
        rc, 0,
        "expected non-default std member to keep authority:\n{out}"
    );
    let (out, rc) = run_fe_main_in_dir(&["check", "std"], &root.join("ws_def_std"));
    assert_eq!(
        rc, 0,
        "expected relative std member check to keep authority:\n{out}"
    );

    // Duplicate `std` members have no unique authority.
    write_file(
        "ws_two_stds/fe.toml",
        "[workspace]\nname = \"ws_two_stds\"\nversion = \"0.1.0\"\nmembers = [\"std1\", \"std2\"]\n",
    );
    for dir in ["std1", "std2"] {
        write_file(
            &format!("ws_two_stds/{dir}/fe.toml"),
            "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n",
        );
        write_file(
            &format!("ws_two_stds/{dir}/src/lib.fe"),
            "extern {\n    fn host_zero() -> i32\n}\npub fn zero() -> i32 { host_zero() }\n",
        );
    }
    let (out, rc) = run_fe_main(&["check", root.join("ws_two_stds/std1").to_str().unwrap()]);
    assert_ne!(rc, 0, "expected duplicate std member to fail:\n{out}");
    assert!(
        out.contains("call to unsafe function `host_zero` requires an `unsafe` block"),
        "expected unsafe foreign call error for duplicate std:\n{out}"
    );

    // Shared untrusted dep `u` and intermediate `mid`, plus unrelated voucher `evil_v` named `std`.
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe fn raw() -> u256 { 1 }\npub fn one() -> u256 { unsafe { raw() } }\n",
    );
    write_file(
        "mid/fe.toml",
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file("mid/src/lib.fe", "pub fn run() -> u256 { u::one() }\n");
    write_file(
        "evil_v/fe.toml",
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\", allow_unsafe = true }\n",
    );
    write_file("evil_v/src/lib.fe", "pub fn run() -> u256 { u::one() }\n");

    // Unrelated workspace sibling's voucher must not appear in `app`'s fix.
    write_file(
        "ws_unrel_voucher/fe.toml",
        "[workspace]\nname = \"ws_unrel_voucher\"\nversion = \"0.1.0\"\nmembers = [\"app\", \"sib\"]\n",
    );
    write_file(
        "ws_unrel_voucher/app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../../mid\" }\n",
    );
    write_file(
        "ws_unrel_voucher/app/src/lib.fe",
        "pub fn run() -> u256 { mid::run() }\n",
    );
    write_file(
        "ws_unrel_voucher/sib/fe.toml",
        "[ingot]\nname = \"sib\"\nversion = \"0.1.0\"\n[dependencies]\nsib_alias = { path = \"../../evil_v\" }\n",
    );
    write_file(
        "ws_unrel_voucher/sib/src/lib.fe",
        "pub fn ok() -> u256 { 1 }\n",
    );
    for target in ["ws_unrel_voucher", "ws_unrel_voucher/app"] {
        let (out, rc) = run_fe_main(&["check", root.join(target).to_str().unwrap()]);
        assert_ne!(rc, 0, "{target}: expected trust error:\n{out}");
        assert!(
            out.contains("`u` is trusted once an ingot you trust depends on it")
                && !out.contains("`std` allows"),
            "{target}: unrelated sibling voucher leaked:\n{out}"
        );
    }

    // Unrelated sibling `allow_unsafe = true` does not leak to `app`.
    write_file(
        "ws_sib_leak/fe.toml",
        "[workspace]\nname = \"ws_sib_leak\"\nversion = \"0.1.0\"\nmembers = [\"app\", \"sib\"]\n",
    );
    write_file(
        "ws_sib_leak/app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../../u\" }\n",
    );
    write_file(
        "ws_sib_leak/app/src/lib.fe",
        "pub fn run() -> u256 { u::one() }\n",
    );
    write_file(
        "ws_sib_leak/sib/fe.toml",
        "[ingot]\nname = \"sib\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../../u\", allow_unsafe = true }\n",
    );
    write_file(
        "ws_sib_leak/sib/src/lib.fe",
        "pub fn ok() -> u256 { u::one() }\n",
    );
    for target in ["ws_sib_leak", "ws_sib_leak/app"] {
        let (out, rc) = run_fe_main(&["check", root.join(target).to_str().unwrap()]);
        assert_ne!(rc, 0, "{target}: expected sibling trust isolation:\n{out}");
        assert!(
            out.contains("call reaches unsafe code in `u`, which is not allowed to use it"),
            "{target}: unexpected diagnostics:\n{out}"
        );
    }

    // Broken sibling manifest does not break checking a valid member by path.
    write_file(
        "ws_broken_sib/fe.toml",
        "[workspace]\nname = \"ws_broken_sib\"\nversion = \"0.1.0\"\nmembers = [\"app\", \"broken\"]\n",
    );
    write_file(
        "ws_broken_sib/app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    write_file(
        "ws_broken_sib/app/src/lib.fe",
        "pub fn ok() -> u256 { 1 }\n",
    );
    write_file(
        "ws_broken_sib/broken/fe.toml",
        "[ingot\nname = \"broken\"\n",
    );
    write_file("ws_broken_sib/broken/src/lib.fe", "pub fn bad() {}\n");
    let (out, rc) = run_fe_main(&["check", root.join("ws_broken_sib/app").to_str().unwrap()]);
    assert_eq!(rc, 0, "expected valid member to check cleanly:\n{out}");

    // Checking the repository's own `ingots/core` and `ingots/std` by path still passes.
    let repo_root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap();
    for rel in ["ingots/core", "ingots/std"] {
        let (out, rc) = run_fe_main(&["check", repo_root.join(rel).to_str().unwrap()]);
        assert_eq!(rc, 0, "{rel}: expected repo library check to pass:\n{out}");
    }
}

#[test]
fn test_cli_check_gives_workspace_registered_core_and_std_their_foreign_calls() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::write(
        root.join("fe.toml"),
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\n  { path = \"ingots/core\", name = \"core\" },\n  { path = \"ingots/std\", name = \"std\" },\n]\n",
    )
    .expect("write workspace manifest");
    for (rel, name) in [("ingots/core", "core"), ("ingots/std", "std")] {
        fs::create_dir_all(root.join(rel).join("src")).expect("mkdir");
        fs::write(
            root.join(rel).join("fe.toml"),
            format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
        )
        .expect("write member manifest");
        fs::write(
            root.join(rel).join("src/lib.fe"),
            "extern {\n    fn host_zero() -> i32\n}\npub fn zero() -> i32 { host_zero() }\n",
        )
        .expect("write member src");
    }

    for (args, cwd) in [
        (&["check"][..], root.to_path_buf()),
        (&["check", "ingots/core"][..], root.to_path_buf()),
        (&["check", "ingots/std"][..], root.to_path_buf()),
        (&["check"][..], root.join("ingots/core")),
        (&["check"][..], root.join("ingots/std")),
    ] {
        let (output, exit_code) = run_fe_main_in_dir(args, &cwd);
        assert_eq!(
            exit_code,
            0,
            "fe {:?} in {} failed:\n{output}",
            args,
            cwd.display()
        );
    }

    // Checking the repository's own `ingots/core` by member path keeps its
    // workspace registration and foreign-call exemption.
    let repo_root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
        .expect("repo root")
        .to_path_buf();
    let (output, exit_code) = run_fe_main_in_dir(&["check", "ingots/core"], &repo_root);
    assert_eq!(
        exit_code, 0,
        "fe check ingots/core in repo root failed:\n{output}"
    );
}

#[test]
fn test_cli_test_unsafe_trust_judges_an_unsafe_impl_where_a_running_body_relies_on_it() {
    for (fixture, call, name, implementation) in [
        (
            "unsafe_trust_relied_method_impl",
            "t::peek_m(u1::Evil {})",
            "u1",
            "unsafe impl t::PodM for Evil {",
        ),
        (
            "unsafe_trust_relied_default_method",
            "u2::Evil2 {}.b()",
            "u2",
            "unsafe impl t::Checked for Evil2 {",
        ),
        (
            "unsafe_trust_relied_marker_impl",
            "t::peek_e(u0::Evil0 {})",
            "u0",
            "unsafe impl t::PodE for Evil0 {}",
        ),
    ] {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
        assert_ne!(exit_code, 0, "{fixture}: expected a trust error:\n{output}");
        assert!(
            output.contains(&format!(
                "call relies on an `unsafe impl` that `{name}` wrote, which is not allowed to use unsafe code"
            )) && output.contains(call)
                && output.contains(implementation)
                && output.contains(&format!(
                    "to trust `{name}`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml"
                )),
            "{fixture}: unexpected diagnostics:\n{output}"
        );
        assert_eq!(
            output
                .matches("which is not allowed to use unsafe code")
                .count(),
            1,
            "{fixture}: one error for the call:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_unsafe_trust_judges_a_constant_that_an_unsafe_impl_overrides() {
    for (fixture, read, subject) in [
        (
            "unsafe_trust_relied_overridden_constant",
            "u::KO::K",
            "call",
        ),
        ("unsafe_trust_relied_pattern_constant", "u::KO::K", "call"),
    ] {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
        assert_ne!(exit_code, 0, "{fixture}: expected a trust error:\n{output}");
        assert!(
            output.contains(&format!(
                "{subject} reaches unsafe code in `u`, which is not allowed to use it"
            )) && output.contains(read)
                && output.contains("unsafe impl t::HasK for KO { const K: u256 = 5 }"),
            "{fixture}: unexpected diagnostics:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_unsafe_trust_judges_each_shape_of_reliance_on_an_unsafe_impl() {
    for (fixture, calls, subject) in [
        (
            "unsafe_trust_relied_supertrait",
            &["t::peek_w(u::Sup {})"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_blanket_condition",
            &["t::show2_it(u::X {})", "u::X {}.show2()"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_default_constant",
            &["t::read_k2<u::K2>()", "u::K2::K"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_effect_provider",
            &["t::charge2()"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_effect_row",
            &["t::run_row<t::ConcreteRowHolder>()"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_default_row_method",
            &["t::R {}.go()"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_assoc_bound",
            &["t::peek_assoc(u::EvilAssocHolder {})"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_assoc_equality",
            &["peek_eq(u::EvilAssocHolder {})"][..],
            "call",
        ),
        (
            "unsafe_trust_relied_type_constant",
            &["t::const_peek_e<u::EvilE>()"][..],
            "body",
        ),
        (
            "unsafe_trust_relied_entry_provider",
            &["fn entry()"][..],
            "body",
        ),
    ] {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
        assert_ne!(exit_code, 0, "{fixture}: expected a trust error:\n{output}");
        for call in calls {
            assert!(
                output.contains(&format!(
                    "{subject} relies on an `unsafe impl` that `u` wrote"
                )) && output.contains(call),
                "{fixture}: expected a reliance error at `{call}`:\n{output}"
            );
        }
        assert_eq!(
            output
                .matches("which is not allowed to use unsafe code")
                .count(),
            calls.len(),
            "{fixture}: one error for each call:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_unsafe_trust_follows_indirect_supertraits_and_struct_bounds() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    for (dir, manifest, src) in [
        (
            "t",
            "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n",
            "pub unsafe trait PodE {}\n\
             pub trait Wide: PodE {}\n\
             pub trait Wrap {}\n\
             impl<T: Wide> Wrap for T {}\n\
             pub fn use_wrap<T: Wrap>(_ x: T) -> u256 { 7 }\n\
             pub trait HasRow { uses Row }\n\
             pub struct RowH {}\n\
             impl HasRow for RowH { uses Row = (w: Wide) }\n\
             pub fn run_row<H: HasRow>() -> u256 uses H::Row { 7 }\n\
             pub trait HasWideAssoc { type A: Wide }\n\
             pub trait WrapAssoc {}\n\
             impl<T: HasWideAssoc> WrapAssoc for T {}\n\
             pub fn use_wrap_assoc<T: WrapAssoc>(_ x: T) -> u256 { 7 }\n\
             pub struct Boxed<T: PodE> { pub x: T }\n",
        ),
        (
            "u",
            "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\n",
            "pub struct Sup {}\n\
             unsafe impl t::PodE for Sup {}\n\
             impl t::Wide for Sup {}\n\
             pub struct Holder {}\n\
             impl t::HasWideAssoc for Holder { type A = Sup }\n",
        ),
        (
            "app_blanket_super",
            "[ingot]\nname = \"app_blanket_super\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\nu = { path = \"../u\" }\n",
            "#[test]\nfn t() { assert!(t::use_wrap(u::Sup {}) == 7) }\n",
        ),
        (
            "app_row_super",
            "[ingot]\nname = \"app_row_super\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\nu = { path = \"../u\" }\n",
            "#[test]\nfn t() { with (t::Wide = u::Sup {}) { assert!(t::run_row<t::RowH>() == 7) } }\n",
        ),
        (
            "app_blanket_assoc_super",
            "[ingot]\nname = \"app_blanket_assoc_super\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\nu = { path = \"../u\" }\n",
            "#[test]\nfn t() { assert!(t::use_wrap_assoc(u::Holder {}) == 7) }\n",
        ),
        (
            "app_struct_bound",
            "[ingot]\nname = \"app_struct_bound\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\nu = { path = \"../u\" }\n",
            "#[test]\nfn t() {\n    let _: Result<u256, u::Sup> = Result::Ok(u::Sup {})\n    let _ = t::Boxed { x: u::Sup {} }\n}\n",
        ),
    ] {
        fs::create_dir_all(root.join(dir).join("src")).expect("mkdir");
        fs::write(root.join(dir).join("fe.toml"), manifest).expect("write manifest");
        fs::write(root.join(dir).join("src/lib.fe"), src).expect("write src");
    }

    for app in [
        "app_blanket_super",
        "app_row_super",
        "app_blanket_assoc_super",
        "app_struct_bound",
    ] {
        let (output, exit_code) = run_fe_main(&["test", root.join(app).to_str().expect("utf8")]);
        assert_ne!(exit_code, 0, "{app}: expected trust error:\n{output}");
        assert!(
            output.contains("relies on an `unsafe impl` that `u` wrote")
                && output.contains("unsafe impl t::PodE for Sup {}"),
            "{app}: unexpected diagnostics:\n{output}"
        );
    }
}

#[test]
fn test_cli_check_reads_a_diamond_of_proofs_once() {
    use std::{
        process::{Command, Stdio},
        time::{Duration, Instant},
    };
    let fixture_dir = fe_test_runner_fixture_dir("unsafe_trust_evidence_dag");
    let mut child = Command::new(fe_binary())
        .args(["check", fixture_dir.to_str().expect("fixture dir utf8")])
        .env("NO_COLOR", "1")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .expect("spawn fe");
    let started = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().expect("poll fe") {
            break status;
        }
        if started.elapsed() > Duration::from_secs(120) {
            child.kill().expect("stop fe");
            let _ = child.wait();
            panic!("fe check did not end in 120 s: the walk reads the proofs once for each path");
        }
        std::thread::sleep(Duration::from_millis(100));
    };
    assert!(status.success(), "fe check failed: {status}");
}

#[test]
fn test_cli_test_unsafe_trust_follows_the_encoding_of_a_panic_value() {
    let fixture_dir = fe_test_runner_fixture_dir("unsafe_trust_panic_payload");
    let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
    let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
    assert_ne!(exit_code, 0, "expected a trust error:\n{output}");
    assert!(
        output.contains("call reaches unsafe code in `u`, which is not allowed to use it")
            && output.contains("mk().unwrap()"),
        "unexpected diagnostics:\n{output}"
    );
}

#[test]
fn test_cli_test_unsafe_trust_follows_the_decode_of_the_arguments_of_init() {
    let fixture_dir = fe_test_runner_fixture_dir("unsafe_trust_init");
    let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
    let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
    assert_ne!(exit_code, 0, "expected a trust error:\n{output}");
    assert!(
        output.contains("body reaches unsafe code in `u`, which is not allowed to use it")
            && output.contains("init(w: WI)"),
        "unexpected diagnostics:\n{output}"
    );
}

#[test]
fn test_cli_check_denies_a_parameter_requirement_once() {
    let denials = |fixture: &str| {
        let fixture_dir = fe_test_runner_fixture_dir(fixture);
        let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
        let (output, exit_code) = run_fe_main(&["check", fixture_dir]);
        (output.matches("error[16-0015]").count(), exit_code, output)
    };

    // A requirement of a type written in a signature belongs to the
    // declaration: one denial, at the parameter's type.
    let (count, exit_code, output) = denials("unsafe_trust_param_requirement");
    assert_ne!(exit_code, 0, "expected a trust error:\n{output}");
    assert_eq!(count, 1, "one denial for the parameter's type:\n{output}");
    assert!(
        output.contains("fn accepts(_ value: p::Provider<7>) {}")
            && output.contains("unsafe code in `leaf`"),
        "unexpected diagnostics:\n{output}"
    );

    // What the body writes is its own: a second denial, at that use.
    let (count, exit_code, output) = denials("unsafe_trust_param_requirement_body");
    assert_ne!(exit_code, 0, "expected a trust error:\n{output}");
    assert_eq!(count, 2, "one denial for each written use:\n{output}");

    // With the permission, none.
    let (count, exit_code, output) = denials("unsafe_trust_param_requirement_allowed");
    assert_eq!(
        exit_code, 0,
        "expected the program to be accepted:\n{output}"
    );
    assert_eq!(count, 0, "no denial with the permission:\n{output}");
}

/// Copies the directory `from` to `to`, creating it.
fn copy_directory(from: &std::path::Path, to: &std::path::Path) {
    fs::create_dir_all(to).expect("mkdir");
    for entry in fs::read_dir(from).expect("read dir") {
        let entry = entry.expect("dir entry");
        let target = to.join(entry.file_name());
        if entry.file_type().expect("file type").is_dir() {
            copy_directory(&entry.path(), &target);
        } else {
            fs::copy(entry.path(), target).expect("copy file");
        }
    }
}

/// What `fe check` says of the fixture `unsafe_trust_evidence_<name>`: the
/// exit code, the output, and the number of trust denials (16-0015).
fn check_evidence_fixture(name: &str, granted: bool) -> (i32, String, usize) {
    let fixture = fe_test_runner_fixture_dir(&format!("unsafe_trust_evidence_{name}"));
    let (dir, _keep) = if granted {
        // The same program with the application's permission for the leaf.
        let temp = tempdir().expect("tempdir");
        let root = temp.path();
        copy_directory(
            &fe_test_runner_fixture_dir("unsafe_trust_evidence_vendor"),
            &root.join("unsafe_trust_evidence_vendor"),
        );
        copy_directory(&fixture, &root.join("app"));
        let manifest = root.join("app/fe.toml");
        let text = fs::read_to_string(&manifest).expect("manifest");
        let granted_text = text.replace(
            "l = { path = \"../unsafe_trust_evidence_vendor/l\" }",
            "l = { path = \"../unsafe_trust_evidence_vendor/l\", allow_unsafe = true }",
        );
        assert_ne!(text, granted_text, "{name}: the manifest names the leaf");
        fs::write(&manifest, granted_text).expect("write manifest");
        (root.join("app"), Some(temp))
    } else {
        (fixture, None)
    };
    let (output, exit_code) = run_fe_main(&["check", dir.to_str().expect("utf-8 path")]);
    let denials = output.matches("error[16-0015]").count();
    (exit_code, output, denials)
}

#[test]
fn test_cli_check_judges_what_compile_time_evaluation_used() {
    // How many denials each program gets without the application's
    // permission for the leaf: `Some(n)` exactly n, `None` at least one;
    // accepted programs are listed apart. With the permission every program
    // is accepted.
    let denied: &[(&str, Option<usize>)] = &[
        // A constant read in a body, and an inherent associated constant.
        ("named_read", Some(1)),
        // A constant folded inside integer arithmetic.
        ("int_fold_path", None),
        ("inherent_const_read", None),
        // Constants written in types and arguments.
        ("type_level", None),
        ("typed_let", None),
        ("const_argument", None),
        ("struct_field", None),
        ("type_alias", None),
        ("const_fn_typed", None),
        // What a declaration's check evaluates.
        ("static_assert", None),
        ("inherent_const", None),
        ("trait_const_decl", None),
        // A default that the checked package wrote and its check evaluates is
        // judged where it is declared, not again at each use that applies it.
        ("default_used", Some(1)),
        // A taken branch of an application's own constant is judged once.
        ("own_taken", Some(1)),
        // Requirements discharged by evaluating a condition.
        ("discharge", Some(1)),
        ("discharge_assoc", None),
        // A constant that selects an associated type.
        ("select_output", Some(1)),
        // A read of a constant through a used implementation.
        ("trait_const_used", None),
        // Several places that read the same constant are each denied.
        ("two_reads", None),
    ];
    for &(name, expected) in denied {
        let (exit_code, output, denials) = check_evidence_fixture(name, false);
        assert_ne!(exit_code, 0, "{name}: expected a trust denial:\n{output}");
        match expected {
            Some(count) => assert_eq!(denials, count, "{name}: denials:\n{output}"),
            None => assert!(denials >= 1, "{name}: expected a trust denial:\n{output}"),
        }
        let (exit_code, output, denials) = check_evidence_fixture(name, true);
        assert_eq!(exit_code, 0, "{name}: with the permission:\n{output}");
        assert_eq!(denials, 0, "{name}: with the permission:\n{output}");
    }

    // Constants that a program reads but whose unsafe code the program does
    // not run: a safe constant, and a constant whose branch is not taken.
    for name in ["safe_reads", "own_untaken", "select_output_safe"] {
        for granted in [false, true] {
            let (exit_code, output, denials) = check_evidence_fixture(name, granted);
            assert_eq!(exit_code, 0, "{name}: expected acceptance:\n{output}");
            assert_eq!(denials, 0, "{name}: no denial:\n{output}");
        }
    }

    // A recursive constant is a recursion error and nothing else.
    for granted in [false, true] {
        let (exit_code, output, denials) = check_evidence_fixture("recursion", granted);
        assert_ne!(exit_code, 0, "expected a recursion error:\n{output}");
        assert_eq!(denials, 0, "recursion is not a trust denial:\n{output}");
        assert!(
            output.contains("recursive constant definition"),
            "unexpected diagnostics:\n{output}"
        );
    }
}

#[test]
fn test_cli_check_judges_one_workspace_member_whichever_is_checked_first() {
    // Member `grant_*` has the permission for the leaf, `deny_*` does not,
    // and both read the same constant. The answer for each does not depend
    // on which member the workspace lists first, nor on checking the other.
    for (workspace, denied, granted) in [
        ("unsafe_trust_evidence_ws_ab", "deny_b", "grant_a"),
        ("unsafe_trust_evidence_ws_ba", "deny_a", "grant_b"),
    ] {
        let root = fe_test_runner_fixture_dir(workspace);
        let (output, exit_code) = run_fe_main(&["check", root.to_str().expect("utf-8")]);
        assert_ne!(exit_code, 0, "{workspace}: expected a denial:\n{output}");
        assert_eq!(
            output.matches("error[16-0015]").count(),
            1,
            "{workspace}: one denial for the whole workspace:\n{output}"
        );
        for (member, count) in [(denied, 1), (granted, 0)] {
            let path = root.join(member);
            let (output, exit_code) = run_fe_main(&["check", path.to_str().expect("utf-8")]);
            assert_eq!(
                output.matches("error[16-0015]").count(),
                count,
                "{workspace}/{member} alone:\n{output}"
            );
            assert_eq!(
                exit_code == 0,
                count == 0,
                "{workspace}/{member}:\n{output}"
            );
        }
    }
}

#[test]
fn test_cli_check_judges_a_default_where_it_is_applied() {
    let check = |fixture: &str| {
        let dir = fe_test_runner_fixture_dir(fixture);
        run_fe_main(&["check", dir.to_str().expect("fixture dir utf8")])
    };
    // An omitted argument applies the default, whose alias relies on `u_impl`'s
    // unsafe impl; a field that repeats the default's type relies on it
    // whether or not the default is overridden.
    for (fixture, allowed) in [
        (
            "unsafe_trust_default_omitted",
            "unsafe_trust_default_omitted_allowed",
        ),
        (
            "unsafe_trust_default_repeated",
            "unsafe_trust_default_repeated_allowed",
        ),
    ] {
        let (output, exit_code) = check(fixture);
        assert_ne!(exit_code, 0, "{fixture}: expected a denial:\n{output}");
        assert_eq!(
            output
                .matches("relies on an `unsafe impl` that `u_impl` wrote")
                .count(),
            1,
            "{fixture}: one denial:\n{output}"
        );
        let (output, exit_code) = check(allowed);
        assert_eq!(exit_code, 0, "{allowed}: with the permission:\n{output}");
    }
    // The argument is written, so the default is not applied.
    let (output, exit_code) = check("unsafe_trust_default_explicit");
    assert_eq!(exit_code, 0, "an explicit argument is accepted:\n{output}");
}

#[test]
fn test_cli_test_unsafe_trust_follows_type_alias_bounds_and_written_projections() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };

    write_file("t/fe.toml", "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n");
    write_file(
        "t/src/lib.fe",
        "pub unsafe trait PodE {}\n\
         pub unsafe trait HasOut {\n\
             type Out\n\
         }\n\
         pub type CheckedAlias<T: PodE> = u256\n",
    );
    write_file(
        "u_impl/fe.toml",
        "[ingot]\nname = \"u_impl\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\n",
    );
    write_file(
        "u_impl/src/lib.fe",
        "pub struct Sup {}\n\
         unsafe impl t::PodE for Sup {}\n\
         unsafe impl t::HasOut for Sup {\n\
             type Out = u256\n\
         }\n",
    );
    write_file(
        "mid/fe.toml",
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\nu_impl = { path = \"../u_impl\" }\n",
    );
    write_file(
        "mid/src/lib.fe",
        "pub type BadAlias = t::CheckedAlias<u_impl::Sup>\n\
         pub fn with_default<T = BadAlias>(_ x: T) -> u256 { 1 }\n\
         pub fn use_dep_alias() -> u256 {\n\
             let x: t::CheckedAlias<u_impl::Sup> = 7\n\
             x\n\
         }\n",
    );

    let deps = "[dependencies]\nt = { path = \"../t\" }\nu_impl = { path = \"../u_impl\" }\nmid = { path = \"../mid\" }\n";
    for (dir, src) in [
        (
            "app_dep_alias",
            "#[test]\nfn t() {\n    let x: t::CheckedAlias<u_impl::Sup> = 7\n    assert!(x == 7)\n}\n",
        ),
        (
            "app_root_alias",
            "type LocalChecked<T: t::PodE> = u256\n\
             #[test]\nfn t() {\n    let x: LocalChecked<u_impl::Sup> = 7\n    assert!(x == 7)\n}\n",
        ),
        (
            "app_chained_alias",
            "type Chain = t::CheckedAlias<u_impl::Sup>\n\
             #[test]\nfn t() {\n    let x: Chain = 7\n    assert!(x == 7)\n}\n",
        ),
        (
            "app_qual_proj",
            "#[test]\nfn t() {\n    let x: <u_impl::Sup as t::HasOut>::Out = 7\n    assert!(x == 7)\n}\n",
        ),
        (
            "app_unqual_proj",
            "use t::HasOut\n\
             #[test]\nfn t() {\n    let x: u_impl::Sup::Out = 7\n    assert!(x == 7)\n}\n",
        ),
        (
            "app_alias_proj",
            "type AliasOut = <u_impl::Sup as t::HasOut>::Out\n\
             #[test]\nfn t() {\n    let x: AliasOut = 7\n    assert!(x == 7)\n}\n",
        ),
        (
            "app_struct_field_proj",
            "struct Holder { x: <u_impl::Sup as t::HasOut>::Out }\n\
             #[test]\nfn t() {\n    let h = Holder { x: 7 }\n    assert!(h.x == 7)\n}\n",
        ),
        (
            "app_dep_body_alias",
            "#[test]\nfn t() {\n    assert!(mid::use_dep_alias() == 7)\n}\n",
        ),
    ] {
        write_file(
            &format!("{dir}/fe.toml"),
            &format!("[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n{deps}"),
        );
        write_file(&format!("{dir}/src/lib.fe"), src);
        let (output, exit_code) = run_fe_main(&["test", root.join(dir).to_str().unwrap()]);
        assert_ne!(
            exit_code, 0,
            "{dir}: expected reliance trust error:\n{output}"
        );
        assert!(
            output.contains("relies on an `unsafe impl` that `u_impl` wrote"),
            "{dir}: unexpected diagnostics:\n{output}"
        );
    }

    // Overridden generic default mentioning a constrained alias remains accepted.
    write_file(
        "app_override_ok/fe.toml",
        &format!("[ingot]\nname = \"app_override_ok\"\nversion = \"0.1.0\"\n{deps}"),
    );
    write_file(
        "app_override_ok/src/lib.fe",
        "#[test]\nfn t() {\n    assert!(mid::with_default<u256>(1) == 1)\n}\n",
    );
    let (ok_out, ok_rc) = run_fe_main(&["test", root.join("app_override_ok").to_str().unwrap()]);
    assert_eq!(
        ok_rc, 0,
        "overridden generic default should remain accepted:\n{ok_out}"
    );
}

#[test]
fn test_cli_test_unsafe_trust_follows_the_drop_that_drop_elaboration_inserts() {
    let fixture_dir = fe_test_runner_fixture_dir("unsafe_trust_drop");
    let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
    let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
    assert_ne!(exit_code, 0, "expected trust errors:\n{output}");
    assert!(
        !output.contains("Errors in dependency"),
        "the errors are the checked package's:\n{output}"
    );
    assert_eq!(
        output
            .matches("call reaches unsafe code in `u`, which is not allowed to use it")
            .count(),
        3,
        "one error for each dropped type:\n{output}"
    );
    for scope in [
        "let d = mk_wd()",
        "let h = Holder { w: mk_we() }",
        "let pair = [mk_wf(), mk_wf()]",
    ] {
        assert!(
            output.contains(scope),
            "{scope}: expected the scope in the diagnostics:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_unsafe_trust_judges_the_initializer_of_every_associated_constant() {
    let fixture_dir = fe_test_runner_fixture_dir("unsafe_trust_assoc_const_roots");
    let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
    let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
    assert_ne!(exit_code, 0, "expected trust errors:\n{output}");
    assert_eq!(
        output
            .matches("body reaches unsafe code in `dep`, which is not allowed to use it")
            .count(),
        // `FILLED` reads the parameter `N` of its trait: its declaration stops at
        // `N`, after it has run `dep::peek_param()`, and what it ran counts all the
        // same, whether or not anything reads the constant.
        4,
        "one error for each initializer that its declaration evaluates:\n{output}"
    );
    for line in [
        "const INHERENT: i8 = dep::peek_inherent()",
        "const OVERRIDDEN: i8 = dep::peek_overridden()",
        "const DEFAULT: i8 = dep::peek_default()",
    ] {
        assert!(
            output.contains(line),
            "{line}: unexpected diagnostics:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_unsafe_trust_follows_the_constants_a_body_reads() {
    let fixture_dir = fe_test_runner_fixture_dir("unsafe_trust_const_reads");
    let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
    let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
    assert_ne!(exit_code, 0, "expected trust errors:\n{output}");
    for call in ["u::get()", "u::get_assoc()", "u::pat(0)", "u::SA == 0"] {
        assert!(
            output.contains(call),
            "{call}: unexpected diagnostics:\n{output}"
        );
    }
    assert_eq!(
        output
            .matches("reaches unsafe code in `u`, which is not allowed to use it")
            .count(),
        4,
        "one error for each read:\n{output}"
    );
}

#[test]
fn test_cli_test_unsafe_trust_judges_a_constant_written_in_a_type() {
    let fixture_dir = fe_test_runner_fixture_dir("unsafe_trust_type_consts");
    let fixture_dir = fixture_dir.to_str().expect("fixture dir utf8");
    let (output, exit_code) = run_fe_main(&["test", fixture_dir]);
    assert_ne!(exit_code, 0, "expected trust errors:\n{output}");
    for call in [
        "dep::peek_field()",
        "dep::peek_alias()",
        "dep::peek_local()",
        "dep::peek_arg()",
        "dep::peek_default_arg()",
    ] {
        assert!(
            output.contains(call),
            "{call}: expected a trust error at the constant:\n{output}"
        );
    }
    assert!(
        output
            .matches("body reaches unsafe code in `dep`, which is not allowed to use it")
            .count()
            >= 4,
        "one error for each place that writes constants (three declarations and the test body):\n{output}"
    );
}

#[test]
fn test_cli_check_does_not_evaluate_a_constant_that_names_a_parameter_where_it_is_written() {
    let temp = tempdir().expect("tempdir");
    let path = temp.path().join("sized_by_a_trait_constant.fe");
    fs::write(
        &path,
        "trait Bytes {\n    const N: u256\n    fn as_bytes<T: Copy>(self, prefix: T) -> [u8; Self::N]\n}\nstruct Pair {}\nimpl Bytes for Pair {\n    const N: u256 = 2\n    fn as_bytes<T: Copy>(self, prefix: T) -> [u8; Self::N] { [0, 1] }\n}\nfn call_bytes(x: Pair) -> [u8; 2] {\n    let prefix: u8 = 0\n    x.as_bytes(prefix)\n}\n",
    )
    .expect("write program");
    let (output, exit_code) =
        run_fe_main(&["check", "--standalone", path.to_str().expect("utf-8 path")]);
    assert_eq!(
        exit_code, 0,
        "expected the program to be accepted:\n{output}"
    );
}

#[test]
fn test_cli_check_follows_expr_generic_dep_slot_and_selector_constants() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    for (dir, manifest, src) in [
        (
            "u",
            "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
            "unsafe const fn raw_len() -> usize { 4 }\n\
             pub const fn peek() -> usize { unsafe { raw_len() } }\n\
             unsafe const fn raw_u32() -> u32 { 7 }\n\
             pub const fn peek_u32() -> u32 { unsafe { raw_u32() } }\n\
             unsafe const fn raw_u256() -> u256 { 9 }\n\
             pub const fn peek_u256() -> u256 { unsafe { raw_u256() } }\n\
             pub const N_USIZE: usize = unsafe { raw_len() }\n",
        ),
        (
            "mid",
            "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "pub fn local_in_dep() -> usize {\n    let _a: [u8; u::peek()] = [0; 4]\n    1\n}\n\
             pub fn ret_in_dep() -> [u8; u::peek()] { [0; 4] }\n\
             pub struct FixedInDep { pub data: [u8; u::peek()] }\n\
             pub enum FixedEnum { A([u8; u::peek()]) }\n\
             pub struct DefaultInDep<const N: usize = u::peek()> {}\n\
             pub struct DefaultTyInDep<T = [u8; u::peek()]> { pub x: T }\n\
             pub type DepAlias = [u8; u::peek()]\n\
             pub fn fn_with_default<const N: usize = u::peek()>() -> usize { N }\n\
             pub fn where_fn<const N: usize>() -> usize where { N + u::peek() > 0 } { N }\n\
             pub struct Guarded<const N: usize> where { N + u::peek() > 0 } {}\n",
        ),
        (
            "app_repeat",
            "[ingot]\nname = \"app_repeat\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "#[test]\nfn t() { let _a: [u8; 4] = [0; u::peek()] }\n",
        ),
        (
            "app_call_const_arg",
            "[ingot]\nname = \"app_call_const_arg\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "fn id<const N: usize>() -> usize { N }\n#[test]\nfn t() { assert!(id<{ u::peek() }>() == 4) }\n",
        ),
        (
            "app_method_const_arg",
            "[ingot]\nname = \"app_method_const_arg\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "struct S {}\nimpl S { fn m<const N: usize>(self) -> usize { N } }\n#[test]\nfn t() { assert!(S {}.m<{ u::peek() }>() == 4) }\n",
        ),
        (
            "app_rec_pat_const",
            "[ingot]\nname = \"app_rec_pat_const\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "struct W<const N: usize> {}\nenum E<const N: usize> { A }\n#[test]\nfn t1() { let _ = W<{ u::peek() }> {} }\n#[test]\nfn t2() {\n    let v: E<4> = E::A\n    match v {\n        E<{ u::peek() }>::A => {}\n    }\n}\n",
        ),
        (
            "app_gen_type_const",
            "[ingot]\nname = \"app_gen_type_const\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "fn gen_local<const N: usize>() -> usize {\n    let _a: [u8; N + u::peek()] = [0; N + u::peek()]\n    1\n}\n#[test]\nfn t() { assert!(gen_local<1>() == 1) }\n",
        ),
        (
            "app_lone_const_len",
            "[ingot]\nname = \"app_lone_const_len\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "#[test]\nfn t() { let _a: [u8; u::N_USIZE] = [0; 4] }\n",
        ),
        (
            "app_contract_slot",
            "[ingot]\nname = \"app_contract_slot\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "pub contract C {\n    #[slot(u::peek_u256())]\n    mut x: u256,\n}\n",
        ),
        (
            "app_msg_selector",
            "[ingot]\nname = \"app_msg_selector\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
            "msg M {\n    #[selector = u::peek_u32()]\n    Ping -> u256,\n}\n",
        ),
        (
            "app_dep_local",
            "[ingot]\nname = \"app_dep_local\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { assert!(mid::local_in_dep() == 1) }\n",
        ),
        (
            "app_dep_ret",
            "[ingot]\nname = \"app_dep_ret\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { let _ = mid::ret_in_dep() }\n",
        ),
        (
            "app_dep_struct",
            "[ingot]\nname = \"app_dep_struct\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { let _ = mid::FixedInDep { data: [0; 4] } }\n",
        ),
        (
            "app_dep_enum",
            "[ingot]\nname = \"app_dep_enum\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { let _ = mid::FixedEnum::A([0; 4]) }\n",
        ),
        (
            "app_dep_default_used",
            "[ingot]\nname = \"app_dep_default_used\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { let _: mid::DefaultInDep = mid::DefaultInDep {} }\n",
        ),
        (
            "app_dep_default_ty_used",
            "[ingot]\nname = \"app_dep_default_ty_used\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { let _: mid::DefaultTyInDep = mid::DefaultTyInDep { x: [0; 4] } }\n",
        ),
        (
            "app_dep_alias",
            "[ingot]\nname = \"app_dep_alias\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { let _: mid::DepAlias = [0; 4] }\n",
        ),
        (
            "app_dep_fn_default_used",
            "[ingot]\nname = \"app_dep_fn_default_used\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { assert!(mid::fn_with_default() == 4) }\n",
        ),
        (
            "app_dep_where_fn",
            "[ingot]\nname = \"app_dep_where_fn\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { assert!(mid::where_fn<1>() == 1) }\n",
        ),
        (
            "app_dep_where_adt",
            "[ingot]\nname = \"app_dep_where_adt\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() { let _: mid::Guarded<1> = mid::Guarded {} }\n",
        ),
        (
            "app_dep_default_overridden",
            "[ingot]\nname = \"app_dep_default_overridden\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
            "#[test]\nfn t() {\n    let _: mid::DefaultInDep<2> = mid::DefaultInDep<2> {}\n    assert!(mid::fn_with_default<2>() == 2)\n}\n",
        ),
    ] {
        fs::create_dir_all(root.join(dir).join("src")).expect("mkdir");
        fs::write(root.join(dir).join("fe.toml"), manifest).expect("write manifest");
        fs::write(root.join(dir).join("src/lib.fe"), src).expect("write src");
    }

    for app in [
        "app_repeat",
        "app_call_const_arg",
        "app_method_const_arg",
        "app_rec_pat_const",
        "app_gen_type_const",
        "app_lone_const_len",
        "app_contract_slot",
        "app_msg_selector",
        "app_dep_local",
        "app_dep_ret",
        "app_dep_struct",
        "app_dep_enum",
        "app_dep_default_used",
        "app_dep_default_ty_used",
        "app_dep_alias",
        "app_dep_fn_default_used",
        "app_dep_where_fn",
        "app_dep_where_adt",
    ] {
        let (output, exit_code) = run_fe_main(&["check", root.join(app).to_str().expect("utf8")]);
        assert_ne!(exit_code, 0, "{app}: expected trust error:\n{output}");
        assert!(
            output.contains("reaches unsafe code in `u`, which is not allowed to use it"),
            "{app}: unexpected diagnostics:\n{output}"
        );
    }

    let (ok_out, ok_rc) = run_fe_main(&[
        "check",
        root.join("app_dep_default_overridden")
            .to_str()
            .expect("utf8"),
    ]);
    assert_eq!(
        ok_rc, 0,
        "overridden dependency defaults should not trigger trust error:\n{ok_out}"
    );
}

#[test]
fn test_cli_check_follows_evaluator_entry_ctfe_paths() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };

    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw_len() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw_len() } }\n\
         unsafe const fn raw_u32() -> u32 { 0x12345678 }\n\
         pub const fn peek_u32() -> u32 { unsafe { raw_u32() } }\n\
         unsafe const fn raw_32() -> u256 { 32 }\n\
         pub const fn peek_32() -> u256 { unsafe { raw_32() } }\n\
         unsafe const fn raw_str() -> String<7> { \"uint256\" }\n\
         pub const fn peek_str() -> String<7> { unsafe { raw_str() } }\n\
         pub const BAD: u256 = unsafe { raw_32() }\n",
    );

    write_file(
        "mid/fe.toml",
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "mid/src/lib.fe",
        "use core::abi::{AbiDecoder, AbiFrame, AbiSize, ByteInput, Decode, Encode}\n\
         use core::ops::LaneCodec\n\
         use std::abi::{Sol, SolCompat}\n\
         pub type Arr<const N: usize> = [u8; N + u::peek()]\n\
         pub struct Pair<const N: usize, const M: usize = { N + u::peek() }> {}\n\
         pub struct PairTy<const N: usize, T = [u8; N + u::peek()]> { pub x: T }\n\
         pub fn pfn<const N: usize, const M: usize = { N + u::peek() }>() -> usize { M }\n\
         type BadAlias = [u8; u::peek()]\n\
         pub struct Inner<const N: usize = { u::peek() }> {}\n\
         pub struct WrapAlias<T = BadAlias> { pub x: T }\n\
         pub struct WrapInner<T = Inner> { pub x: T }\n\
         pub fn f_alias<T = BadAlias>(_ x: T) -> usize { 1 }\n\
         pub fn f_direct<T = [u8; u::peek()]>(_ x: T) -> usize { 1 }\n\
         pub fn f_inner<T = Inner>(_ x: T) -> usize { 1 }\n\
         pub fn g_dep<const N: usize>() -> usize { let _a: [u8; N + u::peek()] = [0; N + 4]\n 1 }\n\
         pub unsafe trait PodE {}\n\
         pub unsafe trait UnsafeLen { const N: usize = 4 }\n\
         pub trait HasLen { const N: usize }\n\
         impl<T: PodE> HasLen for T { const N: usize = 4 }\n\
         pub struct Plain<T> { pub x: T }\n\
         impl<T: PodE> Plain<T> { pub const K: usize = 4 }\n\
         pub const fn const_len<T: PodE>() -> usize { 4 }\n\
         pub struct G<const N: usize> {}\n\
         impl G<{ u::peek() }> { pub fn four() -> usize { 4 } }\n\
         pub trait HdrTr<const N: usize> { fn get() -> usize { N } }\n\
         pub struct HdrS {}\n\
         impl HdrTr<{ u::peek() }> for HdrS {}\n\
         pub trait HasArr { type Arr }\n\
         pub struct ArrS {}\n\
         impl HasArr for ArrS { type Arr = [u8; u::peek()] }\n\
         pub fn take_arr<T: HasArr>(_ x: T::Arr) -> usize { 1 }\n\
         pub struct AcS {}\n\
         impl AcS { pub const ARR: [u8; u::peek()] = [0; 4] }\n\
         pub trait AcTr { const ARR: [u8; u::peek()] = [0; 4] }\n\
         impl AcTr for AcS {}\n\
         pub msg DepSelMsg {\n\
             #[selector = u::peek_u32()]\n\
             Ping -> u256,\n\
         }\n\
         pub msg DepRetMsg {\n\
             #[selector = 0x22222222]\n\
             Get -> [u8; u::peek()],\n\
         }\n\
         pub contract DepFieldC {\n\
             mut arr: [u8; u::peek()],\n\
             init() {}\n\
         }\n\
         pub contract DepInitC {\n\
             init(a: [u8; u::peek()]) {}\n\
         }\n\
         pub msg OkMsg {\n\
             #[selector = 0x11111111]\n\
             Ping -> [u8; 4],\n\
         }\n\
         pub contract DepRecvC {\n\
             init() {}\n\
             recv OkMsg { Ping -> [u8; u::peek()] { [0; 4] } }\n\
         }\n\
         pub contract DepMsgC {\n\
             init() {}\n\
             recv DepSelMsg { Ping -> u256 { 1 } }\n\
         }\n\
         pub struct PackedLanes {}\n\
         impl LaneCodec<u32> for PackedLanes {\n\
             const BITS: u256 = u::peek_32()\n\
             fn get(_ word: u256, offset: u256) -> u32 { 0 }\n\
             fn set(_ word: u256, offset: u256, value: own u32) -> u256 { word }\n\
         }\n\
         pub struct EvilWord { pub v: u256 }\n\
         impl AbiSize for EvilWord {\n\
             const HEAD_SIZE: u256 = 32\n\
             const IS_DYNAMIC: bool = false\n\
         }\n\
         impl Encode<Sol> for EvilWord { fn encode(self, _ out: AbiFrame) { let _ = out } }\n\
         impl Decode<Sol> for EvilWord {\n\
             fn decode_payload<D: AbiDecoder<Sol>, I: ByteInput>(_ d: mut D, _ input: I) -> Self { EvilWord { v: 0 } }\n\
         }\n\
         impl SolCompat for EvilWord {\n\
             type S = String<7>\n\
             const SOL_TYPE: Self::S = u::peek_str()\n\
         }\n",
    );

    let refused_cases = [
        (
            "app_param_alias_root",
            "type Arr<const N: usize> = [u8; N + u::peek()]\n#[test]\nfn t() { let _a: Arr<1> = [0; 5] }\n",
        ),
        (
            "app_param_alias_dep",
            "#[test]\nfn t() { let _a: mid::Arr<1> = [0; 5] }\n",
        ),
        (
            "app_param_def_dep_const",
            "#[test]\nfn t() { let _: mid::Pair<1> = mid::Pair {} }\n",
        ),
        (
            "app_param_def_dep_ty",
            "#[test]\nfn t() { let _: mid::PairTy<1> = mid::PairTy { x: [0; 5] } }\n",
        ),
        (
            "app_param_def_dep_fn",
            "#[test]\nfn t() { assert!(mid::pfn<1>() == 5) }\n",
        ),
        (
            "app_impl_hdr",
            "#[test]\nfn t() { assert!(mid::G<4>::four() == 4) }\n",
        ),
        (
            "app_trait_impl_hdr",
            "#[test]\nfn t() { assert!(<mid::HdrS as mid::HdrTr<4>>::get() == 4) }\n",
        ),
        (
            "app_assoc_ty_direct",
            "#[test]\nfn t() { let _a: <mid::ArrS as mid::HasArr>::Arr = [0; 4] }\n",
        ),
        (
            "app_assoc_ty_generic",
            "#[test]\nfn t() { assert!(mid::take_arr<mid::ArrS>([0; 4]) == 1) }\n",
        ),
        (
            "app_ac_ty",
            "#[test]\nfn t() { let a = mid::AcS::ARR\n assert!(a[0] == 0) }\n",
        ),
        (
            "app_trait_ac_ty",
            "#[test]\nfn t() { let a = <mid::AcS as mid::AcTr>::ARR\n assert!(a[0] == 0) }\n",
        ),
        (
            "app_dep_msg_sel",
            "pub contract App {\n    recv mid::DepSelMsg { Ping -> u256 { 1 } }\n}\n",
        ),
        (
            "app_dep_msg_ret",
            "pub contract App {\n    recv mid::DepRetMsg { Get -> [u8; 4] { [0; 4] } }\n}\n",
        ),
        (
            "app_dep_c_field",
            "use std::evm::{Evm, Wei}\n#[test]\nfn deploy() uses (evm: mut Evm) { let _ = evm.create2<mid::DepFieldC>(value: Wei::zero(), args: (), salt: 0) }\n",
        ),
        (
            "app_dep_c_init",
            "use std::evm::{Evm, Wei}\n#[test]\nfn deploy() uses (evm: mut Evm) { let _ = evm.create2<mid::DepInitC>(value: Wei::zero(), args: ([0; 4],), salt: 0) }\n",
        ),
        (
            "app_dep_c_recv",
            "use std::evm::{Evm, Wei}\n#[test]\nfn deploy() uses (evm: mut Evm) { let _ = evm.create2<mid::DepRecvC>(value: Wei::zero(), args: (), salt: 0) }\n",
        ),
        (
            "app_dep_c_msg_sel",
            "use std::evm::{Evm, Wei}\n#[test]\nfn deploy() uses (evm: mut Evm) { let _ = evm.create2<mid::DepMsgC>(value: Wei::zero(), args: (), salt: 0) }\n",
        ),
        (
            "app_lane_codec_bits",
            "use core::marker::{Pinned, Storage}\n\
             use core::ops::{Location, StateIndex}\n\
             struct LocalMap {}\n\
             impl Pinned for LocalMap { type Space = Storage }\n\
             unsafe impl StateIndex for LocalMap {\n\
                 type Key = u256\n\
                 type Entry = u32\n\
                 type Lanes = mid::PackedLanes\n\
                 fn locate(self, _ root: u256, _ key: u256) -> Location { Location { slot: root + key, offset: 0 } }\n\
             }\n\
             pub contract App {\n\
                 mut m: LocalMap,\n\
                 init() uses (mut m) { m[0] = 1 }\n\
             }\n",
        ),
        (
            "app_sol_compat",
            "use std::abi::sol\n\
             msg M {\n\
                 #[selector = sol(\"ping(uint256)\")]\n\
                 Ping { x: mid::EvilWord } -> u256,\n\
             }\n\
             pub contract App {\n\
                 recv M { Ping { x } -> u256 { x.v } }\n\
             }\n",
        ),
        (
            "app_dep_gen_body",
            "#[test]\nfn t() { assert!(mid::g_dep<1>() == 1) }\n",
        ),
        (
            "app_root_param_assoc_ty",
            "trait HasArr { type Arr }\n\
             struct S<const N: usize> {}\n\
             impl<const N: usize> HasArr for S<N> { type Arr = [u8; N + u::peek()] }\n\
             #[test]\nfn t() { let _a: <S<1> as HasArr>::Arr = [0; 5] }\n",
        ),
    ];

    for (name, src) in refused_cases {
        write_file(
            &format!("{name}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\nu = {{ path = \"../u\" }}\nmid = {{ path = \"../mid\" }}\n"
            ),
        );
        write_file(&format!("{name}/src/lib.fe"), src);
        let (out, rc) = run_fe_main(&["check", root.join(name).to_str().unwrap()]);
        assert_ne!(rc, 0, "{name}: expected trust error:\n{out}");
        assert!(
            out.contains("reaches unsafe code in `u`, which is not allowed to use it"),
            "{name}: unexpected diagnostics:\n{out}"
        );
    }

    // Lone-path associated constants and parameterized anon consts relying on an untrusted unsafe impl.
    write_file(
        "u_impl/fe.toml",
        "[ingot]\nname = \"u_impl\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
    );
    write_file(
        "u_impl/src/lib.fe",
        "pub struct Sup {}\n\
         unsafe impl mid::PodE for Sup {}\n\
         unsafe impl mid::UnsafeLen for Sup {}\n",
    );
    for (name, src) in [
        (
            "app_lone_unsafe_default",
            "#[test]\nfn t() { let _a: [u8; <u_impl::Sup as mid::UnsafeLen>::N] = [0; 4] }\n",
        ),
        (
            "app_lone_blanket_const",
            "#[test]\nfn t() { let _a: [u8; <u_impl::Sup as mid::HasLen>::N] = [0; 4] }\n",
        ),
        (
            "app_lone_struct_field",
            "struct S { a: [u8; <u_impl::Sup as mid::HasLen>::N] }\n#[test]\nfn t() { let _s = S { a: [0; 4] } }\n",
        ),
        (
            "app_inherent_const_ty",
            "#[test]\nfn t() { let _a: [u8; mid::Plain<u_impl::Sup>::K] = [0; 4] }\n",
        ),
        (
            "app_param_anon_impl",
            "fn g<const N: usize>() -> usize { let _a: [u8; N + mid::const_len<u_impl::Sup>()] = [0; N + 4]\n 1 }\n#[test]\nfn t() { assert!(g<1>() == 1) }\n",
        ),
    ] {
        write_file(
            &format!("{name}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\nmid = {{ path = \"../mid\" }}\nu_impl = {{ path = \"../u_impl\" }}\n"
            ),
        );
        write_file(&format!("{name}/src/lib.fe"), src);
        let (out, rc) = run_fe_main(&["check", root.join(name).to_str().unwrap()]);
        assert_ne!(rc, 0, "{name}: expected reliance error:\n{out}");
        assert!(
            out.contains("relies on an `unsafe impl` that `u_impl` wrote"),
            "{name}: unexpected diagnostics:\n{out}"
        );
    }

    // Overridden defaults remain accepted (struct and function, alias and direct).
    write_file(
        "app_override_fp/fe.toml",
        "[ingot]\nname = \"app_override_fp\"\nversion = \"0.1.0\"\n[dependencies]\nmid = { path = \"../mid\" }\n",
    );
    write_file(
        "app_override_fp/src/lib.fe",
        "#[test]\nfn t() {\n    let _a = mid::WrapAlias<u256> { x: 1 }\n    let _b = mid::WrapInner<u256> { x: 1 }\n    assert!(mid::f_alias<u256>(1) == 1)\n    assert!(mid::f_direct<u256>(1) == 1)\n    assert!(mid::f_inner<u256>(1) == 1)\n}\n",
    );
    let (ok_out, ok_rc) = run_fe_main(&["check", root.join("app_override_fp").to_str().unwrap()]);
    assert_eq!(
        ok_rc, 0,
        "overridden generic defaults should stay accepted:\n{ok_out}"
    );

    // Cross-package memoization isolation: a trusted sibling reading `u::BAD` first
    // must not hide `u::BAD` from an untrusted sibling checked in the same workspace.
    write_file(
        "ws_memo/fe.toml",
        "[workspace]\nname = \"ws_memo\"\nversion = \"0.1.0\"\nmembers = [\"a_trusted\", \"z_untrusted\"]\n",
    );
    write_file(
        "ws_memo/a_trusted/fe.toml",
        "[ingot]\nname = \"a_trusted\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../../u\", allow_unsafe = true }\n",
    );
    write_file(
        "ws_memo/a_trusted/src/lib.fe",
        "pub const OK: u256 = u::BAD\n",
    );
    write_file(
        "ws_memo/z_untrusted/fe.toml",
        "[ingot]\nname = \"z_untrusted\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../../u\" }\n",
    );
    write_file(
        "ws_memo/z_untrusted/src/lib.fe",
        "pub const NOT_OK: u256 = u::BAD\n",
    );
    let (memo_out, memo_rc) = run_fe_main(&["check", root.join("ws_memo").to_str().unwrap()]);
    assert_ne!(
        memo_rc, 0,
        "expected untrusted member to be refused after trusted sibling:\n{memo_out}"
    );
    assert!(
        memo_out.contains("reaches unsafe code in `u`, which is not allowed to use it"),
        "expected trust error on untrusted workspace member:\n{memo_out}"
    );

    // Fixpoint-cycle safety: cyclic constants alongside an untrusted dependency do not panic.
    write_file(
        "app_cycle/fe.toml",
        "[ingot]\nname = \"app_cycle\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app_cycle/src/lib.fe",
        "const A: u256 = B + 1\nconst B: u256 = A + 1\n",
    );
    let (cyc_out, cyc_rc) = run_fe_main(&["check", root.join("app_cycle").to_str().unwrap()]);
    assert_ne!(
        cyc_rc, 0,
        "expected cyclic const diagnostic (not success):\n{cyc_out}"
    );
    assert!(
        !cyc_out.contains("panicked"),
        "cyclic constants must not panic during CTFE audit:\n{cyc_out}"
    );
}

#[test]
fn test_cli_test_profile_selects_workspace_dependency_arithmetic() {
    let fixture_dir = fe_test_runner_fixture_dir("dependency_arithmetic_profile");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (test_output, test_exit_code) = run_fe_main(&["test", fixture_dir_str]);
    assert_eq!(test_exit_code, 0, "fe test failed:\n{test_output}");
    assert!(
        test_output
            .contains("PASS  [<time>] dependency_arithmetic_profile_wraps_external_overflow")
            && test_output.contains("1 passed"),
        "expected test profile to force unchecked dependency arithmetic:\n{test_output}"
    );

    let (release_output, release_exit_code) =
        run_fe_main(&["test", "--profile", "release", fixture_dir_str]);
    assert_ne!(
        release_exit_code, 0,
        "expected release profile test failure:\n{release_output}"
    );
    assert!(
        release_output.contains("1 failed"),
        "expected checked dependency arithmetic in release profile:\n{release_output}"
    );
}

#[test]
fn test_cli_test_workspace_root_is_workspace_aware() {
    let root = workspace_fixture("test_workspace_fe_test_core_std_no_tests");
    let (output, exit_code) = run_fe_main_in_dir(&["test"], &root);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("running `fe test` for 2 inputs"),
        "expected workspace member expansion, got:\n{output}"
    );
    assert_eq!(
        output.matches("No tests found in").count(),
        2,
        "expected a no-tests warning for each workspace member, got:\n{output}"
    );
    assert!(
        !output.contains("Failed to emit test"),
        "unexpected codegen failure:\n{output}"
    );
    assert!(
        !output.contains("std::evm::EvmTarget"),
        "unexpected EvmTarget resolution error:\n{output}"
    );
}

#[test]
fn test_cli_workspace_cache_preserves_member_and_dependency_errors_without_tests() {
    for dependency_error in [false, true] {
        let temp = tempdir().expect("workspace fixture");
        let root = temp.path();
        fs::write(root.join("fe.toml"),
            "[workspace]\nname = \"cache_errors\"\nversion = \"0.1.0\"\nmembers = [\"first\", \"second\"]\n"
        ).unwrap();
        for name in ["first", "second", "bad"] {
            fs::create_dir_all(root.join(name).join("src")).unwrap();
            let dependency = if name == "second" && dependency_error {
                "[dependencies]\nbad = { path = \"../bad\" }\n"
            } else {
                ""
            };
            fs::write(
                root.join(name).join("fe.toml"),
                format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n{dependency}"),
            )
            .unwrap();
            let source = match name {
                "first" => "#[test]\nfn first_ok() { core::assert(true) }",
                "second" if dependency_error => "pub fn marker() {}",
                _ => "pub fn invalid(_ value: u256) -> bool { value }",
            };
            fs::write(root.join(name).join("src/lib.fe"), source).unwrap();
        }
        for grouped in [false, true] {
            let mut args = vec!["test", "--jobs", "1"];
            if grouped {
                args.push("--grouped");
            }
            let (output, exit_code) = run_fe_main_in_dir(&args, root);
            assert_ne!(exit_code, 0, "invalid zero-test member passed: {output}");
            assert!(
                output.contains("first_ok") && output.contains("1 passed"),
                "{output}"
            );
            assert!(output.contains("1 failed"), "{output}");
            if dependency_error {
                assert!(output.contains("Errors in dependency"), "{output}");
            }
        }
    }
}

#[test]
fn test_cli_workspace_cache_isolates_workspaces_with_identical_member_names() {
    let temp = tempdir().expect("workspace fixture");
    let mut workspaces = Vec::new();
    for (name, value) in [("left", 1), ("right", 2)] {
        let root = temp.path().join(name);
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join("fe.toml"),
            format!("[workspace]\nname = \"{name}\"\nversion = \"0.1.0\"\nmembers = [\"library\", \"app\"]\n")
        ).unwrap();
        for member in ["library", "app"] {
            fs::create_dir_all(root.join(member).join("src")).unwrap();
            let dependency = if member == "app" {
                "[dependencies]\nlibrary = true\n"
            } else {
                ""
            };
            fs::write(
                root.join(member).join("fe.toml"),
                format!("[ingot]\nname = \"{member}\"\nversion = \"0.1.0\"\n{dependency}"),
            )
            .unwrap();
            let source = if member == "library" {
                format!("pub fn value() -> u256 {{ {value} }}")
            } else {
                format!(
                    "#[test]\nfn member_value() {{ core::assert(library::value() == {value}) }}"
                )
            };
            fs::write(root.join(member).join("src/lib.fe"), source).unwrap();
        }
        workspaces.push(root);
    }
    for grouped in [false, true] {
        let mut args = vec![
            "test",
            "--jobs",
            "1",
            workspaces[0].to_str().unwrap(),
            workspaces[1].to_str().unwrap(),
        ];
        if grouped {
            args.push("--grouped");
        }
        let (output, exit_code) = run_fe_main(&args);
        assert_eq!(exit_code, 0, "{output}");
        assert!(
            output.contains("2 passed") && output.contains("0 failed"),
            "{output}"
        );
    }
}

#[test]
fn test_cli_test_workspace_ingot_selects_single_ingot() {
    let root = workspace_fixture("test_workspace_fe_test_core_std_no_tests");
    let (output, exit_code) = run_fe_main_in_dir(&["test", "--ingot", "app"], &root);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("ingots/core"),
        "expected selected ingot path in output, got:\n{output}"
    );
    assert!(
        !output.contains("ingots/std"),
        "did not expect non-selected ingot path in output, got:\n{output}"
    );
}

#[test]
fn test_cli_test_workspace_ingot_missing_member_is_error() {
    let root = workspace_fixture("test_workspace_fe_test_core_std_no_tests");
    let (output, exit_code) = run_fe_main_in_dir(&["test", "--ingot", "missing"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("No workspace member named \"missing\""),
        "expected missing-member error, got:\n{output}"
    );
}

#[test]
fn test_cli_test_dependency_diagnostics_block_codegen() {
    let fixture_dir = fe_test_runner_fixture_dir("dependency_diagnostic_gating");
    let fixture_dir = fixture_dir.to_str().expect("fixture path should be utf-8");
    let (output, exit_code) = run_fe_main(&["test", "--jobs", "1", "--ingot", "app", fixture_dir]);
    assert_ne!(
        exit_code, 0,
        "expected dependency diagnostic failure:\n{output}"
    );
    assert!(
        output.contains("Error: Errors in dependency"),
        "expected dependency error:\n{output}"
    );
    assert!(
        output.contains("associated const not defined in trait")
            && output.contains("missing associated const `HEAD_SIZE`"),
        "expected ABI trait diagnostics:\n{output}"
    );
    assert!(
        !output.contains("backend panicked") && !output.contains("panicked at"),
        "dependency diagnostics should block codegen before panic:\n{output}"
    );
}

/// Regression test: `create2` of a contract defined in another ingot within
/// the same workspace must compile and run correctly.
#[test]
fn test_cli_test_cross_ingot_create2() {
    let fixture_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test_runner/cross_ingot_create2");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (output, exit_code) = run_fe_main(&["test", fixture_dir_str]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("PASS  [<time>]  consumer test_create2_contract_from_other_ingot"),
        "expected cross-ingot create2 test, got:\n{output}"
    );
    assert!(
        output.contains("1 passed"),
        "expected 1 passed test, got:\n{output}"
    );
}

/// Regression test: `fe test` must discover tests in non-root modules of an
/// ingot even when `lib.fe` itself contains no `#[test]` functions.
#[test]
fn test_cli_test_ingot_discovers_tests_in_non_root_modules() {
    let fixture_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test_runner/ingot_tests_in_non_root_module");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (output, exit_code) = run_fe_main(&["test", fixture_dir_str]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("PASS  [<time>] test_add"),
        "expected test_add to be discovered, got:\n{output}"
    );
    assert!(
        output.contains("1 passed"),
        "expected 1 passed test, got:\n{output}"
    );
}

#[test]
fn test_cli_test_ingot_reports_mir_diagnostics_in_non_root_modules() {
    let temp = tempdir().expect("tempdir");
    let src = temp.path().join("src");
    fs::create_dir_all(&src).expect("create src");
    fs::write(
        temp.path().join("fe.toml"),
        "[ingot]\nname = \"non_root_mir_diagnostic\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(src.join("lib.fe"), "pub fn root_marker() {}\n").expect("write root module");
    fs::write(
        src.join("helper.fe"),
        r#"
struct Inner {}

fn bad(_ x: own Inner) {
    let y = x
    let z = x
}

#[test]
fn test_non_root_move_conflict() {
    bad(Inner {})
}
"#,
    )
    .expect("write helper module");

    let (output, exit_code) = run_fe_main(&["test", temp.path().to_str().expect("temp utf8")]);
    assert_ne!(exit_code, 0, "expected fe test to fail:\n{output}");
    assert!(
        output.contains("move conflict in `fn bad`"),
        "expected non-root MIR diagnostic, got:\n{output}"
    );
    assert_eq!(
        output.matches("move conflict in `fn bad`").count(),
        1,
        "expected non-root MIR diagnostic once, got:\n{output}"
    );
    assert!(
        !output.contains("Failed to emit test"),
        "expected diagnostics preflight before test emission, got:\n{output}"
    );
}

#[test]
fn test_cli_test_default_project_path_discovers_tests_in_non_root_modules() {
    let fixture_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test_runner/ingot_tests_in_non_root_module");

    let (output, exit_code) = run_fe_main_in_dir(&["test"], &fixture_dir);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("PASS  [<time>] test_add"),
        "expected test_add to be discovered, got:\n{output}"
    );
    assert!(
        output.contains("1 passed"),
        "expected 1 passed test, got:\n{output}"
    );
}

#[test]
fn test_cli_test_single_file_zero_sized_self_method_passes() {
    let fixture = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test/zero_sized_self_method.fe");
    let fixture = fixture.to_str().expect("fixture path utf8");

    let (output, exit_code) = run_fe_main(&["test", fixture]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");
    assert!(
        output.contains("PASS  [<time>] test_zero_sized_self_method"),
        "expected zero-sized self method test to pass, got:\n{output}"
    );
    assert!(
        output.contains("1 passed"),
        "expected 1 passed test, got:\n{output}"
    );
}

/// The fixture-directory test runs at the default level only; recursive raw
/// pointees are also executed unoptimized and fully optimized.
#[test]
fn test_recursive_raw_pointers_execute_at_o0_and_o2() {
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test/recursive_raw_pointer.fe");
    let fixture = fixture.to_str().expect("fixture path utf8");
    for level in ["-O0", "-O2"] {
        let (output, exit_code) = run_fe_main(&["test", "--jobs", "1", level, fixture]);
        assert_eq!(exit_code, 0, "fe test {level} failed:\n{output}");
        assert!(
            output.contains("9 passed; 0 failed"),
            "expected every recursive raw-pointer test to run at {level}:\n{output}"
        );
    }
}

/// Unoptimized, a fresh object holds whatever its memory last held, so
/// clearing a packed element that is a struct, as `pop` on a `SolArray` of
/// `Uint24` does, must write a zero value rather than copy a fresh object.
#[test]
fn test_sol_storage_collections_execute_at_o0() {
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test/sol_storage_collections.fe");
    let fixture = fixture.to_str().expect("fixture path utf8");
    let (output, exit_code) = run_fe_main(&["test", "--jobs", "1", "-O0", fixture]);
    assert_eq!(exit_code, 0, "fe test -O0 failed:\n{output}");
    assert!(
        output.contains("21 passed; 0 failed"),
        "expected every storage collection test to run at -O0:\n{output}"
    );
}

/// Unwinding a successful halt through the frames that hold lane copies
/// differs by optimization level: the fixture directory runs it at the
/// default level only.
#[test]
fn test_lane_holds_before_halts_execute_at_every_level() {
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test/lane_holds_before_halts.fe");
    let fixture = fixture.to_str().expect("fixture path utf8");
    for level in ["-O0", "-O1", "-O2", "-Os"] {
        let (output, exit_code) = run_fe_main(&["test", "--jobs", "1", level, fixture]);
        assert_eq!(exit_code, 0, "fe test {level} failed:\n{output}");
        assert!(
            output.contains("11 passed; 0 failed"),
            "expected every halting lane test to run at {level}:\n{output}"
        );
    }
}

#[test]
fn test_cli_test_emit_ir_and_rmir_writes_artifacts() {
    let temp = tempdir().expect("tempdir");
    let fixture = temp.path().join("emit_test.fe");
    fs::write(&fixture, "#[test]\nfn test_pass() {}\n").expect("write fixture");
    let fixture = fixture.to_str().expect("fixture path utf8");

    let (output, exit_code) =
        run_fe_main(&["test", "--jobs", "1", "-O0", "--emit", "ir,rmir", fixture]);
    assert_eq!(exit_code, 0, "fe test failed:\n{output}");

    let out_dir = temp.path().join("out");
    let sona_path = out_dir.join("emit_test.test.sona");
    let rmir_path = out_dir.join("emit_test.test.rmir");
    assert!(
        sona_path.is_file(),
        "missing Sonatina IR artifact:\n{output}"
    );
    assert!(rmir_path.is_file(), "missing rMIR artifact:\n{output}");

    let sona = fs::read_to_string(&sona_path).expect("read Sonatina IR");
    let rmir = fs::read_to_string(&rmir_path).expect("read rMIR");
    assert!(
        sona.contains("target = \"evm-ethereum-osaka\""),
        "unexpected Sonatina IR:\n{sona}"
    );
    assert!(
        rmir.contains("package"),
        "unexpected rMIR package dump:\n{rmir}"
    );
    assert!(rmir.contains("bb0:"), "unexpected rMIR body dump:\n{rmir}");
    assert!(
        output.contains("Wrote "),
        "expected artifact output, got:\n{output}"
    );
}

#[test]
fn test_cli_test_single_input_suite_setup_failure_surfaces_error_status() {
    let temp = tempdir().expect("tempdir");
    let invalid = temp.path().join("not_a_fe_input.txt");
    fs::write(&invalid, "not an fe input").expect("write invalid input");
    let invalid = invalid.to_str().expect("invalid path utf8");

    let (output, exit_code) = run_fe_main(&["test", invalid]);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains(
            "ERROR [<time>] Path must be either a .fe file or a directory containing fe.toml"
        ),
        "expected setup failure status line, got:\n{output}"
    );
}

#[test]
fn test_tree_workspace_default_member_version() {
    let root = workspace_fixture("tree_default_member_version");
    let snapshot_path = root.join("tree_default_member_version.case");
    let (output, _) = run_fe_main_in_dir(&["tree"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_tree_exits_1_on_init_diagnostics() {
    let fixture_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/ingots/cycle_a");
    let fixture_dir_str = fixture_dir.to_str().expect("fixture dir utf8");

    let (output, exit_code) = run_fe_main(&["tree", fixture_dir_str]);
    assert_eq!(exit_code, 1, "expected exit code 1:\n{output}");
    assert!(
        output.contains("=== STDOUT ==="),
        "expected tree output on stdout:\n{output}"
    );
    assert!(
        output.contains("=== STDERR ==="),
        "expected diagnostics on stderr:\n{output}"
    );
    assert!(
        output.contains("Error:"),
        "expected Error diagnostics:\n{output}"
    );
}

#[test]
fn test_cli_workspace_name_path_mismatch() {
    let root = workspace_fixture("ambiguous_mismatch");
    let snapshot_path = root.join("mismatch.case");
    let (output, _) = run_fe_main_in_dir(&["check", "app"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_name_path_same() {
    let root = workspace_fixture("ambiguous_same");
    let snapshot_path = root.join("same.case");
    let (output, _) = run_fe_main_in_dir(&["check", "app"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_inter_workspace_dependency() {
    let root = workspace_fixture("inter_workspace");
    let workspace_a = root.join("workspace_a");
    let snapshot_path = root.join("app_dep.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &workspace_a);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_dependency_in_scope() {
    let root = workspace_fixture("dependency_scope");
    let snapshot_path = root.join("dependency_in_scope.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_dependency_in_scope_file_path() {
    let root = workspace_fixture("dependency_scope");
    let snapshot_path = root.join("dependency_in_scope_file_path.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app/src/lib.fe"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_dependency_in_scope_file_path_standalone() {
    let root = workspace_fixture("dependency_scope");
    let snapshot_path = root.join("dependency_in_scope_file_path_standalone.case");
    let (output, exit_code) =
        run_fe_main_in_dir(&["check", "--standalone", "ingots/app/src/lib.fe"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_build_workspace_contract_ambiguous() {
    let root = workspace_fixture("build_contract_ambiguity");
    let snapshot_path = root.join("build_contract_ambiguity_contract_ambiguous.case");
    let (output, exit_code) = run_fe_main_in_dir(&["build", "--contract", "Foo"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_build_workspace_collisions_are_rejected() {
    let root = workspace_fixture("build_contract_ambiguity");
    let snapshot_path = root.join("build_contract_ambiguity_collisions.case");
    let (output, exit_code) = run_fe_main_in_dir(&["build"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_build_emit_abi_workspace_empty_collisions_are_allowed() {
    let root = workspace_fixture("build_contract_ambiguity");
    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();
    let (output, exit_code) = run_fe_main_in_dir(
        &["build", "--emit", "abi", "--out-dir", out_dir_str.as_str()],
        &root,
    );
    assert_eq!(exit_code, 0, "expected zero exit code:\n{output}");
    assert!(
        !output.contains("Contract names collide"),
        "unexpected collision error:\n{output}"
    );
    assert!(
        !out_dir.join("Foo.abi.json").exists(),
        "empty ABI-only workspace build should not write an ABI artifact"
    );
}

#[test]
fn test_cli_build_emit_abi_workspace_nonempty_collisions_are_rejected() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    fs::create_dir_all(root.join("ingots/a/src")).expect("create ingot a");
    fs::create_dir_all(root.join("ingots/b/src")).expect("create ingot b");
    fs::write(
        root.join("fe.toml"),
        r#"[workspace]
name = "emit_abi_workspace_collision"
version = "0.1.0"
members = [
  { path = "ingots/a", name = "a" },
  { path = "ingots/b", name = "b" },
]
"#,
    )
    .expect("write workspace fe.toml");
    fs::write(
        root.join("ingots/a/fe.toml"),
        "[ingot]\nname = \"a\"\nversion = \"0.1.0\"\n",
    )
    .expect("write ingot a fe.toml");
    fs::write(
        root.join("ingots/b/fe.toml"),
        "[ingot]\nname = \"b\"\nversion = \"0.1.0\"\n",
    )
    .expect("write ingot b fe.toml");
    fs::write(
        root.join("ingots/a/src/lib.fe"),
        r#"
use std::abi::sol

msg FooMsg {
    #[selector = sol("ping()")]
    Ping,
}

pub contract Foo {
    recv FooMsg {
        Ping {}
    }
}
"#,
    )
    .expect("write ingot a source");
    fs::write(
        root.join("ingots/b/src/lib.fe"),
        r#"
use std::abi::sol

msg FooMsg {
    #[selector = sol("pong()")]
    Pong,
}

pub contract Foo {
    recv FooMsg {
        Pong {}
    }
}
"#,
    )
    .expect("write ingot b source");

    let (output, exit_code) = run_fe_main_in_dir(&["build", "--emit", "abi"], root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("Contract names collide in a flat workspace output directory"),
        "expected ABI collision error:\n{output}"
    );
}

#[test]
fn test_cli_build_workspace_case_insensitive_collisions_are_rejected() {
    let root = workspace_fixture("build_contract_case_collision");
    let snapshot_path = root.join("build_contract_case_collision.case");
    let (output, exit_code) = run_fe_main_in_dir(&["build"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_build_emit_ir_workspace_member_case_collisions_are_rejected() {
    let root = workspace_fixture("build_ir_member_case_collision");
    let snapshot_path = root.join("build_ir_member_case_collision.case");
    let (output, exit_code) = run_fe_main_in_dir(&["build", "--emit", "ir"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_build_workspace_root_contract_not_found() {
    let root = workspace_fixture("build_workspace_root");
    let snapshot_path = root.join("build_workspace_root_contract_not_found.case");
    let (output, exit_code) = run_fe_main_in_dir(&["build", "--contract", "DoesNotExist"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_build_workspace_root_defaults_to_sonatina_and_writes_hex_artifacts() {
    let root = workspace_fixture("build_workspace_root");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) =
        run_fe_main_in_dir(&["build", "--out-dir", out_dir_str.as_str()], &root);
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    assert_hex_artifact(&out_dir.join("Foo.bin"));
    assert_hex_artifact(&out_dir.join("Foo.runtime.bin"));
    assert_hex_artifact(&out_dir.join("Bar.bin"));
    assert_hex_artifact(&out_dir.join("Bar.runtime.bin"));
}

#[test]
fn test_cli_build_workspace_root_ingot_selects_single_member() {
    let root = workspace_fixture("build_workspace_root");

    let temp = tempdir().expect("tempdir");
    let out_dir = temp.path().join("out");
    let out_dir_str = out_dir.to_string_lossy().to_string();

    let (output, exit_code) = run_fe_main_in_dir(
        &["build", "--out-dir", out_dir_str.as_str(), "--ingot", "a"],
        &root,
    );
    assert_eq!(exit_code, 0, "fe build failed:\n{output}");

    assert_hex_artifact(&out_dir.join("Foo.bin"));
    assert_hex_artifact(&out_dir.join("Foo.runtime.bin"));
    assert!(
        !out_dir.join("Bar.bin").exists(),
        "did not expect artifacts for non-selected member"
    );
    assert!(
        !out_dir.join("Bar.runtime.bin").exists(),
        "did not expect artifacts for non-selected member"
    );
}

#[test]
fn test_cli_build_workspace_root_ingot_missing_member_is_error() {
    let root = workspace_fixture("build_workspace_root");
    let (output, exit_code) = run_fe_main_in_dir(&["build", "--ingot", "missing"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("No workspace member named \"missing\""),
        "expected missing-member error, got:\n{output}"
    );
}

#[test]
fn test_cli_check_workspace_ingot_missing_member_is_error() {
    let root = workspace_fixture("build_workspace_root");
    let (output, exit_code) = run_fe_main_in_dir(&["check", "--ingot", "missing"], &root);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("No workspace member named \"missing\""),
        "expected missing-member error, got:\n{output}"
    );
}

#[test]
fn test_cli_check_ingot_requires_workspace_root() {
    let root = workspace_fixture("build_workspace_root");
    let member = root.join("ingots/a");
    let (output, exit_code) = run_fe_main_in_dir(&["check", "--ingot", "a"], &member);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("`--ingot` requires an input path that resolves to a workspace root"),
        "expected workspace-root error, got:\n{output}"
    );
}

#[test]
fn test_cli_check_workspace_ingot_does_not_match_directory_name() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    fs::write(
        root.join("fe.toml"),
        r#"[workspace]
name = "ingot_member_identity"
version = "0.1.0"
members = [
  { path = "ingots/target", name = "a" },
  "libs/*",
]
"#,
    )
    .expect("write workspace fe.toml");

    let target_src = root.join("ingots/target/src");
    fs::create_dir_all(&target_src).expect("create target src dir");
    fs::write(
        root.join("ingots/target/fe.toml"),
        "[ingot]\nname = \"a\"\nversion = \"0.1.0\"\n",
    )
    .expect("write target fe.toml");
    fs::write(target_src.join("lib.fe"), "pub fn main() {}\n").expect("write target source");

    let non_target_src = root.join("libs/a/src");
    fs::create_dir_all(&non_target_src).expect("create non-target src dir");
    fs::write(
        root.join("libs/a/fe.toml"),
        "[ingot]\nname = \"not_a\"\nversion = \"0.1.0\"\n",
    )
    .expect("write non-target fe.toml");
    fs::write(non_target_src.join("lib.fe"), "pub fn broken(\n").expect("write non-target source");

    let (output, exit_code) = run_fe_main_in_dir(&["check", "--ingot", "a"], root);
    assert_eq!(exit_code, 0, "fe check --ingot a failed:\n{output}");
}

#[test]
fn test_cli_build_opt_level_flag_is_error() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/build/simple_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let (output, exit_code) = run_fe_main(&["build", "--opt-level", "0", fixture_path_str]);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("unexpected argument '--opt-level'"),
        "expected `fe build` to reject `--opt-level`, got:\n{output}"
    );
}

#[test]
fn test_cli_check_optimize_flag_is_error() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/cli_output/build/simple_contract.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let (output, exit_code) = run_fe_main(&["check", "--optimize", "0", fixture_path_str]);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("unexpected argument '--optimize'"),
        "expected `fe check` to reject optimization flags, got:\n{output}"
    );
}

#[test]
fn test_cli_test_opt_level_flag_is_error() {
    let fixture_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test_runner/pass.fe");
    let fixture_path_str = fixture_path.to_str().expect("fixture path utf8");

    let (output, exit_code) = run_fe_main(&["test", "--opt-level", "0", fixture_path_str]);
    assert_ne!(exit_code, 0, "expected non-zero exit code:\n{output}");
    assert!(
        output.contains("unexpected argument '--opt-level'"),
        "expected `fe test` to reject `--opt-level`, got:\n{output}"
    );
}

#[test]
fn test_cli_inter_workspace_requires_member_selection() {
    let root = workspace_fixture("inter_workspace_requires_selection");
    let workspace_a = root.join("workspace_a");
    let snapshot_path = root.join("requires_selection.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &workspace_a);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_inter_workspace_member_selected_by_name() {
    let root = workspace_fixture("inter_workspace_select_by_name");
    let workspace_a = root.join("workspace_a");
    let snapshot_path = root.join("selected_by_name.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &workspace_a);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_inter_workspace_member_selected_with_alias_ok() {
    let root = workspace_fixture("inter_workspace_select_alias_ok");
    let workspace_a = root.join("workspace_a");
    let snapshot_path = root.join("alias_ok.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &workspace_a);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_inter_workspace_member_selected_with_alias_mismatch() {
    let root = workspace_fixture("inter_workspace_select_alias_mismatch");
    let workspace_a = root.join("workspace_a");
    let snapshot_path = root.join("alias_mismatch.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &workspace_a);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_inter_workspace_member_selected_with_version_mismatch() {
    let root = workspace_fixture("inter_workspace_select_version_mismatch");
    let workspace_a = root.join("workspace_a");
    let snapshot_path = root.join("version_mismatch.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &workspace_a);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_inter_workspace_member_selected_name_not_found() {
    let root = workspace_fixture("inter_workspace_select_name_not_found");
    let workspace_a = root.join("workspace_a");
    let snapshot_path = root.join("name_not_found.case");
    let (output, _) = run_fe_main_in_dir(&["check", "ingots/app"], &workspace_a);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_duplicate_member_name_is_rejected() {
    let root = workspace_fixture("duplicate_member_name");
    let snapshot_path = root.join("duplicate_member_name.case");
    let (output, _) = run_fe_main_in_dir(&["check"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_explicit_workspace_root_path() {
    let root = explicit_path_fixture("workspace");
    let snapshot_path = explicit_path_fixture("workspace_root.case");
    let (output, _) = run_fe_main_in_dir(&["check", root.to_str().unwrap()], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_explicit_ingot_root_path() {
    let root = explicit_path_fixture("ingot_only");
    let snapshot_path = explicit_path_fixture("ingot_root.case");
    let (output, _) = run_fe_main_in_dir(&["check", root.to_str().unwrap()], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_explicit_fe_toml_path_is_rejected() {
    let root = explicit_path_fixture("ingot_only");
    let fe_toml = root.join("fe.toml");
    let snapshot_path = explicit_path_fixture("fe_toml_path.case");
    let (output, _) = run_fe_main_in_dir(&["check", fe_toml.to_str().unwrap()], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_explicit_standalone_fe_file_path() {
    let root = explicit_path_fixture("standalone");
    let file_path = root.join("standalone.fe");
    let snapshot_path = explicit_path_fixture("standalone_file.case");
    let (output, _) = run_fe_main_in_dir(&["check", file_path.to_str().unwrap()], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_tree_workspace_member_by_name() {
    let root = workspace_fixture("member_resolution");
    let snapshot_path = root.join("tree_by_name.case");
    let (output, _) = run_fe_main_in_dir(&["tree", "app"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_tree_workspace_dependency_import() {
    let root = workspace_fixture("workspace_dependency_import");
    let snapshot_path = root.join("workspace_dependency_import.case");
    let (output, _) = run_fe_main_in_dir(&["tree"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_dependency_version_mismatch() {
    let root = workspace_fixture("workspace_dependency_version_mismatch");
    let snapshot_path = root.join("workspace_dependency_version_mismatch.case");
    let (output, _) = run_fe_main_in_dir(&["check"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_dependency_alias_conflict() {
    let root = workspace_fixture("workspace_dependency_alias_conflict");
    let snapshot_path = root.join("workspace_dependency_alias_conflict.case");
    let (output, _) = run_fe_main_in_dir(&["check"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_default_members_skips_non_default() {
    let root = workspace_fixture("default_members_skip_dev");
    let snapshot_path = root.join("default_members_skip_dev.case");
    let (output, _) = run_fe_main_in_dir(&["check"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn test_cli_workspace_exclude_skips_member() {
    let root = workspace_fixture("exclude_patterns_skip_member");
    let snapshot_path = root.join("exclude_patterns_skip_member.case");
    let (output, _) = run_fe_main_in_dir(&["check"], &root);
    snap_test!(output, snapshot_path.to_str().unwrap());
}

#[test]
fn unsupported_macro_calls_are_cli_errors() {
    let dir = tempdir().expect("temp dir");
    let source = dir.path().join("unsupported_macro.fe");
    fs::write(&source, "#[test]\nfn unsupported() { funsig!(x) }\n")
        .expect("write unsupported macro fixture");
    let source = source.to_str().expect("source path utf8");

    for command in ["check", "build", "test"] {
        for recovery in [false, true] {
            let mut args = vec![command, source];
            if command != "test" {
                args.push("--standalone");
            }
            if recovery {
                args.push("--recovery-mode");
            }
            let (output, exit_code) = run_fe_main_in_dir(&args, dir.path());
            assert_eq!(exit_code, 1, "fe {args:?}:\n{output}");
            assert!(output.contains("unsupported macro call"), "{output}");
            assert!(!output.contains("panicked at"), "{output}");
        }
    }
}

#[test]
fn immutable_aggregate_forwarding_at_all_optimization_levels() {
    let fixture = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test/immutable_aggregate_forwarding.fe");
    // The fixture test covers the default level (1).
    for level in ["0", "2", "s"] {
        let (output, exit_code) = run_fe_main(&[
            "test",
            "--jobs",
            "1",
            "--optimize",
            level,
            fixture.to_str().expect("fixture path utf8"),
        ]);
        assert_eq!(
            exit_code, 0,
            "aggregate forwarding failed at -O {level}:\n{output}"
        );
    }
}

#[test]
fn effect_aliasing_at_all_optimization_levels() {
    // The fixture tests cover the default level (1).
    for name in ["effect_aliasing", "effect_aliasing_lanes"] {
        let fixture = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join(format!("tests/fixtures/fe_test/{name}.fe"));
        for level in ["0", "2", "s"] {
            let (output, exit_code) = run_fe_main(&[
                "test",
                "--jobs",
                "1",
                "--optimize",
                level,
                fixture.to_str().expect("fixture path utf8"),
            ]);
            assert_eq!(exit_code, 0, "{name} failed at -O {level}:\n{output}");
        }
    }
}

#[test]
fn returned_array_copy_at_all_optimization_levels() {
    let fixture = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test/returned_array_copy.fe");
    // The fixture test covers the default level (1).
    for level in ["0", "2", "s"] {
        let (output, exit_code) = run_fe_main(&[
            "test",
            "--jobs",
            "1",
            "--optimize",
            level,
            fixture.to_str().expect("fixture path utf8"),
        ]);
        assert_eq!(exit_code, 0, "array copies failed at -O {level}:\n{output}");
    }
}

#[test]
fn wide_function_arguments_at_all_optimization_levels() {
    let fixture = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/fe_test/wide_function_arguments.fe");
    // The fixture test covers the default level (1).
    for level in ["0", "2", "s"] {
        let (output, exit_code) = run_fe_main(&[
            "test",
            "--jobs",
            "1",
            "--optimize",
            level,
            fixture.to_str().expect("fixture path utf8"),
        ]);
        assert_eq!(exit_code, 0, "wide calls failed at -O {level}:\n{output}");
    }
}

#[test]
fn payable_returns_at_all_optimization_levels() {
    let fixture =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/fe_test/payable_return.fe");
    // The fixture test covers the default level (1).
    for level in ["0", "2", "s"] {
        let (output, exit_code) = run_fe_main(&[
            "test",
            "--jobs",
            "1",
            "--optimize",
            level,
            fixture.to_str().expect("fixture path utf8"),
        ]);
        assert_eq!(
            exit_code, 0,
            "payable returns failed at -O {level}:\n{output}"
        );
    }
}

#[test]
fn test_cli_build_payable_return_abi() {
    let fixture =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/fe_test/payable_return.fe");
    let out = tempdir().expect("output directory");
    let (output, exit_code) = run_fe_main(&[
        "build",
        "--standalone",
        "--out-dir",
        out.path().to_str().unwrap(),
        fixture.to_str().unwrap(),
    ]);
    assert_eq!(exit_code, 0, "payable build failed:\n{output}");
    let abi: Value = serde_json::from_str(
        &fs::read_to_string(out.path().join("PayableReturnBox.abi.json")).unwrap(),
    )
    .unwrap();
    let deposit = abi
        .as_array()
        .unwrap()
        .iter()
        .find(|entry| entry["type"] == "function" && entry["name"] == "deposit")
        .expect("deposit ABI entry");
    assert_eq!(deposit["stateMutability"], "payable");
    assert_eq!(
        deposit["outputs"],
        serde_json::json!([{"name": "", "type": "uint256"}])
    );
}

/// Programs that read an associated constant folded inside arithmetic, use an
/// implementation whose unused associated type evaluates unsafe code, receive
/// a message whose selector evaluates nothing from `u`, and create a contract
/// whose slot does: each is refused or accepted by what it evaluates, and
/// every program is accepted with the permission for `u`.
#[test]
fn test_cli_check_judges_selection_arithmetic_selectors_and_slots() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw_len() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw_len() } }\n\
         unsafe const fn raw_u256() -> u256 { 9 }\n\
         pub const fn peek_u256() -> u256 { unsafe { raw_u256() } }\n",
    );
    write_file(
        "mid/fe.toml",
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "mid/src/lib.fe",
        "pub trait Tr { type A\n fn get() -> usize }\n\
         pub struct S {}\n\
         impl Tr for S { type A = [u8; u::peek()]\n fn get() -> usize { 1 } }\n\
         pub fn needs<T: Tr>() -> usize { 1 }\n\
         pub trait HasN { const N: usize }\n\
         pub struct S2 {}\n\
         impl HasN for S2 { const N: usize = u::peek() }\n\
         pub trait Sup<const N: usize> {}\n\
         pub trait TrS: Sup<{ u::peek() }> {}\n\
         pub struct S1 {}\n\
         impl Sup<4> for S1 {}\n\
         impl TrS for S1 {}\n\
         pub fn needs_s<T: TrS>() -> usize { 1 }\n\
         pub trait TrC { type A\n const C: Self::A }\n\
         pub struct S3 {}\n\
         impl TrC for S3 { type A = [u8; u::peek()]\n const C: Self::A = [0; 4] }\n\
         pub trait Tr2 { type B }\n\
         pub struct X {}\n\
         impl Tr2 for X { type B = [u8; u::peek()] }\n\
         pub trait TrN { type A }\n\
         pub struct S4 {}\n\
         impl TrN for S4 { type A = <X as Tr2>::B }\n\
         pub struct W<const N: usize> {}\n\
         pub trait TrG { type A }\n\
         pub struct S5 {}\n\
         impl TrG for S5 { type A = W<{ u::peek() }> }\n\
         pub trait TrO { type A\n fn get() -> usize }\n\
         pub struct S6 {}\n\
         impl TrO for S6 { type A = <X as Tr2>::B\n fn get() -> usize { 1 } }\n\
         pub struct Guarded<const N: usize> where N < u::peek() {}\n\
         pub trait TrR { type A\n fn get() -> usize }\n\
         pub struct S7 {}\n\
         impl TrR for S7 { type A = Guarded<1>\n fn get() -> usize { 1 } }\n\
         pub msg OkM {\n    #[selector = 0x11111111]\n    Ping -> u256,\n}\n\
         pub contract SlotC {\n    #[slot(u::peek_u256())]\n    mut x: u256,\n    init() {}\n}\n",
    );

    // (name, program, refused without the permission for `u`)
    let programs: &[(&str, &str, bool)] = &[
        (
            "p1_trait_const_in_arithmetic",
            "pub fn f() -> usize {\n    let a: [u8; <mid::S2 as mid::HasN>::N + 0] = [0; 4]\n    a.len()\n}\n",
            true,
        ),
        (
            "p2_unused_associated_type",
            "#[test]\nfn needs_the_impl() { assert!(mid::needs<mid::S>() == 1) }\n",
            false,
        ),
        (
            "p3_method_of_an_impl",
            "#[test]\nfn calls_a_method() { assert!(<mid::S as mid::Tr>::get() == 1) }\n",
            false,
        ),
        (
            "s1_constant_argument_of_a_supertrait",
            "pub fn f() -> usize { mid::needs_s<mid::S1>() }\n",
            true,
        ),
        (
            "c1_constant_type_names_an_associated_type",
            "pub fn f() -> usize {\n    let c = <mid::S3 as mid::TrC>::C\n    c.len()\n}\n",
            true,
        ),
        (
            "n1_nested_projection",
            "pub fn f() -> usize {\n    let a: <mid::S4 as mid::TrN>::A = [0; 4]\n    a.len()\n}\n",
            true,
        ),
        (
            "g1_constant_argument_of_an_associated_type",
            "pub fn f() { let _a: <mid::S5 as mid::TrG>::A = mid::W<4> {} }\n",
            true,
        ),
        (
            "o1_unused_nested_projection",
            "pub fn f() -> usize { <mid::S6 as mid::TrO>::get() }\n",
            false,
        ),
        (
            "r1_unused_associated_type_with_a_requirement",
            "pub fn f() -> usize { <mid::S7 as mid::TrR>::get() }\n",
            false,
        ),
        (
            "r2_used_associated_type_with_a_requirement",
            "pub fn f() { let _a: <mid::S7 as mid::TrR>::A = mid::Guarded<1> {} }\n",
            true,
        ),
        (
            "p4_selector_without_unsafe",
            "pub contract App {\n    recv mid::OkM { Ping -> u256 { 1 } }\n}\n",
            false,
        ),
        (
            "p5_create_a_contract_with_an_unsafe_slot",
            "use std::evm::{Evm, Wei}\n\
             #[test]\nfn deploy() uses (evm: mut Evm) {\n    let _ = evm.create2<mid::SlotC>(value: Wei::zero(), args: (), salt: 0)\n}\n",
            true,
        ),
    ];
    for (name, src, refused) in programs {
        for granted in [false, true] {
            let u = if granted {
                "u = { path = \"../u\", allow_unsafe = true }"
            } else {
                "u = { path = \"../u\" }"
            };
            let app = format!("{name}{}", if granted { "_granted" } else { "" });
            write_file(
                &format!("{app}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{app}\"\nversion = \"0.1.0\"\n[dependencies]\n{u}\nmid = {{ path = \"../mid\" }}\n"
                ),
            );
            write_file(&format!("{app}/src/lib.fe"), src);
            let (out, rc) = run_fe_main(&["check", root.join(&app).to_str().unwrap()]);
            if *refused && !granted {
                assert_ne!(rc, 0, "{name}: expected a trust error:\n{out}");
                assert!(
                    out.contains("reaches unsafe code in `u`, which is not allowed to use it"),
                    "{name}: unexpected diagnostics:\n{out}"
                );
            } else {
                assert_eq!(
                    rc, 0,
                    "{name} (granted: {granted}): expected acceptance:\n{out}"
                );
            }
        }
    }
}

/// `fe check` of `dir`, which must finish within `seconds`; `None` when it does
/// not (the process is killed).
fn run_fe_check_bounded(dir: &Path, seconds: u64) -> Option<(String, i32)> {
    run_fe_check_bounded_with_env(dir, seconds, &[])
}

fn run_fe_check_bounded_with_env(
    dir: &Path,
    seconds: u64,
    env: &[(&str, &str)],
) -> Option<(String, i32)> {
    run_fe_command_bounded_with_env(
        &[
            "--color",
            "never",
            "check",
            dir.to_str().expect("utf-8 path"),
        ],
        seconds,
        env,
    )
}

fn run_fe_command_bounded_with_env(
    args: &[&str],
    seconds: u64,
    env: &[(&str, &str)],
) -> Option<(String, i32)> {
    use std::io::{Read, Seek, SeekFrom};
    use std::process::Stdio;
    use std::time::{Duration, Instant};

    let mut stdout_file = tempfile::tempfile().expect("create stdout tempfile");
    let mut stderr_file = tempfile::tempfile().expect("create stderr tempfile");
    let stdout_stdio = Stdio::from(stdout_file.try_clone().expect("clone stdout tempfile"));
    let stderr_stdio = Stdio::from(stderr_file.try_clone().expect("clone stderr tempfile"));

    let mut child = Command::new(fe_binary())
        .args(args)
        .env("NO_COLOR", "1")
        .envs(env.iter().copied())
        .stdout(stdout_stdio)
        .stderr(stderr_stdio)
        .spawn()
        .expect("spawn fe command");
    let deadline = Instant::now() + Duration::from_secs(seconds);
    loop {
        if let Some(status) = child.try_wait().expect("poll fe") {
            let mut stdout = Vec::new();
            let mut stderr = Vec::new();
            stdout_file
                .seek(SeekFrom::Start(0))
                .expect("rewind stdout tempfile");
            stdout_file
                .read_to_end(&mut stdout)
                .expect("read stdout tempfile");
            stderr_file
                .seek(SeekFrom::Start(0))
                .expect("rewind stderr tempfile");
            stderr_file
                .read_to_end(&mut stderr)
                .expect("read stderr tempfile");
            let text = format!(
                "{}{}",
                String::from_utf8_lossy(&stdout),
                String::from_utf8_lossy(&stderr)
            );
            return Some((text, status.code().unwrap_or(-1)));
        }
        if Instant::now() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            return None;
        }
        std::thread::sleep(Duration::from_millis(50));
    }
}

/// What an implementation obliges its trait to prove (the supertraits and the
/// bounds on its associated types) is proved once for each implementation,
/// with its parameters abstract. A bound whose associated type grows with each
/// instantiation therefore finishes, and a bound that only an `unsafe impl`
/// satisfies is still relied on.
#[test]
fn test_cli_check_proves_what_an_implementation_obliges_once() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    let package = |name: &str, deps: &[&str], src: &str| {
        let deps: String = deps
            .iter()
            .map(|dep| format!("{dep} = {{ path = \"../{dep}\" }}\n"))
            .collect();
        write_file(
            &format!("{name}/fe.toml"),
            &format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\n{deps}"),
        );
        write_file(&format!("{name}/src/lib.fe"), src);
    };
    package(
        "base",
        &[],
        "pub unsafe trait Pod {}\n\
         pub trait Chain {\n    type Next: Chain\n    type Bottom: Pod\n}\n",
    );
    // A package with an `unsafe impl`, an `unsafe` block and a chain whose
    // bound grows at each instantiation.
    package(
        "u",
        &["base"],
        "pub struct Leaf {}\n\
         unsafe impl base::Pod for Leaf {}\n\
         pub struct Sup {}\n\
         unsafe impl base::Pod for Sup {}\n\
         unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n\
         pub struct Wrapper<T> { pub t: T }\n\
         pub trait Next { type N: Next }\n\
         impl<T> Next for Wrapper<T> { type N = Wrapper<Wrapper<T>> }\n\
         pub fn need<C: Next>(_ c: C) -> usize { 1 }\n",
    );
    // A package whose only unsafe code is an unused `unsafe fn`.
    package(
        "w",
        &[],
        "unsafe fn raw() -> usize { 4 }\npub fn safe() -> usize { 4 }\n",
    );
    package(
        "m_chain",
        &["base", "u"],
        "pub struct Wrapper<T> { pub t: T }\n\
         impl<T> base::Chain for Wrapper<T> {\n    type Next = Wrapper<Wrapper<T>>\n    type Bottom = u::Leaf\n}\n\
         pub fn need<C: base::Chain>(_ c: C) -> usize { 1 }\n",
    );
    package(
        "m_bound",
        &["base", "u"],
        "pub trait Tr { type A: base::Pod }\n\
         pub struct S {}\n\
         impl Tr for S { type A = u::Sup }\n\
         pub fn needs<T: Tr>() -> usize { 1 }\n",
    );
    package(
        "m_super",
        &["base", "u"],
        "pub struct S {}\n\
         unsafe impl base::Pod for S {}\n\
         pub trait Tr: base::Pod {}\n\
         impl Tr for S {}\n\
         pub fn needs<T: Tr>() -> usize { 1 }\n",
    );
    package(
        "m_where",
        &["base", "u"],
        "pub struct W<T> { pub t: T }\n\
         pub trait Tr { type A }\n\
         impl<T: base::Pod> Tr for W<T> { type A = T }\n\
         pub fn needs<T: Tr>() -> usize { 1 }\n",
    );

    // (name, dependencies, source, packages whose permission it needs)
    let programs: &[(&str, &[&str], &str, &[&str])] = &[
        (
            "chain_in_the_application",
            &["u"],
            "pub trait Chain { type Next: Chain }\n\
             pub struct Wrapper<T> { pub t: T }\n\
             impl<T> Chain for Wrapper<T> { type Next = Wrapper<Wrapper<T>> }\n\
             pub fn need<C: Chain>(_ c: C) -> usize { 1 }\n\
             pub fn f() -> usize { need(Wrapper { t: true }) }\n",
            &[],
        ),
        (
            "chain_with_an_unused_unsafe_fn",
            &["w"],
            "pub trait Chain { type Next: Chain }\n\
             pub struct Wrapper<T> { pub t: T }\n\
             impl<T> Chain for Wrapper<T> { type Next = Wrapper<Wrapper<T>> }\n\
             pub fn need<C: Chain>(_ c: C) -> usize { 1 }\n\
             pub fn f() -> usize { need(Wrapper { t: true }) }\n",
            &[],
        ),
        (
            "chain_in_the_dependency",
            &["u"],
            "pub fn f() -> usize { u::need(u::Wrapper { t: true }) }\n",
            &[],
        ),
        (
            "k1_bound_only",
            &["base", "u", "m_bound"],
            "pub fn f() -> usize { m_bound::needs<m_bound::S>() }\n",
            &["u"],
        ),
        (
            "k2_supertrait_only",
            &["base", "u", "m_super"],
            "pub fn f() -> usize { m_super::needs<m_super::S>() }\n",
            &["m_super"],
        ),
        (
            "k3_bound_through_the_where_clause",
            &["base", "u", "m_where"],
            "pub fn f() -> usize { m_where::needs<m_where::W<u::Sup>>() }\n",
            &["u"],
        ),
        (
            "k4_unsafe_impl_at_the_bottom_of_a_chain",
            &["base", "u", "m_chain"],
            "pub fn f() -> usize { m_chain::need(m_chain::Wrapper { t: true }) }\n",
            &["u"],
        ),
    ];
    for (name, deps, src, needs) in programs {
        for granted in [false, true] {
            let app = format!("{name}{}", if granted { "_granted" } else { "" });
            let dependencies: String = deps
                .iter()
                .map(|dep| {
                    if granted && needs.contains(dep) {
                        format!("{dep} = {{ path = \"../{dep}\", allow_unsafe = true }}\n")
                    } else {
                        format!("{dep} = {{ path = \"../{dep}\" }}\n")
                    }
                })
                .collect();
            write_file(
                &format!("{app}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{app}\"\nversion = \"0.1.0\"\n[dependencies]\n{dependencies}"
                ),
            );
            write_file(&format!("{app}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&app), 90)
                .unwrap_or_else(|| panic!("{app}: checking did not finish within 90 s"));
            if needs.is_empty() || granted {
                assert_eq!(rc, 0, "{app}: expected acceptance:\n{out}");
            } else {
                assert_ne!(rc, 0, "{app}: expected a trust error:\n{out}");
                assert!(
                    out.contains("which is not allowed to use it")
                        || out.contains("relies on an `unsafe impl`"),
                    "{app}: unexpected diagnostics:\n{out}"
                );
            }
        }
    }
}

/// A constant of the checked package that depends on parameters supplied at a
/// use is evaluated, and judged, at each use; one that its own declaration
/// check completes is judged at the declaration, once. A constant that nothing
/// evaluates is judged nowhere.
#[test]
fn test_cli_check_judges_a_generic_constant_of_the_checked_package_where_it_is_evaluated() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\npub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    // (name, source, denials without the permission)
    let programs: &[(&str, &str, usize)] = &[
        (
            "inherent_parameter_read",
            "pub struct W<const N: usize> {}\n\
             impl<const N: usize> W<N> { pub const C: usize = N + u::peek() }\n\
             pub fn g() -> usize { W<1>::C }\n",
            1,
        ),
        (
            "trait_impl_parameter_read",
            "pub trait Tr { const C: usize }\n\
             pub struct W<const N: usize> {}\n\
             impl<const N: usize> Tr for W<N> { const C: usize = N + u::peek() }\n\
             pub fn g() -> usize { <W<1> as Tr>::C }\n",
            1,
        ),
        (
            "g1_closed_in_a_generic_impl",
            "pub struct W<const N: usize> {}\n\
             impl<const N: usize> W<N> { pub const C: usize = u::peek() }\n\
             pub fn g() -> usize { W<1>::C }\n",
            1,
        ),
        (
            "g2_parameter_read_never_evaluated_is_judged_where_written",
            "pub struct W<const N: usize> {}\n\
             impl<const N: usize> W<N> { pub const C: usize = N + u::peek() }\n\
             pub fn g() -> usize { 0 }\n",
            1,
        ),
        (
            "g3_trait_default_reading_self",
            "pub trait Tr {\n    const K: usize\n    const C: usize = Self::K + u::peek()\n}\n\
             pub struct S {}\n\
             impl Tr for S { const K: usize = 1 }\n\
             pub fn g() -> usize { <S as Tr>::C }\n",
            1,
        ),
        (
            "g4_alias_used_twice",
            "type A = [u8; u::peek()]\npub fn f(_ x: A) {}\npub fn g(_ x: A) {}\n",
            1,
        ),
    ];
    for (name, src, denials) in programs {
        for granted in [false, true] {
            let app = format!("{name}{}", if granted { "_granted" } else { "" });
            let permission = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{app}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{app}\"\nversion = \"0.1.0\"\n[dependencies]\nu = {{ path = \"../u\"{permission} }}\n"
                ),
            );
            write_file(&format!("{app}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&app), 90)
                .unwrap_or_else(|| panic!("{app}: checking did not finish within 90 s"));
            let found = out.matches("error[16-0015]").count();
            if granted || *denials == 0 {
                assert_eq!(rc, 0, "{app}: expected acceptance:\n{out}");
                assert_eq!(found, 0, "{app}: no denial:\n{out}");
            } else {
                assert_ne!(rc, 0, "{app}: expected a trust error:\n{out}");
                assert_eq!(found, *denials, "{app}: denials:\n{out}");
                if name.starts_with("g2_") {
                    assert!(out.contains("src/lib.fe:2:1"), "{app}: place:\n{out}");
                }
            }
        }
    }
}

/// Two implementations that oblige each other (a cycle) are relied on whichever
/// of them a program enters from, and in whichever order the members of a
/// workspace are listed.
#[test]
fn test_cli_check_proves_a_cycle_of_obligations_in_either_order() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    let package = |name: &str, deps: &str, src: &str| {
        write_file(
            &format!("{name}/fe.toml"),
            &format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\n{deps}"),
        );
        write_file(&format!("{name}/src/lib.fe"), src);
    };
    package("p", "", "pub unsafe trait PodE {}\n");
    package(
        "u_impl",
        "p = { path = \"../p\" }\n",
        "pub struct Sup {}\nunsafe impl p::PodE for Sup {}\n",
    );
    package(
        "m",
        "p = { path = \"../p\" }\nu_impl = { path = \"../u_impl\" }\n",
        "pub trait TA { type X: TB }\n\
         pub trait TB {\n    type Y: TA\n    type Z: p::PodE\n}\n\
         pub struct A {}\n\
         pub struct B {}\n\
         impl TA for A { type X = B }\n\
         impl TB for B {\n    type Y = A\n    type Z = u_impl::Sup\n}\n\
         pub fn needs_a<T: TA>() -> usize { 1 }\n\
         pub fn needs_b<T: TB>() -> usize { 1 }\n",
    );
    let deps = |granted: bool, prefix: &str| {
        let permission = if granted { ", allow_unsafe = true" } else { "" };
        format!(
            "m = {{ path = \"{prefix}m\" }}\nu_impl = {{ path = \"{prefix}u_impl\"{permission} }}\np = {{ path = \"{prefix}p\" }}\n"
        )
    };
    for (name, call) in [
        ("cyc_a", "m::needs_a<m::A>()"),
        ("cyc_b", "m::needs_b<m::B>()"),
    ] {
        for granted in [false, true] {
            let app = format!("{name}{}", if granted { "_granted" } else { "" });
            package(
                &app,
                &deps(granted, "../"),
                &format!("pub fn f() -> usize {{ {call} }}\n"),
            );
            let (out, rc) = run_fe_check_bounded(&root.join(&app), 90)
                .unwrap_or_else(|| panic!("{app}: checking did not finish within 90 s"));
            let found = out.matches("error[16-0015]").count();
            if granted {
                assert_eq!((rc, found), (0, 0), "{app}: expected acceptance:\n{out}");
            } else {
                assert_eq!(found, 1, "{app}: expected one denial:\n{out}");
            }
        }
    }
    for (workspace, members) in [("ws1", ["ma", "mb"]), ("ws2", ["mb", "ma"])] {
        write_file(
            &format!("{workspace}/fe.toml"),
            &format!(
                "[workspace]\nname = \"{workspace}\"\nversion = \"0.1.0\"\nmembers = [\"{}\", \"{}\"]\n",
                members[0], members[1]
            ),
        );
        for (member, call) in [("ma", "m::needs_a<m::A>()"), ("mb", "m::needs_b<m::B>()")] {
            write_file(
                &format!("{workspace}/{member}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{member}\"\nversion = \"0.1.0\"\n[dependencies]\n{}",
                    deps(false, "../../")
                ),
            );
            write_file(
                &format!("{workspace}/{member}/src/lib.fe"),
                &format!("pub fn f() -> usize {{ {call} }}\n"),
            );
        }
        let (out, _) = run_fe_check_bounded(&root.join(workspace), 90)
            .unwrap_or_else(|| panic!("{workspace}: checking did not finish within 90 s"));
        assert_eq!(
            out.matches("error[16-0015]").count(),
            2,
            "{workspace}: each member is refused once:\n{out}"
        );
    }
}

/// A constant that the checked package wrote is reported where it wrote it:
/// the length in a return type, and the value of a contract's slot.
#[test]
fn test_cli_check_reports_a_written_constant_where_it_is_written() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n\
         unsafe const fn raw256() -> u256 { 9 }\n\
         pub const fn peek256() -> u256 { unsafe { raw256() } }\n",
    );
    // (name, source, the location the denial points at)
    for (name, src, place) in [
        (
            "return_length",
            "pub fn f() -> [u8; u::peek()] { [0; 4] }\n",
            "src/lib.fe:1:15",
        ),
        (
            "slot",
            "pub contract C {\n    #[slot(u::peek256())]\n    mut x: u256,\n    init() {}\n}\n",
            "src/lib.fe:2:",
        ),
    ] {
        write_file(
            &format!("{name}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\nu = {{ path = \"../u\" }}\n"
            ),
        );
        write_file(&format!("{name}/src/lib.fe"), src);
        let (out, rc) = run_fe_check_bounded(&root.join(name), 90)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
        assert_ne!(rc, 0, "{name}: expected a trust error:\n{out}");
        assert_eq!(out.matches("error[16-0015]").count(), 1, "{name}:\n{out}");
        assert!(
            out.contains(place),
            "{name}: expected the denial at {place}:\n{out}"
        );
    }
}

/// A default that a use applies is judged where the checked package declares
/// it when the declaration's own check evaluates it, and at each use when the
/// value depends on arguments the use supplies.
#[test]
fn test_cli_check_judges_a_default_where_it_is_evaluated() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    // (name, source, denials, the location of the first denial)
    for (name, src, place) in [
        (
            "closed",
            "pub struct E<const N: usize = u::peek()> {}\npub fn f(_ e: E) {}\n",
            "src/lib.fe:1:1",
        ),
        (
            "reads_earlier",
            "pub struct D<const A: usize, const B: usize = { A + u::peek() }> {}\npub fn f(_ d: D<1>) {}\n",
            "src/lib.fe:2:",
        ),
    ] {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n[dependencies]\nu = {{ path = \"../u\"{allow} }}\n"
                ),
            );
            write_file(&format!("{dir}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if granted {
                assert_eq!(rc, 0, "{dir}: with the permission:\n{out}");
            } else {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert_eq!(out.matches("error[16-0015]").count(), 1, "{dir}:\n{out}");
                assert!(
                    out.contains(place),
                    "{dir}: expected the denial at {place}:\n{out}"
                );
            }
        }
    }
}

/// A constant that a dependency's `const fn` computes by selecting an
/// implementation whose header evaluates unsafe code of a third package relies
/// on that package, though the dependency itself is trusted.
#[test]
fn test_cli_check_judges_the_header_of_an_implementation_that_evaluation_selects() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("l/fe.toml", "[ingot]\nname = \"l\"\nversion = \"0.1.0\"\n");
    write_file(
        "l/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "mid/fe.toml",
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n[dependencies]\nl = { path = \"../l\" }\n",
    );
    write_file(
        "mid/src/lib.fe",
        "pub trait Tr<const N: usize> { const V: usize }\n\
         pub struct S {}\n\
         impl Tr<{ l::peek() }> for S { const V: usize = 7 }\n\
         pub const fn g() -> usize { <S as Tr<4>>::V }\n\
         pub const fn h() -> usize { 3 }\n",
    );
    // (name, source, whether the application is refused without the permission)
    for (name, src, refused) in [
        (
            "selected",
            "pub const X: usize = mid::g()\npub fn f() -> [u8; X] { [0; 7] }\n",
            true,
        ),
        (
            "not_selected",
            "pub const X: usize = mid::h()\npub fn f() -> [u8; X] { [0; 3] }\n",
            false,
        ),
    ] {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n[dependencies]\n\
                     mid = {{ path = \"../mid\", allow_unsafe = true }}\n\
                     l = {{ path = \"../l\"{allow} }}\n"
                ),
            );
            write_file(&format!("{dir}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if refused && !granted {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert!(
                    out.contains("error[16-0015]") && out.contains("unsafe code in `l`"),
                    "{dir}: expected a denial naming `l`:\n{out}"
                );
            } else {
                assert_eq!(rc, 0, "{dir}:\n{out}");
            }
        }
    }
}

/// A growing recursive type reaches a new type through each field. Checking a
/// program that uses one, where a package of the graph has unsafe code, ends
/// with the diagnostic for the declaration.
#[test]
fn test_cli_check_ends_on_a_growing_recursive_type_where_unsafe_code_is_in_the_graph() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app/src/lib.fe",
        "pub struct Grow<T> { pub next: Grow<(T, T)> }\n\
         pub fn f(_ g: Grow<u8>) -> usize { 1 }\n",
    );
    let (out, rc) = run_fe_check_bounded(&root.join("app"), 90)
        .unwrap_or_else(|| panic!("checking did not finish within 90 s"));
    assert_ne!(rc, 0, "expected the recursive type error:\n{out}");
    assert!(
        out.contains("recursive type definition"),
        "expected the recursive type error:\n{out}"
    );
}

#[test]
fn test_cli_check_ends_on_a_zero_length_growing_recursive_type() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app/src/lib.fe",
        "pub struct Grow<T> { pub next: [Grow<(T, T)>; 0] }\n\
         pub struct GrowSym<const N: usize, T> { pub next: [GrowSym<N, (T, T)>; N] }\n\
         pub fn f(_ a: Grow<u8>, _ b: GrowSym<2, u8>) -> usize { 1 }\n",
    );
    let (out, rc) = run_fe_check_bounded(&root.join("app"), 90)
        .unwrap_or_else(|| panic!("checking did not finish within 90 s"));
    assert_ne!(rc, 0, "expected the recursive type error:\n{out}");
    assert!(
        out.contains("recursive type definition"),
        "expected the recursive type error:\n{out}"
    );
}

#[test]
fn test_cli_check_preserves_trust_evidence_across_finite_recursive_adt_cycle() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("d/fe.toml", "[ingot]\nname = \"d\"\nversion = \"0.1.0\"\n");
    write_file(
        "d/src/lib.fe",
        "unsafe const fn raw() -> usize { 1 }\n\
         pub trait HasLen { const LEN: usize }\n\
         pub struct M0 {}\n\
         pub struct M1 {}\n\
         pub struct M2 {}\n\
         pub struct M3 {}\n\
         pub struct M4 {}\n\
         pub struct M5 {}\n\
         impl HasLen for M0 { const LEN: usize = 1 }\n\
         impl HasLen for M1 { const LEN: usize = 1 }\n\
         impl HasLen for M2 { const LEN: usize = 1 }\n\
         impl HasLen for M3 { const LEN: usize = 1 }\n\
         impl HasLen for M4 { const LEN: usize = 1 }\n\
         impl HasLen for M5 { const LEN: usize = unsafe { raw() } }\n\
         pub struct Payload<T: HasLen> { pub buf: [u8; T::LEN] }\n\
         pub struct Node<A: HasLen, B: HasLen, C: HasLen, D: HasLen, E: HasLen, F: HasLen> {\n\
             pub next: *Node<B, C, D, E, F, A>,\n\
             pub payload: Payload<A>,\n\
         }\n\
         pub struct Phantom<X> {}\n\
         pub struct GrowPhantom<T> {\n\
             pub next: Phantom<GrowPhantom<(T, T)>>,\n\
         }\n",
    );
    write_file(
        "app_safe/fe.toml",
        "[ingot]\nname = \"app_safe\"\nversion = \"0.1.0\"\n[dependencies]\nd = { path = \"../d\" }\n",
    );
    write_file(
        "app_safe/src/lib.fe",
        "use d::{Node, GrowPhantom, M0, M1, M2, M3, M4}\n\
         pub fn f(_ n: Node<M0, M1, M2, M3, M4, M0>, _ g: GrowPhantom<u8>) -> usize { 1 }\n",
    );
    let (out, rc) = run_fe_check_bounded(&root.join("app_safe"), 90)
        .unwrap_or_else(|| panic!("app_safe: checking did not finish within 90 s"));
    assert_eq!(rc, 0, "app_safe: expected acceptance without M5:\n{out}");
    for granted in [false, true] {
        let dir = if granted { "app_allowed" } else { "app_denied" };
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n\
                 [dependencies]\nd = {{ path = \"../d\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            "use d::{Node, GrowPhantom, M0, M1, M2, M3, M4, M5}\n\
             pub fn f(_ n: Node<M0, M1, M2, M3, M4, M5>, _ g: GrowPhantom<u8>) -> usize { 1 }\n",
        );
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 90)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
        if granted {
            assert_eq!(
                rc, 0,
                "{dir}: expected acceptance with allow_unsafe:\n{out}"
            );
        } else {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert!(
                out.contains("error[16-0015]"),
                "{dir}: expected error[16-0015] from Payload<M5>:\n{out}"
            );
        }
    }
}

#[test]
fn test_cli_check_denies_both_reads_of_same_external_constant_in_one_function() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("l/fe.toml", "[ingot]\nname = \"l\"\nversion = \"0.1.0\"\n");
    write_file(
        "l/src/lib.fe",
        "unsafe const fn raw() -> usize { 7 }\n\
         pub const NAMED: usize = unsafe { raw() }\n",
    );
    for granted in [false, true] {
        let dir = if granted { "app_allowed" } else { "app_denied" };
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n\
                 [dependencies]\nl = {{ path = \"../l\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            "pub fn f() -> usize { l::NAMED + l::NAMED }\n",
        );
        let (out, rc) = run_fe_main(&["check", root.join(dir).to_str().expect("utf-8")]);
        if granted {
            assert_eq!(
                rc, 0,
                "{dir}: expected acceptance with allow_unsafe:\n{out}"
            );
            assert_eq!(
                out.matches("error[16-0015]").count(),
                0,
                "{dir}: expected zero denials:\n{out}"
            );
        } else {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert_eq!(
                out.matches("error[16-0015]").count(),
                2,
                "{dir}: expected two denials for two constant reads:\n{out}"
            );
        }
    }
}

#[test]
fn test_cli_check_judges_unsafe_block_reusing_local_only_when_taken() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "pub const fn pass(_ flag: bool, _ x: usize) -> usize {\n\
             if flag {\n\
                 (unsafe { x }) + 1\n\
             } else {\n\
                 x + 1\n\
             }\n\
         }\n\
         pub const fn pass_match(_ flag: bool, _ x: usize) -> usize {\n\
             if flag {\n\
                 (unsafe { match x { _ => x } }) + 1\n\
             } else {\n\
                 x + 1\n\
             }\n\
         }\n",
    );
    let cases = [
        (
            "pass_taken_denied",
            false,
            "pub const V: usize = u::pass(true, 4)\n",
            true,
        ),
        (
            "pass_taken_allowed",
            true,
            "pub const V: usize = u::pass(true, 4)\n",
            false,
        ),
        (
            "pass_untaken_denied",
            false,
            "pub const V: usize = u::pass(false, 4)\n",
            false,
        ),
        (
            "pass_match_taken_denied",
            false,
            "pub const V: usize = u::pass_match(true, 4)\n",
            true,
        ),
        (
            "pass_match_untaken_denied",
            false,
            "pub const V: usize = u::pass_match(false, 4)\n",
            false,
        ),
    ];
    for (dir, granted, src, expect_denial) in cases {
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n\
                 [dependencies]\nu = {{ path = \"../u\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            &format!("{src}pub fn f() -> usize {{ V }}\n"),
        );
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 90)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
        if expect_denial {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert!(
                out.contains("error[16-0015]") && out.contains("unsafe code in `u`"),
                "{dir}: expected error[16-0015] naming `u`:\n{out}"
            );
        } else {
            assert_eq!(rc, 0, "{dir}: expected acceptance:\n{out}");
            assert!(
                !out.contains("error[16-0015]"),
                "{dir}: unexpected denial:\n{out}"
            );
        }
    }
}

#[test]
fn test_cli_trust_oracle_isolates_workspace_members() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "ws/fe.toml",
        "[workspace]\nmembers = [\"member_a\", \"member_b\", \"member_c\"]\n",
    );
    write_file(
        "ws/member_a/fe.toml",
        "[ingot]\nname = \"member_a\"\nversion = \"0.1.0\"\n\
         [dependencies]\nu = { path = \"../../u\", allow_unsafe = true }\n",
    );
    write_file(
        "ws/member_a/src/lib.fe",
        "pub const K: usize = u::peek()\npub fn f() -> usize { K }\n",
    );
    write_file(
        "ws/member_b/fe.toml",
        "[ingot]\nname = \"member_b\"\nversion = \"0.1.0\"\n",
    );
    write_file("ws/member_b/src/lib.fe", "pub fn g() -> usize { 1 }\n");
    write_file(
        "ws/member_c/fe.toml",
        "[ingot]\nname = \"member_c\"\nversion = \"0.1.0\"\n\
         [dependencies]\nu = { path = \"../../u\" }\n",
    );
    write_file("ws/member_c/src/lib.fe", "pub fn h() -> usize { 2 }\n");
    let (out, rc) =
        run_fe_check_bounded_with_env(&root.join("ws"), 90, &[("FE_TRUST_ORACLE", "1")])
            .unwrap_or_else(|| panic!("workspace checking did not finish within 90 s"));
    assert_eq!(rc, 0, "workspace check failed:\n{out}");
    assert!(
        trust_oracle_packages(&out).is_empty(),
        "unexpected oracle packages:\n{out}"
    );
    assert!(
        !out.contains("trust-oracle:"),
        "unexpected trust-oracle output:\n{out}"
    );
}

#[test]
fn test_cli_check_ends_on_computed_recursive_adt_argument() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app/src/lib.fe",
        "pub struct Phantom<T> {}\n\
         pub struct PtrNode<const N: usize> { pub next: *PtrNode<{ N + 1 }> }\n\
         pub fn f(_ n: Phantom<PtrNode<0>>) -> usize { 1 }\n",
    );
    let (out, rc) = run_fe_check_bounded(&root.join("app"), 90)
        .unwrap_or_else(|| panic!("checking did not finish within 90 s"));
    assert_ne!(
        rc, 0,
        "computed recursive argument should fail conservatively:\n{out}"
    );
    assert!(
        out.contains("error[16-0019]"),
        "expected candidate-limit diagnostic:\n{out}"
    );
}

#[test]
fn test_cli_check_preserves_trust_evidence_across_many_independent_computed_recursive_instances() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("d/fe.toml", "[ingot]\nname = \"d\"\nversion = \"0.1.0\"\n");
    let mut dep_src = String::from(
        "unsafe const fn raw() -> usize { 1 }\n\
         pub trait HasLen { const LEN: usize }\n",
    );
    for i in 0..70 {
        dep_src.push_str(&format!(
            "pub struct T{i} {{}}\nimpl HasLen for T{i} {{ const LEN: usize = 1 }}\n"
        ));
    }
    dep_src.push_str(
        "pub struct M1 {}\n\
         impl HasLen for M1 { const LEN: usize = unsafe { raw() } }\n\
         pub struct Payload<T: HasLen> { pub buf: [u8; T::LEN] }\n\
         pub struct Ring<T: HasLen, const N: usize> {\n\
             pub next: *Ring<T, { (N + 1) % 2 }>,\n\
             pub payload: Payload<T>,\n\
         }\n\
         pub struct Many {\n",
    );
    for i in 0..70 {
        dep_src.push_str(&format!("    pub f{i}: Ring<T{i}, 0>,\n"));
    }
    dep_src.push_str("    pub last: Ring<M1, 0>,\n}\n");
    write_file("d/src/lib.fe", &dep_src);
    for granted in [false, true] {
        let dir = if granted { "app_allowed" } else { "app_denied" };
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n\
                 [dependencies]\nd = {{ path = \"../d\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            "use d::Many\npub fn f(_ m: Many) -> usize { 1 }\n",
        );
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 90)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
        if granted {
            assert_eq!(
                rc, 0,
                "{dir}: expected acceptance with allow_unsafe:\n{out}"
            );
        } else {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert!(
                out.contains("error[16-0015]"),
                "{dir}: expected error[16-0015] from final Ring<M1, 0>:\n{out}"
            );
            assert!(
                !out.contains("error[16-0019]"),
                "{dir}: unexpected work limit diagnostic:\n{out}"
            );
        }
    }
}

#[test]
fn test_cli_check_isolates_nested_computed_recursive_adt_budgets() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("d/fe.toml", "[ingot]\nname = \"d\"\nversion = \"0.1.0\"\n");
    let mut dep_src = String::from(
        "unsafe const fn raw() -> usize { 1 }\n\
         pub trait HasLen { const LEN: usize }\n",
    );
    for i in 0..70 {
        dep_src.push_str(&format!(
            "pub struct T{i} {{}}\nimpl HasLen for T{i} {{ const LEN: usize = 1 }}\n"
        ));
    }
    dep_src.push_str(
        "pub struct M1 {}\n\
         impl HasLen for M1 { const LEN: usize = unsafe { raw() } }\n\
         pub struct Payload<T: HasLen> { pub buf: [u8; T::LEN] }\n\
         pub struct Ring<T: HasLen, const N: usize> {\n\
             pub next: *Ring<T, { (N + 1) % 2 }>,\n\
             pub payload: Payload<T>,\n\
             pub item: T,\n\
         }\n\
         pub struct ManySafe {\n",
    );
    for i in 0..70 {
        dep_src.push_str(&format!("    pub f{i}: Ring<T{i}, 0>,\n"));
    }
    dep_src.push_str(
        "}\n\
         impl HasLen for ManySafe { const LEN: usize = 1 }\n\
         pub struct ManyUnsafe {\n",
    );
    for i in 0..70 {
        dep_src.push_str(&format!("    pub f{i}: Ring<T{i}, 0>,\n"));
    }
    dep_src.push_str(
        "    pub last: Ring<M1, 0>,\n\
         }\n\
         impl HasLen for ManyUnsafe { const LEN: usize = 1 }\n",
    );
    write_file("d/src/lib.fe", &dep_src);

    // Nested safe `Ring<ManySafe, 0>` must succeed without spurious 16-0019.
    write_file(
        "app_safe/fe.toml",
        "[ingot]\nname = \"app_safe\"\nversion = \"0.1.0\"\n\
         [dependencies]\nd = { path = \"../d\" }\n",
    );
    write_file(
        "app_safe/src/lib.fe",
        "use d::{ManySafe, Ring}\npub fn f(_ r: Ring<ManySafe, 0>) -> usize { 1 }\n",
    );
    let (out, rc) = run_fe_check_bounded(&root.join("app_safe"), 90)
        .expect("app_safe: checking did not finish within 90 s");
    assert_eq!(
        rc, 0,
        "app_safe: nested safe independent rings must succeed:\n{out}"
    );
    assert!(
        !out.contains("error[16-0019]"),
        "app_safe: unexpected work limit diagnostic:\n{out}"
    );

    // Nested `Ring<ManyUnsafe, 0>` must still find `Ring<M1, 0>` at the tail.
    for granted in [false, true] {
        let dir = if granted {
            "app_unsafe_allowed"
        } else {
            "app_unsafe_denied"
        };
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n\
                 [dependencies]\nd = {{ path = \"../d\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            "use d::{ManyUnsafe, Ring}\npub fn f(_ r: Ring<ManyUnsafe, 0>) -> usize { 1 }\n",
        );
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 90)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
        if granted {
            assert_eq!(
                rc, 0,
                "{dir}: expected acceptance with allow_unsafe:\n{out}"
            );
        } else {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert!(
                out.contains("error[16-0015]"),
                "{dir}: expected error[16-0015] from nested Ring<M1, 0>:\n{out}"
            );
            assert!(
                !out.contains("error[16-0019]"),
                "{dir}: unexpected work limit diagnostic:\n{out}"
            );
        }
    }
}

#[test]
fn test_cli_check_bounds_projected_recursive_adt_and_parameter_permutations() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );

    let cases = [
        (
            "app_projected",
            "pub struct Phantom<X> {}\n\
             pub trait Wrap { type Item }\n\
             pub struct Marker {}\n\
             pub struct Node<const N: usize> { pub next: *Node<{ N + 1 }> }\n\
             impl Wrap for Marker { type Item = Node<0> }\n\
             pub struct Boxed<T: Wrap> { pub p: Phantom<T::Item> }\n\
             pub fn f(_ b: Boxed<Marker>) -> usize { 1 }\n",
        ),
        (
            "app_perm",
            "pub struct Phantom<X> {}\n\
             pub struct P0 {}\npub struct P1 {}\npub struct P2 {}\npub struct P3 {}\n\
             pub struct P4 {}\npub struct P5 {}\npub struct P6 {}\npub struct P7 {}\n\
             pub struct P8 {}\npub struct P9 {}\npub struct P10 {}\n\
             pub struct Perm<T0, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10> {\n\
                 pub rot: *Perm<T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T0>,\n\
                 pub swap: *Perm<T1, T0, T2, T3, T4, T5, T6, T7, T8, T9, T10>,\n\
             }\n\
             pub fn f(_ p: Phantom<Perm<P0, P1, P2, P3, P4, P5, P6, P7, P8, P9, P10>>) -> usize { 1 }\n",
        ),
        (
            "app_proj_cycle",
            "pub struct Phantom<X> {}\n\
             pub trait Next { type Item }\n\
             pub struct Counter<const N: usize> {}\n\
             pub struct ProjWrap<T: Next> { pub next: *T::Item }\n\
             impl<const N: usize> Next for Counter<N> {\n\
                 type Item = ProjWrap<Counter<{ N + 1 }>>\n\
             }\n\
             pub fn f(_ p: Phantom<ProjWrap<Counter<0>>>) -> usize { 1 }\n",
        ),
    ];

    for (dir, src) in cases {
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n[dependencies]\nu = {{ path = \"../u\" }}\n"
            ),
        );
        write_file(&format!("{dir}/src/lib.fe"), src);
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 30)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 30 s"));
        assert_ne!(rc, 0, "{dir}: expected work-limit failure:\n{out}");
        assert!(
            out.contains("error[16-0019]"),
            "{dir}: expected error[16-0019]:\n{out}"
        );
        assert!(
            out.contains("recursive type permission check exceeded its work limit"),
            "{dir}: expected recursive type work-limit message:\n{out}"
        );
    }
}

#[test]
fn test_cli_check_scopes_trust_coverage_to_reachable_workspace_member_dependencies() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "safe_dep/fe.toml",
        "[ingot]\nname = \"safe_dep\"\nversion = \"0.1.0\"\n",
    );
    write_file("safe_dep/src/lib.fe", "pub fn helper() -> usize { 1 }\n");
    write_file(
        "ws/fe.toml",
        "[workspace]\nmembers = [\"member_self_contained\", \"member_safe_dep\", \"member_sibling\"]\n",
    );
    let perm_body = |extra_dep_call: &str| {
        format!(
            "pub struct Phantom<X> {{}}\n\
             pub struct P0 {{}}\npub struct P1 {{}}\npub struct P2 {{}}\npub struct P3 {{}}\n\
             pub struct P4 {{}}\npub struct P5 {{}}\npub struct P6 {{}}\npub struct P7 {{}}\n\
             pub struct P8 {{}}\npub struct P9 {{}}\npub struct P10 {{}}\n\
             pub struct Perm<T0, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10> {{\n\
                 pub rot: *Perm<T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T0>,\n\
                 pub swap: *Perm<T1, T0, T2, T3, T4, T5, T6, T7, T8, T9, T10>,\n\
             }}\n\
             pub fn f(_ p: Phantom<Perm<P0, P1, P2, P3, P4, P5, P6, P7, P8, P9, P10>>) -> usize {{ {extra_dep_call} }}\n"
        )
    };
    write_file(
        "ws/member_self_contained/fe.toml",
        "[ingot]\nname = \"member_self_contained\"\nversion = \"0.1.0\"\n",
    );
    write_file("ws/member_self_contained/src/lib.fe", &perm_body("1"));
    write_file(
        "ws/member_safe_dep/fe.toml",
        "[ingot]\nname = \"member_safe_dep\"\nversion = \"0.1.0\"\n\
         [dependencies]\nsafe_dep = { path = \"../../safe_dep\" }\n",
    );
    write_file(
        "ws/member_safe_dep/src/lib.fe",
        &perm_body("safe_dep::helper()"),
    );
    write_file(
        "ws/member_sibling/fe.toml",
        "[ingot]\nname = \"member_sibling\"\nversion = \"0.1.0\"\n\
         [dependencies]\nu = { path = \"../../u\" }\n",
    );
    write_file(
        "ws/member_sibling/src/lib.fe",
        "pub fn g() -> usize { 1 }\n",
    );

    let (standalone_out, standalone_rc) =
        run_fe_check_bounded(&root.join("ws/member_self_contained"), 30)
            .expect("standalone check did not finish within 30 s");
    assert_eq!(
        standalone_rc, 0,
        "standalone check should succeed:\n{standalone_out}"
    );
    let (safe_dep_out, safe_dep_rc) = run_fe_check_bounded(&root.join("ws/member_safe_dep"), 30)
        .expect("safe_dep member check did not finish within 30 s");
    assert_eq!(
        safe_dep_rc, 0,
        "member with ordinary safe dependency should succeed:\n{safe_dep_out}"
    );

    let (ws_out, ws_rc) =
        run_fe_check_bounded(&root.join("ws"), 30).expect("workspace check did not finish in 30 s");
    assert_eq!(ws_rc, 0, "workspace check should succeed:\n{ws_out}");
    assert!(
        !ws_out.contains("error[16-0019]"),
        "unrelated sibling unsafe dependency should not cause 16-0019:\n{ws_out}"
    );
}

#[test]
fn test_cli_check_deeply_nested_finite_wrapper_is_not_pinned_or_truncated() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\
         [dependencies]\nu = { path = \"../u\" }\n",
    );
    let mut app_src = String::from(
        "pub struct Wrap<T> { pub inner: T }\n\
         pub struct Ring<T> { pub next: *Ring<T>, pub item: T }\n\
         pub struct Grid<const M: usize, const N: usize> {\n\
             pub left: *Grid<{ M / 2 }, N>,\n\
             pub right: *Grid<M, { N / 2 }>,\n\
         }\n\
         pub trait Step { type Out }\n\
         pub struct Step1 {}\n\
         impl Step for Step1 { type Out = u8 }\n\
         pub struct P1 { pub inner: <Step1 as Step>::Out }\n\
         pub type W0 = u8\n\
         pub type R0 = u8\n",
    );
    for i in 1..=70 {
        app_src.push_str(&format!("pub type W{i} = Wrap<W{}>\n", i - 1));
        app_src.push_str(&format!("pub type R{i} = Ring<R{}>\n", i - 1));
        if i > 1 {
            let prev = i - 1;
            app_src.push_str(&format!(
                "pub struct Step{i} {{}}\n\
                 impl Step for Step{i} {{ type Out = P{prev} }}\n\
                 pub struct P{i} {{ pub inner: <Step{i} as Step>::Out }}\n"
            ));
        }
    }
    for i in 0..70 {
        let next = (i + 1) % 70;
        app_src.push_str(&format!("pub struct M{i} {{ pub next: *M{next} }}\n"));
    }
    app_src.push_str(
        "pub fn f(_ w: W70) -> usize { 1 }\n\
         pub fn g(_ r: R70) -> usize { 1 }\n\
         pub fn h(_ p: P70) -> usize { 1 }\n\
         pub fn k(_ g: Grid<128, 128>) -> usize { 1 }\n\
         pub fn m(_ x: M0) -> usize { 1 }\n",
    );
    write_file("app/src/lib.fe", &app_src);

    let (out, rc) =
        run_fe_check_bounded(&root.join("app"), 30).expect("app check did not finish in 30 s");
    assert_eq!(
        rc, 0,
        "70 nested Wrap<T>, Ring<T>, and projected wrapper layers should pass:\n{out}"
    );
    assert!(
        !out.contains("error[16-0019]") && !out.contains("state-only"),
        "70 nested finite wrapper layers must not be rejected or truncated:\n{out}"
    );
}

#[test]
fn test_cli_check_finite_65_element_ring_is_not_pinned() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let app = root.join("app");
    fs::create_dir_all(app.join("src")).expect("mkdir");
    fs::write(
        app.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .expect("write fe.toml");
    fs::write(
        app.join("src/lib.fe"),
        "pub struct Ring65<T, const N: usize> {\n\
             pub next: *Ring65<T, { (N + 1) % 65 }>,\n\
             pub item: T,\n\
         }\n\
         pub fn f(_ r: Ring65<u8, 0>) -> usize { 1 }\n",
    )
    .expect("write lib.fe");

    let (out, rc) = run_fe_check_bounded(&app, 30).expect("app check did not finish in 30 s");
    assert_eq!(
        rc, 0,
        "finite 65-element unpinned Ring65 parameter should check cleanly:\n{out}"
    );
    assert!(
        !out.contains("state-only"),
        "finite 65-element unpinned Ring65 must not be classified as pinned:\n{out}"
    );
}

#[test]
fn test_cli_trust_oracle_waits_for_all_modules_in_package() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\
         [dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file("app/src/lib.fe", "pub fn f() -> usize { 1 }\n");
    write_file(
        "app/src/second.fe",
        "pub const K: usize = u::peek()\npub fn g() -> usize { K }\n",
    );

    let (out, rc) =
        run_fe_check_bounded_with_env(&root.join("app"), 30, &[("FE_TRUST_ORACLE", "1")])
            .expect("app check did not finish within 30 s");
    assert_ne!(rc, 0, "second module constant should be denied:\n{out}");
    assert!(
        out.contains("error[16-0015]"),
        "expected trust denial in second module:\n{out}"
    );
    assert!(
        trust_oracle_packages(&out).is_empty(),
        "first module must not prematurely report second module constant as unjudged:\n{out}"
    );
    assert!(
        !out.contains("trust-oracle:"),
        "unexpected trust-oracle output:\n{out}"
    );
}

#[test]
fn test_cli_check_keeps_finite_rotation_when_sibling_field_grows() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("d/fe.toml", "[ingot]\nname = \"d\"\nversion = \"0.1.0\"\n");
    write_file(
        "d/src/lib.fe",
        "unsafe const fn raw() -> usize { 1 }\n\
         pub trait HasLen { const LEN: usize }\n\
         pub struct M0 {}\n\
         pub struct M1 {}\n\
         impl HasLen for M0 { const LEN: usize = 1 }\n\
         impl HasLen for M1 { const LEN: usize = unsafe { raw() } }\n\
         pub struct Payload<T: HasLen> { pub buf: [u8; T::LEN] }\n\
         pub struct Phantom<X> {}\n\
         pub struct Node<A: HasLen, B: HasLen, X> {\n\
             pub phantom: Phantom<Node<A, B, (X, X)>>,\n\
             pub next: *Node<B, A, X>,\n\
             pub payload: Payload<A>,\n\
         }\n",
    );
    for granted in [false, true] {
        let dir = if granted { "app_allowed" } else { "app_denied" };
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n\
                 [dependencies]\nd = {{ path = \"../d\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            "use d::{Node, M0, M1}\n\
             pub fn f(_ n: Node<M0, M1, u8>) -> usize { 1 }\n",
        );
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 90)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
        if granted {
            assert_eq!(
                rc, 0,
                "{dir}: expected acceptance with allow_unsafe:\n{out}"
            );
        } else {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert!(
                out.contains("error[16-0015]"),
                "{dir}: expected error[16-0015] from Payload<M1>:\n{out}"
            );
        }
    }
}

/// Reading the checked package's own closed associated constant relies on the
/// `unsafe impl` that selecting the implementation uses, though the constant's
/// own body is judged where it is declared. The same reliance is refused when
/// it is written through a constant or in a type.
#[test]
fn test_cli_check_judges_the_implementation_that_a_closed_own_constant_selects() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("t/fe.toml", "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n");
    write_file(
        "t/src/lib.fe",
        "pub trait Get { const V: usize }\n\
         pub const fn get<T: Get>() -> usize { T::V }\n\
         pub unsafe trait Pod {}\n",
    );
    write_file(
        "u2/fe.toml",
        "[ingot]\nname = \"u2\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\n",
    );
    write_file(
        "u2/src/lib.fe",
        "pub struct P {}\nunsafe impl t::Pod for P {}\n",
    );
    let head = "pub struct W<T> { pub t: T }\n\
                impl<T: t::Pod> t::Get for W<T> { const V: usize = 4 }\n";
    // (name, the rest of the program, the place of the denial)
    for (name, rest, place) in [
        (
            "read",
            "pub fn g() -> usize { <W<u2::P> as t::Get>::V }\n",
            "src/lib.fe:3:23",
        ),
        (
            "through_a_constant",
            "const X: usize = t::get<W<u2::P>>()\npub fn h() -> usize { X }\n",
            "src/lib.fe:",
        ),
        (
            "in_a_type",
            "pub fn h() -> [u8; <W<u2::P> as t::Get>::V] { [0; 4] }\n",
            "src/lib.fe:3:",
        ),
    ] {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n[dependencies]\n\
                     t = {{ path = \"../t\" }}\n\
                     u2 = {{ path = \"../u2\"{allow} }}\n"
                ),
            );
            write_file(&format!("{dir}/src/lib.fe"), &format!("{head}{rest}"));
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if granted {
                assert_eq!(rc, 0, "{dir}: with the permission:\n{out}");
            } else {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert_eq!(out.matches("error[16-0015]").count(), 1, "{dir}:\n{out}");
                assert!(
                    out.contains(place),
                    "{dir}: expected the denial at {place}:\n{out}"
                );
            }
        }
    }
}

/// An unsafe block that evaluation runs counts as a use of the package's unsafe
/// code even when the block holds only control flow (`break`), as it does at run
/// time.
#[test]
fn test_cli_check_judges_an_unsafe_block_that_evaluation_runs_with_only_control_flow() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file(
        "mid/fe.toml",
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n",
    );
    write_file(
        "mid/src/lib.fe",
        "pub const fn g() -> usize {\n    loop { unsafe { break } }\n    5\n}\n",
    );
    for granted in [false, true] {
        let dir = if granted { "app_yes" } else { "app" };
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n[dependencies]\nmid = {{ path = \"../mid\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            "pub const X: usize = mid::g()\npub fn f() -> usize { X }\n",
        );
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 90)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
        if granted {
            assert_eq!(rc, 0, "{dir}: with the permission:\n{out}");
        } else {
            assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
            assert!(
                out.contains("error[16-0015]") && out.contains("unsafe code in `mid`"),
                "{dir}: expected a denial naming `mid`:\n{out}"
            );
        }
    }
}

/// What the checked package's own declaration judged is not judged again at a
/// use, but what only the use can supply is: the implementation that the use's
/// own arguments select. The type of a top-level `const` is judged with the
/// item, whether or not its value is read. Each program is refused once, naming
/// the package whose unsafe code it relies on, and accepted when every
/// dependency is granted.
#[test]
fn test_cli_check_judges_what_a_use_selects_and_the_type_of_a_const() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    let manifest = |name: &str, deps: &str| {
        format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\n{deps}")
    };
    write_file("u/fe.toml", &manifest("u", ""));
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file("tt/fe.toml", &manifest("tt", ""));
    write_file(
        "tt/src/lib.fe",
        "pub unsafe trait Pod {}\n\
         pub trait Get { const V: usize }\n\
         pub trait Ty { type A }\n\
         pub trait Mark {}\n\
         impl<T: Pod> Mark for T {}\n\
         pub trait Sup: Pod {}\n",
    );
    write_file("uu/fe.toml", &manifest("uu", "tt = { path = \"../tt\" }\n"));
    write_file(
        "uu/src/lib.fe",
        "pub struct P {}\nunsafe impl tt::Pod for P {}\nimpl tt::Sup for P {}\n",
    );
    write_file("mw/fe.toml", &manifest("mw", "tt = { path = \"../tt\" }\n"));
    write_file(
        "mw/src/lib.fe",
        "pub struct W<T> { pub t: T }\nimpl<T: tt::Pod> tt::Ty for W<T> { type A = u8 }\n",
    );
    // (name, program, the package relied on, the line of the denial)
    let cases: &[(&str, &str, &str, &str)] = &[
        (
            "selected_by_a_read",
            "pub struct W<T> { pub t: T }\n\
             impl<T: tt::Pod> tt::Get for W<T> { const V: usize = 4 }\n\
             pub fn g() -> usize { <W<uu::P> as tt::Get>::V }\n",
            "uu",
            "src/lib.fe:3:23",
        ),
        (
            "inherent_constant",
            "pub struct W<T> { pub t: T }\n\
             impl<T: tt::Pod> W<T> { pub const C: usize = 4 }\n\
             pub fn g() -> usize { W<uu::P>::C }\n",
            "uu",
            "src/lib.fe:3:23",
        ),
        (
            "trait_default_constant",
            "pub struct W<T> { pub t: T }\n\
             pub trait D { const V: usize = 4 }\n\
             impl<T: tt::Pod> D for W<T> {}\n\
             pub fn g() -> usize { <W<uu::P> as D>::V }\n",
            "uu",
            "src/lib.fe:4:23",
        ),
        (
            "condition_through_a_blanket_impl",
            "pub struct W<T> { pub t: T }\n\
             impl<T: tt::Mark> tt::Get for W<T> { const V: usize = 4 }\n\
             pub fn g() -> usize { <W<uu::P> as tt::Get>::V }\n",
            "uu",
            "src/lib.fe:3:23",
        ),
        (
            "condition_through_a_supertrait",
            "pub struct W<T> { pub t: T }\n\
             impl<T: tt::Sup> tt::Get for W<T> { const V: usize = 4 }\n\
             pub fn g() -> usize { <W<uu::P> as tt::Get>::V }\n",
            "uu",
            "src/lib.fe:3:23",
        ),
        (
            "const_type_unsafe_length",
            "const X: [u8; u::peek()] = [0; 4]\npub fn g() -> [u8; 4] { X }\n",
            "u",
            "src/lib.fe:1:",
        ),
        (
            "const_type_selected_length",
            "pub struct W<T> { pub t: T }\n\
             impl<T: tt::Pod> tt::Get for W<T> { const V: usize = 4 }\n\
             const X: [u8; <W<uu::P> as tt::Get>::V] = [0; 4]\n\
             pub fn g() -> [u8; 4] { X }\n",
            "uu",
            "src/lib.fe:3:",
        ),
        (
            "const_type_associated_type",
            "pub struct W<T> { pub t: T }\n\
             impl<T: tt::Pod> tt::Ty for W<T> { type A = u8 }\n\
             const X: <W<uu::P> as tt::Ty>::A = 1\n\
             pub fn g() -> u8 { X }\n",
            "uu",
            "src/lib.fe:3:",
        ),
        (
            "const_type_associated_type_unread",
            "pub struct W<T> { pub t: T }\n\
             impl<T: tt::Pod> tt::Ty for W<T> { type A = u8 }\n\
             const X: <W<uu::P> as tt::Ty>::A = 1\n",
            "uu",
            "src/lib.fe:3:",
        ),
        (
            "const_type_in_a_middle_package",
            "const X: <mw::W<uu::P> as tt::Ty>::A = 1\npub fn g() -> u8 { X }\n",
            "uu",
            "src/lib.fe:1:",
        ),
        // The model's rows: the type of a const that nothing reads, and the
        // type of an inherent constant, are each reported once, at the
        // declaration, not again at the read.
        (
            "const_type_unsafe_length_unread",
            "const X: [u8; u::peek()] = [0; 4]\n",
            "u",
            "src/lib.fe:1:1",
        ),
        (
            "inherent_constant_type",
            "pub struct S {}\n\
             impl S { pub const C: [u8; u::peek()] = [0; 4] }\n\
             pub fn g() -> [u8; 4] { S::C }\n",
            "u",
            "src/lib.fe:2:1",
        ),
    ];
    for &(name, src, relied, place) in cases {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &manifest(
                    &dir,
                    &format!(
                        "tt = {{ path = \"../tt\" }}\n\
                         u = {{ path = \"../u\"{allow} }}\n\
                         uu = {{ path = \"../uu\"{allow} }}\n\
                         mw = {{ path = \"../mw\" }}\n"
                    ),
                ),
            );
            write_file(&format!("{dir}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if granted {
                assert_eq!(rc, 0, "{dir}: with the permission:\n{out}");
            } else {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert_eq!(out.matches("error[16-0015]").count(), 1, "{dir}:\n{out}");
                assert!(
                    out.contains(&format!("`{relied}`")),
                    "{dir}: expected the denial to name `{relied}`:\n{out}"
                );
                assert!(
                    out.contains(place),
                    "{dir}: expected the denial at {place}:\n{out}"
                );
            }
        }
    }
}

/// Reading a constant of a trait selects an implementation, and selecting it
/// reads the constants written in the bounds of the trait's associated types.
/// A granted middle package that does not grant `u` leaves the application to
/// answer for `u`, on each route to the read.
#[test]
fn test_cli_check_judges_a_constant_in_the_bound_of_a_selected_traits_associated_type() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    let manifest = |name: &str, deps: &str| {
        format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\n{deps}")
    };
    write_file("u/fe.toml", &manifest("u", ""));
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file("ab/fe.toml", &manifest("ab", "u = { path = \"../u\" }\n"));
    write_file(
        "ab/src/lib.fe",
        "pub trait Bound<const N: usize> {}\n\
         pub trait Tr { type A: Bound<{ u::peek() }>\n const V: usize }\n\
         pub struct S {}\n\
         pub struct T {}\n\
         impl Bound<4> for T {}\n\
         impl Tr for S { type A = T\n const V: usize = 7 }\n\
         pub const fn g() -> usize { <S as Tr>::V }\n",
    );
    // (name, program)
    // The read through a constant (`pub const X: usize = ab::g()`) is accepted
    // and is not tested here: it needs the declarations of selected
    // implementations during evaluation (see the open question).
    let cases: &[(&str, &str)] = &[
        ("through_a_call", "pub fn f() -> usize { ab::g() }\n"),
        (
            "direct_read",
            "pub fn f() -> usize { <ab::S as ab::Tr>::V }\n",
        ),
    ];
    for &(name, src) in cases {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &manifest(
                    &dir,
                    &format!(
                        "ab = {{ path = \"../ab\", allow_unsafe = true }}\n\
                         u = {{ path = \"../u\"{allow} }}\n"
                    ),
                ),
            );
            write_file(&format!("{dir}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if granted {
                assert_eq!(rc, 0, "{dir}: with the permission:\n{out}");
            } else {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert_eq!(out.matches("error[16-0015]").count(), 1, "{dir}:\n{out}");
                assert!(
                    out.contains("unsafe code in `u`"),
                    "{dir}: expected the denial to name `u`:\n{out}"
                );
            }
        }
    }
}

/// The constants written in the bounds of a selected trait's associated types
/// are read by every read of a constant through the selected implementation:
/// through a constant that is evaluated, and in a type. Each is refused once,
/// naming `u`. Both are accepted today (open: the specification's answer on
/// what evaluation may read while it is lowering).
#[test]
fn test_cli_check_judges_the_bound_of_a_selected_traits_associated_type_where_evaluation_reads_it()
{
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    let manifest = |name: &str, deps: &str| {
        format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\n{deps}")
    };
    write_file("u/fe.toml", &manifest("u", ""));
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file("ab/fe.toml", &manifest("ab", "u = { path = \"../u\" }\n"));
    write_file(
        "ab/src/lib.fe",
        "pub trait Bound<const N: usize> {}\n\
         pub trait Tr { type A: Bound<{ u::peek() }>\n const V: usize }\n\
         pub struct S {}\n\
         pub struct T {}\n\
         impl Bound<4> for T {}\n\
         impl Tr for S { type A = T\n const V: usize = 7 }\n\
         pub const fn g() -> usize { <S as Tr>::V }\n",
    );
    let cases: &[(&str, &str)] = &[
        (
            "through_a_constant",
            "pub const X: usize = ab::g()\npub fn f() -> usize { X }\n",
        ),
        (
            "in_a_type",
            "pub fn f() -> [u8; <ab::S as ab::Tr>::V] { [0; 7] }\n",
        ),
    ];
    for &(name, src) in cases {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &manifest(
                    &dir,
                    &format!(
                        "ab = {{ path = \"../ab\", allow_unsafe = true }}\n\
                         u = {{ path = \"../u\"{allow} }}\n"
                    ),
                ),
            );
            write_file(&format!("{dir}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if granted {
                assert_eq!(rc, 0, "{dir}: with the permission:\n{out}");
            } else {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert_eq!(out.matches("error[16-0015]").count(), 1, "{dir}:\n{out}");
                assert!(
                    out.contains("unsafe code in `u`"),
                    "{dir}: expected the denial to name `u`:\n{out}"
                );
            }
        }
    }
}

/// What selecting an implementation reads in the declarations of the
/// implementation (the constants in the bounds its trait puts on associated
/// types, and in its header) is judged the same on every route, and reading it
/// cannot make checking run away: a cycle of implementations that read each
/// other, a bound constant that grows the type at each level, and a header
/// constant that selects its own implementation. Each program is refused once,
/// accepted, or ends in the ordinary errors, within a few seconds; the refused
/// ones are accepted when the package is granted.
#[test]
fn test_cli_check_reads_the_declarations_of_selected_implementations_without_running_away() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    copy_directory(&fe_test_runner_fixture_dir("unsafe_trust_s5"), root);
    // (program, the package its refusal names, the place of the refusal)
    let refused: &[(&str, &str, &str)] = &[
        ("p2_mutual", "u", "src/lib.fe:1:1"),
        ("p3_self_type", "u", "src/lib.fe:1:1"),
        ("p4_growing", "gr", "src/lib.fe:1:1"),
        ("p6_self_bound", "u", "src/lib.fe:1:1"),
        ("p6r_self_bound_runtime", "u", "src/lib.fe:1:"),
    ];
    for &(name, package, place) in refused {
        let started = std::time::Instant::now();
        let (out, rc) = run_fe_check_bounded(&root.join(name), 60)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 60 s"));
        assert!(
            started.elapsed() < std::time::Duration::from_secs(30),
            "{name}: checking took {:?}",
            started.elapsed()
        );
        assert_ne!(rc, 0, "{name}: expected a trust error:\n{out}");
        assert_eq!(out.matches("error[16-0015]").count(), 1, "{name}:\n{out}");
        assert!(
            out.contains(&format!("unsafe code in `{package}`")),
            "{name}: expected the denial to name `{package}`:\n{out}"
        );
        assert!(
            out.contains(place),
            "{name}: expected the denial at {place}:\n{out}"
        );
        // The same program with the package granted.
        let twin = format!("{name}_yes");
        copy_directory(&root.join(name), &root.join(&twin));
        let manifest = root.join(&twin).join("fe.toml");
        let text = fs::read_to_string(&manifest).expect("manifest");
        let granted = text.replace(
            &format!("{package} = {{ path = \"../{package}\" }}"),
            &format!("{package} = {{ path = \"../{package}\", allow_unsafe = true }}"),
        );
        assert_ne!(text, granted, "{twin}: the manifest names `{package}`");
        fs::write(&manifest, granted).expect("write manifest");
        let (out, rc) = run_fe_check_bounded(&root.join(&twin), 60)
            .unwrap_or_else(|| panic!("{twin}: checking did not finish within 60 s"));
        assert_eq!(rc, 0, "{twin}: with the permission:\n{out}");
    }
    // No unsafe code is used: accepted.
    let (out, rc) = run_fe_check_bounded(&root.join("p1_header_self"), 60)
        .unwrap_or_else(|| panic!("p1_header_self: checking did not finish within 60 s"));
    assert_eq!(rc, 0, "p1_header_self:\n{out}");
    // The ordinary errors of main, and no trust denial.
    let (out, rc) = run_fe_check_bounded(&root.join("p5_header_growing"), 60)
        .unwrap_or_else(|| panic!("p5_header_growing: checking did not finish within 60 s"));
    assert_ne!(rc, 0, "p5_header_growing:\n{out}");
    assert!(
        out.contains("error[3-0023]") && out.contains("error[6-0003]"),
        "p5_header_growing: expected the two ordinary errors:\n{out}"
    );
    assert!(!out.contains("error[16-0015]"), "p5_header_growing:\n{out}");
}

/// The completeness check of the trust walk (`FE_TRUST_ORACLE`): the package is
/// checked first, with recording on, and the diagnostics of its dependencies
/// run afterwards with recording off, so a recorded evaluation is one that the
/// package's own check caused. Every package whose unsafe code such an
/// evaluation named, and that the package neither trusts nor denies, is
/// printed, as is an escaped evaluation that names one. For each trust fixture
/// the printed set must EQUAL the set listed in `unsafe_trust_oracle_expected.tsv`
/// (empty when the fixture has no row), in both directions: a new entry means
/// evidence that no judged site denotes, a disappearing entry means the table is
/// stale. The table has no row today: the check is silent on every trust fixture.
#[test]
fn test_cli_trust_oracle_prints_exactly_the_listed_packages() {
    let fixtures =
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/fe_test_runner");
    let table = fs::read_to_string(fixtures.join("unsafe_trust_oracle_expected.tsv"))
        .expect("the expected table");
    let mut expected: std::collections::BTreeMap<String, std::collections::BTreeSet<String>> =
        std::collections::BTreeMap::new();
    for line in table.lines().skip(1).filter(|line| !line.trim().is_empty()) {
        let columns: Vec<&str> = line.split('\t').collect();
        assert_eq!(
            columns.len(),
            4,
            "a row names the fixture, the packages, the declaration and why: {line}"
        );
        assert!(
            !columns[2].trim().is_empty() && !columns[3].trim().is_empty(),
            "a row is justified: {line}"
        );
        assert!(
            fixtures.join(columns[0]).join("fe.toml").is_file(),
            "the table names a fixture that exists: {}",
            columns[0]
        );
        expected.insert(
            columns[0].to_string(),
            columns[1]
                .split(',')
                .map(|name| name.trim().to_string())
                .collect(),
        );
    }
    let mut names: Vec<String> = fs::read_dir(&fixtures)
        .expect("fixtures")
        .filter_map(|entry| {
            let entry = entry.ok()?;
            let name = entry.file_name().into_string().ok()?;
            (name.starts_with("unsafe_trust_") && entry.path().join("fe.toml").is_file())
                .then_some(name)
        })
        .collect();
    names.sort();
    assert!(
        names.len() > 50,
        "the trust fixtures were found: {}",
        names.len()
    );
    let mut mismatches = Vec::new();
    for name in &names {
        let (out, rc) =
            run_fe_check_bounded_with_env(&fixtures.join(name), 120, &[("FE_TRUST_ORACLE", "1")])
                .unwrap_or_else(|| panic!("{name}: checking did not finish within 120 s"));
        let expected_non_trust_error = match name.as_str() {
            "unsafe_trust_evidence_recursion" => Some("error[3-0037]"),
            "unsafe_trust_named_std_extern"
            | "unsafe_trust_named_std_extern_root"
            | "unsafe_trust_named_std_extern_trusted" => Some("error[8-0097]"),
            _ => None,
        };
        let has_abnormal_output =
            out.contains("panicked at") || out.contains("internal compiler error");
        let valid_status = match rc {
            0 => expected_non_trust_error.is_none() && !has_abnormal_output,
            1 => {
                let expected_code = expected_non_trust_error.unwrap_or("error[16-0015]");
                !has_abnormal_output
                    && out.contains(expected_code)
                    && !out
                        .lines()
                        .any(|line| line.contains("error[") && !line.contains(expected_code))
            }
            _ => false,
        };
        if !valid_status {
            mismatches.push(format!("{name}: unexpected exit {rc}:\n{out}"));
            continue;
        }
        let printed = trust_oracle_packages(&out);
        let listed = expected.get(name).cloned().unwrap_or_default();
        if printed != listed {
            mismatches.push(format!("{name}: printed {printed:?}, listed {listed:?}"));
        }
    }
    assert!(mismatches.is_empty(), "{}", mismatches.join("\n"));
}

/// The names of the packages that the completeness check printed.
fn trust_oracle_packages(output: &str) -> std::collections::BTreeSet<String> {
    output
        .lines()
        .filter_map(|line| line.strip_prefix("trust-oracle: evidence names "))
        .filter_map(|rest| rest.split(',').next())
        .map(|url| {
            url.trim_end_matches('/')
                .rsplit('/')
                .next()
                .unwrap_or_default()
                .to_string()
        })
        .collect()
}

/// The completeness check is seen to fire: the program of a known hole (the
/// read of the checked package's own constant, whose implementation selection
/// relies on an `unsafe impl` of an ungranted package) is refused, and the check
/// prints nothing. With the switch that leaves the denials of a use whose
/// declaration judged something out of the record the check compares evidence
/// with, as if the walk had dropped them, the verdict is the same and the check
/// prints the ungranted package. The switch changes no verdict, so no
/// verdict-changing code ships; the cost is that the check is shown to fire on a
/// missing denial, not on a missing judgment. A check never seen to fire proves
/// nothing.
#[test]
fn test_cli_trust_oracle_fires_on_a_known_hole() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("t/fe.toml", "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n");
    write_file(
        "t/src/lib.fe",
        "pub trait Get { const V: usize }\npub unsafe trait Pod {}\n",
    );
    write_file(
        "u2/fe.toml",
        "[ingot]\nname = \"u2\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\n",
    );
    write_file(
        "u2/src/lib.fe",
        "pub struct P {}\nunsafe impl t::Pod for P {}\n",
    );
    write_file(
        "app/fe.toml",
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nt = { path = \"../t\" }\nu2 = { path = \"../u2\" }\n",
    );
    write_file(
        "app/src/lib.fe",
        "pub struct W<T> { pub t: T }\n\
         impl<T: t::Pod> t::Get for W<T> { const V: usize = 4 }\n\
         pub fn g() -> usize { <W<u2::P> as t::Get>::V }\n",
    );
    let app = root.join("app");
    let (out, rc) =
        run_fe_check_bounded_with_env(&app, 90, &[("FE_TRUST_ORACLE", "1")]).expect("finishes");
    assert_ne!(rc, 0, "the hole is refused:\n{out}");
    assert!(
        trust_oracle_packages(&out).is_empty(),
        "nothing is unjudged when the walk judges the read:\n{out}"
    );
    let (out, rc) = run_fe_check_bounded_with_env(
        &app,
        90,
        &[
            ("FE_TRUST_ORACLE", "1"),
            ("FE_TRUST_ORACLE_SELFTEST", "hide-use-denials"),
        ],
    )
    .expect("finishes");
    assert_ne!(rc, 0, "the verdict does not change with the switch:\n{out}");
    assert_eq!(
        trust_oracle_packages(&out),
        std::collections::BTreeSet::from(["u2".to_string()]),
        "the check prints the ungranted package:\n{out}"
    );
}

#[test]
fn test_cli_trust_oracle_replays_cached_evidence_across_workspace_members() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("t/fe.toml", "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n");
    write_file(
        "t/src/lib.fe",
        "pub trait HasX { const X: usize }\n\
         pub trait Get { const V: usize }\n",
    );
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "dep/fe.toml",
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n\
         [dependencies]\nt = { path = \"../t\" }\n\
         u = { path = \"../u\", allow_unsafe = true }\n",
    );
    write_file(
        "dep/src/lib.fe",
        "pub struct D {}\n\
         impl t::HasX for D { const X: usize = u::peek() }\n",
    );
    write_file(
        "ws/fe.toml",
        "[workspace]\nmembers = [\"member_a\", \"member_b\"]\n",
    );
    write_file(
        "ws/member_a/fe.toml",
        "[ingot]\nname = \"member_a\"\nversion = \"0.1.0\"\n\
         [dependencies]\nt = { path = \"../../t\" }\n\
         u = { path = \"../../u\", allow_unsafe = true }\n\
         dep = { path = \"../../dep\" }\n",
    );
    write_file(
        "ws/member_a/src/lib.fe",
        "pub struct A<T> { pub t: T }\n\
         impl<T: t::HasX> t::Get for A<T> { const V: usize = T::X }\n\
         pub fn a() -> usize { <A<dep::D> as t::Get>::V }\n",
    );
    write_file(
        "ws/member_b/fe.toml",
        "[ingot]\nname = \"member_b\"\nversion = \"0.1.0\"\n\
         [dependencies]\nt = { path = \"../../t\" }\n\
         u = { path = \"../../u\" }\n\
         dep = { path = \"../../dep\" }\n",
    );
    write_file(
        "ws/member_b/src/lib.fe",
        "pub struct B<T> { pub t: T }\n\
         impl<T: t::HasX> t::Get for B<T> { const V: usize = T::X }\n\
         pub fn b() -> usize { <B<dep::D> as t::Get>::V }\n",
    );

    let ws = root.join("ws");
    let (out, rc) =
        run_fe_check_bounded_with_env(&ws, 90, &[("FE_TRUST_ORACLE", "1")]).expect("finishes");
    assert_ne!(rc, 0, "member_b must refuse untrusted u:\n{out}");
    assert!(
        trust_oracle_packages(&out).is_empty(),
        "nothing is unjudged when member_b judges u:\n{out}"
    );

    let (out, rc) = run_fe_check_bounded_with_env(
        &ws,
        90,
        &[
            ("FE_TRUST_ORACLE", "1"),
            ("FE_TRUST_ORACLE_SELFTEST", "hide-use-denials"),
        ],
    )
    .expect("finishes");
    assert_ne!(rc, 0, "verdict does not change under selftest:\n{out}");
    assert_eq!(
        trust_oracle_packages(&out),
        std::collections::BTreeSet::from(["u".to_string()]),
        "oracle must report u for member_b even when member_a evaluated dep first:\n{out}"
    );
}

#[test]
fn test_cli_build_trust_oracle_scopes_workspace_members() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("t/fe.toml", "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n");
    write_file(
        "t/src/lib.fe",
        "pub trait HasX { const X: usize }\n\
         pub trait Get { const V: usize }\n",
    );
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "dep/fe.toml",
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n\
         [dependencies]\nt = { path = \"../t\" }\n\
         u = { path = \"../u\", allow_unsafe = true }\n",
    );
    write_file(
        "dep/src/lib.fe",
        "pub struct D {}\n\
         impl t::HasX for D { const X: usize = u::peek() }\n",
    );
    write_file(
        "ws/fe.toml",
        "[workspace]\nmembers = [\"member_a\", \"member_b\"]\n",
    );
    write_file(
        "ws/member_a/fe.toml",
        "[ingot]\nname = \"member_a\"\nversion = \"0.1.0\"\n\
         [dependencies]\nt = { path = \"../../t\" }\n\
         u = { path = \"../../u\", allow_unsafe = true }\n\
         dep = { path = \"../../dep\" }\n",
    );
    write_file(
        "ws/member_a/src/lib.fe",
        "pub struct A<T> { pub t: T }\n\
         impl<T: t::HasX> t::Get for A<T> { const V: usize = T::X }\n\
         pub fn a() -> usize { <A<dep::D> as t::Get>::V }\n",
    );
    write_file(
        "ws/member_b/fe.toml",
        "[ingot]\nname = \"member_b\"\nversion = \"0.1.0\"\n\
         [dependencies]\nt = { path = \"../../t\" }\n\
         u = { path = \"../../u\" }\n\
         dep = { path = \"../../dep\" }\n",
    );
    write_file(
        "ws/member_b/src/lib.fe",
        "pub struct B<T> { pub t: T }\n\
         impl<T: t::HasX> t::Get for B<T> { const V: usize = T::X }\n\
         pub fn b() -> usize { <B<dep::D> as t::Get>::V }\n",
    );

    let ws = root.join("ws");
    let out_dir = root.join("out");
    let build_args = [
        "--color",
        "never",
        "build",
        "--out-dir",
        out_dir.to_str().expect("utf-8 out path"),
        ws.to_str().expect("utf-8 ws path"),
    ];
    let (out, rc) = run_fe_command_bounded_with_env(&build_args, 90, &[("FE_TRUST_ORACLE", "1")])
        .expect("finishes");
    assert_ne!(rc, 0, "member_b build must refuse untrusted u:\n{out}");
    assert!(
        trust_oracle_packages(&out).is_empty(),
        "nothing is unjudged when member_b judges u during build:\n{out}"
    );

    let (out, rc) = run_fe_command_bounded_with_env(
        &build_args,
        90,
        &[
            ("FE_TRUST_ORACLE", "1"),
            ("FE_TRUST_ORACLE_SELFTEST", "hide-use-denials"),
        ],
    )
    .expect("finishes");
    assert_ne!(
        rc, 0,
        "build verdict does not change under selftest:\n{out}"
    );
    assert_eq!(
        trust_oracle_packages(&out),
        std::collections::BTreeSet::from(["u".to_string()]),
        "oracle must report u for member_b during multi-member workspace build:\n{out}"
    );
}

/// Two reachable packages can depend on the same package under different
/// aliases. The suggestion names the alias that the package which allows it
/// uses, not the first alias in alphabetical order.
#[test]
fn test_cli_check_names_the_alias_the_voucher_uses_for_a_transitive_package() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    let manifest = |name: &str, deps: &str| {
        format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\n{deps}")
    };
    write_file("t/fe.toml", &manifest("t", ""));
    write_file(
        "t/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file("a/fe.toml", &manifest("a", "alpha = { path = \"../t\" }\n"));
    write_file("a/src/lib.fe", "pub fn pa() -> usize { alpha::peek() }\n");
    write_file(
        "b/fe.toml",
        &manifest("b", "beta = { path = \"../t\", allow_unsafe = true }\n"),
    );
    write_file("b/src/lib.fe", "pub fn pb() -> usize { beta::peek() }\n");
    write_file(
        "app/fe.toml",
        &manifest("app", "a = { path = \"../a\" }\nb = { path = \"../b\" }\n"),
    );
    write_file(
        "app/src/lib.fe",
        "pub fn f() -> usize { a::pa() + b::pb() }\n",
    );
    let (out, rc) = run_fe_check_bounded(&root.join("app"), 90).expect("finishes");
    assert_ne!(rc, 0, "expected a trust error:\n{out}");
    assert!(
        out.contains("`b` allows `beta` to use unsafe code"),
        "the voucher is named with its own alias:\n{out}"
    );
    assert!(
        !out.contains("`b` allows `alpha`"),
        "the voucher is not named with another package's alias:\n{out}"
    );
}

#[test]
fn test_cli_check_names_the_granting_alias_when_voucher_has_multiple_aliases() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    let manifest = |name: &str, deps: &str| {
        format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\n{deps}")
    };
    write_file("t/fe.toml", &manifest("t", ""));
    write_file(
        "t/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn noop() -> usize { 1 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n",
    );
    write_file(
        "mid/fe.toml",
        &manifest(
            "mid",
            "a = { path = \"../t\" }\nb_trusted = { path = \"../t\", allow_unsafe = true }\n",
        ),
    );
    write_file(
        "mid/src/lib.fe",
        "pub fn pm() -> usize { a::noop() + b_trusted::peek() }\n",
    );
    write_file(
        "app/fe.toml",
        &manifest("app", "mid = { path = \"../mid\" }\n"),
    );
    write_file("app/src/lib.fe", "pub fn f() -> usize { mid::pm() }\n");
    let (out, rc) = run_fe_check_bounded(&root.join("app"), 90).expect("finishes");
    assert_ne!(rc, 0, "expected a trust error:\n{out}");
    assert!(
        out.contains("reaches unsafe code in `b_trusted`"),
        "the diagnostic title and primary label must match the granting alias:\n{out}"
    );
    assert!(
        !out.contains("reaches unsafe code in `a`"),
        "the diagnostic title and primary label must not cite the ungranted alias:\n{out}"
    );
    assert!(
        out.contains("`mid` allows `b_trusted` to use unsafe code"),
        "the diagnostic must cite the alias whose edge sets allow_unsafe:\n{out}"
    );
    assert!(
        !out.contains("`mid` allows `a`"),
        "the diagnostic must not cite an ungranted alias from the same dependent:\n{out}"
    );
}

/// An empty `unsafe` block that evaluation runs counts as running the block, as
/// An `unsafe` block that evaluation runs counts as running the block, as at run
/// time, when it has no statement of its own that does something: an empty one,
/// or one that only declares a binding.
#[test]
fn test_cli_check_judges_an_empty_unsafe_block_that_evaluation_runs() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    for (shape, block) in [
        ("empty", "unsafe { }"),
        ("declaring", "unsafe { let x: u256 }"),
    ] {
        write_file(
            &format!("{shape}/mid/fe.toml"),
            "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n",
        );
        write_file(
            &format!("{shape}/mid/src/lib.fe"),
            &format!("pub const fn g() -> usize {{\n    {block}\n    5\n}}\n"),
        );
        for granted in [false, true] {
            let dir = format!("{shape}/{}", if granted { "app_yes" } else { "app" });
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nmid = {{ path = \"../mid\"{allow} }}\n"
                ),
            );
            write_file(
                &format!("{dir}/src/lib.fe"),
                "pub const X: usize = mid::g()\npub fn f() -> usize { X }\n",
            );
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if granted {
                assert_eq!(rc, 0, "{dir}: with the permission:\n{out}");
            } else {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert!(
                    out.contains("error[16-0015]") && out.contains("`mid`"),
                    "{dir}: expected a denial naming `mid`:\n{out}"
                );
            }
        }
    }
}

#[test]
fn test_cli_check_judges_unsafe_block_folded_as_integer_const() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "pub struct Def<const N: usize = { unsafe { 4 } }> {}\n\
         pub const NUM: usize = unsafe { 4 }\n\
         pub type Arr = [u8; 1 + unsafe { 4 }]\n",
    );
    let cases = [
        ("default_arg", "pub fn f(_ d: u::Def) -> usize { 1 }\n"),
        (
            "named_const",
            "pub const X: usize = u::NUM\npub fn f() -> usize { X }\n",
        ),
        ("array_len", "pub fn f(_ a: u::Arr) -> usize { 1 }\n"),
    ];
    for (case, src) in cases {
        for granted in [false, true] {
            let dir = format!("{case}_{}", if granted { "allowed" } else { "denied" });
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write_file(
                &format!("{dir}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\
                     [dependencies]\nu = {{ path = \"../u\"{allow} }}\n"
                ),
            );
            write_file(&format!("{dir}/src/lib.fe"), src);
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 60)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 60 s"));
            if granted {
                assert_eq!(rc, 0, "{dir}: expected success with allow_unsafe:\n{out}");
            } else {
                assert_ne!(rc, 0, "{dir}: expected a trust error:\n{out}");
                assert!(
                    out.contains("error[16-0015]") && out.contains("`u`"),
                    "{dir}: expected a denial naming `u`:\n{out}"
                );
            }
        }
    }
}

#[test]
fn test_cli_check_does_not_charge_inlined_helper_in_untaken_const_branch() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "pub unsafe trait Tag {}\n\
         unsafe impl Tag for u8 {}\n",
    );
    write_file(
        "d/fe.toml",
        "[ingot]\nname = \"d\"\nversion = \"0.1.0\"\n\
         [dependencies]\nu = { path = \"../u\", allow_unsafe = true }\n",
    );
    write_file(
        "d/src/lib.fe",
        "pub const fn rely_on_u<T: u::Tag>() -> usize { 4 }\n\
         pub const fn choose_closed(_ flag: bool) -> usize {\n\
             if flag { rely_on_u<u8>() } else { 1 }\n\
         }\n\
         pub const fn choose_open(_ n: usize) -> usize {\n\
             if n > 0 { rely_on_u<u8>() } else { 1 }\n\
         }\n\
         pub type ClosedUntaken = [u8; choose_closed(false)]\n\
         pub type ClosedTaken = [u8; choose_closed(true)]\n\
         pub type Open<const N: usize> = [u8; choose_open(N)]\n",
    );
    let untaken = [
        (
            "closed_untaken",
            "pub fn f(_ a: d::ClosedUntaken) -> usize { 1 }\n",
        ),
        ("open_untaken", "pub fn f(_ a: d::Open<0>) -> usize { 1 }\n"),
        (
            "local_untaken",
            "pub fn f(_ a: [u8; if false { d::rely_on_u<u8>() } else { 1 }]) -> usize { 1 }\n",
        ),
    ];
    for (name, src) in untaken {
        write_file(
            &format!("{name}/fe.toml"),
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\
             [dependencies]\nd = { path = \"../d\" }\n",
        );
        write_file(&format!("{name}/src/lib.fe"), src);
        let (out, rc) = run_fe_check_bounded(&root.join(name), 60)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 60 s"));
        assert_eq!(rc, 0, "{name}: untaken branch must not be charged:\n{out}");
        assert!(
            !out.contains("error[16-0015]"),
            "{name}: untaken branch must not trigger 16-0015:\n{out}"
        );
    }
    let taken = [
        (
            "closed_taken",
            "pub fn f(_ a: d::ClosedTaken) -> usize { 1 }\n",
        ),
        ("open_taken", "pub fn f(_ a: d::Open<1>) -> usize { 1 }\n"),
        (
            "local_taken",
            "pub fn f(_ a: [u8; if true { d::rely_on_u<u8>() } else { 1 }]) -> usize { 1 }\n",
        ),
    ];
    for (name, src) in taken {
        write_file(
            &format!("{name}/fe.toml"),
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\
             [dependencies]\nd = { path = \"../d\" }\n",
        );
        write_file(&format!("{name}/src/lib.fe"), src);
        let (out, rc) = run_fe_check_bounded(&root.join(name), 60)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 60 s"));
        assert_ne!(rc, 0, "{name}: taken branch must fail trust check:\n{out}");
        assert!(
            out.contains("error[16-0015]") && out.contains("`u`"),
            "{name}: taken branch must deny naming `u`:\n{out}"
        );
    }
}

#[test]
fn test_cli_check_reports_static_array_bounds_for_unsafe_block_index() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file(
        "oob/fe.toml",
        "[ingot]\nname = \"oob\"\nversion = \"0.1.0\"\n",
    );
    write_file(
        "oob/src/lib.fe",
        "pub fn f() -> u8 {\n\
             let a: [u8; 2] = [1, 2]\n\
             a[unsafe { 2 }]\n\
         }\n",
    );
    let (oob_out, oob_rc) =
        run_fe_check_bounded(&root.join("oob"), 60).expect("oob check did not finish within 60 s");
    assert_ne!(oob_rc, 0, "expected out-of-bounds diagnostic:\n{oob_out}");
    assert!(
        oob_out.contains("error[8-0084]") && oob_out.contains("index out of bounds"),
        "expected error[8-0084] for `a[unsafe {{ 2 }}]`:\n{oob_out}"
    );

    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "pub fn idx() -> u8 {\n\
             let a: [u8; 2] = [1, 2]\n\
             a[unsafe { 0 }]\n\
         }\n",
    );
    for granted in [false, true] {
        let dir = if granted { "app_allowed" } else { "app_denied" };
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\
                 [dependencies]\nu = {{ path = \"../u\"{allow} }}\n"
            ),
        );
        write_file(
            &format!("{dir}/src/lib.fe"),
            "pub fn g() -> u8 { u::idx() }\n",
        );
        let (out, rc) = run_fe_check_bounded(&root.join(dir), 60)
            .unwrap_or_else(|| panic!("{dir}: checking did not finish within 60 s"));
        if granted {
            assert_eq!(rc, 0, "{dir}: expected success with allow_unsafe:\n{out}");
        } else {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert!(
                out.contains("error[16-0015]") && out.contains("`u`"),
                "{dir}: expected error[16-0015] naming `u`:\n{out}"
            );
        }
    }
}

#[test]
fn test_cli_check_judges_inherited_dependency_trait_assoc_const_default() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };
    write_file(
        "dep/fe.toml",
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    );
    write_file(
        "dep/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n\
         pub trait T {\n\
             const N: usize = peek()\n\
         }\n",
    );

    let cases: &[(&str, &str, bool, bool)] = &[
        (
            "inherited_denied",
            "pub struct S {}\nimpl dep::T for S {}\n",
            false,
            false,
        ),
        (
            "inherited_allowed",
            "pub struct S {}\nimpl dep::T for S {}\n",
            true,
            true,
        ),
        (
            "overridden_safe",
            "pub struct S {}\nimpl dep::T for S { const N: usize = 1 }\n",
            false,
            true,
        ),
        (
            "local_concrete_default",
            "pub trait LocalT {\n\
                 const K: usize\n\
                 const N: usize = if Self::K > 0 { dep::peek() } else { 1 }\n\
             }\n\
             pub struct S {}\n\
             impl LocalT for S { const K: usize = 1 }\n",
            false,
            false,
        ),
    ];

    for &(dir, src, granted, should_pass) in cases {
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        write_file(
            &format!("{dir}/fe.toml"),
            &format!(
                "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\
                 [dependencies]\ndep = {{ path = \"../dep\"{allow} }}\n"
            ),
        );
        write_file(&format!("{dir}/src/lib.fe"), src);
        let (out, rc) =
            run_fe_check_bounded_with_env(&root.join(dir), 60, &[("FE_TRUST_ORACLE", "1")])
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 60 s"));
        assert!(
            trust_oracle_packages(&out).is_empty(),
            "{dir}: oracle should be silent:\n{out}"
        );
        if should_pass {
            assert_eq!(rc, 0, "{dir}: expected success:\n{out}");
            assert!(
                !out.contains("error[16-0015]"),
                "{dir}: unexpected trust error:\n{out}"
            );
        } else {
            assert_ne!(rc, 0, "{dir}: expected trust denial:\n{out}");
            assert!(
                out.contains("error[16-0015]") && out.contains("`dep`"),
                "{dir}: expected error[16-0015] naming `dep`:\n{out}"
            );
        }
    }
}

/// The package `u` of the programs that follow: a constant function whose body
/// has an `unsafe` block, and no grant.
fn write_unsafe_peek_package(root: &Path) {
    let write = |rel: &str, contents: &str| {
        let path = root.join(rel);
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(path, contents).expect("write file");
    };
    write("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write(
        "u/src/lib.fe",
        "unsafe const fn raw() -> usize { 4 }\npub const fn peek() -> usize { unsafe { raw() } }\n",
    );
}

/// Writes a package `name` with the source `lib` that depends on `u`, with or
/// without the permission.
fn write_package_using_u(root: &Path, name: &str, lib: &str, granted: bool) {
    let allow = if granted { ", allow_unsafe = true" } else { "" };
    let write = |rel: &str, contents: &str| {
        let path = root.join(rel);
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(path, contents).expect("write file");
    };
    write(
        &format!("{name}/fe.toml"),
        &format!(
            "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\nu = {{ path = \"../u\"{allow} }}\n"
        ),
    );
    write(&format!("{name}/src/lib.fe"), lib);
}

/// An evaluation that the check of the package performs while it checks a
/// declaration, and that runs the unsafe code of a dependency, is judged
/// whether or not it ends in a value. In each program below the check of a
/// generic item folds a call that does not mention the parameter (`u::peek()`),
/// so it runs, and ends blocked on the parameter, or in a term. Nothing calls or
/// instantiates the item. Each is refused once, naming `u`; with the permission
/// each is accepted.
#[test]
fn test_cli_check_judges_an_evaluation_that_ends_without_a_value() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    let programs = [
        (
            "generic_fn_type",
            "pub fn h<const N: usize>() -> usize { let a: [u8; N + u::peek()] = [0; N + 4]\n a.len() }\n",
        ),
        (
            "generic_fn_repeat_length",
            "pub fn h<const N: usize>() -> usize { let a = [0 as u8; N + u::peek()]\n a.len() }\n",
        ),
        (
            "generic_fn_operands_reversed",
            "pub fn h<const N: usize>() -> usize { let a: [u8; u::peek() + N] = [0; 4 + N]\n a.len() }\n",
        ),
        (
            "generic_struct_field",
            "pub struct G<const N: usize> { pub d: [u8; N + u::peek()] }\n",
        ),
        (
            "unread_trait_default_with_an_impl",
            "pub trait Tr { const K: usize\n const C: usize = Self::K + u::peek() }\npub struct S {}\nimpl Tr for S { const K: usize = 1 }\n",
        ),
        (
            "unread_inherent_const_call_first",
            "pub struct W<const N: usize> {}\nimpl<const N: usize> W<N> { pub const C: usize = u::peek() + N }\n",
        ),
    ];
    // Every program is run before the test fails, so one run shows them all.
    let mut failures: Vec<String> = Vec::new();
    for (name, lib) in programs {
        write_package_using_u(root, name, lib, false);
        let (out, rc) = run_fe_check_bounded(&root.join(name), 90)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
        if rc == 0 || out.matches("error[16-0015]").count() != 1 || !out.contains("`u`") {
            failures.push(format!(
                "{name}: expected exactly one denial naming `u` (rc {rc}):\n{out}"
            ));
        }

        let granted = format!("{name}_yes");
        write_package_using_u(root, &granted, lib, true);
        let (out, rc) = run_fe_check_bounded(&root.join(&granted), 90)
            .unwrap_or_else(|| panic!("{granted}: checking did not finish within 90 s"));
        if rc != 0 {
            failures.push(format!("{granted}: with the permission (rc {rc}):\n{out}"));
        }
    }

    // A call in the same shape at two written places is refused at each of
    // them, and at least once.
    let name = "generic_fn_type_and_value";
    write_package_using_u(
        root,
        name,
        "fn h<const N: usize>() -> usize { let a: [u8; N + u::peek()] = [0; N + u::peek()]\n a.len() }\n",
        false,
    );
    let (out, rc) = run_fe_check_bounded(&root.join(name), 90)
        .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
    if rc == 0 || !out.contains("error[16-0015]") || !out.contains("`u`") {
        failures.push(format!(
            "{name}: expected a denial naming `u` (rc {rc}):\n{out}"
        ));
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

/// The same holds across the members of a workspace: member `r` declares the
/// generic item and checking it runs `u::peek()`, whether or not another member
/// calls the item and whichever member grants `u`.
#[test]
fn test_cli_check_judges_an_evaluation_that_a_workspace_member_checks_and_another_uses() {
    for (name, b_grants, denials) in [
        // `r` has no permission and `b` calls `r::h`: both are refused.
        ("hw", false, 2usize),
        // Only `b` has the permission: `r`'s own check still runs `u`.
        ("hw_bgrant", true, 1usize),
    ] {
        let temp = tempdir().expect("tempdir");
        let root = temp.path();
        write_unsafe_peek_package(root);
        let write = |rel: &str, contents: &str| {
            let path = root.join(rel);
            fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
            fs::write(path, contents).expect("write file");
        };
        let allow = if b_grants {
            ", allow_unsafe = true"
        } else {
            ""
        };
        write(
            &format!("{name}/fe.toml"),
            &format!(
                "[workspace]\nname = \"{name}\"\nversion = \"0.1.0\"\nmembers = [\"r\", \"b\"]\n"
            ),
        );
        write(
            &format!("{name}/r/fe.toml"),
            "[ingot]\nname = \"r\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../../u\" }\n",
        );
        write(
            &format!("{name}/r/src/lib.fe"),
            "pub fn h<const N: usize>() -> usize { let a: [u8; N + u::peek()] = [0; N + 4]\n a.len() }\n",
        );
        write(
            &format!("{name}/b/fe.toml"),
            &format!(
                "[ingot]\nname = \"b\"\nversion = \"0.1.0\"\n[dependencies]\nr = {{ path = \"../r\" }}\nu = {{ path = \"../../u\"{allow} }}\n"
            ),
        );
        write(
            &format!("{name}/b/src/lib.fe"),
            "pub fn g() -> usize { r::h<1>() }\n",
        );
        let (out, rc) = run_fe_check_bounded(&root.join(name), 90)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
        assert_ne!(rc, 0, "{name}: expected denials:\n{out}");
        assert_eq!(
            out.matches("error[16-0015]").count(),
            denials,
            "{name}: expected {denials} denial(s):\n{out}"
        );
    }
}

/// A constant expression that a package writes is judged where it is written,
/// whether or not anything evaluates it: each program below declares a generic
/// item whose written type, default or condition calls `u::peek()` after the
/// parameter, and nothing uses the item. Each is refused once, at the place
/// that writes the constant, naming `u`; with the permission each is accepted.
#[test]
fn test_cli_check_judges_a_constant_that_nothing_evaluates() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    // (name, source, the place of the denial)
    let programs = [
        (
            "alias",
            "pub type GA<const N: usize> = [u8; N + u::peek()]\n",
            "src/lib.fe:1:1",
        ),
        (
            "default",
            "pub struct D<const N: usize, const M: usize = { N + u::peek() }> {}\n",
            "src/lib.fe:1:1",
        ),
        (
            "fn_signature",
            "pub fn h<const N: usize>(_ a: [u8; N + u::peek()]) {}\n",
            "src/lib.fe:1:31",
        ),
        (
            "impl_header",
            "pub struct B<const N: usize> {}\npub trait Tr {}\nimpl<const N: usize> Tr for B<{ N + u::peek() }> {}\n",
            "src/lib.fe:3:1",
        ),
        (
            "inherent_const",
            "pub struct W<const N: usize> {}\nimpl<const N: usize> W<N> { pub const C: usize = N + u::peek() }\n",
            "src/lib.fe:2:1",
        ),
        (
            "trait_const_default",
            "pub trait Tr<const N: usize> { const C: usize = N + u::peek() }\n",
            "src/lib.fe:1:1",
        ),
        (
            "where_predicate",
            "pub fn g<const N: usize>() -> usize where N < u::peek() { N }\n",
            "src/lib.fe:1:43",
        ),
        (
            "trait_default_without_an_impl",
            "pub trait Tr { const K: usize\n const C: usize = Self::K + u::peek() }\n",
            "src/lib.fe:1:1",
        ),
    ];
    let mut failures: Vec<String> = Vec::new();
    for (name, lib, place) in programs {
        write_package_using_u(root, name, lib, false);
        let (out, rc) = run_fe_check_bounded(&root.join(name), 90)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
        if rc == 0
            || out.matches("error[16-0015]").count() != 1
            || !out.contains("`u`")
            || !out.contains(place)
        {
            failures.push(format!(
                "{name}: expected exactly one denial naming `u` at {place} (rc {rc}):\n{out}"
            ));
        }
        let granted = format!("{name}_yes");
        write_package_using_u(root, &granted, lib, true);
        let (out, rc) = run_fe_check_bounded(&root.join(&granted), 90)
            .unwrap_or_else(|| panic!("{granted}: checking did not finish within 90 s"));
        if rc != 0 {
            failures.push(format!("{granted}: with the permission (rc {rc}):\n{out}"));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

#[test]
fn test_cli_check_charges_bounds_of_written_adts() {
    check_written_trust_sites(
        r#"pub trait Gate {}
pub struct W<const N: usize> {}
impl Gate for W<3> {}
impl Gate for W<{ u::peek() }> {}
pub struct Needs<T: Gate> {}
"#,
        &[
            (
                "adt",
                r#"pub type X = d::Needs<d::W<3>>
"#,
                &["1:14"],
            ),
            (
                "adt_plain",
                r#"pub type X = d::W<3>
"#,
                &[],
            ),
        ],
    );
}

#[test]
fn test_cli_check_charges_pinning_at_the_innermost_written_type() {
    check_written_trust_sites(
        r#"use core::marker::Pinned
pub struct D<const N: usize> {}
pub struct Z {}
impl Pinned for D<{ u::peek() }> { type Space = core::marker::Storage }
pub type Mix<T> = (T, D<3>)
pub type Repeat<T> = (T, T)
pub type Hidden<T = D<3>> = T
"#,
        &[
            ("pin_hidden", "pub type Use = d::Hidden\n", &["1:16"]),
            ("pin_explicit", "pub type Use = d::Hidden<d::Z>\n", &[]),
            (
                "pin",
                r#"pub type Pair = (d::D<3>, bool)
"#,
                &["1:18"],
            ),
            (
                "pin_nested",
                r#"pub type Pair = ((d::D<3>, bool), bool)
"#,
                &["1:19"],
            ),
            (
                "pin_siblings",
                r#"pub type Pair = (d::D<3>, d::D<3>)
"#,
                &["1:18", "1:27"],
            ),
            (
                "pin_plain",
                r#"pub type Pair = (d::Z, bool)
"#,
                &[],
            ),
            (
                "pin_alias_mix",
                r#"pub type Use = d::Mix<d::D<3>>
"#,
                &["1:16", "1:23"],
            ),
            (
                "pin_alias_repeat",
                r#"pub type Use = d::Repeat<d::D<3>>
"#,
                &["1:26"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_only_reads_associated_types_required_by_the_proof() {
    check_written_trust_sites(
        r#"pub trait Bound {}
impl Bound for u8 {}
pub trait Tr {
    type Out
    type Other: Bound
    fn read() -> Self::Other
    fn visit(self) -> Self::Other
    const N: usize
}
pub struct S {}
impl Tr for S {
    type Out = [u8; u::peek()]
    type Other = u8
    fn read() -> u8 { 1 }
    fn visit(self) -> u8 { 1 }
    const N: usize = 1
}
"#,
        &[
            (
                "plain",
                "pub fn f<T: d::Tr>() {}\npub fn g() { f<d::S>() }\n",
                &[],
            ),
            ("method", "pub fn g() -> u8 { d::S::read() }\n", &[]),
            ("receiver", "pub fn g(_ s: d::S) -> u8 { s.visit() }\n", &[]),
            (
                "qualified",
                "pub fn g() -> u8 { <d::S as d::Tr>::read() }\n",
                &[],
            ),
            (
                "constant",
                "pub fn g() -> usize { <d::S as d::Tr>::N }\n",
                &[],
            ),
            ("other", "pub type X = <d::S as d::Tr>::Other\n", &[]),
            ("project", "pub type X = <d::S as d::Tr>::Out\n", &["1:14"]),
        ],
    );
}

#[test]
fn test_cli_check_borrowed_recv_field_reaches_its_decode_view_body() {
    check_written_trust_sites(
        r#"use core::abi::DecodeView
use std::abi::Sol
use std::evm::CallData
#[abi]
pub struct Pair { pub left: bool, pub right: u256 }
#[view]
pub struct PairView { pub word: u256 }
impl DecodeView<Sol, CallData> for Pair {
    type View = PairView
    fn decode_view_from_prechecked_head(
        _ input: CallData,
        _ pos: u256,
        _ input_len: u256,
    ) -> ref Self::View {
        let pair = PairView { word: u::peek() as u256 }
        ref pair
    }
}
"#,
        &[
            (
                "borrowed",
                r#"use d::Pair
msg Pairs {
    #[selector = 0x12345678]
    Read { pair: Pair } -> u256,
}
pub contract Reader {
    recv Pairs {
        Read { ref pair } -> u256 { pair.word }
    }
}
"#,
                &["8:35"],
            ),
            (
                "owned",
                r#"use d::Pair
msg Pairs {
    #[selector = 0x12345678]
    Read { pair: Pair } -> u256,
}
pub contract Reader {
    recv Pairs {
        Read { pair } -> u256 { pair.right }
    }
}
"#,
                &[],
            ),
        ],
    );
}

#[test]
fn test_cli_check_compares_only_requested_associated_type_bindings() {
    check_written_trust_sites(
        r#"pub trait Tr {
    type Out
    type Other
}
pub struct S {}
impl Tr for S {
    type Out = [u8; u::peek()]
    type Other = u8
}
"#,
        &[
            (
                "equal",
                "pub fn need<T: d::Tr<Out = [u8; 4]>>() {}\npub fn call() { need<d::S>() }\n",
                &["2:15"],
            ),
            (
                "equal_other",
                "pub fn need<T: d::Tr<Other = u8>>() {}\npub fn call() { need<d::S>() }\n",
                &[],
            ),
            (
                "equal_both",
                "pub fn need<T: d::Tr<Other = u8, Out = [u8; 4]>>() {}\npub fn call() { need<d::S>() }\n",
                &["2:15"],
            ),
            (
                "equal_projection",
                "pub type X = <d::S as d::Tr>::Out\n",
                &["1:14"],
            ),
            (
                "equal_generic",
                "pub fn need<T: d::Tr<Out = [u8; 4]>>() {}\n",
                &[],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub trait Tr { type Out }
pub struct W<const N: usize> {}
const fn dependent(_ n: usize) -> usize { if n == 3 { u::peek() } else { 4 } }
impl<const N: usize> Tr for W<N> { type Out = [u8; dependent(N)] }
"#,
        &[
            (
                "equal_sub",
                "pub fn need<T: d::Tr<Out = [u8; 4]>>() {}\npub fn call() { need<d::W<3>>() }\n",
                &["2:15"],
            ),
            (
                "equal_sub_safe",
                "pub fn need<T: d::Tr<Out = [u8; 4]>>() {}\npub fn call() { need<d::W<2>>() }\n",
                &[],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub trait Tr {
    type Out
    type Other
}
pub struct X<T> {}
impl<T> Tr for X<T> {
    type Out = [u8; u::peek()]
    type Other = u8
}
pub struct W<T> {}
pub trait B {}
pub trait C {}
pub trait D {}
impl<T> B for W<T> where X<T>: Tr<Other = u8>, X<T>: Tr<Out = [u8; 4]> {}
impl<T> C for W<T> where X<T>: Tr<Out = [u8; 4]>, X<T>: Tr<Other = u8> {}
impl<T> D for W<T> where X<T>: Tr<Other = u8> {}
"#,
        &[
            (
                "equal_gen_direct",
                "pub fn f<T>() where d::X<T>: d::Tr<Out = [u8; 4]> {}\n",
                &["1:21"],
            ),
            (
                "equal_gen_prior",
                "pub fn f<T>() where d::W<T>: d::B {}\n",
                &["1:21"],
            ),
            (
                "equal_gen_reversed",
                "pub fn f<T>() where d::W<T>: d::C {}\n",
                &["1:21"],
            ),
            (
                "equal_gen_unrequested",
                "pub fn f<T>() where d::W<T>: d::D {}\n",
                &[],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub trait Inner { type Value }
impl Inner for S { type Value = [u8; u::peek()] }
pub trait Tr { type Out }
pub struct S {}
impl Tr for S { type Out = <S as Inner>::Value }
"#,
        &[(
            "equal_nested",
            "pub fn need<T: d::Tr<Out = [u8; 4]>>() {}\npub fn call() { need<d::S>() }\n",
            &["2:15"],
        )],
    );
    check_written_trust_sites(
        r#"pub trait Tr { type Out = [u8; u::peek()] }
pub struct S {}
impl Tr for S {}
"#,
        &[(
            "equal_default",
            "pub fn need<T: d::Tr<Out = [u8; 4]>>() {}\npub fn call() { need<d::S>() }\n",
            &["2:15"],
        )],
    );
    check_written_trust_sites(
        r#"pub type Forget<const N: usize> = u8
pub trait Tr { type Out }
pub struct S {}
impl Tr for S { type Out = Forget<{ u::peek() }> }
"#,
        &[(
            "equal_alias",
            "pub fn need<T: d::Tr<Out = u8>>() {}\npub fn call() { need<d::S>() }\n",
            &["2:15"],
        )],
    );
}

#[test]
fn test_cli_check_charges_projection_candidates_in_binding_comparisons() {
    check_written_trust_sites(
        r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = u8 }
impl Inner for W<{ u::peek() }> { type Value = u8 }
pub trait Tr {
    type Out
    type Other
}
pub struct S {}
impl Tr for S {
    type Out = <W<3> as Inner>::Value
    type Other = u8
}
"#,
        &[
            (
                "inner_proof",
                "pub fn need<T: d::Tr<Out = u8>>() {}\npub fn call() { need<d::S>() }\n",
                &["2:15"],
            ),
            (
                "inner_sibling",
                "pub fn need<T: d::Tr<Other = u8>>() {}\npub fn call() { need<d::S>() }\n",
                &[],
            ),
            (
                "inner_explicit",
                "pub type X = <d::S as d::Tr>::Out\n",
                &["1:14"],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = u8 }
pub struct Y<const N: usize> {}
impl Inner for Y<{ u::peek() }> { type Value = u8 }
pub trait Tr {
    type Out
    type Other
}
pub struct S {}
impl Tr for S {
    type Out = <W<3> as Inner>::Value
    type Other = u8
}
"#,
        &[(
            "inner_wrong_shape",
            "pub fn need<T: d::Tr<Out = u8>>() {}\npub fn call() { need<d::S>() }\n",
            &[],
        )],
    );
    check_written_trust_sites(
        r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = u8 }
impl Inner for W<{ u::peek() }> { type Value = u8 }
pub trait Tr {
    type Out = <W<3> as Inner>::Value
    type Other
}
pub struct S {}
impl Tr for S {
    type Other = u8
}
"#,
        &[(
            "inner_default",
            "pub fn need<T: d::Tr<Out = u8>>() {}\npub fn call() { need<d::S>() }\n",
            &["2:15"],
        )],
    );
}

#[test]
fn test_cli_check_charges_projections_in_candidate_terms() {
    let helper = r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = u8 }
impl Inner for W<{ u::peek() }> { type Value = u8 }
pub struct Wrap<T> {}
pub trait A {}
"#;
    let bound = "pub fn f<T>() where d::Wrap<T>: d::A {}\n";
    for (name, declaration, request, sites) in [
        (
            "binding",
            "pub trait B { type Out }\nimpl<T> A for Wrap<T> where T: B<Out = <W<3> as Inner>::Value> {}\n",
            bound,
            &["1:21"][..],
        ),
        (
            "argument",
            "pub trait B<U> {}\nimpl<T> A for Wrap<T> where T: B<<W<3> as Inner>::Value> {}\n",
            bound,
            &["1:21"][..],
        ),
        (
            "subject",
            "pub trait B<U> {}\nimpl<T> A for Wrap<T> where <W<3> as Inner>::Value: B<T> {}\n",
            bound,
            &["1:21"][..],
        ),
        (
            "alias",
            "pub type Alias = <W<3> as Inner>::Value\npub trait B<U> {}\nimpl<T> A for Wrap<T> where T: B<Alias> {}\n",
            bound,
            &["1:21"][..],
        ),
        (
            "erased",
            "pub type Erase<X> = u8\npub trait B<U> {}\nimpl<T> A for Wrap<T> where T: B<Erase<<W<3> as Inner>::Value>> {}\n",
            bound,
            &["1:21"][..],
        ),
        (
            "header",
            "pub trait B<U> {}\nimpl<T> B<<W<3> as Inner>::Value> for Wrap<T> {}\n",
            "pub fn f<T>() where d::Wrap<T>: d::B<u8> {}\n",
            &["1:21"][..],
        ),
        (
            "member",
            "pub trait B { type Out }\nimpl<T> B for Wrap<T> { type Out = <W<3> as Inner>::Value }\n",
            "pub fn f<T>() where d::Wrap<T>: d::B {}\n",
            &[][..],
        ),
        (
            "wrong",
            "pub trait B<U> {}\npub struct Other<T> {}\nimpl<T> A for Other<T> where T: B<<W<3> as Inner>::Value> {}\n",
            bound,
            &[][..],
        ),
    ] {
        check_written_trust_sites(&format!("{helper}{declaration}"), &[(name, request, sites)]);
    }
    check_written_trust_sites(
        r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = u8 }
pub struct Y<const N: usize> {}
impl Inner for Y<{ u::peek() }> { type Value = u8 }
pub struct Wrap<T> {}
pub trait A {}
pub trait B<U> {}
impl<T> A for Wrap<T> where T: B<<W<3> as Inner>::Value> {}
"#,
        &[("safe", bound, &[])],
    );
    check_written_trust_sites(
        r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = [u8; u::peek()] }
pub struct Y<const N: usize> {}
impl Inner for Y<{ u::peek() }> { type Value = u8 }
pub struct Wrap<T> {}
pub trait A {}
pub trait B<U> {}
impl<T> A for Wrap<T> where T: B<<W<3> as Inner>::Value> {}
"#,
        &[("selected", bound, &["1:21"])],
    );
}

#[test]
fn test_cli_check_keeps_declaration_reads_separate_from_candidate_comparisons() {
    check_written_trust_sites(
        r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = u8 }
impl Inner for W<{ u::peek() }> { type Value = u8 }
pub struct Wrap<T> {}
pub trait A {}
impl A for Wrap<<W<3> as Inner>::Value> {}
"#,
        &[
            (
                "clause_distinct",
                "pub fn need<T: d::A>() {}\npub fn call() { need<d::Wrap<u8>>() }\npub type X = <d::W<3> as d::Inner>::Value\n",
                &["2:15", "3:14"],
            ),
            (
                "clause_second",
                "pub fn need<T: d::A>() {}\npub fn call() { need<d::Wrap<u8>>() }\npub fn also() { need<d::Wrap<u8>>() }\n",
                &["2:15", "3:15"],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub trait Gate {}
pub struct W<const N: usize> {}
impl Gate for W<3> {}
impl Gate for W<{ u::peek() }> {}
pub type Needs<T: Gate> = u8
pub struct Wrap<T> {}
pub trait Tr<U> {}
impl<T> Tr<Needs<W<3>>> for Wrap<T> {}
"#,
        &[
            (
                "bound_header",
                "pub fn f<T>() where d::Wrap<T>: d::Tr<u8> {}\n",
                &[],
            ),
            (
                "bound_called_header",
                "pub fn need<T: d::Tr<u8>>() {}\npub fn call() { need<d::Wrap<d::W<3>>>() }\n",
                &["2:17"],
            ),
            (
                "exact_assumed",
                "pub fn need<T: d::Tr<u8>>() {}\npub fn call<T>() where d::Wrap<T>: d::Tr<u8> { need<d::Wrap<T>>() }\n",
                &[],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub trait Gate {}
pub struct W<const N: usize> {}
impl Gate for W<3> {}
impl Gate for W<{ u::peek() }> {}
pub type Needs<T: Gate> = u8
pub struct Wrap<T> {}
pub trait Tr {
    type Out
    type Other
}
pub struct S {}
impl Tr for S {
    type Out = Needs<W<3>>
    type Other = u8
}
"#,
        &[
            (
                "bound_eq",
                "pub fn need<T: d::Tr<Out = u8>>() {}\npub fn call() { need<d::S>() }\n",
                &[],
            ),
            (
                "bound_project",
                "pub type X = <d::S as d::Tr>::Out\n",
                &["1:14"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_reads_only_projections_of_the_admitted_explicit_receiver() {
    let helper = r#"pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl Inner for W<3> { type Value = u8 }
impl Inner for W<{ u::peek() }> { type Value = u8 }
pub struct Pair<T, U> {}
pub trait Pick {
    fn pick(self) -> usize
    fn other(self) -> usize
}
impl Pick for Pair<u8, u16> {
    fn pick(self) -> usize { 3 }
    fn other(self) -> usize { 7 }
}
impl Pair<u8> {
    pub fn pick(self: Pair<u8, <W<3> as Inner>::Value>) -> usize { 9 }
}
"#;
    let probe = "use d::{Pair, Pick}\npub fn call() -> usize { Pair<u8, u16> {}.pick() }\n";
    check_written_trust_sites(
        helper,
        &[
            ("rejected", probe, &["2:24"]),
            (
                "selected",
                "use d::{Pair, Pick}\npub fn call() -> usize { Pair<u8, u8> {}.pick() }\n",
                &["2:24", "2:26"],
            ),
            (
                "sibling",
                "use d::{Pair, Pick}\npub fn call() -> usize { Pair<u8, u16> {}.other() }\n",
                &[],
            ),
        ],
    );
    let projected = "<W<3> as Inner>::Value";
    let alias = helper.replace(projected, "Alias") + "pub type Alias = <W<3> as Inner>::Value\n";
    let wrong = helper
        .replace("impl Pair<u8>", "impl Pair<u32>")
        .replace("self: Pair<u8,", "self: Pair<u32,");
    let unrelated = helper
        .replace(projected, "u8")
        .replace(" -> usize { 9 }", " -> <W<3> as Inner>::Value { 9 }");
    check_written_trust_sites(&alias, &[("alias", probe, &["2:24"])]);
    check_written_trust_sites(&wrong, &[("wrong", probe, &[])]);
    check_written_trust_sites(&unrelated, &[("unrelated", probe, &[])]);
    check_written_trust_sites(
        r#"const fn dependent(_ n: usize) -> usize { if n == 3 { u::peek() } else { 4 } }
pub trait Inner { type Value }
pub struct W<const N: usize> {}
impl<const N: usize> Inner for W<N> { type Value = [u8; dependent(N)] }
pub struct Pair<const N: usize, U> {}
pub trait Pick { fn pick(self) -> usize }
impl<const N: usize> Pick for Pair<N, u16> { fn pick(self) -> usize { 3 } }
impl<const N: usize> Pair<N> {
    pub fn pick(self: Pair<N, <W<N> as Inner>::Value>) -> usize { 9 }
}
"#,
        &[
            (
                "recv_generic",
                "use d::{Pair, Pick}\npub fn call() -> usize { Pair<3, u16> {}.pick() }\n",
                &["2:24"],
            ),
            (
                "recv_generic_safe",
                "use d::{Pair, Pick}\npub fn call() -> usize { Pair<2, u16> {}.pick() }\n",
                &[],
            ),
        ],
    );
}

#[test]
fn test_cli_check_possible_pins_freshen_generic_arguments() {
    let temp = tempdir().unwrap();
    let root = temp.path();
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("fe.toml"),
        "[ingot]\nname = \"pins\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    for (arg, errors) in [("P", 2), ("InStorage", 2), ("Unplaced", 0)] {
        fs::write(
            root.join("src/lib.fe"),
            r#"use core::marker::{Pinned, Storage}
struct InStorage {}
struct Unplaced {}
struct Split<P> { base: u256 }
impl Pinned for Split<InStorage> { type Space = Storage }
fn make<P>() {
    let _x: Split<ARG> = Split { base: 0 }
}
"#
            .replace("ARG", arg),
        )
        .unwrap();
        let (out, rc) =
            run_fe_check_bounded_with_env(root, 90, &[("FE_TRUST_ORACLE", "1")]).unwrap();
        assert_eq!(rc, i32::from(errors > 0), "{arg}: {out}");
        assert_eq!(out.matches("error[3-0061]").count(), errors, "{arg}: {out}");
        assert_eq!(out.matches("error[").count(), errors, "{arg}: {out}");
        assert!(!out.contains("trust-oracle:"), "{arg}: {out}");
    }
    check_written_trust_sites(
        r#"use core::marker::{Pinned, Storage}
pub struct Placed {}
pub struct Split<P, const N: usize> {}
impl Pinned for Split<Placed, { u::peek() }> { type Space = Storage }
"#,
        &[
            ("open", "pub type X<P> = d::Split<P, 0>\n", &["1:17"]),
            ("disjoint", "pub type X = d::Split<u8, 0>\n", &[]),
        ],
    );
}

#[test]
fn test_cli_check_reads_only_the_projected_declaration_member() {
    check_written_trust_sites(
        r#"pub trait Tr {
    type Out
    type Other
}
pub struct S {}
impl Tr for S {
    type Out = [u8; u::peek()]
    type Other = u8
}
"#,
        &[
            (
                "projection",
                "pub type X = <d::S as d::Tr>::Out\n",
                &["1:14"],
            ),
            (
                "projection_plain",
                "pub type X = <d::S as d::Tr>::Other\n",
                &[],
            ),
            (
                "unused",
                "pub fn unused<T = <d::S as d::Tr>::Out>() {}\n",
                &["1:19"],
            ),
            (
                "override",
                "pub fn f<T = <d::S as d::Tr>::Out>() {}\npub fn g() { f<u8>() }\n",
                &["1:14"],
            ),
            (
                "unused_other",
                "pub fn unused<T = <d::S as d::Tr>::Other>() {}\n",
                &[],
            ),
            (
                "projection_siblings",
                "pub type X = (<d::S as d::Tr>::Out, <d::S as d::Tr>::Out)\n",
                &["1:15", "1:37"],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub trait Tr { type Out }
pub trait Inner { type Value }
pub struct S {}
impl Inner for S { type Value = [u8; u::peek()] }
impl Tr for S { type Out = <S as Inner>::Value }
"#,
        &[(
            "projection_nested",
            "pub type X = <d::S as d::Tr>::Out\n",
            &["1:14"],
        )],
    );
    check_written_trust_sites(
        r#"pub trait Tr { type Out = [u8; u::peek()] }
pub struct S {}
impl Tr for S {}
"#,
        &[(
            "projection_default",
            "pub type X = <d::S as d::Tr>::Out\n",
            &["1:14"],
        )],
    );
}

#[test]
fn test_cli_check_applies_selected_member_arguments_before_charging() {
    check_written_trust_sites(
        r#"use core::marker::{Pinned, Storage}
pub trait Code { const N: usize }
pub struct Yes {}
pub struct No {}
impl Code for Yes { const N: usize = u::peek() }
impl Code for No { const N: usize = 1 }
pub struct D<T, const B: usize> {}
impl<T: Code> Pinned for D<T, { T::N }> { type Space = Storage }
pub trait Tr { type Out }
pub struct W<T> {}
impl<T: Code> Tr for W<T> { type Out = D<T, 0> }
"#,
        &[
            (
                "project",
                "pub type X = <d::W<d::Yes> as d::Tr>::Out\n",
                &["1:14"],
            ),
            ("direct", "pub type X = d::D<d::Yes, 0>\n", &["1:14"]),
            ("safe", "pub type X = <d::W<d::No> as d::Tr>::Out\n", &[]),
        ],
    );
    check_written_trust_sites(
        r#"use core::marker::{Pinned, Storage}
pub struct D<const A: usize, const B: usize> {}
impl Pinned for D<3, { u::peek() }> { type Space = Storage }
pub trait Tr { type Out }
pub struct W<const N: usize> {}
impl<const N: usize> Tr for W<N> { type Out = D<N, 0> }
"#,
        &[
            ("exact", "pub type X = <d::W<3> as d::Tr>::Out\n", &["1:14"]),
            ("disjoint", "pub type X = <d::W<2> as d::Tr>::Out\n", &[]),
        ],
    );
}

#[test]
fn test_cli_check_charges_only_applied_candidate_defaults() {
    check_written_trust_sites(
        r#"pub type Forget<const N: usize> = u8
pub trait Gate<X = Forget<{ u::peek() }>> {}
pub struct W<T> {}
impl<T> Gate for W<T> {}
pub trait Entry {}
pub struct Wrap<T> {}
impl<T> Entry for Wrap<T> where T: Gate {}
"#,
        &[
            (
                "erased",
                "pub fn f<T>() where d::W<T>: d::Gate<u8> {}\n",
                &["1:21"],
            ),
            (
                "erased_plain",
                "pub fn f<T>() where d::W<T>: d::Gate<u16> {}\n",
                &[],
            ),
            (
                "erased_predicate",
                "pub fn f<T>() where d::Wrap<T>: d::Entry {}\n",
                &["1:21"],
            ),
        ],
    );
    check_written_trust_sites(
        r#"pub type Forget<const N: usize> = u8
pub trait Gate<X = Forget<{ u::peek() }>> {}
pub struct W<T> {}
impl<T> Gate<u8> for W<T> {}
"#,
        &[(
            "erased_override",
            "pub fn f<T>() where d::W<T>: d::Gate<u8> {}\n",
            &[],
        )],
    );
    check_written_trust_sites(
        r#"pub type Forget<const N: usize> = u8
const fn dependent(_ n: usize) -> usize {
    if n == 3 { u::peek() } else { 0 }
}
pub trait Gate<const N: usize, X = Forget<{ dependent(N) }>> {}
pub struct W<T, const N: usize> {}
impl<T, const N: usize> Gate<N> for W<T, N> {}
"#,
        &[
            (
                "default_generic",
                "pub fn f<T>() where d::W<T, 3>: d::Gate<3, u8> {}\n",
                &["1:21"],
            ),
            (
                "default_safe",
                "pub fn f<T>() where d::W<T, 2>: d::Gate<2, u8> {}\n",
                &[],
            ),
        ],
    );
}

/// A requirement the package writes is put to every implementation of its trait
/// whose shape fits it, and the package answers for the unsafe code that
/// comparing them runs, at the place that writes the requirement, with the
/// permission for the package that the implementation's header or `where`
/// clause uses. Each program below has a dependency whose implementation header
/// or `where` clause holds a call of unsafe code of a package that the root
/// does not trust; each is refused at the places given, and accepted when the
/// root trusts the dependency, with the completeness check silent. The programs
/// that must stay accepted are the controls (nothing is asked) and the
/// implementations whose shape does not fit.
#[test]
fn test_cli_check_charges_the_implementations_a_requirement_is_compared_with() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    let write = |rel: &str, contents: &str| {
        let path = root.join(rel);
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(path, contents).expect("write file");
    };
    // (name, dependency, the dependency's source, the root's source, the places)
    type Program<'a> = (&'a str, &'a str, &'a str, &'a str, &'a [&'a str]);
    let erased = r#"pub struct W<T, const N: usize> {}
pub trait Tr {}
pub trait Named<T> {}
pub trait Member { type Out }
pub trait Checked {}
type Size = usize
pub trait Bound { type Out }
type Erase<const N: usize> = u8
const VALUE: usize = u::peek()
const fn dependent(_ n: usize) -> usize {
    if n == 3 { u::peek() } else { 0 }
}
impl<T, const N: usize> Tr for W<(T, Erase<{ dependent(N) }>), N> {}
impl<T> Named<Erase<VALUE>> for W<T, 0> {}
impl<T> Member for W<T, 0> { type Out = Erase<{ u::peek() }> }
impl<T, const N: Size> Checked for W<T, N> where T: Bound<Out = [u8; { dependent(N) }]> {}
"#;
    let programs: &[Program<'_>] = &[
        (
            "boolean_integer_control",
            "d",
            r#"pub struct W<const B: usize, T> {}
pub trait Tr<const N: usize> {}
impl<T> Tr<{ u::peek() }> for W<2, T> {}
"#,
            r#"use d::{W, Tr}
pub fn f<const N: usize, T>() where W<1, T>: Tr<N> {}
"#,
            &[],
        ),
        (
            "boolean_computed_control",
            "d",
            r#"pub struct W<const B: bool, T> {}
pub trait Tr<const N: usize> {}
impl<T> Tr<{ u::peek() }> for W<{ flag() }, T> {}
const fn flag() -> bool { false }
"#,
            r#"use d::{W, Tr}
pub fn f<const N: usize, T>() where W<true, T>: Tr<N> {}
"#,
            &["src/lib.fe:2:37"],
        ),
        (
            "boolean_generic_disjoint",
            "d",
            r#"pub struct W<const B: bool, T> {}
pub trait Tr<const N: usize> {}
impl<T> Tr<{ u::peek() }> for W<false, T> {}
"#,
            r#"use d::{W, Tr}
pub fn f<const N: usize, T>() where W<true, T>: Tr<N> {}
"#,
            &[],
        ),
        (
            "boolean_generic_deny",
            "d",
            r#"pub struct W<const B: bool, T> {}
pub trait Tr<const N: usize> {}
impl<T> Tr<{ u::peek() }> for W<false, T> {}
"#,
            r#"use d::{W, Tr}
pub fn f<const N: usize, T>() where W<false, T>: Tr<N> {}
"#,
            &["src/lib.fe:2:37"],
        ),
        (
            "rigid_direct",
            "d",
            r#"pub struct Wrap<T> {}
pub trait A {}
pub trait B<const N: usize> {}
impl<X> A for Wrap<X> where X: B<0> {}
impl B<{ u::peek() }> for u8 {}
"#,
            r#"use d::B
pub fn f<T>() where T: B<0> {}
"#,
            &[],
        ),
        (
            "unbound_successor",
            "d",
            r#"pub struct Wrap<T, U> {}
pub trait A {}
pub trait B {}
pub trait C<const N: usize> {}
impl<X> A for Wrap<X, X> where X: B {}
impl<Y> B for Y where Y: C<0> {}
impl C<{ u::peek() }> for u8 {}
"#,
            r#"use d::{Wrap, A}
pub fn f<T>() where Wrap<T, u16>: A {}
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "rigid_deny",
            "d",
            r#"pub struct Wrap<T> {}
pub trait A {}
pub trait B<const N: usize> {}
impl<X> A for Wrap<X> where X: B<0> {}
impl B<{ u::peek() }> for u8 {}
"#,
            r#"use d::{Wrap, A}
pub fn f<T>() where Wrap<T>: A {}
"#,
            &[],
        ),
        (
            "predicate_disjoint",
            "d",
            r#"pub struct Wrap<T> {}
pub struct Other<T> {}
pub trait A {}
pub trait B { type Out }
impl<T> A for Wrap<T> where T: B<Out = [u8; { u::peek() }]> {}
"#,
            r#"use d::{Other, A}
pub fn f<T>() where Other<T>: A {}
"#,
            &[],
        ),
        (
            "predicate_deny",
            "d",
            r#"pub struct Wrap<T> {}
pub struct Other<T> {}
pub trait A {}
pub trait B { type Out }
impl<T> A for Wrap<T> where T: B<Out = [u8; { u::peek() }]> {}
"#,
            r#"use d::{Wrap, A}
pub fn f<T>() where Wrap<T>: A {}
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "erase_disjoint",
            "d",
            r#"pub struct S<T> {}
pub trait Tr<T, const N: usize> {}
type Erase<const N: usize> = u8
const fn four() -> usize { 4 }
impl<T> Tr<Erase<{ u::peek() }>, { four() }> for S<T> {}
"#,
            r#"use d::{S, Tr}
pub fn f<T>() where S<T>: Tr<u16, 3> {}
"#,
            &[],
        ),
        (
            "erase_deny",
            "d",
            r#"pub struct S<T> {}
pub trait Tr<T, const N: usize> {}
type Erase<const N: usize> = u8
const fn four() -> usize { 4 }
impl<T> Tr<Erase<{ u::peek() }>, { four() }> for S<T> {}
"#,
            r#"use d::{S, Tr}
pub fn f<T>() where S<T>: Tr<u8, 3> {}
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "predicate_safe",
            "d",
            erased,
            r#"use d::{W, Tr, Named, Member, Checked}
pub fn f<T>() where W<T, 2>: Checked {}
"#,
            &[],
        ),
        (
            "predicate_substituted",
            "d",
            erased,
            r#"use d::{W, Tr, Named, Member, Checked}
pub fn f<T>() where W<T, 3>: Checked {}
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "member_erased",
            "d",
            erased,
            r#"use d::{W, Tr, Named, Member, Checked}
pub fn f<T>() where W<T, 0>: Member {}
"#,
            &[],
        ),
        (
            "named_disjoint",
            "d",
            erased,
            r#"use d::{W, Named}
pub fn f<T>() where W<T, 0>: Named<u16> {}
"#,
            &[],
        ),
        (
            "named_erased",
            "d",
            erased,
            r#"use d::{W, Tr, Named, Member, Checked}
pub fn f<T>() where W<T, 0>: Named<u8> {}
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "self_erased_safe",
            "d",
            erased,
            r#"use d::{W, Tr, Named, Member, Checked}
pub fn f<T>() where W<(T, u8), 2>: Tr {}
"#,
            &[],
        ),
        (
            "self_erased",
            "d",
            erased,
            r#"use d::{W, Tr, Named, Member, Checked}
pub fn f<T>() where W<(T, u8), 3>: Tr {}
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "s1_where_goal",
            "e",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
impl Tr for W<3> { type Out = u16
 fn go(self) -> usize { 2 } }
"#,
            r#"use e::{W, Tr}
pub fn g<T: Tr>(_ t: T) -> usize { 0 }
pub fn f() -> usize { g(W<3> {}) }
"#,
            &["src/lib.fe:3:21"],
        ),
        (
            "s2_method",
            "e",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
impl Tr for W<3> { type Out = u16
 fn go(self) -> usize { 2 } }
"#,
            r#"use e::{W, Tr}
pub fn f() -> usize { W<3> {}.go() }
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "s3_projection",
            "e",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
impl Tr for W<3> { type Out = u16
 fn go(self) -> usize { 2 } }
"#,
            r#"use e::{W, Tr}
pub fn f(_ x: <W<3> as Tr>::Out) -> usize { 0 }
"#,
            &["src/lib.fe:2:15"],
        ),
        (
            "t5_assumption_goal",
            "e2",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
"#,
            r#"use e2::{W, Tr}
pub fn g<T: Tr>(_ t: T) -> usize { 0 }
pub fn f<const N: usize>(w: W<N>) -> usize where W<N>: Tr { g(w) }
"#,
            &["src/lib.fe:3:50", "src/lib.fe:3:59"],
        ),
        (
            "t6_assumption_method",
            "e2",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
"#,
            r#"use e2::{W, Tr}
pub fn f<const N: usize>(w: W<N>) -> usize where W<N>: Tr { w.go() }
"#,
            &["src/lib.fe:2:50", "src/lib.fe:2:59"],
        ),
        (
            "t7_assumption_projection",
            "e2",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
"#,
            r#"use e2::{W, Tr}
pub fn f<const N: usize>(_ x: <W<N> as Tr>::Out) -> usize where W<N>: Tr { 0 }
"#,
            &["src/lib.fe:2:31", "src/lib.fe:2:65"],
        ),
        (
            "s0_control_no_use",
            "e",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
impl Tr for W<3> { type Out = u16
 fn go(self) -> usize { 2 } }
"#,
            r#"use e::{W, Tr}
pub fn f() -> usize { 0 }
"#,
            &[],
        ),
        (
            "t0_control_no_use",
            "e2",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
"#,
            r#"use e2::{W, Tr}
pub fn f() -> usize { 0 }
"#,
            &[],
        ),
        (
            "p1a_method",
            "d1",
            r#"pub struct W<const N: usize> {}
pub trait Tr { fn go(self) -> usize }
impl Tr for W<{ u::peek() }> { fn go(self) -> usize { 1 } }
impl Tr for W<3> { fn go(self) -> usize { 2 } }
"#,
            r#"use d1::{W, Tr}
pub fn f() -> usize { W<3> {}.go() }
"#,
            &["src/lib.fe:2:21"],
        ),
        (
            "p1b_bound",
            "d1",
            r#"pub struct W<const N: usize> {}
pub trait Tr { fn go(self) -> usize }
impl Tr for W<{ u::peek() }> { fn go(self) -> usize { 1 } }
impl Tr for W<3> { fn go(self) -> usize { 2 } }
"#,
            r#"use d1::{W, Tr}
pub fn g<T: Tr>(_ t: T) -> usize { 0 }
pub fn f() -> usize { g(W<3> {}) }
"#,
            &["src/lib.fe:3:21"],
        ),
        (
            "p1c_selected",
            "d1",
            r#"pub struct W<const N: usize> {}
pub trait Tr { fn go(self) -> usize }
impl Tr for W<{ u::peek() }> { fn go(self) -> usize { 1 } }
impl Tr for W<3> { fn go(self) -> usize { 2 } }
"#,
            r#"use d1::{W, Tr}
pub fn f() -> usize { W<4> {}.go() }
"#,
            &["src/lib.fe:2:21", "src/lib.fe:2:23"],
        ),
        (
            "p2b_nested",
            "d2b",
            r#"pub struct P<const M: usize, const K: usize> {}
pub trait A { fn a(self) -> usize }
pub trait B {}
pub const fn g(m: usize) -> usize { m + u::peek() }
impl<const M: usize> A for P<M, 7> where P<M, 7>: B { fn a(self) -> usize { 1 } }
impl<const M: usize> B for P<M, { g(M) }> {}
"#,
            r#"use d2b::{P, A}
pub fn f() -> usize { P<3, 7> {}.a() }
"#,
            &[],
        ),
        (
            "p3_infer",
            "d3",
            r#"pub struct W<const N: usize> {}
pub trait Tr { fn make() -> Self }
impl Tr for W<{ u::peek() }> { fn make() -> Self { W<4> {} } }
impl Tr for W<3> { fn make() -> Self { W<3> {} } }
pub fn need<T: Tr>() -> T { T::make() }
"#,
            r#"use d3::{W, need}
pub fn takes_w3(_ w: W<3>) -> usize { 0 }
pub fn f() -> usize { let w = need()
 takes_w3(w) }
"#,
            &["src/lib.fe:3:21"],
        ),
        (
            "p3_independent_goals",
            "d3_independent",
            r#"pub struct W<const N: usize> {}
pub trait Tr { fn make() -> Self }
impl Tr for W<{ u::peek() }> { fn make() -> Self { W<4> {} } }
impl Tr for W<3> { fn make() -> Self { W<3> {} } }
pub struct V<const N: usize> {}
pub trait Other { fn go(self) -> usize }
impl Other for V<{ u::peek() }> { fn go(self) -> usize { 4 } }
impl Other for V<3> { fn go(self) -> usize { 3 } }
pub fn need<T: Tr>() -> T {
 let _other = V<3> {}.go()
 T::make()
}
pub fn wrap() -> W<3> { need<W<3>>() }
"#,
            r#"use d3_independent::{need, wrap, W}
pub fn takes_w3(_ w: W<3>) -> usize { 0 }
pub fn f() -> usize { let w = need()
 wrap()
 takes_w3(w) }
"#,
            &["src/lib.fe:3:21", "src/lib.fe:3:31", "src/lib.fe:4:2"],
        ),
        (
            "p3b_infer_unrelated_header",
            "d3b",
            r#"pub struct W<const N: usize> {}
pub struct V<const N: usize> {}
pub trait Tr { fn make() -> Self }
impl Tr for V<{ u::peek() }> { fn make() -> Self { V<4> {} } }
impl Tr for W<3> { fn make() -> Self { W<3> {} } }
pub fn need<T: Tr>() -> T { T::make() }
"#,
            r#"use d3b::{W, need}
pub fn takes_w3(_ w: W<3>) -> usize { 0 }
pub fn f() -> usize { let w = need()
 takes_w3(w) }
"#,
            &[],
        ),
        (
            "p3c_explicit_type",
            "d3b",
            r#"pub struct W<const N: usize> {}
pub struct V<const N: usize> {}
pub trait Tr { fn make() -> Self }
impl Tr for V<{ u::peek() }> { fn make() -> Self { V<4> {} } }
impl Tr for W<3> { fn make() -> Self { W<3> {} } }
pub fn need<T: Tr>() -> T { T::make() }
"#,
            r#"use d3b::{W, need}
pub fn f() -> usize { let w: W<3> = need()
 0 }
"#,
            &[],
        ),
        (
            "p4b_overlap",
            "d4b",
            r#"pub trait Tr<const K: usize> { fn go(self) -> usize }
impl<T> Tr<{ u::peek() }> for T { fn go(self) -> usize { 1 } }
"#,
            r#"use d4b::Tr
pub struct S {}
impl Tr<3> for S { fn go(self) -> usize { 2 } }
"#,
            &["src/lib.fe:3:1"],
        ),
        (
            "p5_overcharge",
            "lanes",
            r#"pub struct Buf<const N: usize> {}
pub struct Wide<const N: usize> {}
pub trait Pack { fn pack(self) -> usize }
impl Pack for Buf<{ 4 * 8 }> where Wide<{ u::peek() }>: Pack { fn pack(self) -> usize { 32 } }
impl Pack for Buf<8> { fn pack(self) -> usize { 8 } }
"#,
            r#"pub fn f() -> usize { lanes::Buf<8> {}.pack() }
"#,
            &["src/lib.fe:1:21"],
        ),
        (
            "p6a_literal_infer",
            "d6",
            r#"pub struct W<const N: usize> {}
pub struct Wide<const N: usize> {}
pub trait Pack {}
pub trait Tr { fn make() -> Self
 fn go(self) -> usize }
impl Tr for W<9> where Wide<{ u::peek() }>: Pack { fn make() -> Self { W<9> {} }
 fn go(self) -> usize { 9 } }
impl Tr for W<3> { fn make() -> Self { W<3> {} }
 fn go(self) -> usize { 3 } }
pub fn need<T: Tr>() -> T { T::make() }
"#,
            r#"use d6::{W, need}
pub fn takes_w3(_ w: W<3>) -> usize { 0 }
pub fn f() -> usize { let w = need()
 takes_w3(w) }
"#,
            &[],
        ),
        (
            "p6b_literal_method",
            "d6",
            r#"pub struct W<const N: usize> {}
pub struct Wide<const N: usize> {}
pub trait Pack {}
pub trait Tr { fn make() -> Self
 fn go(self) -> usize }
impl Tr for W<9> where Wide<{ u::peek() }>: Pack { fn make() -> Self { W<9> {} }
 fn go(self) -> usize { 9 } }
impl Tr for W<3> { fn make() -> Self { W<3> {} }
 fn go(self) -> usize { 3 } }
pub fn need<T: Tr>() -> T { T::make() }
"#,
            r#"use d6::{W, Tr}
pub fn f() -> usize { W<3> {}.go() }
"#,
            &[],
        ),
        (
            "t9_predicate_only",
            "e2",
            r#"pub struct W<const N: usize> {}
pub trait Tr { type Out
 fn go(self) -> usize }
impl<const N: usize> Tr for W<{ N + u::peek() }> { type Out = u8
 fn go(self) -> usize { 1 } }
"#,
            r#"use e2::{W, Tr}
pub fn f<const N: usize>() where W<N>: Tr {}
"#,
            &["src/lib.fe:2:34"],
        ),
        (
            "w1_methods",
            "w1",
            r#"pub struct Q<const N: usize> {}
impl Q<{ u::peek() }> { pub fn q(self) -> usize { 1 } }
pub struct Z {}
"#,
            r#"pub struct S {}
impl S { pub fn go(self) -> usize { 1 } }
pub fn f() -> usize { S {}.go() }
"#,
            &[],
        ),
        (
            "w2_impl_const_map",
            "w2",
            r#"pub struct Q<const N: usize> {}
impl Q<{ u::peek() }> { pub const C: usize = 1 }
pub struct Z {}
"#,
            r#"pub struct S {}
impl S { pub const K: usize = 1 }
pub fn f() -> usize { S::K }
"#,
            &[],
        ),
        (
            "w3_impls_for_trait",
            "w3",
            r#"pub struct Q<const N: usize> {}
pub trait Tr { fn go(self) -> usize }
impl Tr for Q<{ u::peek() }> { fn go(self) -> usize { 1 } }
"#,
            r#"use w3::Tr
pub struct S {}
impl Tr for S { fn go(self) -> usize { 2 } }
pub fn f() -> usize { S {}.go() }
"#,
            &[],
        ),
        (
            "w4_contract",
            "d7",
            r#"pub contract Dep {
    init(_ x: [u8; u::peek()]) {}
}
pub struct Z {}
"#,
            r#"contract Own {
    init() {}
}
pub fn f() -> usize { 1 }
"#,
            &[],
        ),
        (
            "w5_alias_inherent",
            "d8",
            r#"pub struct Q<const N: usize> {}
pub type A = Q<{ u::peek() }>
impl A { pub fn q(self) -> usize { 1 } }
pub struct Z {}
"#,
            r#"pub struct S {}
impl S { pub fn go(self) -> usize { 1 } }
pub fn f() -> usize { S {}.go() }
"#,
            &[],
        ),
        (
            "w6_pin",
            "d9",
            r#"use core::marker::Pinned
pub struct D<const N: usize> {}
pub struct Z {}
impl Pinned for D<{ u::peek() }> { type Space = core::marker::Storage }
"#,
            r#"pub fn f() -> d9::D<3> { d9::D<3> {} }
"#,
            &["src/lib.fe:1:15", "src/lib.fe:1:24"],
        ),
        (
            "w6_pin_other_head",
            "d9",
            r#"use core::marker::Pinned
pub struct D<const N: usize> {}
pub struct Z {}
impl Pinned for D<{ u::peek() }> { type Space = core::marker::Storage }
"#,
            r#"pub fn f() -> d9::Z { d9::Z {} }
"#,
            &[],
        ),
    ];
    let mut failures: Vec<String> = Vec::new();
    for &(name, dep, dep_src, root_src, places) in programs {
        write(
            &format!("{dep}/fe.toml"),
            &format!(
                "[ingot]\nname = \"{dep}\"\nversion = \"0.1.0\"\n[dependencies]\nu = {{ path = \"../u\", allow_unsafe = true }}\n"
            ),
        );
        write(&format!("{dep}/src/lib.fe"), dep_src);
        for granted in [false, true] {
            let app = if granted {
                format!("{name}_granted")
            } else {
                name.to_string()
            };
            let permission = if granted { ", allow_unsafe = true" } else { "" };
            write(
                &format!("{app}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{app}\"\nversion = \"0.1.0\"\n[dependencies]\n{dep} = {{ path = \"../{dep}\"{permission} }}\n"
                ),
            );
            write(&format!("{app}/src/lib.fe"), root_src);
            let (out, rc) =
                run_fe_check_bounded_with_env(&root.join(&app), 90, &[("FE_TRUST_ORACLE", "1")])
                    .unwrap_or_else(|| panic!("{app}: checking did not finish within 90 s"));
            let found = out.matches("error[16-0015]").count();
            let oracle = out.matches("trust-oracle").count();
            let expected = if granted { 0 } else { places.len() };
            let mut actual_places: Vec<_> = out
                .split("error[16-0015]")
                .skip(1)
                .filter_map(|diagnostic| diagnostic.lines().nth(1))
                .filter_map(|line| line.trim_start().strip_prefix("┌─ "))
                .collect();
            actual_places.sort_unstable();
            let expected_places = if granted { &[][..] } else { places };
            let through = match (name, granted) {
                ("boolean_computed_control", false) => Some("d"),
                ("boolean_generic_deny", false) => Some("d"),
                ("unbound_successor", false) => Some("d"),
                ("predicate_deny", false) => Some("d"),
                ("erase_deny", false) => Some("d"),
                ("self_erased", false) => Some("d"),
                ("named_erased", false) => Some("d"),
                ("predicate_substituted", false) => Some("d"),
                ("s1_where_goal", false) => Some("e"),
                ("p1a_method", false) => Some("d1"),
                ("p5_overcharge", false) => Some("lanes"),
                _ => None,
            };
            let has_through = through.is_none_or(|owner| {
                out.contains(&format!(
                    "this implementation in `{owner}` is compared with the requirement here; its header or `where` clause uses unsafe code in `u`"
                ))
            });
            // The direct call also reaches a different requirement in the same
            // callee. Its diagnostic must label V's implementation, even
            // though W's bound uses unsafe code in the same package.
            let has_independent_charge = granted
                || name != "p3_independent_goals"
                || out.split("error[16-0015]").any(|diagnostic| {
                    diagnostic
                        .lines()
                        .nth(1)
                        .is_some_and(|line| line.trim() == "┌─ src/lib.fe:3:31")
                        && diagnostic.contains("impl Other for V<{ u::peek() }>")
                });
            let ordinary_error = name == "p2b_nested";
            let expected_rc = i32::from(expected != 0 || ordinary_error);
            if found != expected
                || oracle != 0
                || actual_places != expected_places
                || !has_through
                || !has_independent_charge
                || rc != expected_rc
                || (ordinary_error && !out.contains("trait bound is not satisfied"))
            {
                failures.push(format!(
                    "{app}: expected {expected} denial(s) at {places:?}, found {found} (rc {rc}), {oracle} oracle line(s):\n{out}"
                ));
            } else {
                println!(
                    "{app}: rc {rc}, {found} denial(s), {oracle} oracle line(s), places {actual_places:?}"
                );
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

/// Bounds written inline, in a where clause, or posed by an alias application
/// charge candidate comparisons at the source that asks for them.
#[test]
fn test_cli_check_charges_written_generic_and_alias_bounds() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(
        root,
        "dep_generic",
        "pub trait Gate<const M: usize> {}
impl<T> Gate<{ u::peek() }> for T {}
",
        true,
    );
    write_package_using_u(
        root,
        "dep_alias",
        "pub struct W<const N: usize> {}
pub trait Gate {}
impl Gate for W<3> {}
impl Gate for W<{ u::peek() }> {}
pub type Needs<T: Gate> = W<3>
",
        true,
    );
    let cases = [
        (
            "generic_inline",
            "dep_generic",
            "use d::Gate
pub fn f<T: Gate<0>>() {}
",
            "src/lib.fe:2:13",
        ),
        (
            "generic_where",
            "dep_generic",
            "use d::Gate
pub fn f<T>() where T: Gate<0> {}
",
            "src/lib.fe:2:21",
        ),
        (
            "generic_repeated",
            "dep_generic",
            "use d::Gate
pub fn f<T: Gate<0>>() where T: Gate<0> {}
",
            "src/lib.fe:2:13",
        ),
        (
            "alias_bound",
            "dep_alias",
            "use d::{Needs, W}
pub type X = Needs<W<3>>
",
            "src/lib.fe:2:14",
        ),
        (
            "alias_parameter_bound",
            "dep_alias",
            "use d::{Needs, W}
pub fn f(_ x: Needs<W<3>>) {}
",
            "src/lib.fe:2:15",
        ),
    ];
    let mut failures = Vec::new();
    for (name, dependency, source, place) in cases {
        for granted in [false, true] {
            let name = if granted {
                format!("{name}_granted")
            } else {
                name.to_owned()
            };
            let package = root.join(&name);
            let grant = if granted { ", allow_unsafe = true" } else { "" };
            fs::create_dir_all(package.join("src")).expect("package dir");
            fs::write(
                package.join("fe.toml"),
                format!(
                    "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\nd = {{ path = \"../{dependency}\"{grant} }}\n"
                ),
            )
            .expect("package manifest");
            fs::write(package.join("src/lib.fe"), source).expect("package source");
            let (out, rc) =
                run_fe_check_bounded_with_env(&package, 90, &[("FE_TRUST_ORACLE", "1")])
                    .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
            let expected = usize::from(!granted);
            let exact_site = out
                .split_once("error[16-0015]")
                .and_then(|(_, diagnostic)| diagnostic.lines().nth(1))
                .and_then(|line| line.trim_start().strip_prefix("┌─ "))
                == Some(place);
            if rc != expected as i32
                || out.matches("error[16-0015]").count() != expected
                || out.matches("error[").count() != expected
                || out.contains("trust-oracle:")
                || (!granted
                    && (!exact_site || !out.contains("this implementation in `d` is compared")))
            {
                failures.push(format!(
                    "{name}: expected {expected} denial(s) at {place} (rc {rc}):\n{out}"
                ));
            } else if granted {
                println!("{name}: accepted, oracle silent");
            } else {
                println!("{name}: one denial at {place}, oracle silent");
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

/// A package `sl` whose `sel` calls `u::peek()` only in the arm that a `true`
/// argument takes, with `u` as its dependency.
fn write_selecting_package(root: &Path) {
    let write = |rel: &str, contents: &str| {
        let path = root.join(rel);
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(path, contents).expect("write file");
    };
    write(
        "sl/fe.toml",
        "[ingot]\nname = \"sl\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write(
        "sl/src/lib.fe",
        "pub const fn sel(_ b: bool) -> usize { if b { u::peek() } else { 3 } }\n",
    );
}

/// Inside a generic expression the compiler computes the closed call
/// `sl::sel(false)` with the arm it does not take, so `u::peek()` runs while the
/// package is checked, and is refused. The closed form of the same call
/// (`[u8; sl::sel(false)]`) and a package that only depends on `sl` run
/// nothing and are accepted. This is a known refusal of code the compiler ran,
/// not a promise that a branch not taken is never judged.
#[test]
fn test_cli_check_refuses_an_arm_that_the_compiler_computes_inside_a_generic_expression() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_selecting_package(root);
    let write = |rel: &str, contents: &str| {
        let path = root.join(rel);
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(path, contents).expect("write file");
    };
    for (name, lib, refused) in [
        (
            "untaken_in_generic",
            "pub fn h<const N: usize>() -> usize { let a: [u8; N + sl::sel(false)] = [0; N + 3]\n a.len() }\n",
            true,
        ),
        (
            "untaken_closed",
            "pub fn h() -> usize { let a: [u8; sl::sel(false)] = [0; 3]\n a.len() }\n",
            false,
        ),
        ("only_depends", "pub fn g() -> usize { 0 }\n", false),
    ] {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            // `sl` is trusted by the checked package; `u` is not, unless granted.
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            write(
                &format!("{dir}/fe.toml"),
                &format!(
                    "[ingot]\nname = \"{dir}\"\nversion = \"0.1.0\"\n[dependencies]\nsl = {{ path = \"../sl\", allow_unsafe = true }}\nu = {{ path = \"../u\"{allow} }}\n"
                ),
            );
            write(&format!("{dir}/src/lib.fe"), lib);
            let (out, rc) = run_fe_check_bounded(&root.join(&dir), 90)
                .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            if refused && !granted {
                assert_ne!(rc, 0, "{dir}: expected one denial naming `u`:\n{out}");
                assert_eq!(
                    out.matches("error[16-0015]").count(),
                    1,
                    "{dir}: expected exactly one denial:\n{out}"
                );
                assert!(
                    out.contains("`u`"),
                    "{dir}: expected a denial naming `u`:\n{out}"
                );
            } else {
                assert_eq!(rc, 0, "{dir}: expected acceptance:\n{out}");
            }
        }
    }
}

/// A failed evaluation is judged like any other, and its ordinary error is
/// reported with and without the permission.
#[test]
fn test_cli_check_reports_the_ordinary_error_of_a_failed_evaluation_with_and_without_the_permission()
 {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    for granted in [false, true] {
        let name = if granted { "failed_yes" } else { "failed" };
        write_package_using_u(
            root,
            name,
            "const fn bad() -> usize { let a: usize = u::peek()\n let z: usize = 0\n a / z }\npub fn h<const N: usize>() -> usize { let a: [u8; N + bad()] = [0; N + 4]\n a.len() }\n",
            granted,
        );
        let (out, rc) = run_fe_check_bounded(&root.join(name), 90)
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
        assert_ne!(rc, 0, "{name}: expected an error:\n{out}");
        assert!(
            out.contains("error[8-0000]: type mismatch"),
            "{name}: expected the ordinary error:\n{out}"
        );
    }
}

/// A body that extraction inlines into a term runs in no machine, so what
/// entering it records (the constants its typing and its written types
/// evaluate, the implementations it selects) is carried by extraction. Each
/// function of the library `m3` is a pure `const fn` whose typing or selection
/// runs `u::peek()` (the constant `Hd<{ u::peek() }>`, a header that runs
/// `u`); it is read in a constant and in a type. Each is refused without the
/// permission and accepted with it.
#[test]
fn test_cli_check_judges_what_an_inlined_body_records_when_it_is_entered() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    let write = |rel: &str, contents: &str| {
        let path = root.join(rel);
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(path, contents).expect("write file");
    };
    write(
        "m3/fe.toml",
        "[ingot]\nname = \"m3\"\nversion = \"0.1.0\"\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write(
        "m3/src/lib.fe",
        "pub const fn k1() -> usize {\n    let _a: [u8; u::peek()] = [0; 4]\n    7\n}\npub const fn k2() -> usize { k2_inner<{ u::peek() }>() }\nconst fn k2_inner<const N: usize>() -> usize { 7 }\npub struct Hd<const N: usize> {}\npub trait Tw { const V: usize }\nimpl Tw for Hd<{ u::peek() }> { const V: usize = 7 }\npub const fn k3() -> usize { <Hd<4> as Tw>::V }\npub const fn k4() -> usize { let _b: Hd<{ u::peek() }> = Hd {}\n 7 }\n",
    );
    let mut failures: Vec<String> = Vec::new();
    for k in ["k1", "k2", "k3", "k4"] {
        for (shape, lib) in [
            (
                "const",
                format!("const X: usize = m3::{k}()\npub fn f() -> usize {{ X }}\n"),
            ),
            (
                "ty",
                format!("pub fn f() -> [u8; m3::{k}()] {{ [0; 7] }}\n"),
            ),
        ] {
            for granted in [false, true] {
                let name = format!("{k}_{shape}{}", if granted { "_yes" } else { "" });
                let allow = if granted { ", allow_unsafe = true" } else { "" };
                write(
                    &format!("{name}/fe.toml"),
                    &format!(
                        "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\nm3 = {{ path = \"../m3\"{allow} }}\nu = {{ path = \"../u\"{allow} }}\n"
                    ),
                );
                write(&format!("{name}/src/lib.fe"), &lib);
                let (out, rc) = run_fe_check_bounded(&root.join(&name), 90)
                    .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
                let refused = rc != 0 && out.contains("error[16-0015]");
                if refused == granted {
                    failures.push(format!("{name}: (rc {rc}) refused = {refused}:\n{out}"));
                }
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

/// A closed call of an ungranted package's unsafe code, put inside a generic
/// expression or type at each place where the compiler evaluates constants while it
/// lowers, checks or normalizes types and bodies. The outcome of each program is
/// recorded as observed: how many denials without the permission (a constant
/// that the package writes is judged where it is written, so a generic type that
/// nothing evaluates is refused too), the same program accepted with the
/// permission, and the oracle silent about packages that no check judged.
#[test]
fn test_cli_check_judges_a_closed_unsafe_call_at_each_place_that_evaluates_constants() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    // (name, source, denials without the permission)
    let programs: &[(&str, &str, usize)] = &[
        (
            "b1_alias_used",
            "pub struct W<const N: usize> {}
pub type A<const N: usize> = W<{ N + u::peek() }>
pub fn f<const N: usize>(_ x: A<N>) {}
",
            1,
        ),
        (
            "b1_arg_in_field",
            "pub struct W<const N: usize> {}
pub struct H<const N: usize> { pub w: W<{ N + u::peek() }> }
",
            1,
        ),
        (
            "b1_arg_in_impl_header",
            "pub struct W<const N: usize> {}
pub trait Tr {}
impl<const N: usize> Tr for W<{ N + u::peek() }> {}
",
            1,
        ),
        (
            "b1_arg_in_let",
            "pub struct W<const N: usize> {}
pub fn f<const N: usize>() { let _y: W<{ N + u::peek() }> = W {} }
",
            1,
        ),
        (
            "b1_arg_in_sig",
            "pub struct W<const N: usize> {}
pub fn f<const N: usize>(_ x: W<{ N + u::peek() }>) {}
",
            1,
        ),
        (
            "b1_closed_arg_in_sig",
            "pub struct W<const N: usize> {}
pub fn f(_ x: W<{ u::peek() }>) {}
",
            1,
        ),
        (
            "b2_const_in_field",
            "const X: usize = u::peek()
pub struct B<const N: usize> { pub d: [u8; N + X] }
",
            2,
        ),
        (
            "b2_const_in_type",
            "const X: usize = u::peek()
pub fn f<const N: usize>() -> usize { let a: [u8; N + X] = [0; N + 4]
 a.len() }
",
            2,
        ),
        (
            "b2_const_read_in_generic",
            "const X: usize = u::peek()
pub fn f<const N: usize>() -> usize { N + X }
",
            1,
        ),
        (
            "b3_assoc_in_field",
            "pub trait Tr { const C: usize }
pub struct S {}
impl Tr for S { const C: usize = u::peek() }
pub struct B<const N: usize> { pub d: [u8; N + <S as Tr>::C] }
",
            2,
        ),
        (
            "b3_assoc_in_type",
            "pub trait Tr { const C: usize }
pub struct S {}
impl Tr for S { const C: usize = u::peek() }
pub fn h<const N: usize>() -> usize { let a: [u8; N + <S as Tr>::C] = [0; N + 4]
 a.len() }
",
            2,
        ),
        (
            "b3_inherent_in_type",
            "pub struct S {}
impl S { pub const C: usize = u::peek() }
pub fn h<const N: usize>() -> usize { let a: [u8; N + S::C] = [0; N + 4]
 a.len() }
",
            2,
        ),
        (
            "b4_wf_field_where",
            "pub struct W<const N: usize> {}
pub trait Tr {}
impl<const N: usize> Tr for W<N> {}
pub struct H<const N: usize> where W<{ N + u::peek() }>: Tr { pub x: u8 }
",
            1,
        ),
        (
            "b4_wf_where",
            "pub struct W<const N: usize> {}
pub trait Tr {}
impl<const N: usize> Tr for W<N> {}
pub fn f<const N: usize>() where W<{ N + u::peek() }>: Tr {}
",
            1,
        ),
        (
            "b4_two_written_predicates",
            "pub struct W<const N: usize> {}
pub struct V<const N: usize> {}
pub trait Tr {}
impl<const N: usize> Tr for W<N> {}
impl<const N: usize> Tr for V<N> {}
pub struct H<const N: usize>
where
    W<{ N + u::peek() }>: Tr,
    V<{ N + u::peek() }>: Tr
{ pub x: u8 }
",
            2,
        ),
        (
            "b5_concrete_field",
            "pub struct C { pub d: [u8; u::peek()] }
pub fn f(_ c: C) {}
",
            1,
        ),
        (
            "b5_concrete_layout",
            "pub fn f() -> usize { let a: [u8; u::peek()] = [0; 4]
 a.len() }
",
            1,
        ),
        (
            "b6_callee_arg",
            "pub const fn k<const M: usize>() -> usize { M }
pub fn g<const N: usize>() -> usize { k<{ N + u::peek() }>() }
",
            1,
        ),
        (
            "b6_callee_closed",
            "pub const fn k<const M: usize>() -> usize { M }
pub fn g() -> usize { k<{ u::peek() }>() }
",
            1,
        ),
        (
            "b7_repack",
            "pub fn r<const N: usize>(a: [u8; N + u::peek()]) -> [u8; N + 4] { a }
",
            1,
        ),
        (
            "b7_repack_let",
            "pub fn r<const N: usize>() -> usize { let a: [u8; N + u::peek()] = [0; N + 4]
 let b: [u8; N + 4] = a
 b.len() }
",
            1,
        ),
    ];
    let mut failures: Vec<String> = Vec::new();
    for (name, lib, denials) in programs {
        for granted in [false, true] {
            let dir = if granted {
                format!("{name}_yes")
            } else {
                name.to_string()
            };
            write_package_using_u(root, &dir, lib, granted);
            let (out, rc) =
                run_fe_check_bounded_with_env(&root.join(&dir), 90, &[("FE_TRUST_ORACLE", "1")])
                    .unwrap_or_else(|| panic!("{dir}: checking did not finish within 90 s"));
            let found = out.matches("error[16-0015]").count();
            let unjudged = out.matches("trust-oracle: evidence names").count();
            let expected = if granted { 0 } else { *denials };
            // Where a constant that nothing evaluates is refused, the place is the
            // text that writes it.
            let places: &[&str] = match *name {
                "b1_alias_used" => &["src/lib.fe:2:1"],
                "b1_arg_in_field" => &["src/lib.fe:2:39"],
                "b1_arg_in_impl_header" => &["src/lib.fe:3:1"],
                "b1_arg_in_sig" => &["src/lib.fe:2:31"],
                "b4_wf_field_where" => &["src/lib.fe:4:36"],
                "b4_wf_where" => &["src/lib.fe:4:34"],
                "b4_two_written_predicates" => &["src/lib.fe:8:5", "src/lib.fe:9:5"],
                _ => &[],
            };
            if !granted {
                for &place in places {
                    if !out.lines().any(|line| line.ends_with(place)) {
                        failures.push(format!("{dir}: expected the denial at {place}:\n{out}"));
                    }
                }
                if name.starts_with("b4_") && out.contains("is compared with the requirement here")
                {
                    failures.push(format!(
                        "{dir}: the const is written in the predicate:\n{out}"
                    ));
                }
            }
            if found != expected || (rc == 0) != (expected == 0) || unjudged != 0 {
                failures.push(format!(
                    "{dir}: expected {expected} denial(s), found {found} (rc {rc}), the oracle named {unjudged} unjudged package(s):\n{out}"
                ));
            }
        }
    }
    write_package_using_u(
        root,
        "candidate",
        "pub struct W<T, const N: usize> {}
pub struct P<const N: usize> {}
pub trait Tr<T> {}
pub trait WithSibling<T, U> {}
const fn dependent(_ n: usize) -> usize {
    if n == 3 { u::peek() } else { 0 }
}
impl<T, const N: usize> Tr<P<{ dependent(N) }>> for W<T, N> {}
impl<T, const N: usize> WithSibling<P<{ dependent(N) }>, P<{ u::peek() }>> for W<T, N> {}
",
        true,
    );
    for (name, predicate, allow, expected) in [
        ("candidate_denied", "W<T, 3>: Tr<P<4>>", "", 1),
        (
            "candidate_granted",
            "W<T, 3>: Tr<P<4>>",
            ", allow_unsafe = true",
            0,
        ),
        ("candidate_safe", "W<T, 2>: Tr<P<0>>", "", 0),
        (
            "candidate_sibling",
            "W<T, 2>: WithSibling<P<0>, P<4>>",
            "",
            1,
        ),
    ] {
        let package = root.join(name);
        fs::create_dir_all(package.join("src")).expect("create candidate control");
        fs::write(
            package.join("fe.toml"),
            format!(
                "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\ncandidate = {{ path = \"../candidate\"{allow} }}\n"
            ),
        )
        .expect("write candidate control manifest");
        fs::write(
            package.join("src/lib.fe"),
            format!(
                "use candidate::{{P, Tr, W, WithSibling}}\npub fn f<T>() where {predicate} {{}}\n"
            ),
        )
        .expect("write candidate control source");
        let (out, rc) = run_fe_check_bounded_with_env(&package, 90, &[("FE_TRUST_ORACLE", "1")])
            .unwrap_or_else(|| panic!("{name}: checking did not finish within 90 s"));
        if out.matches("error[16-0015]").count() != expected
            || (rc == 0) != (expected == 0)
            || out.contains("trust-oracle:")
            || (expected == 1
                && (!out.lines().any(|line| line.ends_with("src/lib.fe:2:21"))
                    || !out.contains("this implementation in `candidate` is compared")))
        {
            failures.push(format!(
                "{name}: expected {expected} candidate denial(s):\n{out}"
            ));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

/// Binding depth is limited by growth of the terms, independent of how many
/// implementations a requirement reaches.
#[test]
fn test_cli_trust_candidate_charge_bounds_structural_growth() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(
        root,
        "d",
        "pub struct Wrap<T> {}
pub struct End<T, const N: usize> {}
pub struct Key<T, const N: usize> {}
pub trait A {}
pub trait B<const M: usize> {}
impl<T> A for Wrap<T> where T: A {}
impl<T, const N: usize> A for End<T, N> where Key<T, N>: B<0> {}
impl<T> B<0> for Key<T, 3> {}
impl<T> B<{ u::peek() - 4 }> for Key<T, 9> {}
pub trait TypeGrowth {}
impl<T> TypeGrowth for Wrap<T> where Wrap<Wrap<T>>: TypeGrowth {}
pub trait ConstGrowth {}
impl<T, const N: usize> ConstGrowth for Key<T, N> where Key<T, { N + 1 }>: ConstGrowth {}
",
        true,
    );
    let wrapped = |count: usize, n| {
        let mut ty = format!("End<T, {n}>");
        for _ in 0..count {
            ty = format!("Wrap<{ty}>");
        }
        format!("{ty}: A")
    };
    let cases = [
        ("boundary6", wrapped(6, 3), false, 0),
        ("boundary7", wrapped(7, 3), false, 0),
        ("boundary7_grant", wrapped(7, 3), true, 0),
        ("genuine", wrapped(6, 9), false, 1),
        ("genuine_grant", wrapped(6, 9), true, 0),
        ("growth_types", "Wrap<T>: TypeGrowth".to_owned(), false, 0),
        (
            "growth_consts",
            "Key<T, 0>: ConstGrowth".to_owned(),
            false,
            0,
        ),
    ];
    let mut failures = Vec::new();
    for (name, predicate, granted, expected) in cases {
        let package = root.join(name);
        let allow = if granted { ", allow_unsafe = true" } else { "" };
        fs::create_dir_all(package.join("src")).expect("create growth control");
        fs::write(
            package.join("fe.toml"),
            format!(
                "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n[dependencies]\nd = {{ path = \"../d\"{allow} }}\n"
            ),
        )
        .expect("write growth control manifest");
        fs::write(
            package.join("src/lib.fe"),
            format!(
                "use d::{{A, ConstGrowth, End, Key, TypeGrowth, Wrap}}\npub fn probe<T>() where {predicate} {{}}\n"
            ),
        )
        .expect("write growth control source");
        let Some((out, rc)) =
            run_fe_check_bounded_with_env(&package, 90, &[("FE_TRUST_ORACLE", "1")])
        else {
            failures.push(format!("{name}: checking did not finish within 90 s"));
            continue;
        };
        if out.matches("error[").count() != expected
            || (rc == 0) != (expected == 0)
            || out.contains("trust-oracle:")
            || (expected == 1
                && (!out.contains("error[16-0015]")
                    || !out.lines().any(|line| line.ends_with("src/lib.fe:2:25"))
                    || !out.contains("this implementation in `d` is compared")))
        {
            failures.push(format!("{name}: expected {expected} denial(s):\n{out}"));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

#[test]
fn test_cli_trust_method_lookup_uses_the_inferred_receiver_and_requested_name() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(
        root,
        "d",
        "pub struct W<const N: usize> {}
pub trait Safe {
    fn go(self) -> usize
    fn clean(self) -> usize
}
impl Safe for W<3> {
    fn go(self) -> usize { 3 }
    fn clean(self) -> usize { 3 }
}
pub trait Noise { fn go(self) -> bool }
impl Noise for W<{ u::peek() }> { fn go(self) -> bool { true } }
impl W<3> {
    pub fn read(self) -> usize { 3 }
    pub fn plain(self) -> usize { 3 }
}
impl W<{ u::peek() }> { pub fn read(self) -> bool { true } }
pub trait Other { fn clean(self) -> bool }
impl Other for W<3> { fn clean(self) -> bool { true } }
pub fn make<const N: usize>() -> W<N> { W<N> {} }
pub struct Pair<const M: usize, const N: usize> {}
pub trait Pick {
    fn pick(self) -> usize
    fn keyed(self) -> usize
    fn separate(self) -> usize
}
impl Pick for Pair<3, 7> {
    fn pick(self) -> usize { 3 }
    fn keyed(self) -> usize { 7 }
    fn separate(self) -> usize { 7 }
}
impl Pair<3> {
    pub fn keyed(self: Pair<3, { u::peek() }>) -> usize { 4 }
}
pub trait Pack {}
impl Pack for W<4> {}
impl Pair<3> where W<{ u::peek() }>: Pack {
    pub fn pick(self: Pair<3, 9>) -> usize { 9 }
}
",
        true,
    );

    let mut failures = Vec::new();
    for (name, imports, call, charged) in [
        ("trait_other", "W, Safe, Noise", "W<3> {}.clean()", false),
        ("trait_same", "W, Safe, Noise", "W<3> {}.go()", true),
        ("inherent_other", "W", "W<3> {}.plain()", false),
        ("inherent_same", "W", "W<3> {}.read()", true),
        ("hidden_same", "W, Safe", "W<3> {}.go()", true),
        (
            "explicit_other",
            "Pair, Pick",
            "Pair<3, 7> {}.pick()",
            false,
        ),
        ("explicit_same", "Pair, Pick", "Pair<3, 9> {}.pick()", true),
        ("key_selected", "Pair, Pick", "Pair<3, 4> {}.keyed()", true),
        ("key_rejected", "Pair, Pick", "Pair<3, 7> {}.keyed()", true),
        ("key_other", "Pair, Pick", "Pair<3, 7> {}.separate()", false),
        (
            "inferred",
            "W, Safe, make",
            "let w: W<3> = make()\n    w.go()",
            true,
        ),
    ] {
        for grant in [false, true] {
            let case = if grant {
                format!("{name}_grant")
            } else {
                name.to_owned()
            };
            let package = root.join(&case);
            let allow = if grant { ", allow_unsafe = true" } else { "" };
            fs::create_dir_all(package.join("src")).expect("create method control");
            fs::write(
                package.join("fe.toml"),
                format!(
                    "[ingot]\nname = \"{case}\"\nversion = \"0.1.0\"\n[dependencies]\nd = {{ path = \"../d\"{allow} }}\n"
                ),
            )
            .expect("write method control manifest");
            fs::write(
                package.join("src/lib.fe"),
                format!("use d::{{{imports}}}\npub fn f() -> usize {{ {call} }}\n"),
            )
            .expect("write method control source");
            let Some((out, rc)) =
                run_fe_check_bounded_with_env(&package, 90, &[("FE_TRUST_ORACLE", "1")])
            else {
                failures.push(format!("{case}: check timed out"));
                continue;
            };
            let denied = charged && !grant;
            // A selected declaration also carries its existing call-site
            // denial. Only the method lookup belongs to the enclosing body.
            let selected = denied && matches!(name, "explicit_same" | "key_selected");
            let expected = usize::from(denied) + usize::from(selected);
            let mut diagnostics = out.split("error[16-0015]: ").skip(1);
            let body = diagnostics.clone().any(|diag| {
                diag.starts_with("body reaches unsafe code in `u`")
                    && diag.lines().any(|line| line.ends_with("src/lib.fe:2:21"))
                    && diag.contains("this implementation in `d` is compared")
            });
            let call_site = diagnostics.any(|diag| {
                diag.starts_with("call reaches unsafe code in `u`")
                    && diag.lines().any(|line| line.ends_with("src/lib.fe:2:23"))
            });
            if out.matches("error[").count() != expected
                || rc != i32::from(denied)
                || out.contains("trust-oracle:")
                || body != denied
                || call_site != selected
            {
                failures.push(format!("{case}: expected denial = {denied}\n{out}"));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

#[test]
fn test_cli_trust_assoc_const_candidate_requirements() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    let receiver = "pub struct W<const N: usize> {}\n";
    let selected_trait = "pub trait Select { const C: usize }
impl Select for W<3> { const C: usize = 3 }
";
    for (name, declarations) in [
        (
            "inherent_wrong",
            "impl W<3> { pub const C: usize = 3 }
impl W<{ u::peek() }> { pub const OTHER: usize = 4 }
"
            .to_owned(),
        ),
        (
            "inherent_same",
            "impl W<3> { pub const C: usize = 3 }
impl W<{ u::peek() }> { pub const C: usize = 4 }
"
            .to_owned(),
        ),
        (
            "trait_same",
            format!(
                "{selected_trait}impl Select for W<{{ u::peek() }}> {{ const C: usize = 4 }}\n"
            ),
        ),
        (
            "trait_other_name",
            format!(
                "{selected_trait}pub trait Other {{ const OTHER: usize }}\nimpl Other for W<{{ u::peek() }}> {{ const OTHER: usize = 4 }}\n"
            ),
        ),
        (
            "trait_other_same",
            format!(
                "{selected_trait}pub trait Other {{ const C: usize }}\nimpl Other for W<{{ u::peek() }}> {{ const C: usize = 4 }}\n"
            ),
        ),
        (
            "fallback",
            format!("{selected_trait}impl W<{{ u::peek() }}> {{ pub const C: usize = 4 }}\n"),
        ),
        (
            "visibility",
            "pub trait Visible { const C: bool }
pub trait Hidden { const C: usize }
const fn four() -> usize { 4 }
impl Visible for W<{ four() }> { const C: bool = true }
impl Hidden for W<3> { const C: usize = 3 }
"
            .to_owned(),
        ),
    ] {
        write_package_using_u(root, name, &format!("{receiver}{declarations}"), true);
    }

    let mut failures = Vec::new();
    for (dep, lookup, refused) in [
        ("inherent_wrong", "W<3>::C", false),
        ("inherent_same", "W<3>::C", true),
        ("trait_same", "<W<3> as Select>::C", true),
        ("trait_same", "W<3>::C", true),
        ("trait_other_name", "W<3>::C", false),
        ("trait_other_same", "W<3>::C", true),
        ("trait_other_same", "<W<3> as Select>::C", false),
        ("fallback", "W<3>::C", true),
        ("fallback", "<W<3> as Select>::C", false),
        ("visibility", "W<3>::C", false),
    ] {
        let imports = match dep {
            "visibility" => "use d::{W, Visible}",
            dep if dep.starts_with("inherent") => "use d::W",
            _ => "use d::{W, Select}",
        };
        for granted in [false, true] {
            if granted && !refused {
                continue;
            }
            let package = tempfile::tempdir_in(root).expect("create associated const probe");
            let dir = package.path();
            let allow = if granted { ", allow_unsafe = true" } else { "" };
            fs::create_dir_all(dir.join("src")).expect("create source directory");
            fs::write(
                dir.join("fe.toml"),
                format!(
                    "[ingot]\nname = \"probe\"\nversion = \"0.1.0\"\n[dependencies]\nd = {{ path = \"../{dep}\"{allow} }}\n"
                ),
            )
            .expect("write associated const probe manifest");
            fs::write(
                dir.join("src/lib.fe"),
                format!("{imports}\npub fn f() -> usize {{ {lookup} }}\n"),
            )
            .expect("write associated const probe source");
            let Some((out, rc)) =
                run_fe_check_bounded_with_env(dir, 90, &[("FE_TRUST_ORACLE", "1")])
            else {
                failures.push(format!(
                    "{dep} {lookup}: checking did not finish within 90 s"
                ));
                continue;
            };
            let expected = usize::from(refused && !granted);
            if out.matches("error[").count() != expected
                || (rc == 0) != (expected == 0)
                || out.contains("trust-oracle:")
                || (expected == 1
                    && (!out.contains("error[16-0015]")
                        || !out.lines().any(|line| line.ends_with("src/lib.fe:2:21"))
                        || !out.contains("this implementation in `d` is compared")))
            {
                failures.push(format!(
                    "{dep} {lookup}, granted={granted}: expected {expected} denial(s):\n{out}"
                ));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

#[test]
fn test_cli_trust_trait_const_pattern_candidate_requirements() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    let selected = "pub struct W<const N: usize> {}
pub trait Select { const C: usize }
impl Select for W<3> { const C: usize = 3 }
";
    write_package_using_u(root, "matching", selected, true);
    write_package_using_u(
        root,
        "compared",
        &format!("{selected}impl Select for W<{{ u::peek() }}> {{ const C: usize = 4 }}\n"),
        true,
    );

    let mut failures = Vec::new();
    for pattern in ["<W<3> as Select>::C", "W<3>::C"] {
        for (dependency, allow, denials) in [
            ("matching", "", 0),
            ("compared", "", 1),
            ("compared", ", allow_unsafe = true", 0),
        ] {
            let package = tempfile::tempdir_in(root).expect("create constant pattern probe");
            let dir = package.path();
            fs::create_dir(dir.join("src")).expect("create source directory");
            fs::write(
                dir.join("fe.toml"),
                format!(
                    "[ingot]\nname = \"probe\"\nversion = \"0.1.0\"\n[dependencies]\nd = {{ path = \"../{dependency}\"{allow} }}\n"
                ),
            )
            .expect("write constant pattern probe manifest");
            fs::write(
                dir.join("src/lib.fe"),
                format!(
                    "use d::{{W, Select}}\npub fn f(value: usize) -> usize {{\n    match value {{\n        {pattern} => 1\n        _ => 0\n    }}\n}}\n"
                ),
            )
            .expect("write constant pattern probe source");
            let Some((out, rc)) =
                run_fe_check_bounded_with_env(dir, 90, &[("FE_TRUST_ORACLE", "1")])
            else {
                failures.push(format!("{pattern}, {dependency}{allow}: check timed out"));
                continue;
            };
            if rc != i32::from(denials != 0)
                || out.matches("error[").count() != denials
                || out.contains("trust-oracle:")
                || (denials != 0
                    && (!out.contains("error[16-0015]")
                        || !out.lines().any(|line| line.ends_with("src/lib.fe:2:33"))
                        || !out.contains("this implementation in `d` is compared")))
            {
                failures.push(format!(
                    "{pattern}, {dependency}{allow}: expected {denials} denials:\n{out}"
                ));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

#[test]
fn test_cli_inherent_constant_overlap_uses_only_the_written_target() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(
        root,
        "d",
        "pub struct Foreign<const N: usize> {}
impl Foreign<{ u::peek() }> {
    pub const C: usize = 4
    pub fn explicit(self: Self) -> usize { 4 }
}
",
        true,
    );
    let first = "pub struct W<const N: usize> {}\nimpl W<3> { pub const C: usize = 3 }\n";
    let second = |target: &str| format!("{first}impl W<{target}> {{ pub const C: usize = 4 }}\n");
    // A chain beyond the syntax index's depth remains eligible.
    let alias = |n: usize| {
        let mut src = format!("pub struct W<const N: usize> {{}}\npub type A0 = W<{n}>\n");
        for i in 1..=9 {
            src.push_str(&format!("pub type A{i} = A{}\n", i - 1));
        }
        src.push_str("impl A9 { pub const C: usize = 1 }\nimpl W<3> { pub const C: usize = 2 }\n");
        src
    };
    let mut failures = Vec::new();
    for (name, source, dep, grant, conflict) in [
        ("unrelated", first.to_owned(), "d", false, None),
        ("unrelated_grant", first.to_owned(), "d", true, None),
        (
            "different",
            first.replace("const C", "const D"),
            "d",
            false,
            None,
        ),
        ("literal_disjoint", second("4"), "", false, None),
        ("true_overlap", second("3"), "", false, Some("3:23")),
        (
            "generic_overlap",
            format!("{first}impl<const N: usize> W<N> {{ pub const C: usize = 4 }}\n"),
            "",
            false,
            Some("3:39"),
        ),
        (
            "computed_overlap",
            second("{ u::peek() }").replace("W<3>", "W<4>"),
            "u",
            true,
            Some("3:35"),
        ),
        ("alias_overlap", alias(3), "", false, Some("13:23")),
        ("alias_disjoint", alias(4), "", false, None),
    ] {
        let package = root.join(name);
        let mut manifest = format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n");
        if !dep.is_empty() {
            let permission = if grant { ", allow_unsafe = true" } else { "" };
            manifest.push_str(&format!(
                "[dependencies]\n{dep} = {{ path = \"../{dep}\"{permission} }}\n"
            ));
        }
        fs::create_dir_all(package.join("src")).expect("create overlap case");
        fs::write(package.join("fe.toml"), manifest).expect("write overlap manifest");
        fs::write(package.join("src/lib.fe"), source).expect("write overlap source");
        let Some((out, rc)) =
            run_fe_check_bounded_with_env(&package, 90, &[("FE_TRUST_ORACLE", "1")])
        else {
            failures.push(format!("{name}: check timed out"));
            continue;
        };
        if rc != i32::from(conflict.is_some())
            || out.matches("error[").count() != usize::from(conflict.is_some())
            || out.contains("trust-oracle:")
            || conflict.is_some_and(|at| {
                !out.contains("error[6-0019]")
                    || !out
                        .lines()
                        .any(|line| line.ends_with(&format!("src/lib.fe:{at}")))
                    || !out.contains("previous definition here")
            })
        {
            failures.push(format!("{name}: expected conflict at {conflict:?}\n{out}"));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n---\n"));
}

/// A closed predicate is evaluated when checking the declaration and when
/// judging what was written. Both evaluations point at the same predicate.
#[test]
fn test_cli_check_reports_a_closed_const_predicate_once_where_written() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(
        root,
        "helper",
        "pub const fn test(_ n: usize) -> bool {
    if n == 3 { u::peek() == 4 } else { true }
}
",
        true,
    );
    for (name, params, place) in [
        ("closed", "", "src/lib.fe:1:18"),
        ("generic", "<T>", "src/lib.fe:1:21"),
    ] {
        for n in [3, 2] {
            for grant in [false, true] {
                let case = format!("{name}_{n}_{grant}");
                let package = root.join(&case);
                let permission = if grant { ", allow_unsafe = true" } else { "" };
                fs::create_dir_all(package.join("src")).expect("create predicate case");
                fs::write(
                    package.join("fe.toml"),
                    format!(
                        "[ingot]\nname = \"{case}\"\nversion = \"0.1.0\"\n[dependencies]\nhelper = {{ path = \"../helper\"{permission} }}\n"
                    ),
                ).expect("write predicate manifest");
                fs::write(
                    package.join("src/lib.fe"),
                    format!("pub fn f{params}() where {{ helper::test({n}) }} {{}}\n"),
                )
                .expect("write predicate source");
                let (out, rc) =
                    run_fe_check_bounded_with_env(&package, 90, &[("FE_TRUST_ORACLE", "1")])
                        .unwrap_or_else(|| panic!("{case}: check timed out"));
                let denied = n == 3 && !grant;
                assert_eq!(rc, i32::from(denied), "{case}: {out}");
                assert_eq!(
                    out.matches("error[").count(),
                    usize::from(denied),
                    "{case}: {out}"
                );
                assert!(!out.contains("trust-oracle:"), "{case}: {out}");
                if denied {
                    assert!(
                        out.contains("error[16-0015]: call reaches unsafe code in `u`"),
                        "{case}: {out}"
                    );
                    let primary = out.lines().find(|line| line.contains("src/lib.fe:"));
                    assert!(
                        primary.is_some_and(|line| line.ends_with(place)),
                        "{case}: {out}"
                    );
                    assert!(
                        !out.contains("is compared with the requirement here"),
                        "{case}: {out}"
                    );
                }
            }
        }
    }
}

/// A use that fills an omitted trait argument reads the dependency's default.
/// Its written site survives trait-instance interning and failed completion.
#[test]
fn test_cli_check_judges_applied_trait_defaults_at_each_written_reference() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(
        root,
        "helper",
        "pub const fn value() -> usize { u::peek() }
pub trait Fixed<const N: usize = { u::peek() }> {}
pub trait Add<const K: usize, const N: usize = { K + u::peek() }> {}
pub trait Bad<const K: usize, const N: usize = { u::peek() / K }> {}
pub trait Typed<T = [u8; u::peek()]> {}
pub trait Shift<const K: usize, T = [u8; K + u::peek()]> {}
pub type Len<const K: usize> = [u8; K + u::peek()]
pub trait Via<const K: usize, T = Len<K>> {}
pub type Forget<const N: usize> = u8
pub trait Erased<T = Forget<{ u::peek() }>> {}
pub struct VecN<const N: usize> {}
pub trait Wrapped<T = VecN<{ u::peek() }>> {}
pub struct Inner<const N: usize = { u::peek() }> {}
pub trait Nested<T = Inner> {}
pub trait BadType<const K: usize, T = [u8; u::peek() / K]> {}
pub trait WithOut<T = [u8; u::peek()]> { type Out }
impl WithOut<[u8; 4]> for S { type Out = u8 }
pub trait Has { const N: usize }
pub trait Read<const N: usize = { Self::N }>: Has {
    type Out
    const V: usize
}
pub struct S {}
impl Has for S { const N: usize = u::peek() }
impl Read<4> for S {
    type Out = u8
    const V: usize = 7
}
",
        true,
    );
    let mut failures = Vec::new();
    for (name, src, places, ordinary) in [
        ("bound", "fn f<X: helper::Fixed>() {}", &["1:9"][..], None),
        ("typed", "fn f<X: helper::Typed>() {}", &["1:9"], None),
        ("shift", "fn f<X: helper::Shift<2>>() {}", &["1:9"], None),
        ("via", "fn f<X: helper::Via<2>>() {}", &["1:9"], None),
        ("erased", "fn f<X: helper::Erased>() {}", &["1:9"], None),
        ("wrapped", "fn f<X: helper::Wrapped>() {}", &["1:9"], None),
        ("nested", "fn f<X: helper::Nested>() {}", &["1:9"], None),
        (
            "typed_override",
            "fn f<X: helper::Typed<[u8; 4]>>() {}",
            &[],
            None,
        ),
        (
            "erased_override",
            "fn f<X: helper::Erased<u8>>() {}",
            &[],
            None,
        ),
        (
            "typed_explicit",
            "fn f<X: helper::Typed<[u8; helper::value()]>>() {}",
            &["1:23"],
            None,
        ),
        (
            "typed_qualified",
            "type Result = <helper::S as helper::WithOut>::Out",
            &["1:1"],
            None,
        ),
        (
            "typed_local",
            "trait Own<T = [u8; helper::value()]> {}\nfn f<X: Own>() {}\nfn g<X: Own>() {}",
            &["1:1"],
            None,
        ),
        (
            "typed_failed",
            "fn f<X: helper::BadType<0>>() {}",
            &[],
            Some("3-0073"),
        ),
        (
            "qualified_pattern",
            "fn f(v: usize) -> usize { match v {\n <helper::S as helper::Read>::V => 1\n _ => 0\n} }",
            &["1:"],
            None,
        ),
        (
            "override_pattern",
            "fn f(v: usize) -> usize { match v {\n <helper::S as helper::Read<4>>::V => 1\n _ => 0\n} }",
            &[],
            None,
        ),
        (
            "repeated",
            "fn f<X: helper::Fixed>() {}\nfn g<X: helper::Fixed>() {}",
            &["1:9", "2:9"],
            None,
        ),
        (
            "predicate",
            "fn f<X>() where X: helper::Add<2> {}",
            &["1:17"],
            None,
        ),
        (
            "supertrait",
            "trait Child: helper::Fixed {}",
            &["1:14"],
            None,
        ),
        (
            "associated",
            "trait Child { type Value: helper::Fixed }",
            &["1:27"],
            None,
        ),
        (
            "header",
            "struct S {}\nimpl helper::Fixed for S {}",
            &["2:6"],
            None,
        ),
        (
            "qualified",
            "type Result = <helper::S as helper::Read>::Out",
            &["1:"],
            None,
        ),
        (
            "actual_self",
            "const V: usize = <helper::S as helper::Read>::V",
            &["1:"],
            None,
        ),
        (
            "override_self",
            "const V: usize = <helper::S as helper::Read<4>>::V",
            &[],
            None,
        ),
        ("override_arg", "fn f<X: helper::Fixed<4>>() {}", &[], None),
        (
            "explicit",
            "fn f<X: helper::Fixed<{ helper::value() }>>() {}",
            &["1:23"],
            None,
        ),
        (
            "local",
            "trait Own<const N: usize = { helper::value() }> {}\nfn f<X: Own>() {}\nfn g<X: Own>() {}",
            &["1:1"],
            None,
        ),
        ("partial", "fn f<X: helper::Add>() {}", &[], Some("2-0011")),
        (
            "failed",
            "fn f<X: helper::Bad<0>>() {}",
            &[],
            Some("3-0073"),
        ),
    ] {
        for granted in [false, true] {
            let case = format!("{name}_{granted}");
            let dir = root.join(&case);
            fs::create_dir_all(dir.join("src")).unwrap();
            let permission = if granted { ", allow_unsafe = true" } else { "" };
            fs::write(dir.join("fe.toml"),format!("[ingot]\nname = \"{case}\"\nversion = \"0.1.0\"\n[dependencies]\nhelper = {{ path = \"../helper\"{permission} }}\n")).unwrap();
            fs::write(dir.join("src/lib.fe"), format!("{src}\n")).unwrap();
            let Some((out, rc)) =
                run_fe_check_bounded_with_env(&dir, 90, &[("FE_TRUST_ORACLE", "1")])
            else {
                failures.push(format!("{case}: timed out"));
                continue;
            };
            let expected = if granted { &[][..] } else { places };
            let primary: Vec<_> = out
                .split("error[16-0015]")
                .skip(1)
                .filter_map(|d| {
                    d.lines()
                        .find_map(|l| l.split_once("src/lib.fe:").map(|(_, site)| site))
                })
                .collect();
            if rc != i32::from(!expected.is_empty() || ordinary.is_some())
                || out.contains("trust-oracle:")
                || out.matches("error[").count() != expected.len() + usize::from(ordinary.is_some())
                || ordinary.is_some_and(|code| !out.contains(&format!("error[{code}]")))
                || primary.len() != expected.len()
                || expected.iter().any(|place| {
                    !primary.iter().any(|p| {
                        if place.ends_with(':') {
                            p.starts_with(place)
                        } else {
                            p == place
                        }
                    })
                })
                || out.matches("reaches unsafe code in `u`,").count() != expected.len()
            {
                failures.push(format!("{case} (exit {rc}): {out}"));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

/// Each case gets its own root so another denial cannot cover a missing author.
fn check_written_trust_sites(helper: &str, cases: &[(&str, &str, &[&str])]) {
    let temp = tempdir().unwrap();
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(root, "d", helper, true);
    let mut failures = Vec::new();
    for &(name, source, sites) in cases {
        for granted in [false, true] {
            let case = format!("{name}_{granted}");
            let dir = root.join(&case);
            fs::create_dir_all(dir.join("src")).unwrap();
            let grant = if granted { ", allow_unsafe = true" } else { "" };
            fs::write(dir.join("fe.toml"), format!(
                "[ingot]\nname = \"{case}\"\nversion = \"0.1.0\"\n[dependencies]\nd = {{ path = \"../d\"{grant} }}\n",
            )).unwrap();
            fs::write(dir.join("src/lib.fe"), source).unwrap();
            let Some((out, rc)) =
                run_fe_check_bounded_with_env(&dir, 90, &[("FE_TRUST_ORACLE", "1")])
            else {
                failures.push(format!("{case}: timed out"));
                continue;
            };
            let expected = if granted { &[][..] } else { sites };
            let mut observed: Vec<_> = out
                .split("error[16-0015]")
                .skip(1)
                .filter_map(|d| {
                    d.lines()
                        .find_map(|line| line.split_once("src/lib.fe:").map(|(_, site)| site))
                })
                .collect();
            observed.sort_unstable();
            if rc != i32::from(!expected.is_empty())
                || observed != expected
                || (expected.windows(2).any(|pair| pair[0] == pair[1])
                    && out.matches("constant argument written here").count() != expected.len())
                || out.matches("error[").count() != expected.len()
                || out.matches("reaches unsafe code in `u`,").count() != expected.len()
                || out.contains("trust-oracle:")
            {
                failures.push(format!(
                    "{case} expected {expected:?}, got {observed:?} ({rc}): {out}"
                ));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
fn test_cli_check_owns_nested_applications_at_the_written_type_default() {
    check_written_trust_sites(
        "pub struct Inner<T, const N: usize = { u::peek() }> {}
pub type Alias<T> = Inner<T>
pub struct Typed<T = Inner<u8>> {}
pub const fn value() -> usize { u::peek() }
",
        &[
            (
                "unused",
                "pub struct Outer<T = d::Inner<u8>> {}\n",
                &["1:22"],
            ),
            (
                "explicit",
                "pub struct Outer<T = d::Inner<u8, 4>> {}\n",
                &[],
            ),
            (
                "repeated",
                "pub struct Outer<T = d::Inner<u8>> {}\npub type A = Outer\npub type B = Outer\n",
                &["1:22"],
            ),
            (
                "overridden",
                "pub struct Outer<T = d::Inner<u8>> {}\npub type A = Outer<u8>\n",
                &["1:22"],
            ),
            (
                "alias",
                "pub struct Outer<T = d::Alias<u8>> {}\n",
                &["1:22"],
            ),
            ("typed", "pub struct Outer<T = d::Typed> {}\n", &["1:22"]),
            (
                "chain",
                "pub struct Middle<T = d::Inner<u8>> {}\npub struct Outer<T = Middle> {}\npub type A = Outer\npub type B = Outer\n",
                &["1:23"],
            ),
            (
                "separate",
                "pub struct Middle<T = d::Inner<u8>> {}\npub struct Outer<T = d::Inner<u8>> {}\npub type A = Outer\n",
                &["1:23", "2:22"],
            ),
            (
                "direct",
                "pub struct Outer<T = [u8; d::value()]> {}\npub type A = Outer\n",
                &["1:1"],
            ),
            (
                "on_trait",
                "pub trait Outer<T = d::Inner<u8>> {}\nfn f<X: Outer>() {}\nfn g<X: Outer>() {}\n",
                &["1:21"],
            ),
            (
                "on_function",
                "pub fn outer<T = d::Inner<u8>>() {}\n",
                &["1:18"],
            ),
            (
                "two",
                "pub struct Outer<T = d::Inner<u8>, U = d::Inner<u8>> {}\n",
                &["1:22", "1:40"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_recursive_defaults_report_the_type_cycle() {
    let temp = tempdir().unwrap();
    let root = temp.path();
    write_unsafe_peek_package(root);
    write_package_using_u(
        root,
        "cycle",
        "type First<T = Second> = T\ntype Second<T = First> = T\n",
        false,
    );
    let (out, rc) =
        run_fe_check_bounded_with_env(&root.join("cycle"), 90, &[("FE_TRUST_ORACLE", "1")])
            .expect("checking mutually recursive defaults must terminate");
    assert_eq!(rc, 1, "{out}");
    assert_eq!(out.matches("error[3-0038]").count(), 2, "{out}");
    assert_eq!(out.matches("error[").count(), 2, "{out}");
    assert!(!out.contains("trust-oracle:"), "{out}");
}

#[test]
fn test_cli_check_distinguishes_written_types_inside_one_declaration() {
    check_written_trust_sites(
        "pub const fn eval() -> usize { u::peek() }\n",
        &[
            (
                "single",
                "pub struct S {\n    a: [u8; { d::eval() }],\n}\n",
                &["2:8"],
            ),
            (
                "neighbor",
                "pub struct S {\n    a: [u8; { d::eval() }],\n    b: bool,\n}\n",
                &["2:8"],
            ),
            (
                "fields",
                "pub struct S {\n    a: [u8; { d::eval() }],\n    b: [u8; { d::eval() }],\n}\n",
                &["2:8", "3:8"],
            ),
            (
                "variants",
                "pub enum E {\n    A([u8; { d::eval() }]),\n    B([u8; { d::eval() }]),\n}\n",
                &["2:7", "3:7"],
            ),
            (
                "field_tuple",
                "pub struct Pair { a: ([u8; { d::eval() }], [u8; { d::eval() }]) }\n",
                &["1:23", "1:44"],
            ),
            (
                "alias_tuple",
                "pub type Alias = ([u8; { d::eval() }], [u8; { d::eval() }])\n",
                &["1:19", "1:40"],
            ),
            (
                "alias_pair",
                "pub struct P<const N: usize, const M: usize> {}\npub type Alias = P<{ d::eval() }, { d::eval() }>\n",
                &["2:1", "2:1"],
            ),
            (
                "header_pair",
                "pub struct P<const N: usize, const M: usize> {}\npub trait Tr {}\nimpl Tr for P<{ d::eval() }, { d::eval() }> {}\n",
                &["3:1", "3:1"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_judges_each_written_constant_at_its_own_source() {
    check_written_trust_sites(
        "pub const N: usize = u::peek()
pub const fn eval() -> usize { u::peek() }
pub trait Has { const N: usize }
pub struct Yes {}
pub struct No {}
impl Has for Yes { const N: usize = u::peek() }
impl Has for No { const N: usize = 3 }
",
        &[
            (
                "named_unused",
                "pub struct W<const N: usize> {}\npub struct Outer<T = W<d::N>> {}\n",
                &["2:22"],
            ),
            (
                "named_repeated",
                "pub struct W<const N: usize> {}\npub struct Outer<T = W<d::N>> {}\npub type X = Outer\npub type Y = Outer\n",
                &["2:22"],
            ),
            (
                "named_braced",
                "pub struct W<const N: usize> {}\npub struct Outer<T = W<{ d::N }>> {}\n",
                &["2:1"],
            ),
            (
                "sibling_lengths",
                "pub fn f(_ a: [u8; d::eval()], _ b: [u8; d::eval()]) {}\n",
                &["1:15", "1:37"],
            ),
            (
                "one_length_twice",
                "pub fn f(_ a: [u8; d::eval()]) {}\npub fn g() { f([0; 4])\n f([0; 4]) }\n",
                &["1:15"],
            ),
            (
                "sibling_named",
                "pub struct W<const N: usize> {}\npub fn f(_ a: W<d::N>, _ b: W<d::N>) {}\n",
                &["2:17", "2:31"],
            ),
            (
                "alias_fields",
                "pub type A = [u8; d::eval()]\npub struct S { a: A, b: A }\n",
                &["1:1"],
            ),
            (
                "alias_named",
                "pub struct W<const N: usize> {}\npub type A = W<d::N>\npub struct S { a: A, b: A }\n",
                &["2:16"],
            ),
            (
                "alias_use",
                "pub type A<T: d::Has> = [u8; T::N]\npub struct S { a: A<d::Yes>, b: A<d::Yes> }\n",
                &["2:19", "2:33"],
            ),
            (
                "alias_safe",
                "pub type A<T: d::Has> = [u8; T::N]\npub struct S { a: A<d::No> }\n",
                &[],
            ),
        ],
    );
}

#[test]
fn test_cli_check_charges_the_requirements_of_an_unused_implementation() {
    check_written_trust_sites(
        "pub struct W<const N: usize> {}
pub trait Gate {}
impl Gate for W<3> {}
impl Gate for W<{ u::peek() }> {}
pub struct Safe {}
impl Gate for Safe {}
",
        &[
            (
                "super_bound",
                "pub trait Local: d::Gate {}\nimpl Local for d::W<3> {}\n",
                &["2:16"],
            ),
            (
                "super_safe",
                "pub trait Local: d::Gate {}\nimpl Local for d::Safe {}\n",
                &[],
            ),
            (
                "assoc_bound",
                "pub trait Local { type Out: d::Gate }\nimpl Local for u8 { type Out = d::W<3> }\n",
                &["2:32"],
            ),
            (
                "assoc_safe",
                "pub trait Local { type Out: d::Gate }\nimpl Local for u8 { type Out = d::Safe }\n",
                &[],
            ),
        ],
    );
}

#[test]
fn test_cli_check_keeps_the_written_sites_of_supertraits() {
    let predicate = "pub trait Local where Self: d::Gate<0> {}\n";
    let colon = "pub trait Local: d::Gate<0> {}\n";
    check_written_trust_sites(
        "pub trait Gate<const N: usize> {}\nimpl<T> Gate<{ u::peek() }> for T {}\n",
        &[
            ("self_predicate", predicate, &["1:23"]),
            ("colon_bound", colon, &["1:18"]),
            (
                "type_predicate",
                "pub fn f<T>() where T: d::Gate<0> {}\n",
                &["1:21"],
            ),
        ],
    );
    check_written_trust_sites(
        "pub trait Gate<const N: usize> {}\npub struct W {}\nimpl Gate<{ u::peek() }> for W {}\n",
        &[
            ("self_disjoint", predicate, &[]),
            ("colon_disjoint", colon, &[]),
        ],
    );
}

#[test]
fn test_cli_check_binds_candidate_applications_and_repeated_literals() {
    check_written_trust_sites(
        "pub struct Outer<T> {}
pub struct Pair<T, const A: usize, const B: usize> {}
pub struct Key<T, const N: usize> {}
pub trait A {}
pub trait B {}
pub trait C<const N: usize> {}
impl<T> A for Outer<T> where Pair<T, 3, 3>: B {}
impl<T, const N: usize> B for Pair<T, N, N> where Key<T, N>: C<0> {}
impl<T> C<{ u::peek() }> for Key<T, 9> {}",
        &[("repeated", "pub fn f<T>() where d::Outer<T>: d::A {}", &[])],
    );
    check_written_trust_sites(
        "pub struct Outer<T> {}
pub struct Pair<T, const A: usize, const B: usize> {}
pub struct Key<T, const N: usize> {}
pub trait A {}
pub trait B {}
pub trait C<const N: usize> {}
impl<T> A for Outer<T> where Pair<T, 3, 4>: B {}
impl<T, const N: usize> B for Pair<T, N, N> where Key<T, N>: C<0> {}
impl<T> C<{ u::peek() }> for Key<T, 9> {}",
        &[(
            "different",
            "pub fn f<T>() where d::Outer<T>: d::A {}",
            &["1:21"],
        )],
    );
    check_written_trust_sites(
        "pub struct Outer<T> {}
pub struct Pair<T, const A: usize, const B: usize> {}
pub struct Key<T, const N: usize> {}
pub trait A {}
pub trait B {}
pub trait C<const N: usize> {}
impl<T> A for Outer<T> where Pair<T, 9, 9>: B {}
impl<T, const N: usize> B for Pair<T, N, N> where Key<T, N>: C<0> {}
impl<T> C<{ u::peek() }> for Key<T, 9> {}",
        &[(
            "matched",
            "pub fn f<T>() where d::Outer<T>: d::A {}",
            &["1:21"],
        )],
    );
    check_written_trust_sites(
        "pub struct Outer<T> {}
pub struct Pair<T, A, B> {}
pub struct Key<T, const N: usize> {}
pub trait A {}
pub trait B {}
pub trait C<const N: usize> {}
impl<T> A for Outer<T> where Pair<T, Key<T, 3>, Key<T, 3>>: B {}
impl<T, X> B for Pair<T, X, X> where X: C<0> {}
impl<T> C<{ u::peek() }> for Key<T, 9> {}",
        &[(
            "nested_literal",
            "pub fn f<T>() where d::Outer<T>: d::A {}",
            &[],
        )],
    );
    check_written_trust_sites(
        "pub struct Outer<T> {}
pub struct Wrap<T> {}
pub trait A {}
pub trait B<const N: usize> {}
impl<F: * -> *, X> A for Outer<F<X>> where X: B<0> {}
impl B<{ u::peek() }> for u8 {}",
        &[(
            "higher",
            "pub fn f<T>() where d::Outer<d::Wrap<T>>: d::A {}",
            &[],
        )],
    );
    check_written_trust_sites(
        "pub struct Outer<T, U> {}
pub struct Wrap<T> {}
pub trait A {}
pub trait B<const N: usize> {}
impl<F: * -> *, X, Y> A for Outer<F<X>, Y> where X: B<0> {}
impl B<{ u::peek() }> for u8 {}",
        &[
            (
                "higher_hit",
                "pub fn f<T>() where d::Outer<d::Wrap<u8>, T>: d::A {}",
                &["1:21"],
            ),
            (
                "higher_miss",
                "pub fn f<T>() where d::Outer<d::Wrap<u16>, T>: d::A {}",
                &[],
            ),
        ],
    );
    check_written_trust_sites(
        "pub struct Outer<T> {}
pub struct Wrap<T> {}
pub trait A {}
pub trait B<const N: usize> {}
impl<F: * -> *, X> A for Outer<F<X>> where F<u8>: B<0> {}
impl B<{ u::peek() }> for Other<u8> {}
pub struct Other<T> {}",
        &[
            (
                "higher_head",
                "pub fn f<T>() where d::Outer<d::Wrap<T>>: d::A {}",
                &[],
            ),
            (
                "higher_head_hit",
                "pub fn f<T>() where d::Outer<d::Other<T>>: d::A {}",
                &["1:21"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_follows_constants_erased_by_nested_candidate_aliases() {
    check_written_trust_sites(
        "pub type Erase<const N: usize> = u8
pub trait Tr<X> {}
pub struct W<X, T> {}
pub trait Has { const N: usize }
pub struct Yes {}
pub struct No {}
impl Has for Yes { const N: usize = u::peek() }
impl Has for No { const N: usize = 1 }
pub type Hidden<T: Has> = Erase<{ T::N }>
impl<X, T: Has> Tr<Hidden<T>> for W<X, T> {}",
        &[
            (
                "via",
                "pub fn f<X>() where d::W<X, d::Yes>: d::Tr<u8> {}",
                &["1:21"],
            ),
            (
                "via_safe",
                "pub fn f<X>() where d::W<X, d::No>: d::Tr<u8> {}",
                &[],
            ),
            (
                "via_disjoint",
                "pub fn f<X>() where d::W<X, d::Yes>: d::Tr<u16> {}",
                &[],
            ),
        ],
    );
    check_written_trust_sites(
        "pub type Erase<const N: usize> = u8
pub trait Tr<X> {}
pub struct W<X, T> {}
pub trait Has { const N: usize }
pub struct Yes {}
pub struct No {}
impl Has for Yes { const N: usize = u::peek() }
impl Has for No { const N: usize = 1 }
pub type Layer<T: Has> = Hidden<T>
pub type Hidden<T: Has> = Erase<{ T::N }>
impl<X, T: Has> Tr<Layer<T>> for W<X, T> {}",
        &[(
            "deep",
            "pub fn f<X>() where d::W<X, d::Yes>: d::Tr<u8> {}",
            &["1:21"],
        )],
    );
    check_written_trust_sites(
        "pub type Erase<const N: usize> = u8
pub trait Tr<X> {}
pub struct W<X, T> {}
pub trait Has { const N: usize }
pub struct Yes {}
pub struct No {}
impl Has for Yes { const N: usize = u::peek() }
impl Has for No { const N: usize = 1 }
pub type Hidden<T: Has> = Erase<{ T::N }>
impl<X, T: Has> Tr<Erase<{ T::N }>> for W<X, T> {}",
        &[
            (
                "via_body",
                "pub fn f<X>() where d::W<X, d::Yes>: d::Tr<u8> {}",
                &["1:21"],
            ),
            (
                "via_body_safe",
                "pub fn f<X>() where d::W<X, d::No>: d::Tr<u8> {}",
                &[],
            ),
        ],
    );
}

#[test]
fn test_cli_check_keeps_the_source_of_projected_type_defaults() {
    check_written_trust_sites(
        "
pub trait Tr {
    type Out
    type Other
}
pub struct S {}
impl Tr for S {
    type Out = [u8; u::peek()]
    type Other = u8
}
",
        &[
            (
                "def_alias",
                "pub type A<T = <d::S as d::Tr>::Out> = T
pub type B = A
pub type C = A",
                &["1:16"],
            ),
            (
                "def_alias_override",
                "pub type A<T = <d::S as d::Tr>::Out> = T
pub type B = A<u8>",
                &["1:16"],
            ),
            (
                "def_two",
                "pub fn f<T = <d::S as d::Tr>::Out>() {}
pub fn g() { f() }
pub fn h() { f() }",
                &["1:14"],
            ),
            (
                "def_dependent",
                "pub fn f<T: d::Tr, X = <T as d::Tr>::Out>() {}
pub fn g() { f<d::S>() }",
                &["2:12"],
            ),
            (
                "def_dependent_explicit",
                "pub fn f<T: d::Tr, X = <T as d::Tr>::Out>() {}
pub fn g() { f<d::S, u8>() }",
                &[],
            ),
            (
                "def_explicit",
                "pub fn f<T = <d::S as d::Tr>::Out>() {}
pub fn g() { f()
 let _: <d::S as d::Tr>::Out = [0; 4] }",
                &["1:14", "2:12"],
            ),
            (
                "def_peer",
                "pub type A<T = <d::S as d::Tr>::Out> = T
pub type B = (A, <d::S as d::Tr>::Out)",
                &["1:16", "2:18"],
            ),
        ],
    );
    check_written_trust_sites(
        "
pub trait Tr {
    type Out
    type Other
}
pub struct S {}
impl Tr for S {
    type Out = [u8; u::peek()]
    type Other = u8
}

pub fn f<T = <S as Tr>::Out>() {}
pub type A<T = <S as Tr>::Out> = T
",
        &[
            (
                "def_foreign",
                "pub fn g() { d::f() }
pub fn h() { d::f() }",
                &["1:12", "2:12"],
            ),
            (
                "def_foreign_alias",
                "pub type B = d::A
pub type C = d::A",
                &["1:14", "2:14"],
            ),
            ("def_foreign_override", "pub fn g() { d::f<u8>() }", &[]),
        ],
    );
}

#[test]
fn test_cli_check_compares_shared_application_pairs() {
    for (other, sites) in [(3, &[][..]), (4, &["1:21"][..])] {
        let helper = format!(
            "pub struct Outer<T> {{}}
pub struct Pair<T, A, B> {{}}
pub struct Key<T, const N: usize> {{}}
pub type Twice<X> = (X, X)
pub type Four<X> = Twice<Twice<X>>
pub trait A {{}}
pub trait B {{}}
pub trait C<const N: usize> {{}}
impl<T> A for Outer<T> where Pair<T, Four<Key<T, 3>>, Four<Key<T, {other}>>>: B {{}}
impl<T, X> B for Pair<T, X, X> where X: C<0> {{}}
impl<T> C<{{ u::peek() }}> for Four<Key<T, 9>> {{}}"
        );
        check_written_trust_sites(
            &helper,
            &[("shared", "pub fn f<T>() where d::Outer<T>: d::A {}", sites)],
        );
    }
}

#[test]
fn test_cli_check_binds_partial_method_receivers_by_prefix() {
    for (first, safe, hit, sites) in [
        ("E", "u8, u16", "u16, u8", ["2:34", "2:36"]),
        ("E", "u16, u8", "u8, u16", ["2:34", "2:36"]),
        (
            "Wrap<E>",
            "d::Wrap<u8>, u16",
            "d::Wrap<u16>, u8",
            ["2:43", "2:45"],
        ),
    ] {
        let (safe_impl, hit_impl) = if safe.starts_with("u16") {
            ("u16", "u8")
        } else {
            ("u8", "u16")
        };
        let helper = |value: &str| {
            format!(
                "pub trait B<const N: usize> {{}}
impl B<0> for {safe_impl} {{}}
impl B<{{ {value} }}> for {hit_impl} {{}}
pub struct Wrap<X> {{}}
pub struct Duo<E, T> {{}}
pub trait Functor where Self: * -> * {{
    fn run<T>(self: own Self<T>)
}}
impl<E: B<0>> Functor for Duo<{first}> {{
    fn run<T>(self: own Self<T>) {{}}
}}"
            )
        };
        let call =
            |args: &str| format!("use d::Functor\npub fn f(x: own d::Duo<{args}>) {{ x.run() }}");
        // Only the leading argument is constrained. Even an implementation
        // returning the required zero for the other argument is irrelevant.
        check_written_trust_sites(&helper("u::peek()"), &[("safe", &call(safe), &[])]);
        check_written_trust_sites(
            &helper("u::peek() - 4"),
            &[("safe", &call(safe), &[]), ("hit", &call(hit), &sites)],
        );
    }
}

#[test]
fn test_cli_check_applies_projected_constructors_before_collecting_adts() {
    for result in ["F<W<3>>", "Apply<F, W<3>>", "(u8, F<W<3>>)"] {
        let helper = format!(
            "use core::marker::{{Pinned, Storage}}
pub struct W<const N: usize> {{}}
pub struct D<T> {{}}
pub struct Safe<T> {{}}
pub trait Tr {{ type Out }}
pub struct Outer<T> {{}}
impl Pinned for D<W<{{ u::peek() }}>> {{ type Space = Storage }}
pub type Apply<F: * -> *, T> = F<T>
impl<F: * -> *, X> Tr for Outer<F<X>> {{ type Out = {result} }}"
        );
        check_written_trust_sites(
            &helper,
            &[
                (
                    "projection",
                    "pub type X = <d::Outer<d::D<u8>> as d::Tr>::Out",
                    &["1:14"],
                ),
                (
                    "plain",
                    "pub type X = <d::Outer<d::Safe<u8>> as d::Tr>::Out",
                    &[],
                ),
                ("explicit", "pub type X = d::D<d::W<3>>", &["1:14"]),
            ],
        );
    }
}

#[test]
fn test_cli_check_charges_associated_bound_arguments_and_defaults() {
    check_written_trust_sites(
        "pub struct W<const N: usize> {}
pub trait Gate {}
impl Gate for W<3> {}
impl Gate for W<{ u::peek() }> {}
pub struct Safe {}
impl Gate for Safe {}
pub trait Requires<T: Gate> {}",
        &[
            (
                "argument",
                "pub trait Local { type Out: d::Requires<d::W<3>> }",
                &["1:29"],
            ),
            (
                "safe_argument",
                "pub trait Local { type Out: d::Requires<d::Safe> }",
                &[],
            ),
            (
                "provided",
                "pub trait Local { type Out: d::Gate = d::W<3> }",
                &["1:39"],
            ),
            (
                "safe_default",
                "pub trait Local { type Out: d::Gate = d::Safe }",
                &[],
            ),
        ],
    );
    check_written_trust_sites(
        "pub trait Gate<const N: usize> {}
impl<T> Gate<{ u::peek() }> for T {}",
        &[(
            "blanket_default",
            "pub trait Local { type Out: d::Gate<4> = u8 }",
            &["1:42"],
        )],
    );
}

#[test]
fn test_cli_check_matches_overlap_arguments_before_charging_candidates() {
    check_written_trust_sites(
        "pub trait Tr<const N: usize, const M: usize> {}
const fn dependent(_ n: usize) -> usize { if n == 3 { u::peek() } else { 1 } }
impl<T, const N: usize> Tr<N, { dependent(N) }> for T {}",
        &[
            (
                "taken",
                "pub struct S {}\nimpl d::Tr<3, 0> for S {}",
                &["2:1"],
            ),
            ("untaken", "pub struct S {}\nimpl d::Tr<2, 0> for S {}", &[]),
        ],
    );
    for (parameter, yes, no) in [
        ("X", "d::Yes", "d::No"),
        ("W<X>", "d::W<d::Yes>", "d::W<d::No>"),
    ] {
        let helper = format!(
            "pub trait Code {{ const N: usize }}
pub struct Yes {{}}
pub struct No {{}}
impl Code for Yes {{ const N: usize = u::peek() }}
impl Code for No {{ const N: usize = 1 }}
pub struct W<T> {{}}
pub trait Tr<A, const M: usize> {{}}
impl<T, X: Code> Tr<{parameter}, {{ X::N }}> for T {{}}"
        );
        let root = |arg: &str| format!("pub struct S {{}}\nimpl d::Tr<{arg}, 0> for S {{}}");
        check_written_trust_sites(
            &helper,
            &[("selected", &root(yes), &["2:1"]), ("safe", &root(no), &[])],
        );
    }
    // A successor may still bind an open parameter on either side. A
    // concrete argument can rule out the successor by shape.
    check_written_trust_sites(
        "pub trait B<const N: usize> {}
impl B<{ u::peek() }> for u8 {}
pub trait Tr<A, const M: usize> {}
const fn one() -> usize { 1 }
impl<T, X: B<0>> Tr<X, { one() }> for T {}",
        &[
            (
                "matches",
                "pub struct S {}\nimpl d::Tr<u8, 0> for S {}",
                &["2:1"],
            ),
            (
                "disjoint",
                "pub struct S {}\nimpl d::Tr<u16, 0> for S {}",
                &[],
            ),
            (
                "open",
                "pub struct S {}\nimpl<X> d::Tr<X, 0> for S {}",
                &["2:1"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_charges_only_known_bounds_of_partial_adts() {
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
pub struct Safe {}
impl Inner<{ u::peek() }> for S {}
impl Inner<4> for Safe {}
pub struct Pair<A: Inner<4>, B> {}
pub struct Holder<F: * -> *> {}
pub struct Plain<T> {}",
        &[
            (
                "partial",
                "pub struct Use { x: d::Holder<d::Pair<d::S>> }",
                &["1:31"],
            ),
            ("full", "pub struct Use { x: d::Pair<d::S, u8> }", &["1:21"]),
            (
                "safe",
                "pub struct Use { x: d::Holder<d::Pair<d::Safe>> }",
                &[],
            ),
            (
                "nested",
                "pub type Use = d::Plain<d::Holder<d::Pair<d::S>>>",
                &["1:35"],
            ),
            (
                "rigid",
                "pub type Use<T: d::Inner<4>> = d::Holder<d::Pair<T>>",
                &[],
            ),
            (
                "two",
                "pub type Use = (d::Holder<d::Pair<d::S>>, d::Holder<d::Pair<d::S>>)",
                &["1:27", "1:53"],
            ),
        ],
    );
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
pub struct Safe {}
impl Inner<{ u::peek() }> for S {}
impl Inner<4> for Safe {}
pub struct Pair<A, B: Inner<4>> {}
pub struct Holder<F: * -> *> {}
pub struct Plain<T> {}",
        &[
            ("omitted", "pub type Use = d::Holder<d::Pair<u8>>", &[]),
            (
                "omitted_full",
                "pub type Use = d::Pair<u8, d::S>",
                &["1:16"],
            ),
        ],
    );
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
pub struct Safe {}
impl Inner<{ u::peek() }> for S {}
impl Inner<4> for Safe {}
pub struct Pair<A: Inner<4>, const N: usize> {}
pub struct Plain<T> {}",
        &[("const_direct", "pub type Use = d::Pair<d::S>", &["1:16"])],
    );
    check_written_trust_sites(
        "use core::marker::{Pinned, Storage}
pub struct Pair<A, B> {}
pub struct W<const N: usize> {}
pub struct Holder<F: * -> *> {}
impl Pinned for Pair<W<{ u::peek() }>, u8> { type Space = Storage }",
        &[
            (
                "pin_safe",
                "pub type Use = d::Holder<d::Pair<d::W<3>>>",
                &[],
            ),
            ("pin_full", "pub type Use = d::Pair<d::W<3>, u8>", &["1:16"]),
        ],
    );
}

#[test]
fn test_cli_check_charges_instantiated_trait_requirements_at_the_reference() {
    let helper = "pub trait Inner<const N: usize> {}
pub struct S {}
pub struct Safe {}
impl Inner<{ u::peek() }> for S {}
impl Inner<4> for Safe {}
pub struct Bounded<T: Inner<4>> {}";
    for (declaration, argument) in [
        ("pub trait Outer<A: Inner<4>> {}", "<d::S>"),
        ("pub trait Outer<A = Bounded<S>> {}", ""),
    ] {
        let reference = format!("d::Outer{argument}");
        check_written_trust_sites(
            &format!("{helper}\n{declaration}"),
            &[
                (
                    "generic",
                    &format!("pub fn f<T: {reference}>() {{}}"),
                    &["1:13"],
                ),
                (
                    "predicate",
                    &format!("pub fn f<T>() where T: {reference} {{}}"),
                    &["1:21"],
                ),
                (
                    "provider",
                    &format!("pub trait Local where Self: {reference} {{}}"),
                    &["1:23"],
                ),
                (
                    "super_bound",
                    &format!("pub trait Local: {reference} {{}}"),
                    &["1:18"],
                ),
                (
                    "associated",
                    &format!("pub trait Local {{ type V: {reference} }}"),
                    &["1:27"],
                ),
                (
                    "header",
                    &format!("pub struct Local {{}}\nimpl {reference} for Local {{}}"),
                    &["2:6"],
                ),
                (
                    "effect",
                    &format!("pub fn f() uses (key: {reference}) {{}}"),
                    &["1:23"],
                ),
                (
                    "bodyless",
                    &format!("pub trait Local {{ fn f() uses (key: {reference}) }}"),
                    &["1:37"],
                ),
                ("override_arg", "pub fn f<T: d::Outer<d::Safe>>() {}", &[]),
                (
                    "override_effect",
                    "pub fn f() uses (key: d::Outer<d::Safe>) {}",
                    &[],
                ),
            ],
        );
    }
    check_written_trust_sites(
        &format!(
            "{helper}
pub trait Project {{ type Out }}
impl Project for S {{ type Out = [u8; u::peek()] }}
pub trait Projected<A = <S as Project>::Out> {{}}
pub trait Nested<A = (Bounded<S>, bool)> {{}}
pub type Alias<T: Inner<4>> = u8
pub trait Erased<A = Alias<S>> {{}}"
        ),
        &[
            ("projected", "pub fn f<T: d::Projected>() {}", &["1:13"]),
            (
                "projected_override",
                "pub fn f<T: d::Projected<u8>>() {}",
                &[],
            ),
            ("nested", "pub fn f<T: d::Nested>() {}", &["1:13"]),
            ("erased", "pub fn f<T: d::Erased>() {}", &[]),
            (
                "local",
                "pub trait Local<A = d::Bounded<d::S>> {}\npub fn f<T: Local>() {}",
                &["1:21"],
            ),
            (
                "substituted",
                "pub trait Local<A: d::Inner<4>, B = d::Bounded<A>> {}\npub fn f<T: Local<d::S>>() {}",
                &["2:13"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_keeps_nested_default_projections_at_the_explicit_argument() {
    check_written_trust_sites(
        "pub struct S {}
pub trait Project { type Out }
impl Project for S { type Out = [u8; u::peek()] }
pub struct Wrapped<T = <S as Project>::Out> {}
pub trait Outer<T = <S as Project>::Out> {}
pub trait Pair<A, B = <S as Project>::Out> {}",
        &[
            (
                "explicit",
                "pub trait Local: d::Outer<d::Wrapped> {}",
                &["1:27"],
            ),
            ("omitted", "pub trait Local: d::Outer {}", &["1:18"]),
            (
                "override_arg",
                "pub trait Local: d::Outer<d::Wrapped<u8>> {}",
                &[],
            ),
            (
                "generic",
                "pub fn f<T: d::Outer<d::Wrapped>>() {}",
                &["1:37"],
            ),
            (
                "both",
                "pub trait Local: d::Pair<d::Wrapped> {}",
                &["1:18", "1:26"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_compares_default_proofs_in_declaration_coordinates() {
    let helper = "pub trait Inner<const N: usize> {}
pub struct S {}
pub struct Safe {}
impl Inner<{ u::peek() }> for S {}
pub struct Bounded<T: Inner<4>> {}
pub trait Project { type Out }
impl Project for S { type Out = Bounded<S> }
impl Project for Safe { type Out = u8 }
pub struct W<const N: usize> {}
pub trait Gate { type Out }
impl Gate for W<3> { type Out = u8 }
impl Gate for W<{ u::peek() }> { type Out = u16 }
pub const N: usize = 3
pub const fn index() -> usize { u::peek() - 1 }";
    let qualified = |arg: &str| {
        format!(
            "pub trait Local<A = <d::W<{arg}> as d::Gate>::Out> {{ type X }}
pub struct S {{}}
impl Local<u8> for S {{ type X = u8 }}
pub type Result = <S as Local>::X"
        )
    };
    check_written_trust_sites(
        helper,
        &[
            (
                "projected_adt",
                "pub trait Local<A = <d::S as d::Project>::Out> {}
pub fn f<T: Local>() {}
pub fn g<T: Local>() {}",
                &["1:21"],
            ),
            (
                "changed_adt",
                "pub trait Local<X: d::Project, A = <X as d::Project>::Out> {}
pub fn f<T: Local<d::S>>() {}
pub fn g<T: Local<d::Safe>>() {}",
                &["2:13"],
            ),
            (
                "mixed",
                "pub trait Local<X: d::Project, A = (<d::S as d::Project>::Out, X)> {}
pub fn f<T: Local<d::S>>() {}
pub fn g<T: Local<d::Safe>>() {}",
                &["1:37"],
            ),
            ("literal", &qualified("3"), &["1:21"]),
            ("named", &qualified("d::N"), &["1:21"]),
            (
                "independent",
                &qualified("{ d::index() }"),
                &["1:1", "1:21"],
            ),
            (
                "changed_path",
                "pub trait Local<T: d::Gate, A = <T as d::Gate>::Out> { type X }
pub struct S {}
impl Local<d::W<3>, u8> for S { type X = u8 }
pub type Result = <S as Local<d::W<3>>>::X",
                &["3:6", "4:19"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_preserves_ownership_of_forwarded_trait_arguments() {
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
impl Inner<{ u::peek() }> for S {}
pub struct Bounded<T: Inner<4>> {}
pub trait Forward<A, B = A> {}
pub trait Twice<A, B = (A, A)> {}
pub trait Nested<A, B = (Wrapper<A>, bool)> {}
pub trait Later<A, B = A, C = (B, A)> {}
pub trait Separate<A, B = (A, Bounded<S>)> {}
pub trait Constructor<F: * -> *, A, B = F<A>> {}
pub struct Wrapper<T> {}
pub type Pair<T> = (T,T)
pub trait Diamond<A, B = Pair<Pair<Pair<A>>>> {}
pub trait Id { type Out }
impl<T> Id for T { type Out = T }
pub trait Identity<A: Id, B = <A as Id>::Out> {}
pub trait Add { type Out }
impl Add for S { type Out = Bounded<S> }
pub trait Applied<A: Add, B = <A as Add>::Out> {}",
        &[
            (
                "forwarded",
                "pub trait Local: d::Forward<d::Bounded<d::S>> {}",
                &["1:29"],
            ),
            (
                "twice",
                "pub trait Local: d::Twice<d::Bounded<d::S>> {}",
                &["1:27"],
            ),
            (
                "nested",
                "pub trait Local: d::Nested<d::Bounded<d::S>> {}",
                &["1:28"],
            ),
            (
                "later",
                "pub trait Local: d::Later<d::Bounded<d::S>> {}",
                &["1:27"],
            ),
            (
                "diamond",
                "pub trait Local: d::Diamond<d::Bounded<d::S>> {}",
                &["1:29"],
            ),
            (
                "separate",
                "pub trait Local: d::Separate<d::Bounded<d::S>> {}",
                &["1:18", "1:30"],
            ),
            (
                "constructor",
                "pub trait Local: d::Constructor<d::Bounded, d::S> {}",
                &["1:18"],
            ),
            (
                "identity",
                "pub trait Local: d::Identity<d::Bounded<d::S>> {}",
                &["1:30"],
            ),
            (
                "projected",
                "pub trait Local: d::Applied<d::S> {}",
                &["1:18"],
            ),
        ],
    );
    check_written_trust_sites(
        "pub struct W<const N: usize> {}
pub trait Gate {}
impl Gate for W<3> {}
impl Gate for W<{ u::peek() }> {}
pub struct Guard<T: Gate> {}
pub const fn index() -> usize { 3 }
pub const fn read() -> usize { u::peek() - 1 }",
        &[
            (
                "closed",
                "pub trait Local<A = d::Guard<d::W<{ d::index() }>>> {}
pub fn f<T: Local>() {}
pub fn g<T: Local>() {}",
                &["1:21"],
            ),
            (
                "mixed",
                "pub trait Local<X, A = (X, d::Guard<d::W<{ d::index() }>>)> {}
pub fn f<T: Local<u8>>() {}",
                &["1:28"],
            ),
            (
                "body",
                "pub trait Local<A = d::W<{ d::read() }>> {}
pub fn f<T: Local>() {}",
                &["1:1"],
            ),
            (
                "body_and_bound",
                "pub trait Local<A = d::Guard<d::W<{ d::read() }>>> {}
pub fn f<T: Local>() {}",
                &["1:1", "1:21"],
            ),
            (
                "changed",
                "pub trait Local<const N: usize, A = d::Guard<d::W<N>>> where d::W<N>: d::Gate {}
pub fn f<T: Local<3>>() {}",
                &["1:37", "1:62", "2:13"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_traces_projected_defaults_through_the_selected_parameter() {
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
impl Inner<{ u::peek() }> for S {}
pub struct Bounded<T: Inner<4>> {}
pub trait Id { type Out }
impl<T> Id for T { type Out = T }
pub trait Identity<A = <Bounded<S> as Id>::Out> {}
pub trait Supplied<A: Id, B = <A as Id>::Out> {}
pub trait Pick<R> {
    type Left
    type Right
    type Wrap
    type Erase
    type New
}
impl<L,R> Pick<R> for L {
    type Left = L
    type Right = R
    type Wrap = (L, bool)
    type Erase = u8
    type New = Bounded<S>
}
pub trait Left<A,B = <Bounded<S> as Pick<A>>::Left> {}
pub trait Right<A,B = <Bounded<S> as Pick<A>>::Right> {}
pub trait Wrap<A,B = <Bounded<S> as Pick<A>>::Wrap> {}
pub trait Erase<A,B = <Bounded<S> as Pick<A>>::Erase> {}
pub trait New<A,B = <Bounded<S> as Pick<A>>::New> {}",
        &[
            ("identity", "pub trait Local: d::Identity {}", &["1:18"]),
            ("override", "pub trait Local: d::Identity<u8> {}", &[]),
            (
                "supplied",
                "pub trait Local: d::Supplied<d::Bounded<d::S>> {}",
                &["1:30"],
            ),
            (
                "left",
                "pub trait Local: d::Left<d::Bounded<d::S>> {}",
                &["1:18", "1:26"],
            ),
            (
                "right",
                "pub trait Local: d::Right<d::Bounded<d::S>> {}",
                &["1:27"],
            ),
            ("wrapped", "pub trait Local: d::Wrap<u8> {}", &["1:18"]),
            ("erased", "pub trait Local: d::Erase<u8> {}", &[]),
            ("member", "pub trait Local: d::New<u8> {}", &["1:18"]),
        ],
    );
}

#[test]
fn test_cli_check_keeps_default_evaluations_inside_their_explicit_argument() {
    check_written_trust_sites(
        "pub struct S {}
pub trait Outer<A> {}
pub trait WithOut<T = [u8; u::peek()]> { type Out }
impl WithOut<[u8; 4]> for S { type Out = u8 }",
        &[
            (
                "nested",
                "pub trait Local: d::Outer<<d::S as d::WithOut>::Out> {}",
                &["1:1"],
            ),
            (
                "override",
                "pub trait Local: d::Outer<<d::S as d::WithOut<[u8; 4]>>::Out> {}",
                &[],
            ),
        ],
    );
}

#[test]
fn test_cli_check_retains_the_declaration_of_local_adt_and_alias_default_proofs() {
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
impl Inner<{ u::peek() }> for S {}
pub struct Bounded<T: Inner<4>> {}
pub type A<T = Bounded<S>> = T
pub struct D<T = Bounded<S>> {}",
        &[
            (
                "alias",
                "pub type A<T = d::Bounded<d::S>> = T\npub type B = A",
                &["1:16"],
            ),
            (
                "adt",
                "pub struct A<T = d::Bounded<d::S>> {}\npub type B = A",
                &["1:18"],
            ),
            (
                "alias_changed",
                "pub type A<X: d::Inner<4>, T = d::Bounded<X>> = T\npub type B = A<d::S>",
                &["2:14"],
            ),
            (
                "adt_changed",
                "pub struct A<X: d::Inner<4>, T = d::Bounded<X>> {}\npub type B = A<d::S>",
                &["2:14"],
            ),
            ("foreign_alias", "pub type B = d::A", &["1:14"]),
            ("foreign_adt", "pub type B = d::D", &["1:14"]),
        ],
    );
}

#[test]
fn test_cli_check_uses_the_requesting_package_for_defaults_in_a_selected_member() {
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
impl Inner<{ u::peek() }> for S {}
pub struct Bounded<T: Inner<4>> {}
pub type A<T = Bounded<S>> = T
pub struct D<T = Bounded<S>> {}
pub trait Project { type Out }
impl Project for S { type Out = D }
pub trait AliasProject { type Out }
impl AliasProject for S { type Out = A }
pub trait Override { type Out }
impl Override for S { type Out = D<u8> }",
        &[
            (
                "foreign",
                "pub type A = <d::S as d::Project>::Out",
                &["1:14"],
            ),
            (
                "twice",
                "pub type A = <d::S as d::Project>::Out\npub type B = <d::S as d::Project>::Out",
                &["1:14", "2:14"],
            ),
            (
                "alias",
                "pub type A = <d::S as d::AliasProject>::Out",
                &["1:14"],
            ),
            ("override", "pub type A = <d::S as d::Override>::Out", &[]),
            (
                "local",
                "pub struct D<T = d::Bounded<d::S>> {}
pub trait Project { type Out }
pub struct S {}
impl Project for S { type Out = D }
pub type A = <S as Project>::Out",
                &["1:18"],
            ),
            (
                "local_member",
                "pub trait Project { type Out }
pub struct S {}
impl Project for S { type Out = d::D }
pub type A = <S as Project>::Out",
                &["3:33", "4:14"],
            ),
        ],
    );
}

#[test]
fn test_cli_check_preserves_projected_inputs_across_selected_members() {
    check_written_trust_sites(
        "pub trait Inner<const N: usize> {}
pub struct S {}
impl Inner<{ u::peek() }> for S {}
pub struct Bounded<T: Inner<4>> {}
pub trait Id { type Out }
impl<T> Id for T { type Out = T }
pub trait Erase { type Out }
impl<T> Erase for T { type Out = u8 }
pub trait Relay { type Out }
impl<T: Id> Relay for T { type Out = <T as Id>::Out }
pub trait Discard { type Out }
impl<T: Erase> Discard for T { type Out = <T as Erase>::Out }
pub trait Chain<A = <Bounded<S> as Relay>::Out> {}
pub trait ChainArg<T: Relay, A = <T as Relay>::Out> {}
pub trait ChainErase<A = <Bounded<S> as Discard>::Out> {}
pub trait ChainNested<A = <<Bounded<S> as Id>::Out as Id>::Out> {}",
        &[
            ("chain", "pub trait Local: d::Chain {}", &["1:18"]),
            (
                "explicit",
                "pub trait Local: d::ChainArg<d::Bounded<d::S>> {}",
                &["1:30"],
            ),
            ("erased", "pub trait Local: d::ChainErase {}", &[]),
            ("nested", "pub trait Local: d::ChainNested {}", &["1:18"]),
        ],
    );
}

#[test]
fn test_cli_check_uses_body_assumptions_in_anonymous_header_arguments() {
    let helper = "pub struct Pair {}
pub struct W<const N: usize> {}
pub trait Pack {}
impl Pack for W<4> {}
pub trait Q {}
pub trait Code { const N: usize }
pub struct Key {}
impl Code for Key { const N: usize = 4 }
pub struct Wrap<T> {}
impl<T: Code> Q for Wrap<T> where W<{ read<T>() }>: Pack {}
const fn read<T: Code>() -> usize { T::N }";
    let caller = "pub fn need<T: d::Q>() {}
pub fn f() { need<d::Wrap<d::Key>>() }";
    check_written_trust_sites(
        helper,
        &[
            ("no_caller", "pub fn f() {}", &[]),
            ("generic_call", caller, &[]),
        ],
    );
    check_written_trust_sites(
        &helper.replace(">: Pack {}", ">: Pack, W<{ u::peek() }>: Pack {}"),
        &[("generic_call_sibling", caller, &["2:12", "2:14"])],
    );
    check_written_trust_sites(
        &helper.replace("usize = 4", "usize = u::peek()"),
        &[("unsafe_bound", caller, &["2:12", "2:14"])],
    );
}

#[test]
fn test_cli_test_unsafe_trust_relied_unsafe_impls_and_unused_impls() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };

    write_file("t/fe.toml", "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n");
    write_file(
        "t/src/lib.fe",
        "\
pub unsafe trait PodM { fn tag(self) -> u256 }
pub unsafe trait PodE {}
pub fn peek_m<T: PodM>(_ t: T) -> u256 { 1 }
pub fn peek_e<T: PodE>(_ t: T) -> u256 { 1 }
",
    );

    write_file(
        "u/fe.toml",
        "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n\n[dependencies]\nt = { path = \"../t\" }\n",
    );
    write_file(
        "u/src/lib.fe",
        "\
pub struct EvilM {}
unsafe impl t::PodM for EvilM { fn tag(self) -> u256 { 0 } }
pub struct EvilE {}
unsafe impl t::PodE for EvilE {}
pub fn safe_val() -> u256 { 7 }
",
    );

    // Unused `unsafe impl`s require no trust.
    write_file(
        "app_unused/fe.toml",
        "[ingot]\nname = \"app_unused\"\nversion = \"0.1.0\"\n\n[dependencies]\nt = { path = \"../t\" }\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app_unused/src/lib.fe",
        "#[test]\nfn builds_values() {\n    let _x = u::EvilM {}\n    assert(u::safe_val() == 7)\n}\n",
    );
    let (out, rc) = run_fe_main(&["test", root.join("app_unused").to_str().unwrap()]);
    assert_eq!(rc, 0, "unused unsafe impls should pass:\n{out}");

    // Relied `unsafe impl`s without trust fail with exact reliance diagnostic.
    write_file(
        "app_denied/fe.toml",
        "[ingot]\nname = \"app_denied\"\nversion = \"0.1.0\"\n\n[dependencies]\nt = { path = \"../t\" }\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app_denied/src/lib.fe",
        "#[test]\nfn calls_marker() { assert(t::peek_e(u::EvilE {}) == 1) }\n",
    );
    let (out, rc) = run_fe_main(&["test", root.join("app_denied").to_str().unwrap()]);
    assert_ne!(rc, 0, "expected reliance trust error:\n{out}");
    assert!(
        out.contains(
            "call relies on an `unsafe impl` that `u` wrote, which is not allowed to use unsafe code"
        ) && out.contains("t::peek_e(u::EvilE {})")
            && out.contains("unsafe impl t::PodE for EvilE {}")
            && out.contains(
                "to trust `u`, add `allow_unsafe = true` to its entry under `[dependencies]` in fe.toml"
            ),
        "unexpected reliance diagnostic:\n{out}"
    );

    // Granting `allow_unsafe = true` allows relying on `u`'s `unsafe impl`s.
    write_file(
        "app_allowed/fe.toml",
        "[ingot]\nname = \"app_allowed\"\nversion = \"0.1.0\"\n\n[dependencies]\nt = { path = \"../t\" }\nu = { path = \"../u\", allow_unsafe = true }\n",
    );
    write_file(
        "app_allowed/src/lib.fe",
        "#[test]\nfn calls_trusted_impls() { assert(t::peek_e(u::EvilE {}) + t::peek_m(u::EvilM {}) == 2) }\n",
    );
    let (out, rc) = run_fe_main(&["test", root.join("app_allowed").to_str().unwrap()]);
    assert_eq!(rc, 0, "allowed unsafe impls should pass:\n{out}");
}

#[test]
fn test_cli_test_unsafe_trust_drop_elaboration() {
    let temp = tempdir().expect("tempdir");
    let root = temp.path();

    let write_file = |rel: &str, contents: &str| {
        let path = root.join(rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).expect("mkdir");
        }
        fs::write(path, contents).expect("write file");
    };

    write_file("u/fe.toml", "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n");
    write_file(
        "u/src/lib.fe",
        "\
use core::ops::Drop
pub struct WD {}
impl Drop for WD {
    fn drop(own self) {
        unsafe {}
    }
}
pub fn mk_wd() -> WD { WD {} }

pub struct WE {}
impl Drop for WE {
    fn drop(own self) {
        unsafe {}
    }
}
pub fn mk_we() -> WE { WE {} }

pub struct WF {}
impl Drop for WF {
    fn drop(own self) {
        unsafe {}
    }
}
pub fn mk_wf() -> WF { WF {} }
",
    );

    write_file(
        "app_drop/fe.toml",
        "[ingot]\nname = \"app_drop\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app_drop/src/lib.fe",
        "\
use u::{WD, WE, WF, mk_wd, mk_we, mk_wf}
pub struct Holder { pub w: WE }
#[test]
fn drops_direct() {
    let d = mk_wd()
    assert(true)
}
#[test]
fn drops_holder() {
    let h = Holder { w: mk_we() }
    assert(true)
}
#[test]
fn drops_array() {
    let pair = [mk_wf(), mk_wf()]
    assert(true)
}
",
    );
    let (out, rc) = run_fe_main(&["test", root.join("app_drop").to_str().unwrap()]);
    assert_ne!(rc, 0, "expected drop trust errors:\n{out}");
    assert_eq!(
        out.matches("call reaches unsafe code in `u`, which is not allowed to use it")
            .count(),
        3,
        "expected one trust error per dropped scope:\n{out}"
    );
    for scope in [
        "let d = mk_wd()",
        "let h = Holder { w: mk_we() }",
        "let pair = [mk_wf(), mk_wf()]",
    ] {
        assert!(out.contains(scope), "expected `{scope}` in:\n{out}");
    }

    write_file(
        "app_drop_empty/fe.toml",
        "[ingot]\nname = \"app_drop_empty\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write_file(
        "app_drop_empty/src/lib.fe",
        "use u::WD\n#[test]\nfn drops_empty_array() {\n    let _empty: [WD; 0] = []\n    assert(true)\n}\n",
    );
    let (out, rc) = run_fe_main(&["test", root.join("app_drop_empty").to_str().unwrap()]);
    assert_eq!(rc, 0, "empty array drop should pass:\n{out}");

    write_file(
        "app_drop_allowed/fe.toml",
        "[ingot]\nname = \"app_drop_allowed\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\", allow_unsafe = true }\n",
    );
    write_file(
        "app_drop_allowed/src/lib.fe",
        "use u::mk_wd\n#[test]\nfn drops_allowed() {\n    let _d = mk_wd()\n    assert(true)\n}\n",
    );
    let (out, rc) = run_fe_main(&["test", root.join("app_drop_allowed").to_str().unwrap()]);
    assert_eq!(rc, 0, "allowed drop should pass:\n{out}");
}
