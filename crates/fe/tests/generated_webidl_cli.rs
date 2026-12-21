//! End-to-end CLI and Wasmtime integration tests for `ingots/webidl`,
//! `ingots/json`, `ingots/webgpu_queue`, and `ingots/web_events` using
//! real manifest-declared `.webidl` and `.json` assets.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use tempfile::tempdir;

fn repo_root() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap()
}

fn copy_dir_all(src: &Path, dst: &Path) {
    fs::create_dir_all(dst).unwrap();
    for entry in fs::read_dir(src).unwrap() {
        let entry = entry.unwrap();
        let ty = entry.file_type().unwrap();
        let dest = dst.join(entry.file_name());
        if ty.is_dir() {
            copy_dir_all(&entry.path(), &dest);
        } else {
            fs::copy(entry.path(), dest).unwrap();
        }
    }
}

fn run_fe(args: &[&str], expected_code: i32) -> String {
    let mut cmd = Command::new("timeout");
    cmd.arg("120")
        .arg(env!("CARGO_BIN_EXE_fe"))
        .args(args)
        .env("NO_COLOR", "1");
    let out = cmd.output().expect("run fe binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    let combined = format!("{stdout}{stderr}");
    assert_eq!(
        out.status.code(),
        Some(expected_code),
        "fe {:?} exited with {:?}:\n{}",
        args,
        out.status.code(),
        combined
    );
    combined
}

#[test]
fn webidl_json_and_clients_pass_fe_check_and_fe_test() {
    let root = repo_root();
    for rel in [
        "ingots/webidl",
        "ingots/json",
        "ingots/webgpu_queue",
        "ingots/web_events",
    ] {
        let dir = root.join(rel);
        let dir_s = dir.to_str().unwrap();
        run_fe(&["check", dir_s], 0);
        let out = run_fe(&["test", dir_s], 0);
        assert!(
            out.contains("0 failed") && !out.contains("0 passed"),
            "fe test {rel} must run > 0 tests with 0 failures:\n{out}"
        );
    }
}

#[test]
fn webidl_asset_mutation_custody_and_located_diagnostics() {
    let root = repo_root();
    let tmp = tempdir().unwrap();
    copy_dir_all(&root.join("ingots/webidl"), &tmp.path().join("webidl"));

    let bindings_dir = tmp.path().join("gpu_bindings");
    fs::create_dir_all(bindings_dir.join("src")).unwrap();
    fs::create_dir_all(bindings_dir.join("idl")).unwrap();
    fs::write(
        bindings_dir.join("fe.toml"),
        "[ingot]\nname = \"gpu_bindings\"\nversion = \"0.1.0\"\nassets = [\"idl/device.webidl\"]\n\n[dependencies]\nwebidl = { path = \"../webidl\" }\n",
    )
    .unwrap();
    fs::write(
        bindings_dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use webidl::bind_all_pure

pub struct Bindings {}
impl Generate for Bindings {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        bind_all_pure(open("idl/device.webidl"))
    }
}

pub mod gpu with (Bindings)
pub use gpu::{GPUDevice, GPUDeviceHost}

pub unsafe fn adopt_device(_ slot: u32) -> GPUDevice {
    GPUDevice::from_raw(slot)
}

pub unsafe fn take_device_slot(_ dev: own GPUDevice) -> u32 {
    dev.into_raw()
}
"#,
    )
    .unwrap();

    let dir = tmp.path().join("webidl_cli_probe");
    fs::create_dir_all(dir.join("src")).unwrap();
    fs::write(
        dir.join("fe.toml"),
        "[ingot]\nname = \"webidl_cli_probe\"\nversion = \"0.1.0\"\n\n[dependencies]\ngpu_bindings = { path = \"../gpu_bindings\", allow_unsafe = true }\n",
    )
    .unwrap();
    fs::write(
        dir.join("src/lib.fe"),
        r#"
use gpu_bindings::{GPUDevice, GPUDeviceHost, adopt_device, take_device_slot}

struct MockDeviceHost {
    destroyed: u32,
    released: u32,
}

impl GPUDeviceHost for MockDeviceHost {
    fn destroy(mut self, _ target: ref GPUDevice) {
        self.destroyed += 1
    }

    fn release(mut self, _ target: own GPUDevice) {
        let _ = unsafe { take_device_slot(target) }
        self.released += 1
    }
}

#[test]
fn generated_gpu_device() {
    var host = MockDeviceHost { destroyed: 0, released: 0 }
    let d = unsafe { adopt_device(1) }
    host.destroy(ref d)
    host.release(d)
    assert(host.destroyed == 1 && host.released == 1)
}
"#,
    )
    .unwrap();

    // 1. Valid `.webidl` asset passes check and test.
    fs::write(
        bindings_dir.join("idl/device.webidl"),
        "interface GPUDevice {\n  undefined destroy();\n};\n",
    )
    .unwrap();
    run_fe(&["check", dir.to_str().unwrap()], 0);
    let test_out = run_fe(&["test", dir.to_str().unwrap()], 0);
    assert!(
        test_out.contains("generated_gpu_device") && test_out.contains("1 passed; 0 failed"),
        "unexpected test output:\n{test_out}"
    );

    // 2. Editing the real `.webidl` asset to add a parameter invalidates the consumer.
    fs::write(
        bindings_dir.join("idl/device.webidl"),
        "interface GPUDevice {\n  undefined destroy(unsigned long code);\n};\n",
    )
    .unwrap();
    let mutated = run_fe(&["check", dir.to_str().unwrap()], 1);
    assert!(
        mutated.contains("destroy")
            || mutated.contains("argument")
            || mutated.contains("parameter"),
        "expected signature mismatch after editing device.webidl:\n{mutated}"
    );

    // 3. Located `(line, col)` diagnostics on malformed `.webidl` assets.
    for (case_name, bad_idl, expected_substr) in [
        (
            "writable_attribute",
            "interface GPUDevice {\n  attribute unsigned long count;\n};\n",
            "webidl error at line 2, col 3: writable attributes are not supported",
        ),
        (
            "dangling_partial",
            "interface GPUDevice {};\npartial interface Missing {\n  undefined ping();\n};\n",
            "webidl error at line 2, col 19: dangling `partial interface`",
        ),
        (
            "unsupported_type",
            "interface GPUDevice {\n  undefined setRate(double hz);\n};\n",
            "webidl error at line 2, col 21: unsupported Web IDL type",
        ),
        (
            "mixin_collision",
            "interface GPUDevice {\n  undefined ping();\n};\ninterface mixin Extra {\n  undefined ping();\n};\nGPUDevice includes Extra;\n",
            "webidl error at line 5, col 13: duplicate member name",
        ),
        (
            "cross_interface_release_collision_trailing_underscore",
            "interface A_ {};\ninterface A {\n  undefined _release();\n};\n",
            "canonical Wasm import collision with synthetic `release`",
        ),
        (
            "cross_interface_release_collision_double_underscore",
            "interface A__B {};\ninterface A {\n  undefined b__release();\n};\n",
            "canonical Wasm import collision with synthetic `release`",
        ),
    ] {
        fs::write(bindings_dir.join("idl/device.webidl"), bad_idl).unwrap();
        let diag = run_fe(&["check", bindings_dir.to_str().unwrap()], 1);
        assert!(
            diag.contains(expected_substr),
            "case `{case_name}` expected `{expected_substr}`, got:\n{diag}"
        );
    }

    // 4. External caller cannot forge handle via `pub(ingot)` `from_raw`.
    fs::write(
        bindings_dir.join("idl/device.webidl"),
        "interface GPUDevice {\n  undefined destroy();\n};\n",
    )
    .unwrap();
    let forge_dir = tmp.path().join("forge_probe");
    fs::create_dir_all(forge_dir.join("src")).unwrap();
    fs::write(
        forge_dir.join("fe.toml"),
        "[ingot]\nname = \"forge_probe\"\nversion = \"0.1.0\"\n\n[dependencies]\ngpu_bindings = { path = \"../gpu_bindings\" }\n",
    )
    .unwrap();
    fs::write(
        forge_dir.join("src/lib.fe"),
        "use gpu_bindings::GPUDevice\npub fn forge() -> GPUDevice { GPUDevice::from_raw(99) }\n",
    )
    .unwrap();
    let forge_diag = run_fe(&["check", forge_dir.to_str().unwrap()], 1);
    assert!(
        forge_diag.contains("from_raw")
            || forge_diag.contains("private")
            || forge_diag.contains("not visible"),
        "expected custody denial on from_raw:\n{forge_diag}"
    );

    // 5. Fast-path and fallback-path `bind_all_pure` emit identical `ref self`
    //    signatures for `readonly attribute` getters (and accept `)` in comment).
    let parity_bindings = tmp.path().join("attr_parity_bindings");
    fs::create_dir_all(parity_bindings.join("src")).unwrap();
    fs::create_dir_all(parity_bindings.join("idl")).unwrap();
    fs::write(
        parity_bindings.join("fe.toml"),
        "[ingot]\nname = \"attr_parity_bindings\"\nversion = \"0.1.0\"\nassets = [\"idl/fast.webidl\", \"idl/fallback.webidl\"]\n\n[dependencies]\nwebidl = { path = \"../webidl\" }\n",
    )
    .unwrap();
    fs::write(
        parity_bindings.join("idl/fast.webidl"),
        "interface FastMeter {\n  readonly attribute unsigned long ticks;\n  undefined poke(optional unsigned long mode = 1 /* ) */);\n};\n",
    )
    .unwrap();
    fs::write(
        parity_bindings.join("idl/fallback.webidl"),
        "interface FallbackMeter {\n  readonly attribute unsigned long ticks;\n};\npartial interface FallbackMeter {\n  undefined poke(optional unsigned long mode = 1 /* ) */);\n};\n",
    )
    .unwrap();
    fs::write(
        parity_bindings.join("src/lib.fe"),
        r#"
use core::asset::{Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use webidl::bind_all_pure

pub struct FastGen {}
impl Generate for FastGen {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        bind_all_pure(open("idl/fast.webidl"))
    }
}

pub struct FallbackGen {}
impl Generate for FallbackGen {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        bind_all_pure(open("idl/fallback.webidl"))
    }
}

pub mod fast with (FastGen)
pub mod fallback with (FallbackGen)

pub fn make_fast(_ slot: u32) -> fast::FastMeter {
    fast::FastMeter::from_raw(slot)
}

pub fn make_fallback(_ slot: u32) -> fallback::FallbackMeter {
    fallback::FallbackMeter::from_raw(slot)
}

pub fn read_fast(_ m: ref fast::FastMeter) -> u32 {
    m.raw_slot()
}

pub fn read_fallback(_ m: ref fallback::FallbackMeter) -> u32 {
    m.raw_slot()
}

pub fn drop_fast(_ m: own fast::FastMeter) {
    let _ = m.into_raw()
}

pub fn drop_fallback(_ m: own fallback::FallbackMeter) {
    let _ = m.into_raw()
}
"#,
    )
    .unwrap();

    let parity_app = tmp.path().join("attr_parity_app");
    fs::create_dir_all(parity_app.join("src")).unwrap();
    fs::write(
        parity_app.join("fe.toml"),
        "[ingot]\nname = \"attr_parity_app\"\nversion = \"0.1.0\"\n\n[dependencies]\nattr_parity_bindings = { path = \"../attr_parity_bindings\" }\n",
    )
    .unwrap();
    fs::write(
        parity_app.join("src/lib.fe"),
        r#"
use attr_parity_bindings::{
    drop_fallback, drop_fast, fallback, fast, make_fallback, make_fast, read_fallback, read_fast,
}
use attr_parity_bindings::fallback::FallbackMeterHost
use attr_parity_bindings::fast::FastMeterHost

struct FastHost {}
struct FallbackHost {}

impl FastMeterHost for FastHost {
    fn ticks(ref self, _ target: ref fast::FastMeter) -> u32 {
        read_fast(target)
    }
    fn poke(mut self, _ target: ref fast::FastMeter, _ mode: u32) {}
    fn release(mut self, _ target: own fast::FastMeter) {
        drop_fast(target)
    }
}

impl FallbackMeterHost for FallbackHost {
    fn ticks(ref self, _ target: ref fallback::FallbackMeter) -> u32 {
        read_fallback(target)
    }
    fn poke(mut self, _ target: ref fallback::FallbackMeter, _ mode: u32) {}
    fn release(mut self, _ target: own fallback::FallbackMeter) {
        drop_fallback(target)
    }
}

#[test]
fn fast_and_fallback_readonly_attrs_both_use_ref_self() {
    var fast_host = FastHost {}
    var fallback_host = FallbackHost {}
    let a = make_fast(11)
    let b = make_fallback(22)
    assert(fast_host.ticks(a) == 11)
    assert(fallback_host.ticks(b) == 22)
    fast_host.poke(a, 1)
    fallback_host.poke(b, 2)
    fast_host.release(a)
    fallback_host.release(b)
}
"#,
    )
    .unwrap();
    let parity_out = run_fe(&["test", parity_app.to_str().unwrap()], 0);
    assert!(
        parity_out.contains("fast_and_fallback_readonly_attrs_both_use_ref_self")
            && parity_out.contains("1 passed; 0 failed"),
        "expected fast/fallback readonly attribute parity test to pass:\n{parity_out}"
    );
}

#[test]
fn json_abi_asset_consumer_generates_typed_items_and_rejects_malformed() {
    let root = repo_root();
    let tmp = tempdir().unwrap();
    copy_dir_all(&root.join("ingots/json"), &tmp.path().join("json"));

    let app_dir = tmp.path().join("abi_consumer");
    fs::create_dir_all(app_dir.join("src")).unwrap();
    fs::create_dir_all(app_dir.join("abi")).unwrap();
    fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"abi_consumer\"\nversion = \"0.1.0\"\nassets = [\"abi/erc20.json\"]\n\n[dependencies]\njson = { path = \"../json\" }\n",
    )
    .unwrap();
    fs::write(
        app_dir.join("abi/erc20.json"),
        r#"[
  {
    "type": "function",
    "name": "transfer",
    "inputs": [
      { "name": "to", "type": "address" },
      { "name": "amount", "type": "uint256" }
    ],
    "outputs": [
      { "name": "", "type": "bool" }
    ]
  },
  {
    "type": "function",
    "name": "balanceOf",
    "inputs": [
      { "name": "owner", "type": "address" }
    ],
    "outputs": [
      { "name": "", "type": "uint256" }
    ]
  },
  {
    "type": "event",
    "name": "Transfer",
    "inputs": []
  }
]"#,
    )
    .unwrap();
    fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use json::generate_abi_summary

pub struct Erc20Abi {}
impl Generate for Erc20Abi {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        generate_abi_summary(open("abi/erc20.json"))
    }
}

pub mod erc20 with (Erc20Abi)

static_assert(erc20::ABI_FUNCTION_COUNT == 2)

#[test]
fn verifies_generated_erc20_abi_arities() {
    let (t_in, t_out) = erc20::transfer()
    let (b_in, b_out) = erc20::balanceOf()
    assert(t_in == 2 && t_out == 1)
    assert(b_in == 1 && b_out == 1)
}
"#,
    )
    .unwrap();

    let out = run_fe(&["test", app_dir.to_str().unwrap()], 0);
    assert!(
        out.contains("verifies_generated_erc20_abi_arities") && out.contains("1 passed; 0 failed"),
        "expected passing ABI JSON consumer test:\n{out}"
    );

    // Malformed `.json` assets produce located `(line, col)` diagnostics.
    for (case_name, bad_json, expected_substr) in [
        (
            "missing_comma",
            "[\n  { \"type\": \"function\" \"name\": \"broken\" }\n]\n",
            "json error at line 2,",
        ),
        (
            "trailing_garbage_after_empty_root",
            "[] trailing garbage\n",
            "unexpected trailing content after JSON root",
        ),
        (
            "trailing_garbage_after_root",
            "[{\"type\":\"event\",\"name\":\"E\",\"inputs\":[]}] trailing\n",
            "unexpected trailing content after JSON root",
        ),
        (
            "mismatched_nested_brackets",
            "[{\"extra\":[}]",
            "json error at line 1,",
        ),
        (
            "invalid_primitive_trueee",
            "[{\"extra\":trueee}]",
            "unexpected trailing character after JSON literal",
        ),
        (
            "invalid_number_123abc",
            "[{\"extra\":123abc}]",
            "unexpected trailing character in JSON number",
        ),
        (
            "invalid_escape_q",
            "[{\"extra\":\"bad\\qescape\"}]",
            "invalid escape sequence in JSON string",
        ),
        (
            "invalid_unicode_escape",
            "[{\"extra\":\"bad\\uZZZ1\"}]",
            "invalid hex digit in JSON unicode escape",
        ),
        (
            "raw_control_char_in_string",
            "[{\"extra\":\"raw\x01ctrl\"}]",
            "unescaped control character in JSON string",
        ),
    ] {
        fs::write(app_dir.join("abi/erc20.json"), bad_json).unwrap();
        let bad = run_fe(&["check", app_dir.to_str().unwrap()], 1);
        assert!(
            bad.contains(expected_substr),
            "case `{case_name}` expected `{expected_substr}`, got:\n{bad}"
        );
    }
}

#[cfg(feature = "wasm")]
mod wasm_execution {
    use super::*;
    use std::collections::HashSet;
    use wasmtime::{Engine, ExternType, Linker, Module, Store};

    fn build_wasm_ingot(dir: &Path, name: &str) -> Vec<u8> {
        let out_dir = dir.join("out");
        run_fe(
            &[
                "build",
                "--backend",
                "wasm",
                "--out-dir",
                out_dir.to_str().unwrap(),
                dir.to_str().unwrap(),
            ],
            0,
        );
        let wasm_path: PathBuf = out_dir.join(format!("{name}.wasm"));
        fs::read(&wasm_path).unwrap_or_else(|e| panic!("read {}: {e}", wasm_path.display()))
    }

    fn import_section(module: &Module) -> Vec<(String, String, String)> {
        let mut imps = Vec::new();
        for imp in module.imports() {
            let ExternType::Func(ft) = imp.ty() else {
                continue;
            };
            let params: Vec<_> = ft.params().map(|p| format!("{p}")).collect();
            let results: Vec<_> = ft.results().map(|r| format!("{r}")).collect();
            imps.push((
                imp.module().to_string(),
                imp.name().to_string(),
                format!("{}->{}", params.join(","), results.join(",")),
            ));
        }
        imps.sort();
        imps
    }

    fn module_imports_revert(module: &Module) -> bool {
        module
            .imports()
            .any(|imp| imp.module() == "env" && imp.name() == "__fe_revert")
    }

    #[test]
    fn webgpu_queue_and_web_events_mock_host_and_wasmtime_parity() {
        let root = repo_root();
        let tmp = tempdir().unwrap();
        copy_dir_all(&root.join("ingots/webidl"), &tmp.path().join("webidl"));
        copy_dir_all(
            &root.join("ingots/webgpu_queue"),
            &tmp.path().join("webgpu_queue"),
        );
        copy_dir_all(
            &root.join("ingots/web_events"),
            &tmp.path().join("web_events"),
        );

        // 1. Pure-Fe mock hosts execute the same workflows on EVM `fe test`.
        let mock_dir = tmp.path().join("mock_clients");
        fs::create_dir_all(mock_dir.join("src")).unwrap();
        fs::write(
            mock_dir.join("fe.toml"),
            "[ingot]\nname = \"mock_clients\"\nversion = \"0.1.0\"\n\n[dependencies]\nwebgpu_queue = { path = \"../webgpu_queue\", allow_unsafe = true }\nweb_events = { path = \"../web_events\", allow_unsafe = true }\n",
        )
        .unwrap();
        fs::write(
            mock_dir.join("src/lib.fe"),
            r#"
use web_events::{
    Event, EventHost, EventTarget, EventTargetHost, HTMLElement, HTMLElementHost, adopt_event,
    adopt_event_target, adopt_html_element, take_event_slot, take_event_target_slot,
    take_html_element_slot, wire_and_focus,
}
use webgpu_queue::{
    GPUBuffer, GPUBufferHost, GPUCommandBuffer, GPUCommandBufferHost, GPUQueue, GPUQueueHost,
    Pending, adopt_buffer, adopt_command_buffer, adopt_pending, adopt_queue, issue_and_finish,
    take_buffer_slot, take_command_buffer_slot, take_queue_slot,
}

struct MockHost {
    count: usize,
    log: [u32; 8],
}

impl MockHost {
    fn new() -> Self {
        Self { count: 0, log: [0; 8] }
    }

    fn push(mut self, _ code: u32) {
        self.log[self.count] = code
        self.count += 1
    }
}

impl GPUQueueHost for MockHost {
    fn submit(mut self, _ target: ref GPUQueue, _ command_buffer: ref GPUCommandBuffer) {
        self.push(101)
    }

    fn release(mut self, _ target: own GPUQueue) {
        let _ = unsafe { take_queue_slot(target) }
        self.push(105)
    }
}

impl GPUCommandBufferHost for MockHost {
    fn release(mut self, _ target: own GPUCommandBuffer) {
        let _ = unsafe { take_command_buffer_slot(target) }
        self.push(104)
    }
}

impl GPUBufferHost for MockHost {
    fn map_async(
        mut self,
        _ target: ref GPUBuffer,
        _ mode: u32,
        _ offset: u64,
        _ size: u64,
    ) -> Pending<()> {
        self.push(102)
        unsafe { adopt_pending(1) }
    }

    fn unmap(mut self, _ target: ref GPUBuffer) {
        self.push(103)
    }

    fn release(mut self, _ target: own GPUBuffer) {
        let _ = unsafe { take_buffer_slot(target) }
        self.push(106)
    }
}

impl EventTargetHost for MockHost {
    fn add_event_listener(mut self, _ target: ref EventTarget, _ kind: u32, _ handler: u32) {
        self.push(201)
    }

    fn remove_event_listener(mut self, _ target: ref EventTarget, _ kind: u32, _ handler: u32) {
        self.push(204)
    }

    fn release(mut self, _ target: own EventTarget) {
        let _ = unsafe { take_event_target_slot(target) }
        self.push(205)
    }
}

impl EventHost for MockHost {
    fn prevent_default(mut self, _ target: ref Event) {
        self.push(202)
    }

    fn release(mut self, _ target: own Event) {
        let _ = unsafe { take_event_slot(target) }
        self.push(206)
    }
}

impl HTMLElementHost for MockHost {
    fn focus(mut self, _ target: ref HTMLElement, _ prevent_scroll: bool) {
        self.push(203)
    }

    fn release(mut self, _ target: own HTMLElement) {
        let _ = unsafe { take_html_element_slot(target) }
        self.push(207)
    }
}

#[test]
fn pure_fe_mock_hosts_match_expected_lifecycle_trace() {
    var q_host = MockHost::new()
    var c_host = MockHost::new()
    var b_host = MockHost::new()
    let q = unsafe { adopt_queue(1) }
    let c = unsafe { adopt_command_buffer(3) }
    let b = unsafe { adopt_buffer(2) }
    let next = with (GPUQueueHost = q_host, GPUCommandBufferHost = c_host, GPUBufferHost = b_host) {
        issue_and_finish(ref q, c, b, 2, 64)
    }
    q_host.release(q)
    assert(next == 4)
    assert(q_host.count == 2 && q_host.log[0] == 101 && q_host.log[1] == 105)
    assert(c_host.count == 1 && c_host.log[0] == 104)
    assert(b_host.count == 3 && b_host.log[0] == 102 && b_host.log[1] == 103 && b_host.log[2] == 106)

    var t_host = MockHost::new()
    var e_host = MockHost::new()
    var h_host = MockHost::new()
    let t = unsafe { adopt_event_target(10) }
    let e = unsafe { adopt_event(20) }
    let h = unsafe { adopt_html_element(30) }
    let res = with (EventTargetHost = t_host, EventHost = e_host, HTMLElementHost = h_host) {
        wire_and_focus(t, e, h)
    }
    assert(res == 1)
    assert(t_host.count == 3 && t_host.log[0] == 201 && t_host.log[1] == 204 && t_host.log[2] == 205)
    assert(e_host.count == 2 && e_host.log[0] == 202 && e_host.log[1] == 206)
    assert(h_host.count == 2 && h_host.log[0] == 203 && h_host.log[1] == 207)
}
"#,
        )
        .unwrap();
        let mock_out = run_fe(&["test", mock_dir.to_str().unwrap()], 0);
        assert!(
            mock_out.contains("pure_fe_mock_hosts_match_expected_lifecycle_trace")
                && mock_out.contains("1 passed; 0 failed"),
            "pure-Fe mock host test failed:\n{mock_out}"
        );

        // 2. Build Wasm consumer and verify complete import section and Wasmtime trace parity.
        let dir = tmp.path().join("wasm_clients");
        fs::create_dir_all(dir.join("src")).unwrap();
        fs::write(
            dir.join("fe.toml"),
            "[ingot]\nname = \"wasm_clients\"\nversion = \"0.1.0\"\ntarget = \"wasm\"\n\n[dependencies]\nwebgpu_queue = { path = \"../webgpu_queue\", allow_unsafe = true }\nweb_events = { path = \"../web_events\", allow_unsafe = true }\n",
        )
        .unwrap();
        fs::write(
            dir.join("src/lib.fe"),
            r#"
use web_events::{
    Event, EventHost, EventTarget, EventTargetHost, HTMLElement, HTMLElementHost, adopt_event,
    adopt_event_target, adopt_html_element, wasm_add_event_listener, wasm_focus,
    wasm_prevent_default, wasm_release_event, wasm_release_event_target,
    wasm_release_html_element, wasm_remove_event_listener, wire_and_focus,
}
use webgpu_queue::{
    GPUBuffer, GPUBufferHost, GPUCommandBuffer, GPUCommandBufferHost, GPUQueue, GPUQueueHost,
    Pending, adopt_buffer, adopt_command_buffer, adopt_queue, issue_and_finish,
    wasm_buffer_map_async, wasm_buffer_release, wasm_buffer_unmap, wasm_command_buffer_release,
    wasm_queue_release, wasm_queue_submit,
}

pub struct WasmGpuHost {}

impl GPUQueueHost for WasmGpuHost {
    fn submit(mut self, _ target: ref GPUQueue, _ command_buffer: ref GPUCommandBuffer) {
        wasm_queue_submit(target, command_buffer)
    }

    fn release(mut self, _ target: own GPUQueue) {
        wasm_queue_release(target)
    }
}

impl GPUCommandBufferHost for WasmGpuHost {
    fn release(mut self, _ target: own GPUCommandBuffer) {
        wasm_command_buffer_release(target)
    }
}

impl GPUBufferHost for WasmGpuHost {
    fn map_async(
        mut self,
        _ target: ref GPUBuffer,
        _ mode: u32,
        _ offset: u64,
        _ size: u64,
    ) -> Pending<()> {
        wasm_buffer_map_async(target, mode, offset, size)
    }

    fn unmap(mut self, _ target: ref GPUBuffer) {
        wasm_buffer_unmap(target)
    }

    fn release(mut self, _ target: own GPUBuffer) {
        wasm_buffer_release(target)
    }
}

pub struct WasmEventHost {}

impl EventTargetHost for WasmEventHost {
    fn add_event_listener(mut self, _ target: ref EventTarget, _ kind: u32, _ handler: u32) {
        wasm_add_event_listener(target, kind, handler)
    }

    fn remove_event_listener(mut self, _ target: ref EventTarget, _ kind: u32, _ handler: u32) {
        wasm_remove_event_listener(target, kind, handler)
    }

    fn release(mut self, _ target: own EventTarget) {
        wasm_release_event_target(target)
    }
}

impl EventHost for WasmEventHost {
    fn prevent_default(mut self, _ target: ref Event) {
        wasm_prevent_default(target)
    }

    fn release(mut self, _ target: own Event) {
        wasm_release_event(target)
    }
}

impl HTMLElementHost for WasmEventHost {
    fn focus(mut self, _ target: ref HTMLElement, _ prevent_scroll: bool) {
        wasm_focus(target, prevent_scroll)
    }

    fn release(mut self, _ target: own HTMLElement) {
        wasm_release_html_element(target)
    }
}

#[unsafe(export)]
pub fn run_gpu(_ ready: u32, _ bytes: u64) -> u32 {
    var q_host = WasmGpuHost {}
    var c_host = WasmGpuHost {}
    var b_host = WasmGpuHost {}
    let q = unsafe { adopt_queue(1) }
    let c = unsafe { adopt_command_buffer(3) }
    let b = unsafe { adopt_buffer(2) }
    let next = with (GPUQueueHost = q_host, GPUCommandBufferHost = c_host, GPUBufferHost = b_host) {
        issue_and_finish(ref q, c, b, ready, bytes)
    }
    q_host.release(q)
    next
}

#[unsafe(export)]
pub fn run_events() -> u32 {
    var t_host = WasmEventHost {}
    var e_host = WasmEventHost {}
    var h_host = WasmEventHost {}
    let t = unsafe { adopt_event_target(10) }
    let e = unsafe { adopt_event(20) }
    let h = unsafe { adopt_html_element(30) }
    with (EventTargetHost = t_host, EventHost = e_host, HTMLElementHost = h_host) {
        wire_and_focus(t, e, h)
    }
}
"#,
        )
        .unwrap();

        let bytes = build_wasm_ingot(&dir, "wasm_clients");
        let engine = Engine::default();
        let module = Module::new(&engine, &bytes).unwrap();
        let imps = import_section(&module);
        let mut expected_imps = vec![
            (
                "env".into(),
                "webidl__event__prevent_default".into(),
                "i32->".into(),
            ),
            (
                "env".into(),
                "webidl__event__release".into(),
                "i32->".into(),
            ),
            (
                "env".into(),
                "webidl__event_target__add_event_listener".into(),
                "i32,i32,i32->".into(),
            ),
            (
                "env".into(),
                "webidl__event_target__release".into(),
                "i32->".into(),
            ),
            (
                "env".into(),
                "webidl__event_target__remove_event_listener".into(),
                "i32,i32,i32->".into(),
            ),
            (
                "env".into(),
                "webidl__gpu_buffer__map_async".into(),
                "i32,i32,i64,i64->i32".into(),
            ),
            (
                "env".into(),
                "webidl__gpu_buffer__release".into(),
                "i32->".into(),
            ),
            (
                "env".into(),
                "webidl__gpu_buffer__unmap".into(),
                "i32->".into(),
            ),
            (
                "env".into(),
                "webidl__gpu_command_buffer__release".into(),
                "i32->".into(),
            ),
            (
                "env".into(),
                "webidl__gpu_queue__release".into(),
                "i32->".into(),
            ),
            (
                "env".into(),
                "webidl__gpu_queue__submit".into(),
                "i32,i32->".into(),
            ),
            (
                "env".into(),
                "webidl__html_element__focus".into(),
                "i32,i32->".into(),
            ),
            (
                "env".into(),
                "webidl__html_element__release".into(),
                "i32->".into(),
            ),
        ];
        if module_imports_revert(&module) {
            expected_imps.push(("env".into(), "__fe_revert".into(), "i32,i32->".into()));
        }
        expected_imps.sort();
        assert_eq!(
            imps, expected_imps,
            "complete Wasm import set mismatch for webgpu_queue + web_events"
        );

        #[derive(Default)]
        struct HostTrace {
            live_slots: HashSet<u32>,
            events: Vec<String>,
        }
        let mut linker = Linker::new(&engine);
        if module_imports_revert(&module) {
            linker
                .func_wrap("env", "__fe_revert", |_: i32, _: i32| {})
                .unwrap();
        }
        linker
            .func_wrap(
                "env",
                "webidl__gpu_queue__submit",
                |mut c: wasmtime::Caller<'_, HostTrace>,
                 q: i32,
                 cmd: i32|
                 -> Result<(), wasmtime::Error> {
                    if !c.data().live_slots.contains(&(q as u32))
                        || !c.data().live_slots.contains(&(cmd as u32))
                    {
                        return Err(wasmtime::Error::msg("stale GPU handle in submit"));
                    }
                    c.data_mut().events.push(format!("submit({q},{cmd})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__gpu_queue__release",
                |mut c: wasmtime::Caller<'_, HostTrace>, q: i32| -> Result<(), wasmtime::Error> {
                    if !c.data_mut().live_slots.remove(&(q as u32)) {
                        return Err(wasmtime::Error::msg("stale GPUQueue release"));
                    }
                    c.data_mut().events.push(format!("rel_q({q})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__gpu_command_buffer__release",
                |mut c: wasmtime::Caller<'_, HostTrace>, cmd: i32| -> Result<(), wasmtime::Error> {
                    if !c.data_mut().live_slots.remove(&(cmd as u32)) {
                        return Err(wasmtime::Error::msg("stale GPUCommandBuffer release"));
                    }
                    c.data_mut().events.push(format!("rel_c({cmd})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__gpu_buffer__map_async",
                |mut c: wasmtime::Caller<'_, HostTrace>,
                 b: i32,
                 m: i32,
                 off: i64,
                 sz: i64|
                 -> Result<i32, wasmtime::Error> {
                    if !c.data().live_slots.contains(&(b as u32)) {
                        return Err(wasmtime::Error::msg("stale GPUBuffer map_async"));
                    }
                    c.data_mut().events.push(format!("map({b},{m},{off},{sz})"));
                    Ok(1)
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__gpu_buffer__unmap",
                |mut c: wasmtime::Caller<'_, HostTrace>, b: i32| -> Result<(), wasmtime::Error> {
                    if !c.data().live_slots.contains(&(b as u32)) {
                        return Err(wasmtime::Error::msg("stale GPUBuffer unmap"));
                    }
                    c.data_mut().events.push(format!("unmap({b})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__gpu_buffer__release",
                |mut c: wasmtime::Caller<'_, HostTrace>, b: i32| -> Result<(), wasmtime::Error> {
                    if !c.data_mut().live_slots.remove(&(b as u32)) {
                        return Err(wasmtime::Error::msg("stale GPUBuffer release"));
                    }
                    c.data_mut().events.push(format!("rel_b({b})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__event_target__add_event_listener",
                |mut c: wasmtime::Caller<'_, HostTrace>,
                 t: i32,
                 k: i32,
                 h: i32|
                 -> Result<(), wasmtime::Error> {
                    if !c.data().live_slots.contains(&(t as u32)) {
                        return Err(wasmtime::Error::msg("stale EventTarget add"));
                    }
                    c.data_mut().events.push(format!("add({t},{k},{h})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__event_target__remove_event_listener",
                |mut c: wasmtime::Caller<'_, HostTrace>,
                 t: i32,
                 k: i32,
                 h: i32|
                 -> Result<(), wasmtime::Error> {
                    if !c.data().live_slots.contains(&(t as u32)) {
                        return Err(wasmtime::Error::msg("stale EventTarget remove"));
                    }
                    c.data_mut().events.push(format!("rem({t},{k},{h})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__event_target__release",
                |mut c: wasmtime::Caller<'_, HostTrace>, t: i32| -> Result<(), wasmtime::Error> {
                    if !c.data_mut().live_slots.remove(&(t as u32)) {
                        return Err(wasmtime::Error::msg("stale EventTarget release"));
                    }
                    c.data_mut().events.push(format!("rel_t({t})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__event__prevent_default",
                |mut c: wasmtime::Caller<'_, HostTrace>, e: i32| -> Result<(), wasmtime::Error> {
                    if !c.data().live_slots.contains(&(e as u32)) {
                        return Err(wasmtime::Error::msg("stale Event prevent_default"));
                    }
                    c.data_mut().events.push(format!("prevent({e})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__event__release",
                |mut c: wasmtime::Caller<'_, HostTrace>, e: i32| -> Result<(), wasmtime::Error> {
                    if !c.data_mut().live_slots.remove(&(e as u32)) {
                        return Err(wasmtime::Error::msg("stale Event release"));
                    }
                    c.data_mut().events.push(format!("rel_e({e})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__html_element__focus",
                |mut c: wasmtime::Caller<'_, HostTrace>,
                 h: i32,
                 ps: i32|
                 -> Result<(), wasmtime::Error> {
                    if !c.data().live_slots.contains(&(h as u32)) {
                        return Err(wasmtime::Error::msg("stale HTMLElement focus"));
                    }
                    c.data_mut().events.push(format!("focus({h},{ps})"));
                    Ok(())
                },
            )
            .unwrap();
        linker
            .func_wrap(
                "env",
                "webidl__html_element__release",
                |mut c: wasmtime::Caller<'_, HostTrace>, h: i32| -> Result<(), wasmtime::Error> {
                    if !c.data_mut().live_slots.remove(&(h as u32)) {
                        return Err(wasmtime::Error::msg("stale HTMLElement release"));
                    }
                    c.data_mut().events.push(format!("rel_h({h})"));
                    Ok(())
                },
            )
            .unwrap();

        let mut trace = HostTrace::default();
        for slot in [1, 2, 3, 10, 20, 30] {
            trace.live_slots.insert(slot);
        }
        let mut store = Store::new(&engine, trace);
        let inst = linker.instantiate(&mut store, &module).unwrap();
        let run_gpu = inst
            .get_typed_func::<(i32, i64), i32>(&mut store, "run_gpu")
            .unwrap();
        assert_eq!(run_gpu.call(&mut store, (2, 64)).unwrap(), 4);
        let run_events = inst
            .get_typed_func::<(), i32>(&mut store, "run_events")
            .unwrap();
        assert_eq!(run_events.call(&mut store, ()).unwrap(), 1);
        assert_eq!(
            store.data().events,
            vec![
                "submit(1,3)",
                "map(2,1,0,64)",
                "unmap(2)",
                "rel_c(3)",
                "rel_b(2)",
                "rel_q(1)",
                "add(10,1,99)",
                "prevent(20)",
                "focus(30,1)",
                "rem(10,1,99)",
                "rel_t(10)",
                "rel_e(20)",
                "rel_h(30)",
            ]
        );
        // Re-running against retired handles must fail (stale-handle refusal).
        assert!(
            run_gpu.call(&mut store, (2, 64)).is_err(),
            "expected stale GPU handle reuse to fail"
        );
        assert!(
            run_events.call(&mut store, ()).is_err(),
            "expected stale DOM handle reuse to fail"
        );
    }
}
