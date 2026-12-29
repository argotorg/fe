use std::fmt::Write;
use std::path::Path;
use std::{fs, process::Command};

const GENERATOR: &str = r#"use core::asset::{Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use webidl::bind_all

struct Both {}
impl Generate for Both {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let (handles, host) = bind_all(open("test.webidl"))
        quote {
            pub mod view { ${..handles} }
            pub mod env { ${..host} }
        }
    }
}
mod api with (Both)
"#;

fn check(gauges: usize, suffix: &str, consumer: &str) -> (bool, String) {
    let dir = tempfile::tempdir().unwrap();
    let ingots = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../ingots");
    // Fe manifests resolve dependencies relative to the consumer.
    for name in ["byte_source", "webidl"] {
        let src = ingots.join(name);
        let dst = dir.path().join(name);
        fs::create_dir_all(dst.join("src")).unwrap();
        fs::copy(src.join("fe.toml"), dst.join("fe.toml")).unwrap();
        for file in fs::read_dir(src.join("src")).unwrap() {
            let file = file.unwrap();
            fs::copy(file.path(), dst.join("src").join(file.file_name())).unwrap();
        }
    }
    let root = dir.path().join("consumer");
    let manifest = r#"[ingot]
name = "interface_boundary"
version = "0.1.0"
assets = ["test.webidl"]

[dependencies]
webidl = { path = "../webidl" }
"#;
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(root.join("fe.toml"), manifest).unwrap();
    fs::write(root.join("src/lib.fe"), format!("{GENERATOR}\n{consumer}")).unwrap();

    let mut asset = String::new();
    for index in 0..gauges {
        writeln!(asset, "interface Gauge{index} {{}};").unwrap();
    }
    asset.push_str("interface Meter {};\n");
    asset.push_str(suffix);
    fs::write(root.join("test.webidl"), asset).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["--color", "never", "check"])
        .arg(root)
        .output()
        .expect("check bindings generated from a Web IDL asset");
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    (output.status.success(), text)
}

#[test]
fn bindings_include_the_last_cached_and_first_uncached_interface() {
    let release = r#"fn release(_ x: own api::view::Meter) {
    unsafe { api::env::webidl__meter__release(x.into_raw()) }
}"#;
    for gauges in [63, 64] {
        let (ok, text) = check(gauges, "", release);
        assert!(ok, "missing Meter after {gauges} other interfaces:\n{text}");
    }
}

#[test]
fn a_late_partial_reaches_both_generated_interfaces() {
    let consumer = r#"fn imported(_ x: ref api::view::Meter) -> u32 {
    unsafe { api::env::webidl__meter__ticks(x.raw_slot()) }
}
fn pure<H: api::view::MeterHost>(_ h: ref H, _ x: ref api::view::Meter) -> u32 {
    h.ticks(x)
}"#;
    let (ok, text) = check(
        64,
        "partial interface Meter { readonly attribute unsigned long ticks; };\n",
        consumer,
    );
    assert!(ok, "missing method from a partial interface:\n{text}");
}

#[test]
fn readonly_getters_work_with_and_without_a_partial_interface() {
    let app = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../ingots/webidl/tests/readonly");
    let output = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["--color", "never", "test"])
        .arg(app)
        .output()
        .expect("run both Web IDL meter implementations");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success() && stdout.contains("1 passed; 0 failed"),
        "{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

// The same Web IDL declares focus(boolean). The native client supplies a Fe
// host, so it must never present the WebAssembly import to the C ABI checker.
#[cfg(all(feature = "cranelift", feature = "wasm"))]
#[test]
fn host_imports_match_the_selected_backend() {
    let tests = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../ingots/webidl/tests");
    for (backend, client) in [("native", "mock_clients"), ("wasm", "clients")] {
        let output = Command::new(env!("CARGO_BIN_EXE_fe"))
            .args(["--color", "never", "check", "--backend", backend])
            .arg(tests.join(client))
            .output()
            .expect("check a Web IDL client");
        assert!(
            output.status.success(),
            "{client} on {backend}\n{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }
}

#[test]
fn operation_parameters_can_be_named_target() {
    let declarations = "interface Panel { undefined reset(boolean target); };\n\
                        partial interface Meter { unsigned long read(unsigned long target); };\n";
    let consumer = r#"fn pure<H: api::view::PanelHost + api::view::MeterHost>(
    _ h: mut H, _ p: ref api::view::Panel, _ m: ref api::view::Meter,
) -> u32 {
    h.reset(p, true)
    h.read(m, 5)
}
fn imported(_ p: ref api::view::Panel, _ m: ref api::view::Meter) -> u32 {
    unsafe {
        api::env::webidl__panel__reset(p.raw_slot(), true)
        api::env::webidl__meter__read(m.raw_slot(), 5)
    }
}"#;
    let (ok, text) = check(0, declarations, consumer);
    assert!(ok, "a generated receiver shadowed a parameter:\n{text}");

    let (ok, text) = check(
        0,
        "partial interface Meter { undefined reset(boolean target, boolean target); };\n",
        "",
    );
    assert!(
        !ok && text.contains("duplicate parameter name"),
        "two authored parameters still conflict:\n{text}"
    );
}

#[test]
fn normalized_names_collide_before_across_and_after_the_cache_boundary() {
    // At 66 declarations the first name in the conflicting pair is itself uncached.
    for line in [64, 65, 66] {
        let (ok, text) = check(line - 2, "interface METER {};\n", "");
        let expected = format!(
            "webidl error at line {line}, col 11: interface name collides after snake_case normalization"
        );
        assert!(
            !ok && text.contains(&expected),
            "expected {expected}:\n{text}"
        );
    }
}
