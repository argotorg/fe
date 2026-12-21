#![cfg(all(feature = "cranelift", feature = "wasm", native_host))]

//! Differential acceptance tests for Batch B4 target-root abilities across
//! Native (`NativeMul32`) and WebAssembly (`LimbMul32`).

mod wasm_support;

use std::{fs, process::Command};

use tempfile::tempdir;
use wasm_support::{build_wasm, define_revert, engine};
use wasmtime::{Linker, Module, Store};

const PROGRAM_BODY: &str = r#"
use std::native::Host as NativeHost
use std::root::{LimbMul32, NativeMul32, WideningMul, mul_wide_u32}
use std::wasm::Host as WasmHost

trait ProviderTag {
    fn tag() -> i32
}

impl ProviderTag for NativeMul32 {
    fn tag() -> i32 { 1 }
}

impl ProviderTag for LimbMul32 {
    fn tag() -> i32 { 2 }
}

fn tag_of<P: ProviderTag>() -> i32 {
    P::tag()
}

trait RootProviderTag {
    fn root_tag(self) -> i32
}

impl RootProviderTag for NativeHost {
    fn root_tag(self) -> i32 {
        tag_of<<NativeHost as WideningMul>::Provider>()
    }
}

impl RootProviderTag for WasmHost {
    fn root_tag(self) -> i32 {
        tag_of<<WasmHost as WideningMul>::Provider>()
    }
}

trait Bias {
    fn bias(self) -> u32
}

struct OuterBias {}
struct InnerBias {}

impl Bias for OuterBias {
    fn bias(self) -> u32 { 10 }
}

impl Bias for InnerBias {
    fn bias(self) -> u32 { 20 }
}

fn read_bias() -> u32 uses (b: Bias) {
    b.bias()
}

fn check_pair(_ a: u32, _ b: u32, _ want_lo: u32, _ want_hi: u32) -> bool uses (WideningMul) {
    let (lo, hi) = mul_wide_u32(a, b)
    lo == want_lo && hi == want_hi
}

fn leaf_mul(_ a: u32, _ b: u32) -> (u32, u32) uses (WideningMul) {
    mul_wide_u32(a, b)
}

fn mid_mul(_ a: u32, _ b: u32) -> (u32, u32) uses (WideningMul) {
    leaf_mul(a, b)
}

fn generic_helper<T: Copy>(_ a: u32, _ b: u32, _ _marker: T) -> (u32, u32) uses (WideningMul) {
    mul_wide_u32(a, b)
}

fn run_checks() -> i32 uses (WideningMul, tag: RootProviderTag) {
    // 1. Direct edge cases: hi * 2^32 + lo == a * b
    if !check_pair(0, 0, 0, 0) { return 101 }
    if !check_pair(1, 1, 1, 0) { return 102 }
    if !check_pair(0xffffffff, 0xffffffff, 1, 0xfffffffe) { return 103 }
    if !check_pair(0x80000001, 0x80000003, 3, 0x40000002) { return 104 }
    if !check_pair(0x12345678, 0x9abcdef0, 0x242d2080, 0x0b00ea4e) { return 105 }
    if !check_pair(0xffff0000, 0x0001ffff, 0x00010000, 0x0001fffd) { return 106 }

    // 2. Before, inside, and after `with` (ordinary `uses` shadows and restores,
    //    while root-only `WideningMul` remains active throughout).
    let outer = OuterBias {}
    let inner = InnerBias {}
    let status: i32 = with (Bias = outer) {
        if read_bias() != 10 { return 110 }
        let (lo1, hi1) = mul_wide_u32(0xffffffff, 2)
        if lo1 != 0xfffffffe || hi1 != 1 { return 111 }

        let inner_ok: bool = with (Bias = inner) {
            if read_bias() != 20 { return 112 }
            let (lo2, hi2) = mid_mul(0xffffffff, 3)
            if lo2 != 0xfffffffd || hi2 != 2 { return 113 }
            let (lo3, hi3) = generic_helper<u32>(0x80000000, 4, 7)
            lo3 == 0 && hi3 == 2
        }
        if !inner_ok { return 114 }

        if read_bias() != 10 { return 115 }
        let (lo4, hi4) = mid_mul(0xffffffff, 0xffffffff)
        if lo4 != 1 || hi4 != 0xfffffffe { return 116 }
        0
    }
    if status != 0 { return status }

    tag.root_tag()
}
"#;

#[test]
fn widening_mul_differential_native_and_wasm() {
    let temp = tempdir().unwrap();

    // Native executable
    let native_src = temp.path().join("native_root.fe");
    fs::write(
        &native_src,
        format!("{PROGRAM_BODY}\npub fn main() -> i32 uses (std::root::WideningMul, RootProviderTag) {{\n    run_checks()\n}}\n"),
    )
    .unwrap();
    let native_out = temp.path().join("native_out");
    let build_native = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args([
            "build",
            "--backend",
            "native",
            "--emit",
            "executable",
            "-O",
            "1",
        ])
        .arg("--out-dir")
        .arg(&native_out)
        .arg(&native_src)
        .output()
        .unwrap();
    assert!(
        build_native.status.success(),
        "native build failed:\n{}\n{}",
        String::from_utf8_lossy(&build_native.stdout),
        String::from_utf8_lossy(&build_native.stderr)
    );
    let native_status = Command::new(native_out.join("native_root"))
        .status()
        .unwrap();
    assert_eq!(
        native_status.code(),
        Some(1),
        "expected Native target to pass all checks and return NativeMul32 tag 1"
    );

    // WebAssembly module
    let wasm_src = temp.path().join("wasm_root.fe");
    fs::write(
        &wasm_src,
        format!("{PROGRAM_BODY}\n#[unsafe(export)]\npub fn main() -> i32 uses (std::root::WideningMul, RootProviderTag) {{\n    run_checks()\n}}\n"),
    )
    .unwrap();
    let wasm_out = temp.path().join("wasm_out");
    let wasm_bytes = build_wasm(&wasm_src, "1", &wasm_out);
    let module = Module::new(engine(), &wasm_bytes).unwrap();
    let mut store = Store::new(engine(), ());
    let mut linker = Linker::new(engine());
    define_revert(&mut linker);
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let wasm_result = instance
        .get_typed_func::<(), i32>(&mut store, "main")
        .unwrap()
        .call(&mut store, ())
        .unwrap();
    assert_eq!(
        wasm_result, 2,
        "expected Wasm target to pass all checks and return LimbMul32 tag 2"
    );
}
