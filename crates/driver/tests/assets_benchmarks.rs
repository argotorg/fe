//! Real 10 KB CTFE step-count and release wall-clock timing benchmarks for
//! compile-time `.webidl` and `.json` manifest asset parsing (cold + warm
//! `Workspace::update_asset` incremental edit).

use std::fs;
use std::path::Path;
use std::sync::Arc;
use std::time::Instant;

use common::InputDb;
use fe_driver::DriverDataBase;
use hir::analysis::semantic::ctfe::last_meta_hook_steps;
use hir::core::generation::ingot_generation_gate;
use url::Url;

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

fn generate_10kb_webidl(extra_comment: &str) -> String {
    let mut out = String::from("// Synthetic ~10 KB Web IDL benchmark fixture\n");
    out.push_str(extra_comment);
    out.push('\n');
    let mut idx = 0usize;
    while out.len() < 10_240 {
        out.push_str(&format!(
            "// Command encoder interface {idx}: encodes buffer copy, clear, flush, and status queries.\n// Handles are opaque host-owned slots passed across the Wasm boundary.\ninterface GPUCommandEncoder{idx} {{\n  readonly attribute unsigned long id{idx};\n  readonly attribute boolean ready{idx};\n  undefined copyBuffer{idx}(unsigned long long src_offset, unsigned long long dst_offset, unsigned long long size);\n  undefined clearBuffer{idx}(unsigned long long offset, unsigned long long size);\n  Promise<undefined> finish{idx}(unsigned long flags);\n  unsigned long queryStatus{idx}(unsigned short channel, boolean reset);\n}};\n\n"
        ));
        idx += 1;
    }
    out
}

fn generate_10kb_abi_json(extra_param_name: &str) -> String {
    let mut out = String::from("[\n");
    let mut idx = 0usize;
    while out.len() < 10_240 {
        if idx > 0 {
            out.push_str(",\n");
        }
        out.push_str(&format!(
            "  {{\n    \"type\": \"function\",\n    \"name\": \"op_{idx}\",\n    \"stateMutability\": \"nonpayable\",\n    \"inputs\": [\n      {{ \"name\": \"{extra_param_name}_{idx}\", \"type\": \"address\" }},\n      {{ \"name\": \"amount_{idx}\", \"type\": \"uint256\" }}\n    ],\n    \"outputs\": [\n      {{ \"name\": \"ok_{idx}\", \"type\": \"bool\" }}\n    ]\n  }}"
        ));
        idx += 1;
    }
    out.push_str("\n]\n");
    out
}

#[test]
fn benchmark_10kb_webidl_asset_cold_and_warm_update() {
    let root = repo_root();
    let tmp = tempfile::tempdir().expect("tempdir");
    copy_dir_all(&root.join("ingots/webidl"), &tmp.path().join("webidl"));

    let app_dir = tmp.path().join("bench_webidl");
    fs::create_dir_all(app_dir.join("src")).unwrap();
    fs::create_dir_all(app_dir.join("idl")).unwrap();
    let idl_v1 = generate_10kb_webidl("// rev 1");
    let idl_v2 = generate_10kb_webidl("// rev 2");
    assert!(idl_v1.len() >= 10_240, "expected >= 10 KB webidl fixture");
    fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"bench_webidl\"\nversion = \"0.1.0\"\nassets = [\"idl/large.webidl\"]\n\n[dependencies]\nwebidl = { path = \"../webidl\" }\n",
    )
    .unwrap();
    fs::write(app_dir.join("idl/large.webidl"), &idl_v1).unwrap();
    fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use webidl::bind_all_pure

pub struct LargeWebIdl {}
impl Generate for LargeWebIdl {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        bind_all_pure(open("idl/large.webidl"))
    }
}

pub mod api with (LargeWebIdl)
"#,
    )
    .unwrap();

    let mut db = DriverDataBase::default();
    let app_url = Url::from_directory_path(&app_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let asset_url = common::config::join_asset_url(&app_url, "idl/large.webidl").unwrap();

    let t0 = Instant::now();
    let ingot = db
        .workspace()
        .containing_ingot(&db, app_url.clone())
        .expect("bench_webidl ingot");
    if !ingot_generation_gate(&db, ingot) {
        let diag = db.run_on_ingot(ingot).format_diags(&db);
        panic!(
            "webidl 10kb cold generation failed (steps={}):\n{diag}",
            last_meta_hook_steps()
        );
    }
    let cold_ms = t0.elapsed().as_secs_f64() * 1000.0;
    let cold_steps = last_meta_hook_steps();

    let t1 = Instant::now();
    db.workspace()
        .update_asset(&mut db, asset_url, Arc::from(idl_v2.as_bytes()));
    let ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("bench_webidl ingot");
    if !ingot_generation_gate(&db, ingot) {
        let diag = db.run_on_ingot(ingot).format_diags(&db);
        panic!(
            "webidl 10kb warm update failed (steps={}):\n{diag}",
            last_meta_hook_steps()
        );
    }
    let warm_ms = t1.elapsed().as_secs_f64() * 1000.0;
    let warm_steps = last_meta_hook_steps();

    println!(
        "BENCH webidl_10kb: bytes={} cold_steps={} cold_ms={:.2} warm_steps={} warm_update_ms={:.2}",
        idl_v1.len(),
        cold_steps,
        cold_ms,
        warm_steps,
        warm_ms
    );
    assert!(cold_steps > 0, "expected non-zero CTFE step count");
}

#[test]
fn benchmark_10kb_json_abi_asset_cold_and_warm_update() {
    let root = repo_root();
    let tmp = tempfile::tempdir().expect("tempdir");
    copy_dir_all(&root.join("ingots/json"), &tmp.path().join("json"));

    let app_dir = tmp.path().join("bench_json");
    fs::create_dir_all(app_dir.join("src")).unwrap();
    fs::create_dir_all(app_dir.join("abi")).unwrap();
    let json_v1 = generate_10kb_abi_json("recipient");
    let json_v2 = generate_10kb_abi_json("destination");
    assert!(json_v1.len() >= 10_240, "expected >= 10 KB json fixture");
    fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"bench_json\"\nversion = \"0.1.0\"\nassets = [\"abi/large.json\"]\n\n[dependencies]\njson = { path = \"../json\" }\n",
    )
    .unwrap();
    fs::write(app_dir.join("abi/large.json"), &json_v1).unwrap();
    fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use json::generate_abi_summary

pub struct LargeAbi {}
impl Generate for LargeAbi {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        generate_abi_summary(open("abi/large.json"))
    }
}

pub mod abi with (LargeAbi)
"#,
    )
    .unwrap();

    let mut db = DriverDataBase::default();
    let app_url = Url::from_directory_path(&app_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let asset_url = common::config::join_asset_url(&app_url, "abi/large.json").unwrap();

    let t0 = Instant::now();
    let ingot = db
        .workspace()
        .containing_ingot(&db, app_url.clone())
        .expect("bench_json ingot");
    if !ingot_generation_gate(&db, ingot) {
        let diag = db.run_on_ingot(ingot).format_diags(&db);
        panic!(
            "json 10kb cold generation failed (steps={}):\n{diag}",
            last_meta_hook_steps()
        );
    }
    let cold_ms = t0.elapsed().as_secs_f64() * 1000.0;
    let cold_steps = last_meta_hook_steps();

    let t1 = Instant::now();
    db.workspace()
        .update_asset(&mut db, asset_url, Arc::from(json_v2.as_bytes()));
    let ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("bench_json ingot");
    if !ingot_generation_gate(&db, ingot) {
        let diag = db.run_on_ingot(ingot).format_diags(&db);
        panic!(
            "json 10kb warm update failed (steps={}):\n{diag}",
            last_meta_hook_steps()
        );
    }
    let warm_ms = t1.elapsed().as_secs_f64() * 1000.0;
    let warm_steps = last_meta_hook_steps();

    println!(
        "BENCH json_10kb: bytes={} cold_steps={} cold_ms={:.2} warm_steps={} warm_update_ms={:.2}",
        json_v1.len(),
        cold_steps,
        cold_ms,
        warm_steps,
        warm_ms
    );
    assert!(cold_steps > 0, "expected non-zero CTFE step count");
}
