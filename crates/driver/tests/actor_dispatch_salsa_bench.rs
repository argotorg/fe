//! Compile-time and incremental Salsa edit-recheck benchmark for wire-neutral
//! actors, multi-wire `SolEntry` / `SszEntry` dispatch, and derived structs.

use std::path::PathBuf;
use std::sync::{Arc, Mutex};
use std::time::Instant;

use common::{InputDb, SalsaQueryLog};
use fe_driver::DriverDataBase;
use hir::core::generation::ingot_generation_gate;
use salsa::plumbing::AsId;
use url::Url;

fn workspace_ingots_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .join("ingots")
}

#[derive(Clone, Debug)]
struct BenchMetrics {
    scenario: String,
    wall_ms: f64,
    gate_ms: f64,
    check_ms: f64,
    eval_module_request: usize,
    eval_derive_interface: usize,
    eval_derive_body: usize,
    scope_graph_proto: usize,
    ingot_generation_gate: usize,
    total_will_execute: usize,
    did_validate_eval_module: usize,
    did_validate_eval_derive_iface: usize,
    did_validate_eval_derive_body: usize,
    did_validate_scope_graph: usize,
}

fn median_f64(values: &mut [f64]) -> f64 {
    values.sort_by(|a, b| a.total_cmp(b));
    let mid = values.len() / 2;
    if values.len() % 2 == 1 {
        values[mid]
    } else {
        (values[mid - 1] + values[mid]) / 2.0
    }
}

fn types_source(extra_field: &str) -> String {
    format!(
        r#"use core::marker::Copy
use ssz::basic::{{SszDecode, SszEncode, SszLayout}}
use ssz::derive::{{SszDecodeDerive, SszEncodeDerive, SszLayoutDerive}}

pub struct TransferPayload {{
    pub to: u64,
    pub amount: u64,
    {extra_field}
}}
impl Copy for TransferPayload {{}}
impl SszLayout for TransferPayload with (SszLayoutDerive)
impl SszEncode for TransferPayload with (SszEncodeDerive)
impl SszDecode for TransferPayload with (SszDecodeDerive)

pub struct ReceiptPayload {{
    pub ok: bool,
    pub nonce: u32,
}}
impl Copy for ReceiptPayload {{}}
impl SszLayout for ReceiptPayload with (SszLayoutDerive)
impl SszEncode for ReceiptPayload with (SszEncodeDerive)
impl SszDecode for ReceiptPayload with (SszDecodeDerive)
"#
    )
}

fn provider_wrap_source(prov_expr: &str) -> String {
    format!(
        r#"use core::derive::Derive
use core::marker::Copy
use core::meta::{{Code, Item}}
use core::reflect::{{Reflect, field_count}}

pub trait BenchTag {{
    fn bench_tag(self) -> u256
}}

pub struct BenchTagDerive {{}}
impl Copy for BenchTagDerive {{}}

impl Derive<trait BenchTag> for BenchTagDerive {{
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let n: u256 = field_count(subject) as u256 + ({prov_expr})
        quote {{
            fn bench_tag(self) -> u256 {{
                ${{n}}
            }}
        }}
    }}
}}
"#
    )
}

fn protocol_source(method_count: usize, collide_last_selector: bool) -> String {
    let mut s = String::from(
        r#"use actor::{
    Inert, ProtocolItems, SolEntry, SolEntryItems, SszEntry, SszEntryItems, SszInert, SszWire,
}
use core::actor::Request
use core::marker::Copy
use ssz::basic::{SszDecode, SszEncode, SszLayout}
use ssz::derive::{SszDecodeDerive, SszEncodeDerive, SszLayoutDerive}
use std::abi::sol
use ingot::actor_mod::Actor
use ingot::provider_wrap::{BenchTag, BenchTagDerive}
use ingot::types::{ReceiptPayload, TransferPayload}

impl BenchTag for ReceiptPayload with (BenchTagDerive)

pub msg BenchMsg {
"#,
    );
    let collide_idx = method_count.saturating_sub(2);
    for i in 0..method_count {
        let sel_idx = if collide_last_selector && i == collide_idx {
            0
        } else {
            i
        };
        if i % 2 == 0 {
            s.push_str(&format!(
                "    #[selector = sol(\"m{sel_idx}(uint64)\")]\n    M{i} {{ pub x: u64 }} -> u64,\n"
            ));
        } else {
            s.push_str(&format!(
                "    #[selector = sol(\"m{sel_idx}(uint32)\")]\n    M{i} {{ pub y: u32 }} -> bool,\n"
            ));
        }
    }
    s.push_str("}\n\n");
    for i in 0..method_count {
        let ssz_sel: u32 = if collide_last_selector && i == collide_idx {
            0x1000
        } else {
            0x1000 + i as u32
        };
        s.push_str(&format!(
            "impl Copy for BenchMsg::M{i} {{}}\n\
             impl SszLayout for BenchMsg::M{i} with (SszLayoutDerive)\n\
             impl SszEncode for BenchMsg::M{i} with (SszEncodeDerive)\n\
             impl SszDecode for BenchMsg::M{i} with (SszDecodeDerive)\n\
             impl SszWire for BenchMsg::M{i} {{ const SELECTOR: u32 = {ssz_sel} }}\n"
        ));
    }
    s.push_str("\npub enum BenchCalls {\n");
    for i in 0..method_count {
        s.push_str(&format!("    M{i}(BenchMsg::M{i}),\n"));
    }
    s.push_str(
        r#"}

pub mod bench_proto with (ProtocolItems<BenchCalls>)
impl SolEntry<Actor, Inert> for BenchCalls with (SolEntryItems)
impl SszEntry<Actor, SszInert> for BenchCalls with (SszEntryItems)

pub fn use_types(_ a: TransferPayload, _ b: ReceiptPayload) -> u256 {
    let _ = a
    b.bench_tag()
}
"#,
    );
    s
}

fn actor_source(method_count: usize, body_literal: &str) -> String {
    let mut s = String::from(
        r#"use core::actor::Handles
use ingot::protocol::BenchMsg

pub struct Actor {}

pub fn runtime_helper() -> u32 {
    1
}
"#,
    );
    for i in 0..method_count {
        if i == 0 {
            s.push_str(&format!(
                r#"
impl Handles<BenchMsg::M0> for Actor {{
    uses E = ()
    fn handle(mut self, _ m: own BenchMsg::M0) -> u64 {{
        m.x + {body_literal}
    }}
}}
"#
            ));
        } else if i % 2 == 0 {
            s.push_str(&format!(
                r#"
impl Handles<BenchMsg::M{i}> for Actor {{
    uses E = ()
    fn handle(mut self, _ m: own BenchMsg::M{i}) -> u64 {{
        m.x + {i}
    }}
}}
"#
            ));
        } else {
            s.push_str(&format!(
                r#"
impl Handles<BenchMsg::M{i}> for Actor {{
    uses E = ()
    fn handle(mut self, _ m: own BenchMsg::M{i}) -> bool {{
        m.y > 0
    }}
}}
"#
            ));
        }
    }
    s
}

fn other_source(val: u32, field_name: &str) -> String {
    format!("pub fn other() -> u32 {{ {val} }}\npub struct Unrelated {{ pub {field_name}: u32 }}\n")
}

fn lib_source() -> String {
    String::from(
        "pub use types::{self}\npub use provider_wrap::{self}\npub use protocol::{self}\npub use actor_mod::{self}\npub use other::{self}\n",
    )
}

struct BenchWorkspace {
    _tmp: tempfile::TempDir,
    pkg_dir: PathBuf,
    pkg_url: Url,
    types_url: Url,
    provider_url: Url,
    protocol_url: Url,
    actor_url: Url,
    other_url: Url,
}

impl BenchWorkspace {
    fn create(method_count: usize) -> Self {
        let tmp = tempfile::tempdir().expect("tempdir");
        let pkg_dir = tmp.path().join("actor_bench");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        let ingots_dir = workspace_ingots_dir();
        let actor_path = ingots_dir.join("actor");
        let ssz_path = ingots_dir.join("ssz");
        let rel_actor = pathdiff_from(&pkg_dir, &actor_path);
        let rel_ssz = pathdiff_from(&pkg_dir, &ssz_path);
        std::fs::write(
            pkg_dir.join("fe.toml"),
            format!(
                "[ingot]\nname = \"actor_bench\"\nversion = \"0.1.0\"\n\n[dependencies]\nactor = {{ path = \"{rel_actor}\" }}\nssz = {{ path = \"{rel_ssz}\" }}\n"
            ),
        )
        .unwrap();
        std::fs::write(pkg_dir.join("src/lib.fe"), lib_source()).unwrap();
        std::fs::write(pkg_dir.join("src/types.fe"), types_source("")).unwrap();
        std::fs::write(
            pkg_dir.join("src/provider_wrap.fe"),
            provider_wrap_source("40 + 2"),
        )
        .unwrap();
        std::fs::write(
            pkg_dir.join("src/protocol.fe"),
            protocol_source(method_count, false),
        )
        .unwrap();
        std::fs::write(
            pkg_dir.join("src/actor_mod.fe"),
            actor_source(method_count, "100"),
        )
        .unwrap();
        std::fs::write(pkg_dir.join("src/other.fe"), other_source(1, "a")).unwrap();

        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        let types_url = Url::from_file_path(pkg_dir.join("src/types.fe")).unwrap();
        let provider_url = Url::from_file_path(pkg_dir.join("src/provider_wrap.fe")).unwrap();
        let protocol_url = Url::from_file_path(pkg_dir.join("src/protocol.fe")).unwrap();
        let actor_url = Url::from_file_path(pkg_dir.join("src/actor_mod.fe")).unwrap();
        let other_url = Url::from_file_path(pkg_dir.join("src/other.fe")).unwrap();
        Self {
            _tmp: tmp,
            pkg_dir,
            pkg_url,
            types_url,
            provider_url,
            protocol_url,
            actor_url,
            other_url,
        }
    }
}

fn pathdiff_from(base: &std::path::Path, target: &std::path::Path) -> String {
    let base_comps: Vec<_> = base.components().collect();
    let target_comps: Vec<_> = target.components().collect();
    let mut common = 0;
    while common < base_comps.len()
        && common < target_comps.len()
        && base_comps[common] == target_comps[common]
    {
        common += 1;
    }
    let mut out = PathBuf::new();
    for _ in common..base_comps.len() {
        out.push("..");
    }
    for comp in &target_comps[common..] {
        out.push(comp.as_os_str());
    }
    out.to_string_lossy().into_owned()
}

fn run_check_timed(
    db: &DriverDataBase,
    log: &Arc<Mutex<SalsaQueryLog>>,
    pkg_url: &Url,
    proto_url: &Url,
    expect_ok: bool,
    scenario: &str,
) -> (BenchMetrics, String) {
    log.lock().unwrap().clear();
    let t0 = Instant::now();
    let ingot = db
        .workspace()
        .containing_ingot(db, pkg_url.clone())
        .expect("bench ingot");
    let gate_ok = ingot_generation_gate(db, ingot);
    let gate_ms = t0.elapsed().as_secs_f64() * 1000.0;
    let t1 = Instant::now();
    let diags = db.run_on_ingot(ingot);
    let check_ms = t1.elapsed().as_secs_f64() * 1000.0;
    let wall_ms = t0.elapsed().as_secs_f64() * 1000.0;
    let diag_str = diags.format_diags(db);
    if expect_ok {
        assert!(gate_ok, "{scenario}: generation gate failed:\n{diag_str}");
        assert!(
            !diags.has_errors(db),
            "{scenario}: unexpected errors:\n{diag_str}"
        );
    }

    let proto_file = db.workspace().get(db, proto_url).expect("protocol.fe");
    let proto_top_id = db.top_mod(proto_file).as_id();
    let guard = log.lock().unwrap();
    let metrics = BenchMetrics {
        scenario: scenario.to_string(),
        wall_ms,
        gate_ms,
        check_ms,
        eval_module_request: guard.will_execute_count(db, "eval_module_request"),
        eval_derive_interface: guard.will_execute_count(db, "eval_derive_interface"),
        eval_derive_body: guard.will_execute_count(db, "eval_derive_body"),
        scope_graph_proto: guard.will_execute_count_for_key(db, "scope_graph_impl", proto_top_id),
        ingot_generation_gate: guard.will_execute_count(db, "ingot_generation_gate"),
        total_will_execute: guard.will_execute_names(db).len(),
        did_validate_eval_module: guard.did_validate_count(db, "eval_module_request"),
        did_validate_eval_derive_iface: guard.did_validate_count(db, "eval_derive_interface"),
        did_validate_eval_derive_body: guard.did_validate_count(db, "eval_derive_body"),
        did_validate_scope_graph: guard.did_validate_count(db, "scope_graph_impl"),
    };
    (metrics, diag_str)
}

fn print_metrics(m: &BenchMetrics) {
    println!(
        "{{\"scenario\":\"{}\",\"wall_ms\":{:.3},\"gate_ms\":{:.3},\"check_ms\":{:.3},\
         \"eval_module_request\":{},\"eval_derive_interface\":{},\"eval_derive_body\":{},\
         \"scope_graph_proto\":{},\"ingot_generation_gate\":{},\"total_will_execute\":{},\
         \"did_validate_eval_module\":{},\"did_validate_eval_derive_iface\":{},\
         \"did_validate_eval_derive_body\":{},\"did_validate_scope_graph\":{}}}",
        m.scenario,
        m.wall_ms,
        m.gate_ms,
        m.check_ms,
        m.eval_module_request,
        m.eval_derive_interface,
        m.eval_derive_body,
        m.scope_graph_proto,
        m.ingot_generation_gate,
        m.total_will_execute,
        m.did_validate_eval_module,
        m.did_validate_eval_derive_iface,
        m.did_validate_eval_derive_body,
        m.did_validate_scope_graph
    );
}

#[test]
fn actor_dispatch_salsa_incremental_benchmark_12_methods() {
    let ws = BenchWorkspace::create(12);
    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    assert!(!fe_driver::init_ingot(&mut db, &ws.pkg_url));

    // S0: Cold compile
    let (s0, _) = run_check_timed(&db, &log, &ws.pkg_url, &ws.protocol_url, true, "S0_cold");
    print_metrics(&s0);
    assert!(s0.eval_module_request >= 1);
    assert!(s0.eval_derive_interface >= 1);
    assert!(s0.eval_derive_body >= 1);

    // S1: Unrelated file edit (median of 5 after 1 warmup)
    let mut s1_walls = Vec::new();
    let mut s1_gates = Vec::new();
    let mut s1_checks = Vec::new();
    let mut s1_last = s0.clone();
    for iter in 0..6 {
        let v = if iter % 2 == 0 { 2 } else { 3 };
        let f = if iter % 2 == 0 { "b" } else { "c" };
        db.workspace()
            .update(&mut db, ws.other_url.clone(), other_source(v, f));
        let (m, _) = run_check_timed(
            &db,
            &log,
            &ws.pkg_url,
            &ws.protocol_url,
            true,
            "S1_unrelated",
        );
        assert_eq!(
            m.eval_module_request, 0,
            "S1 must not re-run eval_module_request"
        );
        assert_eq!(
            m.eval_derive_interface, 0,
            "S1 must not re-run eval_derive_interface"
        );
        assert_eq!(m.eval_derive_body, 0, "S1 must not re-run eval_derive_body");
        assert_eq!(
            m.scope_graph_proto, 0,
            "S1 must not re-run protocol scope_graph_impl"
        );
        if iter >= 1 {
            s1_walls.push(m.wall_ms);
            s1_gates.push(m.gate_ms);
            s1_checks.push(m.check_ms);
        }
        s1_last = m;
    }
    s1_last.wall_ms = median_f64(&mut s1_walls);
    s1_last.gate_ms = median_f64(&mut s1_gates);
    s1_last.check_ms = median_f64(&mut s1_checks);
    print_metrics(&s1_last);

    // S2a: Same-length runtime body edit in actor_mod.fe (100 <-> 200)
    let mut s2a_walls = Vec::new();
    let mut s2a_gates = Vec::new();
    let mut s2a_checks = Vec::new();
    let mut s2a_last = s0.clone();
    for iter in 0..6 {
        let lit = if iter % 2 == 0 { "200" } else { "300" };
        db.workspace()
            .update(&mut db, ws.actor_url.clone(), actor_source(12, lit));
        let (m, _) = run_check_timed(
            &db,
            &log,
            &ws.pkg_url,
            &ws.protocol_url,
            true,
            "S2a_same_len_body",
        );
        assert_eq!(
            m.eval_module_request, 0,
            "S2a must not re-run eval_module_request"
        );
        assert_eq!(
            m.eval_derive_interface, 0,
            "S2a must not re-run eval_derive_interface"
        );
        assert_eq!(
            m.eval_derive_body, 0,
            "S2a must not re-run eval_derive_body"
        );
        assert_eq!(
            m.scope_graph_proto, 0,
            "S2a must not re-run protocol scope_graph_impl"
        );
        if iter >= 1 {
            s2a_walls.push(m.wall_ms);
            s2a_gates.push(m.gate_ms);
            s2a_checks.push(m.check_ms);
        }
        s2a_last = m;
    }
    s2a_last.wall_ms = median_f64(&mut s2a_walls);
    s2a_last.gate_ms = median_f64(&mut s2a_gates);
    s2a_last.check_ms = median_f64(&mut s2a_checks);
    print_metrics(&s2a_last);

    // S2b: Byte-shifting runtime body edit (observation control for Tier 2 TextRange delta)
    let mut s2b_walls = Vec::new();
    let mut s2b_gates = Vec::new();
    let mut s2b_checks = Vec::new();
    let mut s2b_last = s0.clone();
    for iter in 0..6 {
        let lit = if iter % 2 == 0 { "10000" } else { "100" };
        db.workspace()
            .update(&mut db, ws.actor_url.clone(), actor_source(12, lit));
        let (m, _) = run_check_timed(
            &db,
            &log,
            &ws.pkg_url,
            &ws.protocol_url,
            true,
            "S2b_byte_shift_body",
        );
        if iter >= 1 {
            s2b_walls.push(m.wall_ms);
            s2b_gates.push(m.gate_ms);
            s2b_checks.push(m.check_ms);
        }
        s2b_last = m;
    }
    s2b_last.wall_ms = median_f64(&mut s2b_walls);
    s2b_last.gate_ms = median_f64(&mut s2b_gates);
    s2b_last.check_ms = median_f64(&mut s2b_checks);
    print_metrics(&s2b_last);
    println!(
        "{{\"tier2_delta\":\"S2b-S2a\",\"wall_ms_delta\":{:.3},\"eval_module_delta\":{},\"eval_derive_iface_delta\":{},\"eval_derive_body_delta\":{},\"scope_graph_proto_delta\":{}}}",
        s2b_last.wall_ms - s2a_last.wall_ms,
        s2b_last.eval_module_request as isize - s2a_last.eval_module_request as isize,
        s2b_last.eval_derive_interface as isize - s2a_last.eval_derive_interface as isize,
        s2b_last.eval_derive_body as isize - s2a_last.eval_derive_body as isize,
        s2b_last.scope_graph_proto as isize - s2a_last.scope_graph_proto as isize,
    );

    // S3: Derived-struct edit (add field `pub extra: u256` to TransferPayload)
    db.workspace().update(
        &mut db,
        ws.types_url.clone(),
        types_source("pub extra: u256,"),
    );
    let (s3, _) = run_check_timed(
        &db,
        &log,
        &ws.pkg_url,
        &ws.protocol_url,
        true,
        "S3_derived_struct",
    );
    print_metrics(&s3);
    assert!(
        s3.eval_derive_body >= 1,
        "S3 must re-evaluate modified struct derive"
    );

    // S4: No-op provider edit (40 + 2 -> 41 + 1 produces equal FrozenCode -> early cutoff)
    db.workspace().update(
        &mut db,
        ws.provider_url.clone(),
        provider_wrap_source("41 + 1"),
    );
    let (s4, _) = run_check_timed(
        &db,
        &log,
        &ws.pkg_url,
        &ws.protocol_url,
        true,
        "S4_noop_provider",
    );
    print_metrics(&s4);
    assert!(
        s4.eval_derive_body >= 1,
        "S4 must re-evaluate edited provider slot"
    );
    assert_eq!(
        s4.scope_graph_proto, 0,
        "S4 early cutoff must avoid re-running protocol scope_graph_impl"
    );

    // S5: Selector collision + revert parity (warm == fresh)
    let colliding = protocol_source(12, true);
    db.workspace()
        .update(&mut db, ws.protocol_url.clone(), colliding.clone());
    let (s5_warm, warm_err) = run_check_timed(
        &db,
        &log,
        &ws.pkg_url,
        &ws.protocol_url,
        false,
        "S5_collision_warm",
    );
    print_metrics(&s5_warm);
    assert!(!warm_err.is_empty(), "S5 collision must report an error");
    assert!(
        warm_err.matches("8-0035").count() >= 2,
        "S5 collision must report 8-0035 for both SolEntry and SszEntry, got:\n{warm_err}"
    );

    std::fs::write(
        ws.pkg_dir.join("src/types.fe"),
        types_source("pub extra: u256,"),
    )
    .unwrap();
    std::fs::write(
        ws.pkg_dir.join("src/provider_wrap.fe"),
        provider_wrap_source("41 + 1"),
    )
    .unwrap();
    std::fs::write(ws.pkg_dir.join("src/protocol.fe"), &colliding).unwrap();
    let fresh_log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut fresh_db = DriverDataBase::with_salsa_query_log(fresh_log.clone());
    assert!(!fe_driver::init_ingot(&mut fresh_db, &ws.pkg_url));
    let (_, fresh_err) = run_check_timed(
        &fresh_db,
        &fresh_log,
        &ws.pkg_url,
        &ws.protocol_url,
        false,
        "S5_collision_fresh",
    );
    assert_eq!(
        warm_err, fresh_err,
        "S5 warm vs fresh diagnostics must match identically"
    );

    // Revert collision -> clean again
    db.workspace()
        .update(&mut db, ws.protocol_url.clone(), protocol_source(12, false));
    let (s5_revert, _) = run_check_timed(
        &db,
        &log,
        &ws.pkg_url,
        &ws.protocol_url,
        true,
        "S5_revert_warm",
    );
    print_metrics(&s5_revert);
}

#[test]
#[ignore]
fn actor_dispatch_salsa_scaling_8_16_32_128() {
    for n in [8usize, 16, 32, 128] {
        let ws = BenchWorkspace::create(n);
        let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
        let mut db = DriverDataBase::with_salsa_query_log(log.clone());
        assert!(!fe_driver::init_ingot(&mut db, &ws.pkg_url));
        let label = format!("scaling_N{n}");
        let (m, _) = run_check_timed(&db, &log, &ws.pkg_url, &ws.protocol_url, true, &label);
        print_metrics(&m);
        println!(
            "{{\"scaling_N\":{},\"wall_ms_per_method\":{:.3},\"queries_per_method\":{:.3}}}",
            n,
            m.wall_ms / (n as f64),
            (m.total_will_execute as f64) / (n as f64)
        );
    }
}

// Source-level guard checking that sync `core::actor` stays free of `u64`,
// async resolution types, and wire/host imports. Full `Target::Gpu` compiler
// checking awaits stacking the GPU target branch.
#[test]
fn core_actor_source_avoids_async_and_u64() {
    let ingots = workspace_ingots_dir();
    let core_actor_raw =
        std::fs::read_to_string(ingots.join("core/src/actor.fe")).expect("read core/src/actor.fe");
    let core_actor_code: String = core_actor_raw
        .lines()
        .filter(|line| !line.trim_start().starts_with("//"))
        .collect::<Vec<_>>()
        .join("\n");
    assert!(core_actor_code.contains("pub trait Request"));
    assert!(core_actor_code.contains("pub trait Handles<M: Request>"));
    assert!(
        !core_actor_code.contains("u64"),
        "sync core::actor must not reference u64"
    );
    assert!(
        !core_actor_code.contains("Occurrence")
            && !core_actor_code.contains("FaultCause")
            && !core_actor_code.contains("Resolution"),
        "async resolution metadata must live outside sync core::actor"
    );
    assert!(
        !core_actor_code.contains("std::")
            && !core_actor_code.contains("abi")
            && !core_actor_code.contains("ssz")
            && !core_actor_code.contains("evm"),
        "sync core::actor must remain wire-free and host-free"
    );

    let async_res = std::fs::read_to_string(ingots.join("actor/src/async_res.fe"))
        .expect("read actor/src/async_res.fe");
    assert!(async_res.contains("pub struct Occurrence"));
    assert!(async_res.contains("pub enum FaultCause"));
    assert!(async_res.contains("pub enum Resolution<M: Request>"));
}

#[test]
fn const_ambiguous_effect_row_reports_diagnostic() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///const_ambiguous_row.fe").unwrap();
    let src = r#"
trait A {
    uses E
}

trait B {
    uses E
}

struct S {}

impl A for S {
    uses E = ()
}

impl B for S {
    uses E = ()
}

const X: u32 = 1 uses (S::E)
"#;
    db.workspace()
        .touch(&mut db, url.clone(), Some(src.to_string()));
    let file = db.workspace().get(&db, &url).unwrap();
    let top_mod = db.top_mod(file);
    let diags = db.run_on_top_mod(top_mod);
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("ambiguous"),
        "expected ambiguous effect row diagnostic on const uses, got:\n{formatted}"
    );
}

#[test]
fn nested_compose_beyond_two_levels_is_rejected() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("deep_compose");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    let actor_path = workspace_ingots_dir().join("actor");
    let rel_actor = pathdiff_from(&pkg_dir, &actor_path);
    std::fs::write(
        pkg_dir.join("fe.toml"),
        format!(
            "[ingot]\nname = \"deep_compose\"\nversion = \"0.1.0\"\n\n[dependencies]\nactor = {{ path = \"{rel_actor}\" }}\n"
        ),
    )
    .unwrap();
    std::fs::write(
        pkg_dir.join("src/lib.fe"),
        r#"use actor::ProtocolItems
use core::actor::Request

pub struct Ping {}
impl Request for Ping {
    type Reply = u32
}

pub enum Inner {
    Ping(Ping),
}

pub enum Mid {
    #[compose]
    Inner(Inner),
}

pub enum Outer {
    #[compose]
    Mid(Mid),
}

pub mod outer_proto with (ProtocolItems<Outer>)
"#,
    )
    .unwrap();

    let mut db = DriverDataBase::default();
    let url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &url));
    let ingot = db.workspace().containing_ingot(&db, url).unwrap();
    let diags = db.run_on_ingot(ingot);
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("nested #[compose] beyond 2 levels is not supported"),
        "expected 3-level #[compose] diagnostic, got:\n{formatted}"
    );
}
