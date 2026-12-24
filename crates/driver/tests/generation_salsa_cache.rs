//! Incremental Salsa caching and per-query early-cutoff tests for tracked
//! `Derive` and `Generate` queries.

use std::sync::{Arc, Mutex};

use common::{InputDb, SalsaQueryLog};
use fe_driver::DriverDataBase;
use hir::core::generation::{
    RequestEvalOutcome, eval_derive_body, eval_derive_interface, eval_module_request,
    file_generation_requests, ingot_generation_diagnostics, ingot_generation_gate,
};
use salsa::plumbing::AsId;
use url::Url;

fn clear_log(log: &Arc<Mutex<SalsaQueryLog>>) {
    log.lock().unwrap().clear();
}

fn will_exec(log: &Arc<Mutex<SalsaQueryLog>>, db: &DriverDataBase, query: &str) -> usize {
    log.lock().unwrap().will_execute_count(db, query)
}

fn will_exec_key(
    log: &Arc<Mutex<SalsaQueryLog>>,
    db: &DriverDataBase,
    query: &str,
    key_id: salsa::Id,
) -> usize {
    log.lock()
        .unwrap()
        .will_execute_count_for_key(db, query, key_id)
}

fn provider_source(prov_expr: &str) -> String {
    format!(
        r#"
use core::derive::Derive
use core::meta::{{Code, Item}}
use core::reflect::{{Reflect, field_count}}

pub trait CountFields {{
    fn count(self) -> u256
}}

pub struct CountDerive {{}}

impl Derive<trait CountFields> for CountDerive {{
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let n: u256 = field_count(subject) as u256 + ({prov_expr})
        quote {{
            fn count(self) -> u256 {{
                ${{n}}
            }}
        }}
    }}
}}
"#
    )
}

fn derived_source(
    runtime_val: u32,
    unrelated_field: &str,
    derived_fields: &str,
    prov_expr: &str,
) -> String {
    format!(
        r#"
use core::derive::Derive
use core::meta::{{Code, Item}}
use core::reflect::{{Reflect, field_count}}

pub trait CountFields {{
    fn count(self) -> u256
}}

pub struct CountDerive {{}}

impl Derive<trait CountFields> for CountDerive {{
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let n: u256 = field_count(subject) as u256 + ({prov_expr})
        quote {{
            fn count(self) -> u256 {{
                ${{n}}
            }}
        }}
    }}
}}

pub struct Derived {{
    {derived_fields}
}}

impl CountFields for Derived with (CountDerive)

pub struct Unrelated {{
    pub {unrelated_field}: u32,
}}

pub fn runtime_helper() -> u32 {{
    {runtime_val}
}}
"#
    )
}

#[test]
fn unrelated_file_edit_does_not_reexecute_derive_queries() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let lib_src = derived_source(100, "a", "pub x: u256,", "40 + 2");
    std::fs::write(pkg_dir.join("src/lib.fe"), &lib_src).unwrap();
    std::fs::write(
        pkg_dir.join("src/other.fe"),
        "pub fn other() -> u32 { 1 }\n",
    )
    .unwrap();

    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));

    let lib_url = Url::from_file_path(pkg_dir.join("src/lib.fe")).unwrap();
    let other_url = Url::from_file_path(pkg_dir.join("src/other.fe")).unwrap();
    let lib_file = db.workspace().get(&db, &lib_url).expect("lib.fe");

    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_ingot(ingot).has_errors(&db));
    }

    let slots = file_generation_requests(&db, lib_file);
    assert_eq!(slots.len(), 1);
    let slot = slots[0];

    // Edit an unrelated sibling file and re-query the derive slot on lib.fe.
    clear_log(&log);
    db.workspace().update(
        &mut db,
        other_url,
        "pub fn other() -> u32 { 2 }\n".to_string(),
    );
    let ingot = db
        .workspace()
        .containing_ingot(&db, pkg_url)
        .expect("pkg ingot");
    assert!(matches!(
        eval_derive_interface(&db, ingot, slot),
        RequestEvalOutcome::Ok(_)
    ));
    assert!(matches!(
        eval_derive_body(&db, ingot, slot),
        RequestEvalOutcome::Ok(hook) if !hook.code.is_empty()
    ));
    assert_eq!(
        will_exec(&log, &db, "eval_derive_interface"),
        0,
        "unrelated file edit must not re-execute eval_derive_interface"
    );
    assert_eq!(
        will_exec(&log, &db, "eval_derive_body"),
        0,
        "unrelated file edit must not re-execute eval_derive_body"
    );
}

#[test]
fn same_length_body_and_unrelated_struct_edits_do_not_reexecute_derive() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let lib_v1 = derived_source(100, "a", "pub x: u256,", "40 + 2");
    std::fs::write(pkg_dir.join("src/lib.fe"), &lib_v1).unwrap();
    std::fs::write(
        pkg_dir.join("src/other.fe"),
        "pub struct Other { pub a: u32 }\n",
    )
    .unwrap();

    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));

    let lib_url = Url::from_file_path(pkg_dir.join("src/lib.fe")).unwrap();
    let other_url = Url::from_file_path(pkg_dir.join("src/other.fe")).unwrap();
    let lib_file = db.workspace().get(&db, &lib_url).expect("lib.fe");

    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }

    // Same-byte-length runtime function body edit in the same file: 100 -> 200.
    clear_log(&log);
    let lib_v2 = derived_source(200, "a", "pub x: u256,", "40 + 2");
    db.workspace().update(&mut db, lib_url.clone(), lib_v2);
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert_eq!(
        will_exec(&log, &db, "eval_derive_interface"),
        0,
        "same-length runtime body edit must not re-execute eval_derive_interface"
    );
    assert_eq!(
        will_exec(&log, &db, "eval_derive_body"),
        0,
        "same-length runtime body edit must not re-execute eval_derive_body"
    );

    // Unrelated struct edit in a sibling module: `Other.a` -> `Other.b`.
    clear_log(&log);
    db.workspace().update(
        &mut db,
        other_url,
        "pub struct Other { pub b: u32 }\n".to_string(),
    );
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert_eq!(
        will_exec(&log, &db, "eval_derive_interface"),
        0,
        "unrelated struct edit must not re-execute eval_derive_interface"
    );
    assert_eq!(
        will_exec(&log, &db, "eval_derive_body"),
        0,
        "unrelated struct edit must not re-execute eval_derive_body"
    );
}

#[test]
fn derived_struct_edit_recomputes_and_noop_plan_cuts_off_prepared_scope_graph() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(pkg_dir.join("src/provider.fe"), provider_source("40 + 2")).unwrap();
    let consumer_v1 = r#"
use ingot::provider::{CountDerive, CountFields}

pub struct Derived {
    pub x: u256,
}

impl CountFields for Derived with (CountDerive)

static_assert(Derived { x: 1 }.count() == 43)
"#;
    std::fs::write(pkg_dir.join("src/lib.fe"), consumer_v1).unwrap();

    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));

    let lib_url = Url::from_file_path(pkg_dir.join("src/lib.fe")).unwrap();
    let prov_url = Url::from_file_path(pkg_dir.join("src/provider.fe")).unwrap();
    let lib_file = db.workspace().get(&db, &lib_url).expect("lib.fe");

    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        let diags = db.run_on_top_mod(db.top_mod(lib_file));
        assert!(
            !diags.has_errors(&db),
            "unexpected initial diags:\n{}",
            diags.format_diags(&db)
        );
    }

    // Edit the derived struct to have 2 fields -> eval_derive_body must re-execute.
    clear_log(&log);
    let consumer_v2 = r#"
use ingot::provider::{CountDerive, CountFields}

pub struct Derived {
    pub x: u256,
    pub y: u256,
}

impl CountFields for Derived with (CountDerive)

static_assert(Derived { x: 1, y: 2 }.count() == 44)
"#;
    db.workspace()
        .update(&mut db, lib_url, consumer_v2.to_string());
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        let diags2 = db.run_on_top_mod(db.top_mod(lib_file));
        assert!(
            !diags2.has_errors(&db),
            "expected derived struct edit to recompute count == 44, got:\n{}",
            diags2.format_diags(&db)
        );
    }
    assert!(
        will_exec(&log, &db, "eval_derive_body") >= 1,
        "editing derived struct must re-execute eval_derive_body"
    );

    // No-op provider edit (`40 + 2` -> `41 + 1`, identical output 42):
    // eval_derive_body re-executes, produces an equal FrozenCode, and Prepared
    // scope_graph_impl for lib.fe cuts off with 0 executions.
    let prepared_lib_id = db.top_mod(lib_file).as_id();
    clear_log(&log);
    db.workspace()
        .update(&mut db, prov_url, provider_source("41 + 1"));
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        let diags3 = db.run_on_top_mod(db.top_mod(lib_file));
        assert!(
            !diags3.has_errors(&db),
            "expected clean recheck after no-op provider edit, got:\n{}",
            diags3.format_diags(&db)
        );
    }
    assert!(
        will_exec(&log, &db, "eval_derive_body") >= 1,
        "provider body edit must re-execute eval_derive_body"
    );
    assert_eq!(
        will_exec_key(&log, &db, "scope_graph_impl", prepared_lib_id),
        0,
        "identical derive plan output must cut off Prepared scope_graph_impl on lib.fe"
    );
}

#[test]
fn generate_module_caching_and_noop_early_cutoff() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("gen_pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"gen_pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();

    let gen_provider = |expr: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub struct ApiGen {{}}

impl Generate for ApiGen {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let v: u256 = {expr}
        quote {{
            pub const VAL: u256 = ${{v}}
        }}
    }}
}}
"#
        )
    };
    let lib_src = |runtime_val: u32| {
        format!(
            r#"
use ingot::gen_provider::ApiGen

pub mod api with (ApiGen)

static_assert(api::VAL == 42)

pub fn runtime_fn() -> u32 {{
    {runtime_val}
}}
"#
        )
    };

    std::fs::write(pkg_dir.join("src/gen_provider.fe"), gen_provider("40 + 2")).unwrap();
    std::fs::write(pkg_dir.join("src/lib.fe"), lib_src(100)).unwrap();
    std::fs::write(
        pkg_dir.join("src/other.fe"),
        "pub fn other() -> u32 { 1 }\n",
    )
    .unwrap();

    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));

    let lib_url = Url::from_file_path(pkg_dir.join("src/lib.fe")).unwrap();
    let prov_url = Url::from_file_path(pkg_dir.join("src/gen_provider.fe")).unwrap();
    let other_url = Url::from_file_path(pkg_dir.join("src/other.fe")).unwrap();
    let lib_file = db.workspace().get(&db, &lib_url).expect("lib.fe");

    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("gen_pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        let diags = db.run_on_top_mod(db.top_mod(lib_file));
        assert!(
            !diags.has_errors(&db),
            "unexpected initial generate diags:\n{}",
            diags.format_diags(&db)
        );
    }

    let slots = file_generation_requests(&db, lib_file);
    assert_eq!(slots.len(), 1);
    let slot = slots[0];

    // 1. Unrelated file edit: 0 WillExecute on eval_module_request.
    clear_log(&log);
    db.workspace().update(
        &mut db,
        other_url,
        "pub fn other() -> u32 { 2 }\n".to_string(),
    );
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("gen_pkg ingot");
        assert!(matches!(
            eval_module_request(&db, ingot, slot),
            RequestEvalOutcome::Ok(_)
        ));
    }
    assert_eq!(
        will_exec(&log, &db, "eval_module_request"),
        0,
        "unrelated file edit must not re-execute eval_module_request"
    );

    // 2. Same-byte-length runtime body edit in lib.fe: 0 WillExecute on eval_module_request.
    clear_log(&log);
    db.workspace().update(&mut db, lib_url, lib_src(200));
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("gen_pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert_eq!(
        will_exec(&log, &db, "eval_module_request"),
        0,
        "same-length runtime body edit must not re-execute eval_module_request"
    );

    // 3. No-op provider edit (`40 + 2` -> `41 + 1`): eval_module_request re-executes,
    // produces an identical FrozenModulePlan, and Prepared scope_graph_impl on lib.fe
    // cuts off with 0 executions.
    let prepared_lib_id = db.top_mod(lib_file).as_id();
    clear_log(&log);
    db.workspace()
        .update(&mut db, prov_url, gen_provider("41 + 1"));
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("gen_pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        let diags = db.run_on_top_mod(db.top_mod(lib_file));
        assert!(
            !diags.has_errors(&db),
            "unexpected diags after no-op module provider edit:\n{}",
            diags.format_diags(&db)
        );
    }
    assert!(
        will_exec(&log, &db, "eval_module_request") >= 1,
        "module provider edit must re-execute eval_module_request"
    );
    assert_eq!(
        will_exec_key(&log, &db, "scope_graph_impl", prepared_lib_id),
        0,
        "identical module plan output must cut off Prepared scope_graph_impl on lib.fe"
    );
}

#[test]
fn failure_and_recovery_report_through_analysis_pass_without_prepare() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///salsa_cache_fail_recover.fe").unwrap();

    let broken = r#"
pub trait Tag {
    fn tag(self) -> u256
}

pub struct NotProvider {}
pub struct S {}
impl Tag for S with (NotProvider)
"#;
    let file = db
        .workspace()
        .update(&mut db, url.clone(), broken.to_string());
    {
        let ingot = file.containing_ingot(&db).expect("standalone ingot");
        assert!(!ingot_generation_gate(&db, ingot));
        assert!(!ingot_generation_diagnostics(&db, ingot).is_empty());

        let fail_diags = db.run_on_top_mod(db.top_mod(file));
        let formatted = fail_diags.format_diags(&db);
        assert!(
            fail_diags.has_errors(&db) && formatted.contains("error[8-0090]:"),
            "expected GenerationAnalysisPass to report error[8-0090], got:\n{formatted}"
        );
    }

    let valid = derived_source(100, "a", "pub x: u256,", "40 + 2");
    db.workspace().update(&mut db, url, valid);
    let ingot = file.containing_ingot(&db).expect("standalone ingot");
    assert!(ingot_generation_gate(&db, ingot));
    assert!(ingot_generation_diagnostics(&db, ingot).is_empty());
    let ok_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !ok_diags.has_errors(&db),
        "expected clean recovery without imperative preparation, got:\n{}",
        ok_diags.format_diags(&db)
    );
}

#[test]
fn generation_gate_skips_unused_closed_interface() {
    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    let url = Url::parse("file:///ordinary.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some("pub struct Plain {}".to_string()));
    let ingot = file.containing_ingot(&db).unwrap();
    clear_log(&log);
    assert!(ingot_generation_gate(&db, ingot));
    assert_eq!(will_exec(&log, &db, "ingot_closed_interface_check"), 0);
}
