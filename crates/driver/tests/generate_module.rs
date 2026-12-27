use std::collections::BTreeSet;

use common::{InputDb, diagnostics::CompleteDiagnostic, file::File, stdlib::is_embedded_builtin};
use fe_driver::DriverDataBase;
use hir::{
    analysis::diagnostics::DiagnosticVoucher,
    core::generation::{
        RequestEvalOutcome, eval_module_request, file_generation_requests,
        ingot_generation_diagnostics,
    },
};
use url::Url;

fn file_gen_diags(db: &DriverDataBase, file: File) -> Vec<CompleteDiagnostic> {
    let Some(ingot) = file.containing_ingot(db) else {
        return Vec::new();
    };
    ingot_generation_diagnostics(db, ingot)
        .iter()
        .map(|d| d.to_complete(db))
        .collect()
}

fn ingot_gen_diags(db: &DriverDataBase, root_url: &Url) -> Vec<CompleteDiagnostic> {
    fn collect(
        db: &DriverDataBase,
        url: &Url,
        seen: &mut BTreeSet<String>,
        out: &mut Vec<CompleteDiagnostic>,
    ) {
        if is_embedded_builtin(url) || !seen.insert(url.as_str().to_string()) {
            return;
        }
        for (_, dep_url) in db.dependency_graph().direct_dependencies(db, url) {
            collect(db, &dep_url, seen, out);
        }
        if let Some(ingot) = db.workspace().containing_ingot(db, url.clone()) {
            out.extend(
                ingot_generation_diagnostics(db, ingot)
                    .iter()
                    .map(|d| d.to_complete(db)),
            );
        }
    }
    let mut seen = BTreeSet::new();
    let mut out = Vec::new();
    collect(db, root_url, &mut seen, &mut out);
    out
}

#[test]
fn multi_item_generated_module_and_typed_interface_smoke() {
    let source = r#"
use core::meta::{
    Code, Fields, Generate, Ident, Init, Item, Params, Variants, append, empty, ident_of, init,
}
use core::reflect::{Reflect, field_count}

pub struct SeedData {
    pub x: u256,
    pub y: u256,
}

pub trait ValueOf {
    fn value_of(self) -> u256
}

pub struct ApiGen {}

impl Generate for ApiGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let count: u256 = field_count(SeedData) as u256
        let rec_name: Ident = ident_of([82, 101, 99]) // "Rec"
        let fn_name: Ident = ident_of([109, 97, 107, 101]) // "make"
        let extra_fields: Code<Fields> = quote fields { pub b: u256 }
        let extra_params: Code<Params> = quote params { _ b: u256 }
        let extra_variants: Code<Variants> = quote variants { Two(u256) }
        let extra_args: Code<Init> = init(quote { 7 })
        let items_a: Code<Item> = quote {
            pub const FIELD_COUNT: u256 = ${count}

            pub struct ${rec_name} {
                pub a: u256,
                ${..extra_fields},
            }

            pub enum Tag {
                One,
                ${..extra_variants},
            }

            pub fn add_pair(_ a: u256, ${..extra_params}) -> u256 {
                a + b
            }

            pub fn ${fn_name}(_ a: u256) -> ${rec_name} {
                ${rec_name} { a, b: add_pair(a, ${..extra_args}) }
            }
        }
        let items_b: Code<Item> = quote {
            impl ValueOf for ${rec_name} {
                fn value_of(self) -> u256 {
                    self.a + self.b
                }
            }
        }
        append<Item>(items_a, items_b)
    }
}

pub mod api with (ApiGen)

static_assert(api::FIELD_COUNT == 2)
static_assert(api::make(5).value_of() == 17)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///generate_multi_item.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let slots = file_generation_requests(&db, file);
    assert_eq!(slots.len(), 1);
    let ingot = file.containing_ingot(&db).expect("standalone ingot");
    let RequestEvalOutcome::Ok(plan) = eval_module_request(&db, ingot, slots[0]) else {
        panic!("expected module plan");
    };
    assert!(
        !plan.reflected_ingots.is_empty(),
        "expected reflected_ingots evidence to be persisted on module plan"
    );

    let top_mod = db.top_mod(file);
    let hir_diags = db.run_on_top_mod(top_mod);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
    drop(hir_diags);
}

#[test]
fn cross_package_dependency_reflection_two_requests_same_provider() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep_gen");
    let app_dir = tmp.path().join("app_reflect");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep_gen\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct PairGen {}

impl Generate for PairGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct Item {
                pub val: u256,
            }
        }
    }
}

pub mod left with (PairGen)
pub mod right with (PairGen)
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_reflect\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_gen = { path = \"../dep_gen\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Init, Item, construct, init}
use core::reflect::{Reflect, field_count}
use dep_gen::{left, right}

pub trait MakeOne {
    fn make_one() -> Self
}

pub struct MakeOneDerive {}

impl Derive<trait MakeOne> for MakeOneDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = field_count(subject)
        let inits: Code<Init> = init(quote { 1 })
        let body = construct(subject, inits)
        quote {
            fn make_one() -> Self {
                ${body}
            }
        }
    }
}

pub struct WrapLeft {
    pub inner: left::Item,
}

pub struct WrapRight {
    pub inner: right::Item,
}

impl MakeOne for left::Item with (MakeOneDerive)
impl MakeOne for right::Item with (MakeOneDerive)

static_assert(left::Item::make_one().val == 1)
static_assert(right::Item::make_one().val == 1)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected cross-package gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );

    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app_reflect ingot");
    let hir_diags = db.run_on_ingot(app_ingot);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected cross-package HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn pending_dependency_test1_path_emits_19_0000() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct GenB {}
            impl Generate for GenB {
                fn generate() -> Code<Item> uses (Reflect) {
                    quote { pub const X: u256 = 1 }
                }
            }
        }
    }
}

pub mod a with (GenA)
pub mod b with (a::GenB)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///pending_path.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty() && formatted.contains("19-0000") && formatted.contains("`a`"),
        "expected 19-0000 pending path error naming `a`, got:\n{formatted}"
    );
}

#[test]
fn pending_dependency_test2_named_and_glob_imports_emit_19_0000() {
    let named_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use a::GenB

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const X: u256 = 1 }
    }
}

pub mod a with (GenA)
pub mod b with (GenB)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///pending_named_import.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(named_src.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty() && formatted.contains("19-0000") && formatted.contains("`a`"),
        "expected 19-0000 pending named import error naming `a`, got:\n{formatted}"
    );

    let glob_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use a::*

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const X: u256 = 1 }
    }
}

pub mod a with (GenA)
pub mod b with (GenB)
"#;

    let url2 = Url::parse("file:///pending_glob_import.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(glob_src.to_string()));
    let gen_diags2 = file_gen_diags(&db, file2);
    let formatted2 = db.format_complete_diagnostics(&gen_diags2);
    assert!(
        !gen_diags2.is_empty() && formatted2.contains("19-0000") && formatted2.contains("`a`"),
        "expected 19-0000 pending glob import error naming `a`, got:\n{formatted2}"
    );
}

#[test]
fn pending_dependency_test3_authored_candidate_emits_19_0000() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct GenB {} }
    }
}

impl Generate for a::GenB {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const X: u256 = 1 }
    }
}

pub mod a with (GenA)
pub mod b with (GenA)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///pending_candidate.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty()
            && formatted.contains("19-0000")
            && formatted.contains("authored `impl`"),
        "expected 19-0000 pending authored candidate error, got:\n{formatted}"
    );
}

#[test]
fn pending_dependency_test4_open_input_emits_19_0000() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait Make {
    fn make() -> Self
}

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const A: u256 = 1 }
    }
}

pub struct OpenGen {}
impl Generate for OpenGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Make::make()
        quote { pub const B: u256 = 2 }
    }
}

pub mod a with (GenA)
pub mod b with (OpenGen)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///pending_open_input.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty() && formatted.contains("19-0000"),
        "expected 19-0000 pending open-input error, got:\n{formatted}"
    );
}

#[test]
fn locality_acceptance_and_rejection() {
    let ok_source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait ForeignTrait {
    fn val(self) -> u256
}

pub struct ForeignType {}

pub struct LocalGen {}
impl Generate for LocalGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct LocalType {}
            pub trait LocalTrait {
                fn local_val(self) -> u256
            }
            impl LocalType {
                pub fn inherent(self) -> u256 { 1 }
            }
            impl ForeignTrait for LocalType {
                fn val(self) -> u256 { 2 }
            }
            impl LocalTrait for ForeignType {
                fn local_val(self) -> u256 { 3 }
            }
        }
    }
}

pub mod ok_mod with (LocalGen)

static_assert(ok_mod::LocalType {}.inherent() == 1)
static_assert(ForeignTrait::val(ok_mod::LocalType {}) == 2)
static_assert(ok_mod::LocalTrait::local_val(ForeignType {}) == 3)
"#;

    let mut db = DriverDataBase::default();
    let ok_url = Url::parse("file:///locality_ok.fe").unwrap();
    let ok_file = db
        .workspace()
        .touch(&mut db, ok_url, Some(ok_source.to_string()));
    let ok_diags = file_gen_diags(&db, ok_file);
    assert!(
        ok_diags.is_empty(),
        "expected local generated impls to pass, got:\n{}",
        db.format_complete_diagnostics(&ok_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(ok_file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
    drop(hir_diags);

    let bad_source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait ForeignTrait {
    fn val(self) -> u256
}

pub struct ForeignType {}

pub struct NonLocalGen {}
impl Generate for NonLocalGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            impl ForeignTrait for ForeignType {
                fn val(self) -> u256 { 9 }
            }
        }
    }
}

pub mod bad_mod with (NonLocalGen)
"#;

    let bad_url = Url::parse("file:///locality_bad.fe").unwrap();
    let bad_file = db
        .workspace()
        .touch(&mut db, bad_url, Some(bad_source.to_string()));
    let bad_diags = file_gen_diags(&db, bad_file);
    let formatted = db.format_complete_diagnostics(&bad_diags);
    assert!(
        !bad_diags.is_empty() && formatted.contains("rigid occurrence"),
        "expected locality rejection for non-local generated impl, got:\n{formatted}"
    );
}

#[test]
fn quoted_extern_inside_generated_module_and_untrusted_rejection() {
    let ok_source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct HostGen {}

impl Generate for HostGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            extern {
                pub fn host_add(_ a: u32, _ b: u32) -> u32
            }

            pub fn call_add(_ a: u32, _ b: u32) -> u32 {
                unsafe { host_add(a, b) }
            }
        }
    }
}

pub mod host with (HostGen)

pub fn entry() -> u32 {
    host::call_add(2, 3)
}
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///quoted_extern_ok.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(ok_source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags for quoted extern:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let top_mod = db.top_mod(file);
    let hir_diags = db.run_on_top_mod(top_mod);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags for quoted extern:\n{}",
        hir_diags.format_diags(&db)
    );

    // Cross-package untrusted provider emitting `extern` + `unsafe` wrapper
    // must be rejected by UnsafeTrust when `allow_unsafe` is not granted.
    let tmp = tempfile::tempdir().expect("tempdir");
    let prov_dir = tmp.path().join("untrusted_host_gen");
    let app_dir = tmp.path().join("app_host");
    std::fs::create_dir_all(prov_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        prov_dir.join("fe.toml"),
        "[ingot]\nname = \"untrusted_host_gen\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        prov_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct UntrustedHostGen {}

impl Generate for UntrustedHostGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            extern {
                pub fn host_ping() -> u32
            }

            pub fn ping() -> u32 {
                unsafe { host_ping() }
            }
        }
    }
}
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_host\"\nversion = \"0.1.0\"\n\n[dependencies]\nuntrusted_host_gen = { path = \"../untrusted_host_gen\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use untrusted_host_gen::UntrustedHostGen

pub mod host with (UntrustedHostGen)

pub fn run() -> u32 {
    host::ping()
}
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut pkg_db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut pkg_db, &app_url));
    let pkg_gen_diags = ingot_gen_diags(&pkg_db, &app_url);
    assert!(
        pkg_gen_diags.is_empty(),
        "generation itself should succeed:\n{}",
        pkg_db.format_complete_diagnostics(&pkg_gen_diags)
    );
    let app_ingot = pkg_db
        .workspace()
        .containing_ingot(&pkg_db, app_url)
        .expect("app_host ingot");
    let pkg_mir_diags = pkg_db.mir_diagnostics_for_ingot(app_ingot);
    let formatted = pkg_db.format_complete_diagnostics(&pkg_mir_diags);
    assert!(
        !pkg_mir_diags.is_empty()
            && formatted.contains("untrusted_host_gen")
            && formatted.contains("unsafe"),
        "expected UnsafeTrust rejection blaming `untrusted_host_gen` for generated extern/unsafe, got:\n{formatted}"
    );
}

#[test]
fn stale_module_plan_invalidation_on_edit() {
    let v1 = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct GenV1 {}
impl Generate for GenV1 {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VAL: u256 = 10 }
    }
}

pub mod m with (GenV1)
static_assert(m::VAL == 10)
"#;

    let v2 = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct GenV2 {}
impl Generate for GenV2 {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VAL: u256 = 20 }
    }
}

pub mod m with (GenV2)
static_assert(m::VAL == 20)
"#;

    let v3 = "pub const PLAIN: u256 = 30\nstatic_assert(PLAIN == 30)\n";

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///stale_mod.fe").unwrap();

    let file = db.workspace().touch(&mut db, url.clone(), Some(v1.into()));
    assert!(file_gen_diags(&db, file).is_empty());
    assert_eq!(file_generation_requests(&db, file).len(), 1);
    assert!(!db.run_on_top_mod(db.top_mod(file)).has_errors(&db));

    let file = db.workspace().update(&mut db, url.clone(), v2.into());
    assert!(file_gen_diags(&db, file).is_empty());
    assert_eq!(file_generation_requests(&db, file).len(), 1);
    assert!(!db.run_on_top_mod(db.top_mod(file)).has_errors(&db));

    let file = db.workspace().update(&mut db, url, v3.into());
    assert!(file_gen_diags(&db, file).is_empty());
    assert!(
        file_generation_requests(&db, file).is_empty(),
        "stale module requests should disappear when request is removed"
    );
    assert!(!db.run_on_top_mod(db.top_mod(file)).has_errors(&db));
}

#[test]
fn fragment_hygiene_cross_fragment_and_domain_separation() {
    let source = r#"
use core::meta::{Code, Generate, Item, append}
use core::reflect::Reflect

pub struct Dup {
    pub x: u256,
}

const VAL: u256 = 99

pub struct HygieneGen {}
impl Generate for HygieneGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let frag1: Code<Item> = quote {
            pub const VAL: u256 = 10
            pub const Dup: u256 = 5
            pub fn from_frag1() -> u256 { VAL }
            pub fn take_dup(_ d: Dup) -> u256 { d.x + Dup }
        }
        let frag2: Code<Item> = quote {
            pub fn from_frag2() -> u256 { VAL }
        }
        append<Item>(frag1, frag2)
    }
}

pub mod h with (HygieneGen)

static_assert(h::from_frag1() == 10)
static_assert(h::from_frag2() == 99)
static_assert(h::take_dup(Dup { x: 10 }) == 15)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///fragment_hygiene.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

fn check_reflection_request(source: &str, expected_error: Option<&str>) {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///reflection.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_owned()));
    let generation = file_gen_diags(&db, file);
    let hir = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let diagnostics = db.format_complete_diagnostics(&generation);
    if let Some(message) = expected_error {
        assert_eq!(generation.len(), 1, "{source}\n{diagnostics}");
        assert!(
            generation[0].message.contains(message),
            "{source}\n{diagnostics}"
        );
    } else {
        assert!(generation.is_empty(), "{source}\n{diagnostics}");
    }
    // The module pass may also report the same generation error.
    assert!(
        hir.is_empty() || hir == generation,
        "{source}\n{}",
        db.format_complete_diagnostics(&hir)
    );
}

#[test]
fn suspended_projection_preserves_reflection_caller_visibility() {
    let source = r#"
use core::meta::*
use core::reflect::*

pub mod model {
    pub enum Event {
        Record { hidden: bool, pub shown: u256 },
    }

    pub const fn forward(_ value: mut u8) -> mut u8 { mut value }
}

pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let record = variant(model::Event, 0)
        var value: u8 = 0
        let counter = mut model::forward(mut value)
        let count = variant_field_count(record)
        let index = field_index(variant_field(record, 0))
        counter += 1
        core::assert(value == 1)
        core::assert(count == 1)
        core::assert(index == 1)
        empty<Item>()
    }
}
pub mod generated with (Probe)
"#;
    check_reflection_request(source, None);
}

#[test]
fn generated_type_and_member_attribute_names_follow_declaration_order() {
    let source = r#"
use core::meta::*
use core::reflect::*

#[abi]
/// Documentation is not a reflected normal attribute.
#[type_alpha]
/// This doc comment is excluded between retained attributes too.
#[type_beta]
pub struct Annotated { pub id: u256 }

pub mod model {
    pub struct Subject {
        #[hidden_field]
        hidden: u256,
        /// The visible field keeps its written index after its predecessor is filtered out.
        #[field_alpha]
        pub shown: u256,
    }

    pub enum Event {
        /// Doc comments do not enter the variant attribute index.
        #[variant_alpha]
        Record {
            #[hidden_payload]
            hidden: bool,
            /// The field attribute uses the original record-field index.
            #[payload_alpha]
            pub shown: u256,
        },
        Open { pub value: u256 },
        Pair(u256, bool),
        End,
    }

    pub struct Tuple(pub u256)
}

pub struct AttrGen {}
impl Generate for AttrGen {
    fn generate() -> Code<Item> uses (Reflect) {
        core::assert(type_attr_count(Annotated) == 2)
        let type_first = attr_name(type_attr(Annotated, 0))
        let type_second = attr_name(type_attr(Annotated, 1))

        let subject_field = field(model::Subject, 0)
        core::assert(field_attr_count(subject_field) == 1)
        let field_name = attr_name(field_attr(subject_field, 0))

        let event_variant = variant(model::Event, 0)
        core::assert(variant_attr_count(event_variant) == 1)
        let variant_name = attr_name(variant_attr(event_variant, 0))
        core::assert(variant_field_count(event_variant) == 1)
        let payload_field = variant_field(event_variant, 0)
        core::assert(field_attr_count(payload_field) == 1)
        let payload_name = attr_name(field_attr(payload_field, 0))

        core::assert(field_index(subject_field) == 1)
        core::assert(field_index(payload_field) == 1)
        core::assert(type_eq(field_ty(payload_field), u256))
        core::assert(describe(model::Event).variants[0].field_count == 1)
        let public_record = variant(model::Event, 1)
        let _ = construct_variant(public_record, init(quote { 7 }))
        let _ = with_variant_pat<Expr>(
            public_record, BindMode::Ref, |_p: Code<Pat>, _s: PatScope| { quote { 0 } },
        )
        let pair = variant(model::Event, 2)
        core::assert(variant_field_count(pair) == 2)
        core::assert(field_attr_count(variant_field(pair, 1)) == 0)
        core::assert(variant_field_count(variant(model::Event, 3)) == 0)
        let tuple_field = field(model::Tuple, 0)
        let tuple_attr_count = field_attr_count(tuple_field)
        core::assert(tuple_attr_count == 0)
        quote {
            pub const ${type_first}: bool = true
            pub const ${type_second}: bool = false
            pub const ${field_name}: bool = true
            pub const ${variant_name}: bool = true
            pub const ${payload_name}: bool = true
        }
    }
}

pub mod generated with (AttrGen)
static_assert(generated::type_alpha && !generated::type_beta)
static_assert(generated::field_alpha)
static_assert(generated::variant_alpha)
static_assert(generated::payload_alpha)
"#;
    check_reflection_request(source, None);
}

#[test]
fn generated_record_variant_visibility_and_attribute_bounds() {
    let hidden = "cannot construct or destructure an enum variant with inaccessible fields";
    let bounds = "index out of bounds";
    for (operation, error) in [
        ("construct_variant(v, init(quote { 7 }))", hidden),
        (
            "with_variant_pat<Expr>(v, BindMode::Ref, |_p: Code<Pat>, _s: PatScope| { quote { 0 } })",
            hidden,
        ),
        ("type_attr(model::Event, 1)", bounds),
        ("variant_attr(v, 1)", bounds),
        ("field_attr(variant_field(v, 0), 1)", bounds),
        ("variant_field(v, 1)", bounds),
    ] {
        let source = format!(
            r#"
use core::meta::*
use core::reflect::*

pub mod model {{
    #[event_marker]
    pub enum Event {{
        #[record_marker]
        Record {{
            hidden: bool,
            #[payload]
            pub visible: u256,
        }},
    }}
}}

pub struct Probe {{}}
impl Generate for Probe {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let v = variant(model::Event, 0)
        let _ = {operation}
        empty<Item>()
    }}
}}
pub mod generated with (Probe)
"#
        );
        check_reflection_request(&source, Some(error));
    }
}

#[test]
fn generated_variant_marker_reflection_matches_compose_request() {
    let source = r#"
use core::meta::*
use core::reflect::*

pub enum Request {
    #[unrelated]
    #[compose]
    Bare,
    #[compose = true]
    Valued,
    #[compose(1)]
    WithArgs,
    #[unrelated]
    Unrelated,
}

#[kind_none]
#[kind_ident = fast]
#[kind_int = 7]
#[kind_bool = true]
#[kind_str = "x"]
#[kind_expr = 1 + 2]
#[kind_path = marker::value]
pub struct ValueKinds {}

pub struct FieldMarkers {
    #[field_alpha]
    pub id: u256,
}

fn has_compose(_ v: Variant) -> bool uses (Reflect) {
    let compose_id = ident_of([99, 111, 109, 112, 111, 115, 101])
    let count = variant_attr_count(v)
    var i: usize = 0
    while i < count {
        let a = variant_attr(v, i)
        if ident_eq(attr_name(a), compose_id) {
            return attr_arg_count(a) == 0 && attr_value_kind(a) == AttrValueKind::None
        }
        i += 1
    }
    false
}

pub struct MarkerProbe {}
impl Generate for MarkerProbe {
    fn generate() -> Code<Item> uses (Reflect) {
        let bare = has_compose(variant(Request, 0))
        let valued = has_compose(variant(Request, 1))
        let with_args = has_compose(variant(Request, 2))
        let unrelated = has_compose(variant(Request, 3))

        let compose_id = ident_of([99, 111, 109, 112, 111, 115, 101])
        let unrelated_id = ident_of([117, 110, 114, 101, 108, 97, 116, 101, 100])
        let bare_attr = variant_attr(variant(Request, 0), 1)
        let value_attr = variant_attr(variant(Request, 1), 0)
        let args_attr = variant_attr(variant(Request, 2), 0)
        let compose_name = attr_name(bare_attr)
        core::assert(attr_arg_count(bare_attr) == 0)
        core::assert(attr_value_kind(bare_attr) == AttrValueKind::None)
        core::assert(attr_arg_count(value_attr) == 0)
        core::assert(attr_value_kind(value_attr) == AttrValueKind::Bool)
        core::assert(attr_arg_count(args_attr) == 1)
        core::assert(attr_value_kind(args_attr) == AttrValueKind::None)
        core::assert(type_attr_count(ValueKinds) == 7)
        core::assert(attr_value_kind(type_attr(ValueKinds, 0)) == AttrValueKind::None)
        core::assert(attr_value_kind(type_attr(ValueKinds, 1)) == AttrValueKind::Ident)
        core::assert(attr_value_kind(type_attr(ValueKinds, 2)) == AttrValueKind::Int)
        core::assert(attr_value_kind(type_attr(ValueKinds, 3)) == AttrValueKind::Bool)
        core::assert(attr_value_kind(type_attr(ValueKinds, 4)) == AttrValueKind::Str)
        core::assert(attr_value_kind(type_attr(ValueKinds, 5)) == AttrValueKind::Opaque)
        core::assert(attr_value_kind(type_attr(ValueKinds, 6)) == AttrValueKind::Opaque)
        core::assert(ident_eq(compose_name, compose_id))
        core::assert(compose_name == compose_id)
        core::assert(!ident_eq(compose_name, unrelated_id))
        core::assert(!(compose_name == unrelated_id))

        let f = field(FieldMarkers, 0)
        core::assert(field_attr_count(f) == 1)
        core::assert(ident_eq(
            attr_name(field_attr(f, 0)),
            ident_of([102, 105, 101, 108, 100, 95, 97, 108, 112, 104, 97]),
        ))
        quote {
            pub const BARE: bool = ${bare}
            pub const VALUED: bool = ${valued}
            pub const WITH_ARGS: bool = ${with_args}
            pub const UNRELATED: bool = ${unrelated}
        }
    }
}
pub mod generated with (MarkerProbe)

static_assert(generated::BARE)
static_assert(!generated::VALUED)
static_assert(!generated::WITH_ARGS)
static_assert(!generated::UNRELATED)
"#;
    check_reflection_request(source, None);
}

fn check_report(
    db: &DriverDataBase,
    diagnostics: &[CompleteDiagnostic],
    expected: &[(File, &str, &str)],
) {
    let [diag] = diagnostics else {
        panic!(
            "expected one diagnostic:\n{}",
            db.format_complete_diagnostics(diagnostics)
        );
    };
    assert_eq!(
        diag.message,
        "bad",
        "{}",
        db.format_complete_diagnostics(diagnostics)
    );
    assert_eq!(diag.sub_diagnostics.len(), expected.len(), "{diag:?}");
    for (i, (label, &(file, message, text))) in
        diag.sub_diagnostics.iter().zip(expected).enumerate()
    {
        let span = label.span.as_ref().expect("located label");
        assert_eq!(span.file, file);
        assert_eq!(label.is_primary(), i == 0);
        assert_eq!(label.message, message);
        let source = file.text(db);
        let start = source.find(text).expect("expected source fragment");
        assert_eq!(
            std::ops::Range::<usize>::from(span.range),
            start..start + text.len(),
            "{diag:?}\n{source}"
        );
    }
}

#[test]
fn generated_marker_failure_tracks_edits_and_recovery() {
    fn check(db: &mut DriverDataBase, source: &str, valid: bool) {
        let url = Url::parse("file:///marker.fe").unwrap();
        let file = db.workspace().update(db, url, source.to_owned());
        let diagnostics = file_gen_diags(db, file);
        let ingot = file.containing_ingot(db).unwrap();
        assert_eq!(
            hir::core::generation::ingot_generation_gate(db, ingot),
            valid
        );
        if valid {
            assert!(diagnostics.is_empty());
            let hir = db.run_on_top_mod(db.top_mod(file));
            assert!(!hir.has_errors(db), "{}", hir.format_diags(db));
        } else {
            check_report(
                db,
                &diagnostics,
                &[
                    (file, "bad", "Child"),
                    (
                        file,
                        "reported here",
                        "fail(DiagSite::Variant(v), [98, 97, 100])",
                    ),
                    (
                        file,
                        "while expanding this generated module request",
                        "pub mod generated with (Probe)",
                    ),
                ],
            );
        }
    }

    let source = r#"
use core::meta::*
use core::reflect::*
pub enum Request {
    #[compose(1)]
    Child,
    // pad
}
fn check_marker(_ v: Variant) uses (Reflect) {
    let a = variant_attr(v, 0)
    if ident_eq(attr_name(a), ident_of([99, 111, 109, 112, 111, 115, 101])) {
        if attr_arg_count(a) != 0 || attr_value_kind(a) != AttrValueKind::None {
            fail(DiagSite::Variant(v), [98, 97, 100])
        }
    }
}
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        check_marker(variant(Request, 0))
        quote { pub const OK: bool = true }
    }
}
pub mod generated with (Probe)
static_assert(generated::OK)
"#;
    let mut warm = DriverDataBase::default();
    check(&mut warm, source, false);
    // Move only the variant. The call and request keep their byte ranges.
    let moved = source.replace("    Child,\n    // pad", "    // pad\n    Child,");
    assert_ne!(source.find("Child"), moved.find("Child"));
    assert_eq!(source.len(), moved.len());
    for (source, valid) in [
        (moved.clone(), false),
        (moved.replace("compose(1)", "compose"), true),
        (moved.replace("compose(1)", "compose = true"), false),
    ] {
        check(&mut warm, &source, valid);
        check(&mut DriverDataBase::default(), &source, valid);
    }
}

#[test]
fn derive_failure_selects_original_declarations() {
    for (declaration, target, site, primary) in [
        (
            "#[abi]\n/// Doc\n#[forbidden]\npub struct Bad { pub x: u256 }",
            "Bad",
            "Attr(type_attr(subject, 0))",
            "#[forbidden]",
        ),
        (
            "#[abi]\npub struct Bad { pub x: u256 }",
            "Bad",
            "Type(subject)",
            "Bad",
        ),
        (
            "#[event]\npub struct Bad {\n    #[indexed]\n    #[forbidden]\n    pub x: u256,\n}",
            "Bad",
            "Attr(field_attr(field(subject, 0), 0))",
            "#[forbidden]",
        ),
        (
            "msg M {\n    #[selector = 1]\n    #[forbidden]\n    Read { x: u256 } -> u256,\n}",
            "M::Read",
            "Attr(type_attr(subject, 0))",
            "#[forbidden]",
        ),
        (
            "msg M {\n    #[selector = 1]\n    Read {\n        #[forbidden]\n        x: u256,\n    } -> u256,\n}",
            "M::Read",
            "Attr(field_attr(field(subject, 0), 0))",
            "#[forbidden]",
        ),
        (
            "msg M {\n    #[selector = 1]\n    Read { x: u256 } -> u256,\n}",
            "M::Read",
            "Field(field(subject, 0))",
            "x: u256",
        ),
        (
            "pub enum Bad {\n    #[forbidden]\n    V,\n}",
            "Bad",
            "Attr(variant_attr(variant(subject, 0), 0))",
            "#[forbidden]",
        ),
        (
            "pub enum Bad { V(u256), }",
            "Bad",
            "Field(variant_field(variant(subject, 0), 0))",
            "u256",
        ),
    ] {
        let call = format!("fail(DiagSite::{site}, [98, 97, 100])");
        let request = format!("impl Check for {target} with (Reject)");
        let source = format!(
            r#"
use core::derive::Derive
use core::meta::*
use core::reflect::*
{declaration}
pub trait Check {{}}
pub struct Reject {{}}
impl Derive<trait Check> for Reject {{
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {{
        {call}
    }}
}}
{request}
"#
        );
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///derive_failure.fe").unwrap();
        let file = db.workspace().update(&mut db, url, source);
        check_report(
            &db,
            &db.run_on_top_mod(db.top_mod(file)).finalize(&db),
            &[
                (file, "bad", primary),
                (file, "reported here", &call),
                (file, "while expanding this derive request", &request),
            ],
        );
    }
}

#[test]
fn generated_attribute_failure_labels_the_generation_request() {
    let message = r#"
        let variants: Code<MsgVariants> = quote msg_variants {
            #[selector = 1]
            #[marker]
            First {}
        }
        quote {
            pub msg Requests {
                ${..variants},
                #[selector = 2]
                #[other]
                Second {}
            }
        }"#;
    let record =
        |attr| format!("quote {{ #[{attr}]\n#[marker]\npub struct First {{ pub amount: u256 }} }}");
    for (body, target) in [
        (message.to_owned(), "Requests::First"),
        (record("abi"), "First"),
        (record("event"), "First"),
        (record("error"), "First"),
    ] {
        let request = "pub mod generated with (Api)";
        let call =
            format!("fail(DiagSite::Attr(type_attr(generated::{target}, 0)), [98, 97, 100])");
        let source = format!(
            r#"
use core::meta::*
use core::reflect::*
pub struct Api {{}}
impl Generate for Api {{
    fn generate() -> Code<Item> uses (Reflect) {{ {body} }}
}}
{request}
const BAD: u256 uses (Reflect) = {call}
"#
        );
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///generated_attribute.fe").unwrap();
        let file = db.workspace().update(&mut db, url, source);
        let diagnostics = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        check_report(
            &db,
            &diagnostics,
            &[(file, "bad", request), (file, "reported here", &call)],
        );
    }
}

#[test]
fn constant_failure_labels_the_field_and_authored_call() {
    let source = r#"
use core::meta::{fail, DiagSite}
use core::reflect::{Reflect, field}
pub struct Bad { pub value: u256 }
const BAD: u256 uses (Reflect) = fail(DiagSite::Field(field(Bad, 0)), [98, 97, 100])
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///constant_failure.fe").unwrap();
    let file = db.workspace().update(&mut db, url, source.to_owned());
    let diagnostics = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    check_report(
        &db,
        &diagnostics,
        &[
            (file, "bad", "pub value: u256"),
            (
                file,
                "reported here",
                "fail(DiagSite::Field(field(Bad, 0)), [98, 97, 100])",
            ),
        ],
    );
}

#[test]
fn reflected_array_length_keeps_the_original_failure() {
    for query in ["field_type(Container, 0)", "size_of(Container)"] {
        let source = r#"
use core::meta::{Code, Generate, Item, fail, DiagSite}
use core::reflect::{Reflect, field, field_type, size_of}
pub struct Bad { pub value: u256 }
const BAD: usize uses (Reflect) = fail(DiagSite::Field(field(Bad, 0)), [98, 97, 100])
pub struct Container { pub data: [u8; BAD] }
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = QUERY
        core::meta::empty<Item>()
    }
}
pub mod generated with (Probe)
"#
        .replace("QUERY", query);
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///array_failure.fe").unwrap();
        let file = db.workspace().update(&mut db, url, source);
        check_report(
            &db,
            &file_gen_diags(&db, file),
            &[
                (file, "bad", "pub value: u256"),
                (
                    file,
                    "reported here",
                    "fail(DiagSite::Field(field(Bad, 0)), [98, 97, 100])",
                ),
                (
                    file,
                    "while expanding this generated module request",
                    "pub mod generated with (Probe)",
                ),
            ],
        );
    }
}

#[test]
fn generated_failure_falls_back_to_the_call_for_a_structural_tuple() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    std::fs::create_dir(root.join("src")).unwrap();
    std::fs::write(
        root.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let request = "pub mod generated with (Reject)";
    std::fs::write(
        root.join("src/lib.fe"),
        format!("use ingot::provider::Reject\n{request}\n"),
    )
    .unwrap();
    let url = Url::from_directory_path(root).unwrap();
    for site in ["Call", "Field(field((u256, bool), 0))"] {
        let call = format!("fail(DiagSite::{site}, [98, 97, 100])");
        let source = format!(
            r#"
use core::meta::*
use core::reflect::*
pub struct Reject {{}}
impl Generate for Reject {{
    fn generate() -> Code<Item> uses (Reflect) {{ {call} }}
}}
"#
        );
        std::fs::write(root.join("src/provider.fe"), source).unwrap();
        let mut db = DriverDataBase::default();
        assert!(!fe_driver::init_ingot(&mut db, &url));
        let file = |name: &str| db.workspace().get(&db, &url.join(name).unwrap()).unwrap();
        let lib = file("src/lib.fe");
        let provider = file("src/provider.fe");
        // The request owns the diagnostic even when the primary label is in another module.
        let diagnostics = db.run_on_top_mod(db.top_mod(lib)).finalize(&db);
        check_report(
            &db,
            &diagnostics,
            &[
                (provider, "bad", &call),
                (
                    lib,
                    "while expanding this generated module request",
                    request,
                ),
            ],
        );
        assert!(!db.run_on_top_mod(db.top_mod(provider)).has_errors(&db));
    }
}

#[test]
fn generation_keeps_one_report_per_failed_request_in_source_order() {
    let source = r#"
use core::derive::Derive
use core::meta::*
use core::reflect::Reflect
pub trait Check {}
pub struct Subject {}
pub struct Reject {}
impl Derive<trait Check> for Reject {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        fail(DiagSite::Type(subject), [98, 97, 100])
    }
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, [120])
    }
}
impl Generate for Reject {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Type(u256), [98, 97, 100])
    }
}
pub struct Good {}
impl Generate for Good {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const OK: bool = true }
    }
}
impl Check for Subject with (Reject)
pub mod valid with (Good)
pub mod generated with (Reject)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///mixed_requests.fe").unwrap();
    let file = db.workspace().update(&mut db, url, source.to_owned());
    let ingot = file.containing_ingot(&db).unwrap();
    let slots = file_generation_requests(&db, file);
    assert_eq!(slots.len(), 3);
    assert!(eval_module_request(&db, ingot, slots[1]).is_ok());
    assert!(eval_module_request(&db, ingot, slots[2]).is_err());
    let diagnostics = file_gen_diags(&db, file);
    assert_eq!(diagnostics.len(), 2, "{diagnostics:?}");
    // A failing requires hook takes precedence over a failing interface hook.
    check_report(
        &db,
        &diagnostics[..1],
        &[
            (file, "bad", "Subject"),
            (
                file,
                "reported here",
                "fail(DiagSite::Type(subject), [98, 97, 100])",
            ),
            (
                file,
                "while expanding this derive request",
                "impl Check for Subject with (Reject)",
            ),
        ],
    );
    // A primitive has no declaration. The request supplies the primary label.
    check_report(
        &db,
        &diagnostics[1..],
        &[
            (file, "bad", "pub mod generated with (Reject)"),
            (
                file,
                "reported here",
                "fail(DiagSite::Type(u256), [98, 97, 100])",
            ),
        ],
    );
}

#[test]
fn generated_failure_rejects_invalid_message_bytes() {
    check_reflection_request(
        r#"
use core::meta::*
pub struct Reject {}
impl Generate for Reject {
    fn generate() -> Code<Item> uses (Reflect) { fail(DiagSite::Call, [255]) }
}
pub mod generated with (Reject)
"#,
        Some("`fail` message bytes are not valid UTF-8"),
    );
}

#[test]
fn generated_tuple_struct_reflected_via_construct_and_with_type_pat() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep_tuple");
    let app_dir = tmp.path().join("app_tuple");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep_tuple\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct TupleGen {}
impl Generate for TupleGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct Pair(pub u256, pub u256)
            pub struct Empty()
        }
    }
}

pub mod tup with (TupleGen)
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_tuple\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_tuple = { path = \"../dep_tuple\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{BindMode, Code, Init, Item, append, construct, empty, init, with_type_pat}
use core::reflect::{Reflect, field, field_count}
use dep_tuple::tup

pub trait BuildAndSum {
    fn build() -> Self
    fn sum(self) -> u256
}

pub struct BuildAndSumDerive {}
impl Derive<trait BuildAndSum> for BuildAndSumDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let n = field_count(subject)
        var inits: Code<Init> = empty<Init>()
        var i: usize = 0
        while i < n {
            let v: u256 = (i + 3) as u256
            inits = append<Init>(inits, init(quote { ${v} }))
            i += 1
        }
        let ctor = construct(subject, inits)
        let sum_body = with_type_pat<Item>(subject, BindMode::Ref, |pat, scope| {
            var acc: Code<core::meta::Expr> = quote { 0 }
            var j: usize = 0
            while j < n {
                let fj = scope.field(field(subject, j))
                acc = quote { ${acc} + ${fj} }
                j += 1
            }
            quote {
                fn sum(self) -> u256 {
                    let ${pat} = self
                    ${acc}
                }
            }
        })
        append<Item>(
            quote {
                fn build() -> Self {
                    ${ctor}
                }
            },
            sum_body,
        )
    }
}

impl BuildAndSum for tup::Pair with (BuildAndSumDerive)
impl BuildAndSum for tup::Empty with (BuildAndSumDerive)

static_assert(tup::Pair::build().sum() == 7)
static_assert(tup::Empty::build().sum() == 0)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected tuple reflection gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app_tuple ingot");
    let hir_diags = db.run_on_ingot(app_ingot);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected tuple reflection HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn pending_dependency_glob_no_false_positive_and_reexport_super_alias_caught() {
    // 1. A pending glob cannot displace a local in the helper used by GenB.
    // Qualify its type because the glob could displace a bare primitive.
    let benign_glob = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub type Word = u256

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const FROM_A: u256 = 1 }
    }
}

pub struct GenB {}
impl Generate for GenB {
    fn generate() -> Code<Item> uses (Reflect) {
        let local_val = consumer::answer()
        quote { pub const FROM_B: u256 = ${local_val} }
    }
}

pub mod a with (GenA)
pub mod b with (GenB)

mod consumer {
    use super::a::*
    pub const fn answer() -> super::Word {
        let local_val: super::Word = 42
        local_val
    }
    static_assert(FROM_A == 1)
}
static_assert(b::FROM_B == 42)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///benign_glob.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(benign_glob.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "benign `use a::*` should not false-positive 19-0000:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
    drop(hir_diags);

    // 2. Re-export chain `mod re { pub use super::a::GenB }` must emit 19-0000.
    let reexport_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct GenB {} }
    }
}

mod re {
    pub use super::a::GenB
}

pub mod a with (GenA)
pub mod b with (re::GenB)
"#;
    let url2 = Url::parse("file:///pending_reexport.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(reexport_src.to_string()));
    let diags2 = file_gen_diags(&db, file2);
    let fmt2 = db.format_complete_diagnostics(&diags2);
    assert!(
        !diags2.is_empty() && fmt2.contains("19-0000"),
        "expected 19-0000 for re-export chain, got:\n{fmt2}"
    );

    // 3. `super::GenB` through parent's pending import must emit 19-0000.
    let super_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use a::GenB

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct GenB {} }
    }
}

pub mod a with (GenA)
mod child {
    pub mod b with (super::GenB)
}
"#;
    let url3 = Url::parse("file:///pending_super.fe").unwrap();
    let file3 = db
        .workspace()
        .touch(&mut db, url3, Some(super_src.to_string()));
    let diags3 = file_gen_diags(&db, file3);
    let fmt3 = db.format_complete_diagnostics(&diags3);
    assert!(
        !diags3.is_empty() && fmt3.contains("19-0000"),
        "expected 19-0000 for `super::GenB`, got:\n{fmt3}"
    );

    // 4. Transparent type alias `type MyGenAlias = a::GenB` must emit 19-0000.
    let alias_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct GenB {} }
    }
}

type MyGenAlias = a::GenB

pub mod a with (GenA)
pub mod b with (MyGenAlias)
"#;
    let url4 = Url::parse("file:///pending_alias.fe").unwrap();
    let file4 = db
        .workspace()
        .touch(&mut db, url4, Some(alias_src.to_string()));
    let diags4 = file_gen_diags(&db, file4);
    let fmt4 = db.format_complete_diagnostics(&diags4);
    assert!(
        !diags4.is_empty() && fmt4.contains("19-0000"),
        "expected 19-0000 for type alias to pending mod, got:\n{fmt4}"
    );
}

#[test]
fn locality_trait_family_accepted_and_assoc_ty_bypass_rejected() {
    let ok_src = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct ForeignProvider {}

pub struct FamGen {}
impl Generate for FamGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub trait LocalTr {
                fn get(self) -> u256
            }
            impl Derive<trait LocalTr> for ForeignProvider {
                fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
                    quote { fn get(self) -> u256 { 1 } }
                }
            }
        }
    }
}

pub mod fam with (FamGen)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///locality_trait_family.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(ok_src.to_string()));
    let diags = file_gen_diags(&db, file);
    assert!(
        diags.is_empty(),
        "expected TraitFamily owned by generated mod to satisfy locality:\n{}",
        db.format_complete_diagnostics(&diags)
    );

    let bypass_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait AssocTr {
    type Out<A, B>
}
pub struct Foreign {}
pub struct ForeignTarget {}
impl AssocTr for Foreign {
    type Out<A, B> = ForeignTarget
}
pub trait ForeignTrait {
    fn f(self) -> u256
}

pub struct BypassGen {}
impl Generate for BypassGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct LocalType {}
            impl ForeignTrait for <Foreign as AssocTr>::Out<u256, LocalType> {
                fn f(self) -> u256 { 1 }
            }
        }
    }
}

pub mod bypass with (BypassGen)
"#;

    let url2 = Url::parse("file:///locality_assoc_bypass.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(bypass_src.to_string()));
    let diags2 = file_gen_diags(&db, file2);
    let fmt2 = db.format_complete_diagnostics(&diags2);
    assert!(
        !diags2.is_empty() && fmt2.contains("rigid occurrence"),
        "expected assoc-ty bypass to fail locality check, got:\n{fmt2}"
    );
}

#[test]
fn nested_generated_mod_and_extern_non_func_diagnosed() {
    let nested_mod_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct InnerGen {}
impl Generate for InnerGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const X: u256 = 1 }
    }
}

pub struct OuterGen {}
impl Generate for OuterGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub mod inner with (InnerGen)
        }
    }
}

pub mod outer with (OuterGen)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///nested_mod_gen.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(nested_mod_src.to_string()));
    let diags = file_gen_diags(&db, file);
    let fmt = db.format_complete_diagnostics(&diags);
    assert!(
        !diags.is_empty() && fmt.contains("nested generated module"),
        "expected nested generated module diagnostic, got:\n{fmt}"
    );

    let bad_extern_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct BadExternGen {}
impl Generate for BadExternGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let not_a_fn: Code<Item> = quote { pub const X: u256 = 1 }
        quote {
            extern {
                ${not_a_fn}
            }
        }
    }
}

pub mod bad_ext with (BadExternGen)
"#;

    let url2 = Url::parse("file:///bad_extern_item.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(bad_extern_src.to_string()));
    let diags2 = file_gen_diags(&db, file2);
    let fmt2 = db.format_complete_diagnostics(&diags2);
    assert!(
        !diags2.is_empty() && fmt2.contains("only function declarations"),
        "expected non-function extern item diagnostic, got:\n{fmt2}"
    );
}

#[test]
fn super_ident_hole_destination_hygiene() {
    let source = r#"
use core::meta::{Code, Generate, Ident, Item, ident_of}
use core::reflect::Reflect

pub const TARGET: u256 = 111

mod producer_mod {
    use core::meta::{Code, Generate, Ident, Item, ident_of}
    use core::reflect::Reflect

    pub const TARGET: u256 = 222

    pub struct SuperHoleGen {}
    impl Generate for SuperHoleGen {
        fn generate() -> Code<Item> uses (Reflect) {
            let id: Ident = ident_of([84, 65, 82, 71, 69, 84]) // "TARGET"
            quote {
                pub const DEST_VAL: u256 = super::${id}
            }
        }
    }
}

pub mod dest with (producer_mod::SuperHoleGen)

static_assert(dest::DEST_VAL == 111)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///super_hole_hygiene.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn standalone_extern_only_under_untrusted_provider_policy() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("untrusted_extern_only");
    let app_dir = tmp.path().join("app_extern_only");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"untrusted_extern_only\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct ExternOnlyGen {}
impl Generate for ExternOnlyGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            extern {
                pub fn raw_host() -> u256
            }
        }
    }
}
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_extern_only\"\nversion = \"0.1.0\"\n\n[dependencies]\nuntrusted_extern_only = { path = \"../untrusted_extern_only\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use untrusted_extern_only::ExternOnlyGen

pub mod host with (ExternOnlyGen)

pub fn call_raw() -> u256 {
    unsafe { host::raw_host() }
}
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app_extern_only ingot");
    let mir_diags = db.mir_diagnostics_for_ingot(app_ingot);
    assert!(
        mir_diags.is_empty(),
        "standalone extern declaration (called inside trusted root unsafe) should be allowed:\n{}",
        db.format_complete_diagnostics(&mir_diags)
    );
}

#[test]
fn parameterized_derive_three_request_forms_and_spanned_bound_diag() {
    let ok_source = r#"
use core::derive::Derive
use core::meta::{BindMode, Code, Item, Where, append, empty, with_type_pat}
use core::reflect::{Reflect, field, field_count, field_ty}

pub trait SszHasher {
    const CHUNK_BYTES: usize
    fn hash_pair(_ left: [u8; Self::CHUNK_BYTES], _ right: [u8; Self::CHUNK_BYTES]) -> [u8; Self::CHUNK_BYTES]
}

pub struct Chunk<H: SszHasher> {
    pub bytes: [u8; H::CHUNK_BYTES],
}

pub trait SszHash<H: SszHasher> {
    fn hash_tree_root(self) -> Chunk<H>
}

pub struct Dummy32 {}
impl SszHasher for Dummy32 {
    const CHUNK_BYTES: usize = 32
    fn hash_pair(_ left: [u8; 32], _ right: [u8; 32]) -> [u8; 32] {
        left
    }
}

pub struct Dummy40 {}
impl SszHasher for Dummy40 {
    const CHUNK_BYTES: usize = 40
    fn hash_pair(_ left: [u8; 40], _ right: [u8; 40]) -> [u8; 40] {
        left
    }
}

impl<H: SszHasher> SszHash<H> for u64 {
    fn hash_tree_root(self) -> Chunk<H> {
        Chunk { bytes: [0; H::CHUNK_BYTES] }
    }
}

pub struct SszHashDerive {}
impl<H: SszHasher> Derive<trait SszHash<H>> for SszHashDerive {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        var preds = empty<Where>()
        let n = field_count(subject)
        var i: usize = 0
        while i < n {
            let ft = field_ty(field(subject, i))
            preds = append<Where>(preds, quote { where ${ft}: SszHash<H> })
            i += 1
        }
        preds
    }

    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        with_type_pat<Item>(subject, BindMode::Ref, |pat, scope| {
            let f0 = scope.field(field(subject, 0))
            quote {
                fn hash_tree_root(self) -> Chunk<H> {
                    let ${pat} = self
                    SszHash<H>::hash_tree_root(${f0})
                }
            }
        })
    }
}

pub struct WrapA<T> { pub inner: T }
pub struct WrapB<T> { pub inner: T }
pub struct WrapC { pub inner: u64 }

impl<H: SszHasher, T> SszHash<H> for WrapA<T> with (SszHashDerive)
impl<MyH: SszHasher, T> SszHash<MyH> for WrapB<T> with (SszHashDerive)
impl SszHash<Dummy32> for WrapC with (SszHashDerive)

pub fn test_all(
    _ a: WrapA<u64>,
    _ b: WrapB<u64>,
    _ c: WrapC,
) -> (Chunk<Dummy32>, Chunk<Dummy40>, Chunk<Dummy32>, Chunk<Dummy40>, Chunk<Dummy32>) {
    (
        SszHash<Dummy32>::hash_tree_root(a),
        SszHash<Dummy40>::hash_tree_root(a),
        SszHash<Dummy32>::hash_tree_root(b),
        SszHash<Dummy40>::hash_tree_root(b),
        SszHash<Dummy32>::hash_tree_root(c),
    )
}
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///param_derive_c3a.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(ok_source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected param derive gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected param derive HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
    drop(hir_diags);

    // Negative check: an unsatisfied synthesized `where` predicate from
    // `Derive::requires` must produce a spanned diagnostic, never panic.
    let bad_source = r#"
use core::derive::Derive
use core::meta::{Code, Item, Where, append, empty}
use core::reflect::{Reflect, field, field_count, field_ty}

pub trait Tag {
    fn tag(self) -> u256
}

pub struct TagDerive {}
impl Derive<trait Tag> for TagDerive {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        var preds = empty<Where>()
        let n = field_count(subject)
        var i: usize = 0
        while i < n {
            let ft = field_ty(field(subject, i))
            preds = append<Where>(preds, quote { where ${ft}: Tag })
            i += 1
        }
        preds
    }
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { fn tag(self) -> u256 { 1 } }
    }
}

pub struct Unimplemented {}
pub struct Holder<T> { pub inner: T }
impl<T> Tag for Holder<T> with (TagDerive)

pub fn call_bad(_ h: Holder<Unimplemented>) -> u256 {
    h.tag()
}
"#;
    let url2 = Url::parse("file:///param_derive_spanned_err.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(bad_source.to_string()));
    assert!(file_gen_diags(&db, file2).is_empty());
    let bad_diags = db.run_on_top_mod(db.top_mod(file2));
    assert!(bad_diags.has_errors(&db));
    let formatted = bad_diags.format_diags(&db);
    assert!(
        formatted.contains("trait bound is not satisfied"),
        "expected spanned trait-bound error without panic, got:\n{formatted}"
    );
}

#[test]
fn nested_generated_mod_super_and_root_self_resolution() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct NestedGen {}
impl Generate for NestedGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct S { pub v: u256 }
            pub fn root_self(_ s: self::S) -> u256 { s.v }
            pub mod sub {
                pub fn from_super(_ s: super::S) -> u256 { s.v + 1 }
            }
        }
    }
}

pub mod h with (NestedGen)

pub fn check() -> u256 {
    let s = h::S { v: 41 }
    h::root_self(s) + h::sub::from_super(s)
}
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///nested_super_self.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn visited_uses_memoizes_across_multiple_paths_and_glob_then_named() {
    // 1. Multiple paths in one body: the second path referencing `use a::Pending`
    // must still be caught as 19-0000 (not dropped by permanent visited_uses).
    let multi_path_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use a::Pending

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const Pending: u256 = 7 }
    }
}
pub mod a with (GenA)

pub const SETTLED: u256 = 1

pub struct GenB {}
impl Generate for GenB {
    fn generate() -> Code<Item> uses (Reflect) {
        let _x: u256 = SETTLED
        let _y: u256 = Pending
        quote { pub const B: u256 = 2 }
    }
}
pub mod b with (GenB)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///visited_uses_multi_path.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(multi_path_src.to_string()));
    let diags = file_gen_diags(&db, file);
    let fmt = db.format_complete_diagnostics(&diags);
    assert!(
        fmt.contains("19-0000"),
        "expected 19-0000 on second path using `Pending`, got:\n{fmt}"
    );

    // 2. `use a::*` followed by `use a::Foo`: `Foo` must not be falsely treated
    // as settled by `has_explicit_settled_binding_in_mod`.
    let glob_then_named_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use a::*
use a::Foo

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const Foo: u256 = 9 }
    }
}
pub mod a with (GenA)

pub struct GenB {}
impl Generate for GenB {
    fn generate() -> Code<Item> uses (Reflect) {
        let _x: u256 = Foo
        quote { pub const B: u256 = 2 }
    }
}
pub mod b with (GenB)
"#;
    let url2 = Url::parse("file:///visited_uses_glob_then_named.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(glob_then_named_src.to_string()));
    let diags2 = file_gen_diags(&db, file2);
    let fmt2 = db.format_complete_diagnostics(&diags2);
    assert!(
        fmt2.contains("19-0000"),
        "expected 19-0000 when `use a::*` is followed by `use a::Foo`, got:\n{fmt2}"
    );

    // 3. Const generic param `N` in `fn helper<const N: Word>() -> Word { N }`
    // must NOT false-positive 19-0000 under `use a::*`.
    let const_generic_glob_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub type Word = usize

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const OTHER: u256 = 1 }
    }
}
pub mod a with (GenA)

mod helpers {
    use super::a::*
    pub const fn helper<const N: super::Word>() -> super::Word { N }
}

pub struct GenB {}
impl Generate for GenB {
    fn generate() -> Code<Item> uses (Reflect) {
        let _n: usize = helpers::helper<4>()
        quote { pub const B: u256 = 2 }
    }
}
pub mod b with (GenB)
"#;
    let url3 = Url::parse("file:///const_generic_under_glob.fe").unwrap();
    let file3 = db
        .workspace()
        .touch(&mut db, url3, Some(const_generic_glob_src.to_string()));
    let diags3 = file_gen_diags(&db, file3);
    assert!(
        diags3.is_empty(),
        "const generic param `N` must not trigger 19-0000 under `use a::*`, got:\n{}",
        db.format_complete_diagnostics(&diags3)
    );
}

#[test]
fn quoted_method_local_type_and_const_generics_in_derive_and_generate() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait ByteSink {
    fn push(own self, _ b: u8) -> Self
}

pub struct DummySink {
    pub count: u8,
}
impl ByteSink for DummySink {
    fn push(own self, _ b: u8) -> Self {
        DummySink { count: self.count + b }
    }
}

pub trait EncodeWith<H> {
    fn encode_to<K: ByteSink>(self, _ sink: own K) -> K
    fn fixed_buf<const N: usize>(self) -> [u8; N]
}

pub struct EncodeDerive {}
impl<H> Derive<trait EncodeWith<H>> for EncodeDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn encode_to<K: ByteSink>(self, _ sink: own K) -> K {
                let H: u8 = 1
                sink.push(H)
            }
            fn fixed_buf<const N: usize>(self) -> [u8; N] {
                [0; N]
            }
        }
    }
}

pub struct Tag {}
pub struct ItemData {}
impl EncodeWith<Tag> for ItemData with (EncodeDerive)

// Also test inner generic-param shadowing of a captured provider param `H`.
pub trait Shadowable {
    fn shadow_binder<H>(self, _ x: H) -> H
}
pub struct ShadowDerive<H> {}
impl<H> Derive<trait Shadowable> for ShadowDerive<H> {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn shadow_binder<H>(self, _ x: H) -> H {
                x
            }
        }
    }
}
impl Shadowable for ItemData with (ShadowDerive<Tag>)

// Also test method-local const & type generics in `Generate`.
pub struct GenericModGen {}
impl Generate for GenericModGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub fn zeros<const N: usize>() -> [u8; N] {
                [0; N]
            }
            pub fn id<T>(_ x: T) -> T {
                x
            }
        }
    }
}
pub mod gen_fns with (GenericModGen)

// Also test const-generic provider param in parameterized `Derive`.
pub trait FixedLen<const N: usize> {
    fn len_val(self) -> usize
}
pub struct FixedLenDerive {}
impl<const N: usize> Derive<trait FixedLen<N>> for FixedLenDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn len_val(self) -> usize {
                N
            }
        }
    }
}
impl FixedLen<8> for ItemData with (FixedLenDerive)

pub fn check_all() -> u8 {
    let d = ItemData {}
    let s = d.encode_to(DummySink { count: 4 })
    let _buf: [u8; 3] = d.fixed_buf<3>()
    let _z: [u8; 4] = gen_fns::zeros<4>()
    let x: u8 = d.shadow_binder<u8>(gen_fns::id<u8>(s.count))
    let _l: usize = d.len_val()
    x
}
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///quoted_method_generics.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn slice3_p3_locality_nested_derive_and_producer_const_regressions() {
    // 1. Nested `impl ... with (Derive)` inside generated module output is diagnosed.
    let nested_derive_src = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait T { fn f(self) -> u256 }
pub struct D {}
impl Derive<trait T> for D {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { fn f(self) -> u256 { 1 } }
    }
}
pub struct BadGen {}
impl Generate for BadGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct S {}
            impl T for S with (D)
        }
    }
}
pub mod m with (BadGen)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///nested_derive_in_gen.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(nested_derive_src.to_string()));
    let diags = file_gen_diags(&db, file);
    assert!(
        !diags.is_empty(),
        "expected diagnostic for nested `impl ... with (Derive)` inside generated module"
    );

    // 2. `AuthoredLocator::Producer` from a nested helper module function.
    let const_producer_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

mod helper {
    use core::meta::{Code, Item}
    pub const VAL: u256 = 77
    pub fn frag() -> Code<Item> {
        quote { pub const OUT: u256 = VAL }
    }
}

pub struct ConstFragGen {}
impl Generate for ConstFragGen {
    fn generate() -> Code<Item> uses (Reflect) {
        helper::frag()
    }
}
pub mod out_mod with (ConstFragGen)

static_assert(out_mod::OUT == 77)
"#;
    let url2 = Url::parse("file:///const_producer_hygiene.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(const_producer_src.to_string()));
    let gen_diags2 = file_gen_diags(&db, file2);
    assert!(
        gen_diags2.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags2)
    );
    let hir_diags2 = db.run_on_top_mod(db.top_mod(file2));
    assert!(
        !hir_diags2.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags2.format_diags(&db)
    );
    drop(hir_diags2);
}

#[test]
fn pre_push_hygiene_sibling_and_super_boundary() {
    // 1. Sibling fragment `self::Sib` is rejected inside the same generated root module,
    //    while referencing an already-completed external generated module `other_mod::X` works.
    let sibling_reject_src = r#"
use core::meta::{Code, Generate, Item, append}
use core::reflect::Reflect

pub struct SibGen {}
impl Generate for SibGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let frag_a: Code<Item> = quote {
            pub struct Sib { pub v: u256 }
        }
        let frag_b: Code<Item> = quote {
            pub fn leak(_ s: self::Sib) -> u256 { s.v }
        }
        append<Item>(frag_a, frag_b)
    }
}
pub mod h with (SibGen)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///sibling_self_reject.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(sibling_reject_src.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        hir_diags.has_errors(&db),
        "expected HIR error when sibling fragment references `self::Sib`"
    );
    drop(hir_diags);

    // 2. External completed generated module `other_mod::X` still resolves from a later generated module.
    let ext_completed_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct FirstGen {}
impl Generate for FirstGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const X: u256 = 99 }
    }
}
pub mod other_mod with (FirstGen)

pub struct SecondGen {}
impl Generate for SecondGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const Y: u256 = other_mod::X + 1 }
    }
}
pub mod h2 with (SecondGen)

static_assert(h2::Y == 100)
"#;
    let url2 = Url::parse("file:///external_completed_gen_ok.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(ext_completed_src.to_string()));
    let gen_diags2 = file_gen_diags(&db, file2);
    assert!(
        gen_diags2.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags2)
    );
    let hir_diags2 = db.run_on_top_mod(db.top_mod(file2));
    assert!(
        !hir_diags2.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags2.format_diags(&db)
    );
    drop(hir_diags2);

    // 3. `super::super::Outer` inside a submodule of a generated module must not escape
    //    into the consumer's enclosing module.
    let super_escape_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

mod producer {
    use core::meta::{Code, Generate, Item}
    use core::reflect::Reflect

    pub struct EscapeGen {}
    impl Generate for EscapeGen {
        fn generate() -> Code<Item> uses (Reflect) {
            quote {
                pub mod inner {
                    pub fn escape() -> u256 {
                        super::super::OUTER_SECRET
                    }
                }
            }
        }
    }
}

mod consumer {
    pub const OUTER_SECRET: u256 = 42
    pub mod h with (super::producer::EscapeGen)
}
"#;
    let url3 = Url::parse("file:///super_escape_reject.fe").unwrap();
    let file3 = db
        .workspace()
        .touch(&mut db, url3, Some(super_escape_src.to_string()));
    let gen_diags3 = file_gen_diags(&db, file3);
    assert!(
        gen_diags3.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags3)
    );
    let hir_diags3 = db.run_on_top_mod(db.top_mod(file3));
    assert!(
        hir_diags3.has_errors(&db),
        "expected HIR error when quoted `super::super::OUTER_SECRET` escapes generated root module"
    );
}

#[test]
fn pre_push_capture_shadowing_const_arg_and_non_nominal_head() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct FixedLen<const N: usize> {
    pub data: [u8; N],
}

pub trait Chunked {
    const CHUNK_BYTES: usize
}

impl Chunked for [u8; 32] {
    const CHUNK_BYTES: usize = 32
}

pub struct CaptureProvider<H, const N: usize> {}

impl<H, const N: usize> Generate for CaptureProvider<H, N> {
    fn generate() -> Code<Item> uses (Reflect) {
        let inner_h: Code<core::meta::Expr> = quote { H::CHUNK_BYTES }
        quote {
            // Param value shadow does not clobber type domain in signature.
            pub fn id_val(_ H: H) -> H {
                H
            }

            // Generic struct param `H` shadows captured `H` in type domain.
            pub struct Wrap<H> {
                pub x: H,
            }

            // Value-domain shadows (`var`, destructuring `let`, `for`, `match`, closure).
            pub fn shadow_values(_ pair: (u256, u256), _ arr: [u256; 2]) -> u256 {
                var H: u256 = 1
                H += 1
                let (H, _) = pair
                var acc: u256 = H
                for H in arr {
                    acc += H
                }
                let m = match acc {
                    H => H,
                }
                let c = |H: u256| -> u256 { H + 1 }
                c(m)
            }

            // Nested splice inside generic `fn nested_frame<H>` keeps its own frame's `H = [u8; 32]`.
            pub fn nested_frame<H>(_ x: H) -> usize {
                let _ = x
                ${inner_h}
            }

            // Const-generic provider param `N` in type-argument position.
            pub type Buf = FixedLen<N>

            // Non-nominal captured type head `H = [u8; 32]` in `H::CHUNK_BYTES`.
            pub const CHUNKS: usize = H::CHUNK_BYTES
        }
    }
}

pub mod gen_cap with (CaptureProvider<[u8; 32], 4>)

static_assert(gen_cap::CHUNKS == 32)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///capture_shadow_const_non_nominal.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn pre_push_pending_cycles_and_p3_regressions() {
    // 1. Cyclic `TypeAlias` + pending dependency does not false-negative due to cycle memoization.
    let cyclic_alias_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct T {} }
    }
}
pub mod a with (GenA)

type Cyc1 = (Cyc2, a::T)
type Cyc2 = Cyc1

pub struct GenB<X> {}
impl<X> Generate for GenB<X> {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const K: u256 = 1 }
    }
}
pub mod b with (GenB<Cyc2>)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///cyclic_alias_pending.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(cyclic_alias_src.to_string()));
    // Must terminate cleanly (no stack overflow) and either diagnose pending dep or type cycle.
    let gen_diags = file_gen_diags(&db, file);
    let hir_diags = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !gen_diags.is_empty() || hir_diags.has_errors(&db),
        "expected diagnostic for cyclic alias referencing pending module"
    );
    drop(hir_diags);

    // 2. Invalid attribute on a quoted `extern fn` is diagnosed.
    let invalid_extern_attr_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct BadExternAttr {}
impl Generate for BadExternAttr {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            extern {
                #[arithmetic(unchecked)]
                fn ext_f()
            }
        }
    }
}
pub mod m_ext with (BadExternAttr)
"#;
    let url2 = Url::parse("file:///invalid_extern_attr.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(invalid_extern_attr_src.to_string()));
    let gen_diags2 = file_gen_diags(&db, file2);
    let hir_diags2 = db.run_on_top_mod(db.top_mod(file2));
    assert!(
        !gen_diags2.is_empty() || hir_diags2.has_errors(&db),
        "expected diagnostic for invalid attribute on quoted extern fn"
    );
}

fn check_generated(body: &str, assertions: &str) -> String {
    let source = format!(
        r#"
use core::meta::*
use core::reflect::{{Reflect, field}}

pub struct Factory<const x: u256> {{}}
impl<const x: u256> Generate for Factory<x> {{
    fn generate() -> Code<Item> uses (Reflect) {{
        {body}
    }}
}}
pub mod generated with (Factory<99>)
{assertions}
"#
    );
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///quote_regression.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let diags = db.run_on_top_mod(db.top_mod(file));
    if diags.has_errors(&db) {
        diags.format_diags(&db)
    } else {
        String::new()
    }
}

#[test]
fn quote_regression_pattern_never_becomes_wildcard() {
    let errors = check_generated(
        r#"
        let p: Code<Pat> = quote { 7 }
        quote {
            pub const fn test(_ n: u256) -> bool {
                match n {
                    ${p} => true
                    _ => false
                }
            }
        }
    "#,
        "static_assert(!generated::test(8))",
    );
    assert!(
        errors.contains("Code<Pat>") && errors.contains("Code<Expr>"),
        "{errors}"
    );
}

#[test]
fn quote_regression_scalar_type_requires_one_type() {
    let errors = check_generated(
        r#"
        let t: Code<Ty> = quote type { u8, u256 }
        quote { pub const N: ${t} = 1 }
    "#,
        "",
    );
    assert!(
        errors.contains("Code<Ty>") && errors.contains("Code<TyList>"),
        "{errors}"
    );
}

#[test]
fn quote_regression_statement_order() {
    let errors = check_generated(
        r#"
        let steps: Code<Stmts> = quote stmts {
            x = x * 3
            x = x + 1
        }
        quote {
            pub const fn test() -> u256 {
                var x: u256 = 4
                ${..steps}
                x
            }
        }
    "#,
        "static_assert(generated::test() == 13)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generated_impl_const_can_wait_for_a_type_argument() {
    let errors = check_generated(
        r#"
        quote {
            pub struct Wrapper<T> { pub inner: T }
            impl<T: Check> Check for Wrapper<T> { const VALUE: u256 = T::VALUE }
        }
    "#,
        r#"
pub trait Check { const VALUE: u256 }
pub struct Input {}
impl Check for Input { const VALUE: u256 = 7 }
static_assert(generated::Wrapper<Input>::VALUE == 7)
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn reflected_generated_const_fail_keeps_type_site() {
    let errors = check_generated(
        "quote { pub struct S {}\n impl Check for S { const BAD: u256 = fail(DiagSite::Type(Target), [98, 97, 100]) } }",
        "pub struct Target {}\npub trait Check { const BAD: u256 }",
    );
    assert!(
        errors.contains("bad") && errors.contains("pub struct Target"),
        "{errors}"
    );
}

#[test]
fn generated_type_shadows_captured_const_only_in_its_scope() {
    // The generator captures const x = 99. Only Wrap introduces a new type x.
    let errors = check_generated(
        r#"
        quote {
            pub struct Wrap<x> { pub inner: Boxed<x> }
            pub type Captured = Slot<x>
        }
    "#,
        r#"
pub struct Boxed<T> { pub value: T }
pub struct Slot<const N: u256> {}
pub fn check(_ w: own generated::Wrap<bool>, _ s: own generated::Captured) -> (Boxed<bool>, Slot<99>) {
    (w.inner, s)
}
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_parameter_shadows_capture() {
    let errors = check_generated(
        r#"
        let args: Code<Params> = quote params { _ x: u256 }
        quote { pub const fn test(${..args}) -> u256 { x } }
    "#,
        "static_assert(generated::test(5) == 5)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_where_spread() {
    let errors = check_generated(
        r#"
        let bounds: Code<Where> = quote { where T: Required }
        quote {
            pub trait Required { fn answer(self) -> u256 }
            pub fn test<T>(_ value: T) -> u256 where ${..bounds} {
                value.answer()
            }
        }
    "#,
        "",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_uses_spread() {
    let errors = check_generated(
        r#"
        let effects: Code<Uses> = quote uses { value: u256 }
        quote {
            pub fn test() -> u256 uses (${..effects}) { value }
        }
    "#,
        "",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_let_shadows_capture() {
    let errors = check_generated(
        r#"
        let steps: Code<Stmts> = quote stmts {
            let x: u256 = 5
            let y: u256 = x + 1
        }
        quote {
            pub const fn test() -> u256 {
                ${..steps}
                x + y
            }
        }
    "#,
        "static_assert(generated::test() == 11)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_contract_and_message_lists() {
    use hir::hir_def::FieldParent;
    let source = r#"
use core::meta::*
use core::reflect::Reflect
pub struct Api<const amount: u256> {}
impl<const amount: u256> Generate for Api<amount> {
    fn generate() -> Code<Item> uses (Reflect) {
        let payload: Code<Fields> = quote fields { amount: u256 }
        let variants: Code<MsgVariants> = quote msg_variants {
            #[selector = 1]
            Deposit { ${..payload} }
        }
        let storage: Code<Fields> = quote fields { mut balance: u256 }
        let fields: Code<PatFields> = quote pat_fields { amount }
        let handlers: Code<RecvArms> = quote recv_arms {
            Deposit { ${..fields} } { let _ = amount }
        }
        quote {
            pub msg Requests { ${..variants} }
            pub contract Vault {
                ${..storage}
                init(amount: u256) { let _ = amount }
                recv Requests { ${..handlers} }
            }
        }
    }
}
pub mod api with (Api<99>)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///generated_vault.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let diagnostics = file_gen_diags(&db, file);
    assert!(
        diagnostics.is_empty(),
        "{}",
        db.format_complete_diagnostics(&diagnostics)
    );
    let module = db.top_mod(file);
    let vault = module.all_contracts(&db)[0];
    use hir::hir_def::{Expr, Partial, Pat};
    let arm = vault.recv_arm(&db, 0, 0).unwrap();
    assert!(
        matches!(arm.pat.data(&db, arm.body), Partial::Present(Pat::Record(_, fields)) if fields.len() == 1)
    );
    for body in [vault.init(&db).unwrap().body(&db), arm.body] {
        assert!(body.exprs(&db).iter().any(|(_, expr)| matches!(expr,
            Partial::Present(Expr::Path(Partial::Present(path))) if path.as_ident(&db).is_some_and(|id| id.data(&db) == "amount")
        )), "entry body must read the binding");
    }
    let deposit = module
        .all_structs(&db)
        .iter()
        .find(|s| s.name(&db).to_opt().unwrap().data(&db) == "Deposit");
    assert_eq!(
        (
            FieldParent::Contract(vault).fields(&db).count(),
            vault.recv_arm(&db, 0, 0).is_some(),
            deposit.map(|s| FieldParent::Struct(*s).fields(&db).count())
        ),
        (1, true, Some(1))
    );
}

#[test]
fn quote_regression_materialized_syntax_budget() {
    let mut body = String::from("let v0: Code<Expr> = quote { 1 + 2 + 3 + 4 }\n");
    for i in 0..13 {
        body.push_str(&format!(
            "let v{}: Code<Expr> = quote {{ ${{v{i}}} + ${{v{i}}} }}\n",
            i + 1
        ));
    }
    body.push_str("let _ = v13\nquote { pub const OK: bool = true }");
    let errors = check_generated(&body, "");
    assert!(errors.contains("limit exceeded"), "{errors}");
}

#[test]
fn quote_regression_string_scalar() {
    let errors = check_generated(
        r#"
        let text: String<4> = "test"
        quote { pub const WORD: String<4> = ${text} }
    "#,
        r#"static_assert(generated::WORD == "test")"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_conditional_pattern_shadows_capture() {
    let errors = check_generated(
        r#"
        quote {
            pub const fn test(_ value: Option<u256>) -> u256 {
                if let Option::Some(x) = value && x == 7 { x } else { x }
            }
        }
    "#,
        "static_assert(generated::test(Option::Some(7)) == 7)\nstatic_assert(generated::test(Option::None) == 99)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_effect_shadows_capture() {
    let errors = check_generated(
        r#"
        let effects: Code<Uses> = quote uses { x: u256 }
        quote {
            pub const fn read() -> u256 uses (${..effects}) { x }
            pub const fn test() -> u256 {
                let value: u256 = 7
                with (u256 = value) { read() }
            }
        }
    "#,
        "static_assert(generated::test() == 7)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_destructured_spread() {
    let errors = check_generated(
        r#"
        let params: Code<Params> = quote params { _ (x, y): (u256, u256) }
        quote {
            pub const fn test(${..params}, _ (a, b): (u256, u256)) -> u256 {
                x + y + a + b
            }
        }
    "#,
        "static_assert(generated::test((1, 2), (3, 4)) == 10)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_scoped_binding_is_fresh() {
    let errors = check_generated(
        r#"
        let steps = bind_local(ident_of([120]), |b: ParamBinding| {
            let p = b.pattern()
            let v = b.value()
            quote stmts {
                let ${p}: u256 = 7
                let __fe_s0_x: u256 = 10
                let __fe_s1_x: u256 = 11
                let __fe_s2_x: u256 = 12
                let __fe_s3_x: u256 = 13
                let answer: u256 = ${v}
            }
        })
        quote {
            pub const fn test() -> u256 {
                ${..steps}
                answer
            }
        }
    "#,
        "static_assert(generated::test() == 7)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_local_binding_count() {
    for statements in ["let _ = 3", "let ${p}: u256 = 1\nlet ${p}: u256 = 2"] {
        let errors = check_generated(
            &format!(
                r#"
            let _ = bind_local(ident_of([120]), |b: ParamBinding| {{
                let p = b.pattern()
                quote stmts {{ {statements} }}
            }})
            quote {{ pub const OK: bool = true }}
        "#
            ),
            "",
        );
        assert!(errors.contains("exactly once"), "{errors}");
    }
}

#[test]
fn quote_regression_qualified_explicit_binding_precedes_pending_glob() {
    let errors = check_generated(
        r#"
        let answer = helpers::VALUE
        quote { pub const RESULT: u256 = ${answer} }
    "#,
        r#"
pub type Word = u256
pub mod helpers {
    use super::generated::*
    pub const VALUE: super::Word = 42
}
static_assert(generated::RESULT == 42)
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_later_local_does_not_hide_pending_reference() {
    let errors = check_generated(
        r#"
        use generated::*
        let answer = VALUE
        let VALUE = 5
        quote { pub const RESULT: u256 = ${answer} }
    "#,
        "",
    );
    assert!(
        errors.contains("unsettled import") && errors.contains("VALUE"),
        "{errors}"
    );
}

#[test]
fn quote_regression_spliced_parameter_name() {
    let errors = check_generated(
        r#"
        let name = ident_of([118])
        let params: Code<Params> = quote params { _ ${name}: u256 }
        quote { pub const fn test(${..params}) -> u256 { ${name} } }
    "#,
        "static_assert(generated::test(7) == 7)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_generic_name() {
    let errors = check_generated(
        r#"
        let name = ident_of([84])
        quote { pub struct Wrapper<${name}> { pub value: ${name} } }
    "#,
        "pub fn unwrap(_ w: generated::Wrapper<u256>) -> u256 { w.value }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_labels() {
    let errors = check_generated(
        r#"
        let label = ident_of([118])
        quote {
            pub struct Boxed { pub v: u256 }
            pub const fn read(v: u256) -> u256 { v }
            pub const fn test() -> u256 {
                let b = Boxed { ${label}: 7 }
                let Boxed { ${label}: value } = b
                read(${label}: value)
            }
        }
    "#,
        "static_assert(generated::test() == 7)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_import() {
    let errors = check_generated(
        r#"
        let name = ident_of([86])
        let alias = ident_of([87])
        quote {
            pub use super::${name} as ${alias}
            pub const RESULT: u256 = W
        }
    "#,
        "pub const V: u256 = 7\nstatic_assert(generated::W == 7)\nstatic_assert(generated::RESULT == 7)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_variadic() {
    let errors = check_generated(
        r#"
        let params: Code<Params> = quote params { ... }
        quote { pub fn test(${..params}) {} }
    "#,
        "",
    );
    assert!(errors.contains("variadic"), "{errors}");
}

#[test]
fn quote_regression_primitive_not_rebound() {
    let errors = check_generated(
        r#"
        let ty: Type = u256
        let number: u256 = 7
        quote {
            pub struct u256 {}
            pub const RESULT: ${ty} = ${number}
        }
    "#,
        "static_assert(generated::RESULT == 7)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_pattern_capture() {
    let errors = check_generated(
        r#"
        let name = ident_of([120])
        quote { pub const fn test() -> u256 { let ${name}: u256 = 5
            x } }
    "#,
        "static_assert(generated::test() == 5)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_var() {
    let errors = check_generated(
        r#"
        let name = ident_of([118])
        quote { pub const fn test() -> u256 { var ${name}: u256 = 5
            v = 7
            v } }
    "#,
        "static_assert(generated::test() == 7)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_whole_where() {
    let errors = check_generated(
        r#"
        let bounds: Code<Where> = quote { where T: Required }
        let copy: Code<Where> = quote { where ${bounds} }
        quote {
            pub trait Required { fn answer(self) -> u256 }
            pub fn test<T>(_ value: T) -> u256 where ${copy} {
                value.answer()
            }
        }
    "#,
        "",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_expression_item() {
    let errors = check_generated(
        r#"
        let invalid: Code<Item> = quote { 1 + 2 }
        quote { pub struct Ok {} }
    "#,
        "",
    );
    assert!(errors.contains("Code<Item>"), "{errors}");
}

#[test]
fn quote_regression_bodyless_module() {
    let errors = check_generated("quote { pub fn test() -> u256 }", "");
    assert!(errors.contains("requires a body"), "{errors}");
}

#[test]
fn quote_regression_extern_definition() {
    let errors = check_generated(
        r#"
        let methods: Code<Item> = quote { fn test() -> u256 { 1 } }
        quote { extern { ${..methods} } }
    "#,
        "",
    );
    assert!(
        errors.contains("extern function cannot have a body"),
        "{errors}"
    );
}

#[test]
fn quote_regression_field_owner() {
    let errors = check_generated(
        r#"
        let member = field(A, 0)
        quote { pub fn read(_ b: B) -> u256 { b.${member} } }
    "#,
        "pub struct A { pub value: u256 }\npub struct B { pub value: u256 }",
    );
    assert!(errors.contains("type mismatch"), "{errors}");
}

#[test]
fn quote_regression_tuple_constructor_type() {
    let errors = check_generated(
        r#"
        let pair: Type = (u8, bool)
        let values = append<Init>(init(quote { true }), init(quote { false }))
        let body = construct(pair, values)
        quote { pub fn test() -> (bool, bool) { ${body} } }
    "#,
        "",
    );
    assert!(errors.contains("type mismatch"), "{errors}");
}

#[test]
fn quote_regression_format_spread() {
    let errors = check_generated(
        r#"
        let values = append<Init>(init(quote { true }), init(quote { false }))
        quote { pub fn test() { let _ = format!(${..values}) } }
    "#,
        "",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_tuple_pattern_type() {
    let errors = check_generated(
        r#"
        let pair: Type = (u8, bool)
        with_type_pat<Item>(pair, BindMode::Ref, |pat, scope| {
            let _ = scope
            quote { pub fn test(_ value: (bool, bool)) { let ${pat} = value } }
        })
    "#,
        "",
    );
    assert!(errors.contains("type mismatch"), "{errors}");
}

#[test]
fn quote_regression_sibling_import() {
    let errors = check_generated(
        r#"
        let imports: Code<Item> = quote { pub use super::V as W }
        append<Item>(imports, quote { pub const RESULT: u256 = self::W })
    "#,
        "pub const V: u256 = 7",
    );
    assert!(errors.contains("W"), "{errors}");
}

#[test]
fn quote_regression_private_method() {
    let errors = check_generated(
        r#"
        quote {
            pub struct S {}
            impl S { fn answer(self) -> u256 { 42 } }
            pub fn test(_ s: S) -> u256 { s.answer() }
        }
    "#,
        "",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_nested_module_items() {
    let errors = check_generated(
        r#"
        let items: Code<Item> = quote { pub const N: u256 = 8 }
        quote { pub mod inner { ${..items} } }
    "#,
        "static_assert(generated::inner::N == 8)",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_nested_impl_items() {
    let errors = check_generated(
        r#"
        let methods: Code<Item> = quote { pub fn answer(self) -> u256 { 42 } }
        quote { pub struct A {}
                impl A { ${..methods} } }
    "#,
        "pub fn test(_ a: generated::A) -> u256 { a.answer() }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_nested_trait_items() {
    let errors = check_generated(
        r#"
        let sigs: Code<Item> = quote { fn answer(self) -> u256 }
        let methods: Code<Item> = quote { fn answer(self) -> u256 { 42 } }
        quote { pub struct A {}
                pub trait Answer { ${..sigs} }
                impl Answer for A { ${..methods} } }
    "#,
        "use generated::Answer\npub fn test(_ a: generated::A) -> u256 { a.answer() }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_nested_type_list() {
    let errors = check_generated(
        r#"
        let inner: Code<TyList> = quote type { u8, bool }
        let outer: Code<TyList> = quote type { ${..inner} }
        quote { pub struct Pair<A, B> { pub a: A, pub b: B }
                pub type Result = Pair<${..outer}> }
    "#,
        "pub fn test(_ p: generated::Result) -> bool { p.b }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_extern_associated_item() {
    let errors = check_generated(
        r#"
        let items: Code<Item> = quote { type X }
        quote { extern { ${..items} } }
    "#,
        "",
    );
    assert!(errors.contains("only function declarations"), "{errors}");
}

#[test]
fn quote_regression_inner_attributes() {
    let errors = check_generated(
        r#"
        quote { pub mod inner {
            #![arithmetic(unchecked)]
            pub const N: u256 = 8
        } }
    "#,
        "static_assert(generated::inner::N == 8)",
    );
    assert!(errors.is_empty(), "{errors}");
}

fn pending_lexical_source(body: &str, extra: &str, output: &str) -> String {
    format!(
        r#"
use core::meta::{{Generate, Code, Item}}
use core::reflect::Reflect
pub struct Factory {{}}
impl Generate for Factory {{
    fn generate() -> Code<Item> uses (Reflect) {{
        {body}
        quote {{ {output} }}
    }}
}}
pub mod generated with (Factory)
{extra}
"#
    )
}

fn pending_lexical_errors(body: &str, extra: &str) -> String {
    let source = pending_lexical_source(body, extra, "pub const VALUE: u256 = 7");
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///pending_lexical.fe").unwrap(),
        Some(source),
    );
    db.format_complete_diagnostics(&file_gen_diags(&db, file))
}

#[test]
fn quote_regression_pending_lexical_order() {
    let errors = pending_lexical_errors("use generated::*\nlet answer = VALUE\nlet VALUE = 5", "");
    assert!(
        errors.contains("unsettled import") && errors.contains("VALUE"),
        "{errors}"
    );
}

#[test]
fn quote_regression_pending_parameter() {
    let errors = pending_lexical_errors(
        "let _ = helper(3)",
        "use generated::VALUE\nconst fn helper(_ VALUE: u256) -> u256 { VALUE }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_pending_shadowed_function() {
    let errors = pending_lexical_errors(
        "let helper: u256 = 3\nlet _ = helper",
        "const fn helper() -> u256 { generated::VALUE }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn only_competing_imports_delay_an_ambiguity() {
    // Local modules settle the prefixes of both imports even while the
    // generated glob is pending. Only the competing names differ in rank.
    for (item, waits) in [("VALUE", false), ("*", true)] {
        let helper = format!(
            r#"
const fn selected() -> bool {{
    mod a {{ pub const VALUE: bool = true }}
    mod b {{ pub const VALUE: bool = false }}
    use a::{item}
    use b::{item}
    use generated::*
    VALUE
}}
"#
        );
        let source = pending_lexical_source(
            "core::assert(selected())",
            &helper,
            "pub const VALUE: bool = true",
        );
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///ambiguous.fe").unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let errors = db.run_on_top_mod(db.top_mod(file)).format_diags(&db);
        assert!(errors.contains("`VALUE` is ambiguous"), "{errors}");
        let generation = file_gen_diags(&db, file);
        assert_eq!(
            generation
                .iter()
                .any(|d| d.error_code.to_string() == "19-0000"),
            waits,
            "use a::{item}\n{}",
            db.format_complete_diagnostics(&generation),
        );
    }
}

#[test]
fn quote_regression_block_impl_locality() {
    let errors = check_generated(
        r#"
        quote {
            pub fn wrapper() {
                impl ForeignTrait for ForeignType {
                    fn val(self) -> u256 { 9 }
                }
            }
        }
    "#,
        "pub trait ForeignTrait { fn val(self) -> u256 }\npub struct ForeignType {}",
    );
    assert!(errors.contains("rigid occurrence"), "{errors}");
}

#[test]
fn quote_regression_spliced_pattern_marker() {
    let errors = check_generated(
        r#"
        let name = ident_of([118])
        quote {
            pub fn test(_ pair: (u256, u256)) -> u256 {
                let (var ${name}, _) = pair
                v = 7
                v
            }
        }
    "#,
        "",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_abi_field_spreads() {
    let source = r#"
use core::meta::*
use core::reflect::Reflect
pub struct Api {}
impl Generate for Api {
    fn generate() -> Code<Item> uses (Reflect) {
        let name = ident_of([97, 109, 111, 117, 110, 116])
        let data: Code<Fields> = quote fields { ${name}: u256 }
        let topics: Code<Fields> = quote fields {
            #[indexed]
            id: u256,
            ${..data}
        }
        quote {
            #[event]
            pub struct Paid { ${..topics}, tail: u8 }
            #[error]
            pub struct Failed { head: u8, ${..data} }
        }
    }
}
pub mod api with (Api)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///generated_abi.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let diagnostics = file_gen_diags(&db, file);
    assert!(
        diagnostics.is_empty(),
        "{}",
        db.format_complete_diagnostics(&diagnostics)
    );
    let module = db.top_mod(file);
    let fields = |name: &str| {
        let item = module
            .all_structs(&db)
            .iter()
            .find(|s| s.name(&db).to_opt().unwrap().data(&db) == name)
            .unwrap();
        hir::hir_def::FieldParent::Struct(*item)
            .fields(&db)
            .map(|field| field.name(&db).unwrap().data(&db).as_str())
            .collect::<Vec<_>>()
    };
    assert_eq!(
        (fields("Paid"), fields("Failed")),
        (vec!["id", "amount", "tail"], vec!["head", "amount"])
    );
}

#[test]
fn quote_regression_block_item_frames() {
    let errors = check_generated(
        r#"
        let value: Code<Expr> = quote { VALUE }
        quote {
            pub const fn local() -> u256 {
                const VALUE: u256 = 2
                VALUE + ${value}
            }
            pub const fn imported() -> u256 {
                use super::OTHER as VALUE
                VALUE + ${value}
            }
        }
        "#,
        r#"
        pub const VALUE: u256 = 7
        pub const OTHER: u256 = 3
        static_assert(generated::local() == 9)
        static_assert(generated::imported() == 10)
        "#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_spliced_closure_frame() {
    let errors = check_generated(
        r#"
        let add: Code<Expr> = quote { |n: u256| n + 1 }
        quote {
            pub fn apply(_ n: bool) -> u256 {
                let f = ${add}
                f(6)
            }
        }
        "#,
        "",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_interned_bind_mode() {
    let errors = check_generated(
        r#"
        with_type_pat<Item>((u8, bool), MODE, |pat, scope| {
            let _ = scope
            quote { pub fn test(_ value: (u8, bool)) { let ${pat} = value } }
        })
        "#,
        "const MODE: BindMode = BindMode::Ref",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_abi_field_location() {
    let errors = check_generated(
        r#"
        let fields: Code<Fields> = quote fields { bad: (u8, u8) }
        quote {
            #[event]
            pub struct Paid { ${..fields} }
            #[error]
            pub struct Failed { ${..fields} }
        }
        "#,
        "",
    );
    assert_eq!(
        errors.matches("unsupported ABI field type").count(),
        2,
        "{errors}"
    );
    assert_eq!(errors.matches("bad: (u8, u8)").count(), 2, "{errors}");
}

#[test]
fn quote_regression_non_path_type_expression() {
    let body = r#"
        let pair: Type = (u8, bool)
        quote {
            pub const SAME: bool uses (Reflect) = core::reflect::type_eq(${pair}, (u8, bool))
        }
    "#;
    let errors = check_generated(body, "static_assert(generated::SAME)");
    assert!(errors.is_empty(), "{errors}");
    let errors = check_generated(body, "static_assert(!generated::SAME)");
    assert!(errors.contains("static assertion failed"), "{errors}");
}

#[test]
fn generation_waits_for_const_parameter_type() {
    let body = "let _ = core::reflect::size_of(Buf<1>)";
    let extra = "struct Buf<const N: generated::IntTy> { x: u256 }";
    let settled = pending_lexical_errors(body, &extra.replace("generated::IntTy", "usize"));
    assert!(settled.is_empty(), "{settled}");
    let errors = pending_lexical_errors(body, extra);
    assert!(errors.contains("19-0000"), "{errors}");
}

#[test]
fn pending_helper_bounds() {
    for (call, declaration) in [
        (
            "helper<u256>()",
            "const fn helper<T: generated::Gate>() -> bool { true }",
        ),
        (
            "Helper<u256>::check()",
            "struct Helper<T> {}\nimpl<T: generated::Gate> Helper<T> { const fn check() -> bool { true } }",
        ),
    ] {
        let body = format!("let _ = {call}");
        let extra = format!("pub trait Gate {{}}\nimpl Gate for u256 {{}}\n{declaration}");
        let settled = pending_lexical_errors(&body, &extra.replace("generated::Gate", "Gate"));
        assert!(settled.is_empty(), "{call}: {settled}");
        let pending = pending_lexical_errors(&body, &extra);
        assert!(pending.contains("19-0000"), "{call}: {pending}");
    }
}

#[test]
fn generation_waits_for_inherent_const_bounds() {
    for body in [
        "let _ = Helper<u256>::N",
        "let _ = match 1 { Helper<u256>::N => true, _ => false }",
    ] {
        let extra = "pub trait Gate {}\nimpl Gate for u256 {}\nstruct Helper<T> {}\nimpl<T: generated::Gate> Helper<T> { pub const N: usize = 1 }";
        let settled = pending_lexical_errors(body, &extra.replace("generated::Gate", "Gate"));
        assert!(settled.is_empty(), "{body}: {settled}");
        let errors = pending_lexical_errors(body, extra);
        assert!(errors.contains("19-0000"), "{body}: {errors}");
    }
}

fn check_pending_revisions(revisions: impl IntoIterator<Item = (String, bool)>) {
    let check = |db: &mut DriverDataBase, text: String| {
        let url = Url::parse("file:///pending_bound.fe").unwrap();
        let file = db.workspace().update(db, url, text);
        let generation = file_gen_diags(db, file);
        if generation.is_empty() {
            let hir = db.run_on_top_mod(db.top_mod(file));
            assert!(!hir.has_errors(db), "{}", hir.format_diags(db));
        }
        db.format_complete_diagnostics(&generation)
    };
    let mut db = DriverDataBase::default();
    for (text, waits) in revisions {
        let actual = check(&mut db, text.clone());
        assert_eq!(actual, check(&mut DriverDataBase::default(), text));
        if waits {
            assert!(actual.contains("19-0000"), "{actual}");
        } else {
            assert!(actual.is_empty(), "{actual}");
        }
    }
}

fn assert_generation_waits(source: String) -> String {
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///pending.fe").unwrap(),
        Some(source),
    );
    let mut generation = file_gen_diags(&db, file);
    assert!(
        matches!(generation.as_slice(), [diag] if diag.error_code.to_string() == "19-0000"),
        "expected a single pending dependency:\n{}",
        db.format_complete_diagnostics(&generation)
    );
    generation.pop().unwrap().message
}

#[test]
fn only_visible_competitors_can_delay_a_visible_inherent_method() {
    let items = r#"
pub struct Target {}
impl Target { pub const fn read(self) -> usize { 1 } }
pub mod sibling {
    impl ingot::generated::Ready {
        VIS const fn read(self) -> usize { 2 }
    }
}
"#;
    let body = "core::assert(Target {}.read() == 1)";
    let source =
        |vis| pending_lexical_source(body, &items.replace("VIS", vis), "pub struct Ready {}");
    check_reflection_request(&source(""), None);
    assert_generation_waits(source("pub"));
}

#[test]
fn pending_defaults_compete_only_when_the_trait_can_be_visible() {
    let known = r#"
pub struct Target {}
pub trait Read {
    const fn read(self) -> bool
    const VALUE: usize
}
impl Read for Target {
    const fn read(self) -> bool { true }
    const VALUE: usize = 1
}
impl generated::Other for Target { fn unrelated(self) {} }
"#;
    let other = r#"
pub trait Other {
    fn unrelated(self)
    const fn read(self) -> bool { false }
    const VALUE: usize = 2
}
"#;
    for body in [
        "core::assert(Target {}.read())",
        "core::assert(Target::VALUE == 1)",
    ] {
        let source =
            |items: &str| pending_lexical_source(body, &format!("{known}\n{items}"), other);
        check_reflection_request(&source(""), None);
        check_reflection_request(
            &source(
                "pub mod bridge { use ingot::generated::Other as Alias\n pub struct Marker {} }\nuse bridge::*",
            ),
            None,
        );
        for import in [
            "use generated::Other as _",
            "pub mod bridge { pub use ingot::generated::Other as Alias }\nuse bridge::*",
            "pub trait Child: generated::Other {}",
        ] {
            assert_generation_waits(source(import));
        }
        // The pending path may name a trait already in scope.
        assert_generation_waits(pending_lexical_source(
            body,
            &format!("{known}\n{other}"),
            "pub use ingot::Other",
        ));
        // The implementations can both be known before an import makes
        // the second trait visible.
        let settled = known.replace("generated::Other", "ready::Other");
        let items = format!("pub mod ready {{ {other} }}\n{settled}");
        check_reflection_request(&pending_lexical_source(body, &items, other), None);
        assert_generation_waits(pending_lexical_source(
            body,
            &format!("{items}\nuse generated::Alias"),
            "pub use ingot::ready::Other as Alias",
        ));
    }
}

#[test]
fn pending_fresh_trait_can_replace_an_out_of_scope_provider() {
    let providers = r#"
pub struct Target {}
pub mod hidden {
    pub trait Prior {
        const fn read(self) -> bool { true }
        const VALUE: usize = 1
    }
    impl Prior for ingot::Target {}
}
"#;
    let output = r#"
pub trait Fresh {
    const fn read(self) -> bool { false }
    const VALUE: usize = 2
}
impl Fresh for ingot::Target {}
"#;
    let pending = format!("{providers}\nuse generated::Fresh");
    let settled = format!("{providers}\npub mod fixed {{ {output} }}\nuse fixed::Fresh");
    for (before, after) in [
        (
            "core::assert(Target {}.read())",
            "core::assert(!(Target {}.read()))",
        ),
        (
            "core::assert(Target::VALUE == 1)",
            "core::assert(Target::VALUE == 2)",
        ),
    ] {
        let unrelated = "pub struct Unrelated {}";
        check_reflection_request(&pending_lexical_source(before, providers, unrelated), None);
        assert_generation_waits(pending_lexical_source(before, &pending, output));
        check_reflection_request(&pending_lexical_source(after, &settled, unrelated), None);
        // With Prior imported, Fresh would tie rather than replace it.
        assert_generation_waits(pending_lexical_source(
            before,
            &format!("{pending}\nuse hidden::Prior"),
            output,
        ));
    }
}
#[test]
fn an_open_import_can_add_a_trait_even_if_existing_competitors_are_private() {
    let items = r#"
pub struct Target {}
pub trait Read {
    const fn read(self) -> bool { true }
    const VALUE: usize = 1
}
impl Read for Target {}
pub mod ready {
    trait Other {
        const fn read(self) -> bool { false }
        const VALUE: usize = 2
    }
    impl Other for ingot::Target {}
}
"#;
    let harmless = "pub struct Alias {}";
    let fresh = r#"
pub trait Alias {
    const fn read(self) -> bool { false }
    const VALUE: usize = 2
}
impl Alias for ingot::Target {}
"#;
    for body in [
        "core::assert(Target {}.read())",
        "core::assert(Target::VALUE == 1)",
    ] {
        let pending = format!("{items}\nuse generated::Alias");
        // Both outputs have the same inputs. Only the second adds a provider.
        for output in [harmless, fresh] {
            assert_generation_waits(pending_lexical_source(body, &pending, output));
        }
        for import in [
            "pub mod sibling { use ingot::generated::Alias }",
            "pub mod fixed { pub struct Alias {} }\nuse fixed::Alias",
        ] {
            check_reflection_request(
                &pending_lexical_source(body, &format!("{items}\n{import}"), harmless),
                None,
            );
        }
    }
}

#[test]
fn associated_type_lookup_waits_for_a_possible_second_provider() {
    let known = r#"
pub struct Target {}
pub trait Known { type Item }
impl Known for Target { type Item = bool }
"#;
    let fresh = r#"
pub trait Other { type Item }
impl Other for ingot::Target { type Item = u8 }
"#;
    let body = "let x: Target::Item = true\ncore::assert(x)";
    let open = format!("{known}\nuse generated::Other");
    for output in [fresh, "pub struct Other {}"] {
        assert_generation_waits(pending_lexical_source(body, &open, output));
    }
    for (items, read) in [
        (
            format!("{known}\npub mod sibling {{ use ingot::generated::Other }}"),
            body.to_owned(),
        ),
        (
            open,
            body.replace("Target::Item", "<Target as Known>::Item"),
        ),
    ] {
        check_reflection_request(&pending_lexical_source(&read, &items, fresh), None);
    }
    let pending = format!(
        "{known}\npub trait Other {{ type Item }}\nimpl generated::Other for Target {{ type Item = u8 }}"
    );
    let output = "pub use ingot::Other";
    assert_generation_waits(pending_lexical_source(body, &pending, output));
    let disjoint = format!(
        "pub struct Different {{}}\n{}",
        pending.replace(
            "generated::Other for Target",
            "generated::Other for Different"
        )
    );
    check_reflection_request(&pending_lexical_source(body, &disjoint, output), None);
}
#[test]
fn an_unresolved_override_preserves_contextual_arguments() {
    let items = r#"
pub struct Target {}
impl generated::Other for Target {
    const fn choose(self, _ t: Type) -> usize { 2 }
}
"#;
    let output = "pub trait Other { const fn choose(self, _ t: Type) -> usize }";
    let settled = format!(
        "pub mod available {{ {output} }}\n{}",
        items.replace("generated::Other", "available::Other")
    );
    for arg in [
        "(u8, bool)",
        "[u8; 2]",
        "{ (u8, bool) }",
        // The inner binding shadows the boolean in the calling scope.
        "{ let ty: Type = u8\n (ty, bool) }",
    ] {
        let body = format!(
            "let ty = false\nlet n: usize = Target {{}}.choose({arg})\ncore::assert(n == 2)"
        );
        check_reflection_request(&pending_lexical_source(&body, &settled, output), None);
        assert_generation_waits(pending_lexical_source(&body, items, output));
    }
}
#[test]
fn an_incompatible_override_does_not_delay_a_known_method() {
    for (arg, accepted, other) in [
        ("true", "bool", "u8"),
        ("flag()", "bool", "Type"),
        ("(true, false)", "(bool, bool)", "bool"),
        ("(true, false)", "(bool, bool)", "(u8, u8)"),
        ("(flag(), flag())", "(bool, bool)", "(u8, u8)"),
        ("(true, false)", "(bool, bool)", "Type"),
        ("{ (true, false) }", "(bool, bool)", "bool"),
        ("{ let x = true\n (x, false) }", "(bool, bool)", "bool"),
        ("[true; 2]", "[bool; 2]", "bool"),
        ("[true; 2]", "[bool; 2]", "[u8; 2]"),
        ("[true; 2]", "[bool; 2]", "[bool; 3]"),
        ("[true; 1 + 1]", "[bool; 2]", "[bool; 3]"),
        ("[true; 2]", "[bool; 2]", "Type"),
        ("[true, false]", "[bool; 2]", "[bool; 3]"),
    ] {
        let items = format!(
            r#"
const fn flag() -> bool {{ true }}
pub struct Target {{}}
pub trait Known {{ const fn choose(self, _ t: {accepted}) -> usize }}
impl Known for Target {{ const fn choose(self, _ t: {accepted}) -> usize {{ 1 }} }}
pub trait Other {{ const fn choose(self, _ t: {other}) -> usize }}
impl generated::Other for Target {{ const fn choose(self, _ t: {other}) -> usize {{ 2 }} }}
"#
        );
        let body = format!("let n: usize = Target {{}}.choose({arg})\ncore::assert(n == 1)");
        let output = "pub use ingot::Other";
        let settled = items.replace("generated::Other", "Other");
        for declarations in [&settled, &items] {
            check_reflection_request(&pending_lexical_source(&body, declarations, output), None);
        }
    }
}
#[test]
fn a_pending_spread_can_change_method_selection() {
    let items = r#"
pub struct Target {}
pub trait Number { const fn choose(self) -> usize }
pub trait Other<shape A> { const fn choose(self, ..A) -> usize }
impl Number for Target {
    const fn choose(self) -> usize { 1 }
}
impl Other<generated::Args> for Target {
    const fn choose(self, _ flag: bool) -> usize { 2 }
}
"#;
    let source = |args: &str, expected: usize, declarations: &str| {
        pending_lexical_source(
            &format!(
                "let result: usize = Target {{}}.choose({args})\ncore::assert(result == {expected})"
            ),
            declarations,
            "pub type Args = (bool,)",
        )
    };

    let closed = items.replace("generated::Args", "(bool,)");
    check_reflection_request(&source("true", 2, &closed), None);
    check_reflection_request(&source("", 1, &closed), None);
    assert_generation_waits(source("true", 2, items));
    // Even a call with no arguments can match a spread of unknown length.
    assert_generation_waits(source("", 1, items));

    let wrong_result = items
        .replace("..A) -> usize", "..A) -> bool")
        .replace("flag: bool) -> usize { 2 }", "flag: bool) -> bool { flag }");
    check_reflection_request(&source("", 1, &wrong_result), None);
    let required = items
        .replace("..A", "_ first: bool, ..A")
        .replace("_ flag: bool", "_ first: bool, _ flag: bool");
    check_reflection_request(&source("", 1, &required), None);
}

#[test]
fn a_pending_callable_impl_can_precede_the_mutable_fallback() {
    let pick = "pub struct Pick {}";
    let mutable = r#"impl core::functional::FnMut<(bool,)> for Pick {
    uses E = ()
    type Out = usize
    fn call_mut(mut self, _ flag: bool) -> usize { 2 }
}"#;
    let preferred = r#"impl core::functional::Fn<(bool,)> for Pick {
    uses E = ()
    type Out = usize
    fn call(self, _ flag: bool) -> usize { 1 }
}"#;
    let source = |items: &str, expected: usize, output: &str| {
        pending_lexical_source(
            &format!(
                "var f = Pick {{}}\nlet result: usize = f(true)\ncore::assert(result == {expected})"
            ),
            items,
            output,
        )
    };
    let output = "pub use core::functional::Fn as Preferred";
    let fallback = format!("{pick}\n{mutable}");
    let both = format!("{pick}\n{mutable}\n{preferred}");
    check_reflection_request(&source(&fallback, 2, output), None);
    check_reflection_request(&source(&both, 1, output), None);
    let pending = both.replace("core::functional::Fn<", "generated::Preferred<");
    assert_generation_waits(source(&pending, 2, output));
    assert_generation_waits(source(
        &pending.replace("Preferred<(bool,)>", "Preferred<(generated::Arg,)>"),
        2,
        &format!("{output}\npub type Arg = bool"),
    ));
    check_reflection_request(
        &source(
            &both.replace("core::functional::FnMut<", "generated::Mutable<"),
            1,
            "pub use core::functional::FnMut as Mutable",
        ),
        None,
    );

    // Neither an ordinary type argument nor an impl missing Out can
    // implement the core callable trait, even when the method is called call.
    let other = format!(
        "{fallback}\nimpl generated::Other<bool> for Pick {{
        type Out = usize
        fn call(self, _ flag: bool) -> usize {{ 3 }}
    }}"
    );
    check_reflection_request(
        &source(
            &other,
            2,
            "pub trait Other<T> { type Out\nfn call(self, _ flag: bool) -> Self::Out }",
        ),
        None,
    );
    let missing = format!(
        "{fallback}\nimpl generated::Other<(bool,)> for Pick {{
        fn call(self, _ flag: bool) -> usize {{ 3 }}
    }}"
    );
    check_reflection_request(
        &source(
            &missing,
            2,
            "pub trait Other<shape A> { fn call(self, _ flag: bool) -> usize }",
        ),
        None,
    );
}

#[test]
fn only_compatible_pending_impls_can_supply_a_known_bound() {
    let source = |required: &str, provided: &str| {
        let items = format!(
            r#"
pub struct Target {{}}
pub trait Ready {{ {required} }}
impl Ready for Target {{ {provided} }}
const fn selected<T: Ready>() -> bool {{ true }}
impl generated::Marker for Target {{}}
"#
        );
        pending_lexical_source(
            "core::assert(selected<Target>())",
            &items,
            "pub trait Marker {}",
        )
    };
    for (requirement, definition) in [
        ("fn ready(self) -> bool", "fn ready(self) -> bool { true }"),
        ("type Flag", "type Flag = bool"),
        ("const FLAG: bool", "const FLAG: bool = true"),
    ] {
        check_reflection_request(&source(requirement, definition), None);
    }
    // A default allows an empty implementation.
    assert_generation_waits(source("fn ready(self) -> bool { true }", ""));
}

#[test]
fn pending_associated_members_must_agree_on_types_and_kinds() {
    // The name alone need not identify a compatible member. Compare
    // declared constant types and distinguish ordinary types from shapes
    // and unapplied constructors.
    let members = |declaration: &str, binding: &str| {
        let items = format!(
            r#"
pub struct Wrap<T> {{}}
pub struct Target {{}}
pub trait Ready<X> {{ const FLAG: X
type Step }}
impl Ready<bool> for Target {{ const FLAG: bool = true
type Step = u8 }}
const fn selected<T: Ready<bool>>() -> bool {{ true }}
impl generated::Marker<bool> for Target {{ {binding} }}
"#
        );
        let output = format!("pub trait Marker<X> {{ {declaration} }}");
        pending_lexical_source("core::assert(selected<Target>())", &items, &output)
    };
    for (declaration, binding) in [
        (
            "const FLAG: u8\ntype Step",
            "const FLAG: u8 = 1\ntype Step = u8",
        ),
        (
            "const FLAG: bool\nshape Step",
            "const FLAG: bool = true\nshape Step = (own u8, own bool)",
        ),
        (
            "const FLAG: bool\ntype Step: * -> *",
            "const FLAG: bool = true\ntype Step = Wrap",
        ),
    ] {
        check_reflection_request(&members(declaration, binding), None);
    }
    assert_generation_waits(members(
        "const FLAG: bool\ntype Step",
        "const FLAG: bool = false\ntype Step = u16",
    ));
}

#[test]
fn pending_methods_compare_modes_and_effects_before_delaying_a_bound() {
    let source = |expected: &str, provided: &str| {
        let items = format!(
            r#"
pub struct Target {{}}
pub struct Env {{}}
pub struct Other {{}}
pub trait Ready {{ fn ready{expected} }}
impl Ready for Target {{ fn ready{expected} {{ true }} }}
const fn selected<T: Ready>() -> bool {{ true }}
impl generated::Marker for Target {{ fn ready{provided} {{ true }} }}
"#
        );
        let output = format!("pub struct Extra {{}}\npub trait Marker {{ fn ready{provided} }}");
        pending_lexical_source("core::assert(selected<Target>())", &items, &output)
    };
    for (expected, supplied) in [
        ("(self) -> bool", "(own self) -> bool"),
        ("(self, _ n: own u8) -> bool", "(self, _ n: u8) -> bool"),
        ("(self, _ n: mut u8) -> bool", "(self, _ n: ref u8) -> bool"),
        ("(self) -> bool", "(self) -> bool uses (ingot::Env)"),
        (
            "(self) -> bool uses (ingot::Env)",
            "(self) -> bool uses (ingot::Other)",
        ),
        (
            "(self) -> bool uses (a: ingot::Env)",
            "(self) -> bool uses (a: mut ingot::Env)",
        ),
    ] {
        check_reflection_request(&source(expected, supplied), None);
    }
    // Effect labels and order are local to the declaration.
    assert_generation_waits(source(
        "(self) -> bool uses (a: ingot::Env, b: ingot::Other)",
        "(self) -> bool uses (two: ingot::Other, one: ingot::Env)",
    ));

    // A generated key can alias Env. It cannot remove another effect,
    // change its own mode, or fill two slots in the opposite signature.
    let pending = "(self) -> bool uses (b: ingot::generated::Extra)";
    let env = "(self) -> bool uses (a: ingot::Env)";
    let both = "(self) -> bool uses (a: ingot::Env, c: ingot::Other)";
    let mixed = "(self) -> bool uses (a: ingot::Env, b: ingot::generated::Extra)";
    let none = "(self) -> bool";
    check_pending_revisions([
        (source(none, mixed), false),
        (source(env, pending), true),
        (source(env, mixed), false),
        (source(none, pending), false),
        (source(pending, none), false),
        (source(both, pending), false),
        (source(pending, both), false),
        (
            source("(self) -> bool uses (a: mut ingot::Env)", pending),
            false,
        ),
        (source(mixed, both), true),
        (source(none, mixed), false),
    ]);
}

#[test]
fn pending_effects_distinguish_row_splices_from_individual_keys() {
    let source = |extra: &str, ready: (&str, &str, &str), marker: (&str, &str, &str)| {
        let (ready_row, impl_row, required) = ready;
        let (marker_row, candidate_row, supplied) = marker;
        let items = format!(
            r#"
pub struct Target {{}}
pub struct Env {{}}
pub struct Other {{}}
{extra}
pub trait Ready {{
    {ready_row}
    fn ready(self) -> bool {required}
}}
impl Ready for Target {{
    {impl_row}
    fn ready(self) -> bool {required} {{ true }}
}}
const fn selected<T: Ready>() -> bool {{ true }}
impl generated::Marker for Target {{
    {candidate_row}
    fn ready(self) -> bool {supplied} {{ true }}
}}
"#
        );
        let output = format!(
            "pub type Env = ingot::Env\npub trait Marker {{ {marker_row}\n    fn ready(self) -> bool {supplied} }}"
        );
        pending_lexical_source("core::assert(selected<Target>())", &items, &output)
    };

    fn row(effects: &str) -> (&str, &str, &str) {
        ("uses E", "uses E = ()", effects)
    }
    let env = "uses (ingot::Env)";
    let other = "uses (ingot::Other)";
    let full = "uses E = (ingot::Env)";
    let uses = "uses E";

    // An unused row has no bearing on individual effects.
    check_reflection_request(&source("", row(""), row(env)), None);
    check_reflection_request(&source("", row(env), row(other)), None);
    assert_generation_waits(source("", row(env), row(env)));
    check_reflection_request(&source("", ("", "", ""), row("")), None);
    check_reflection_request(&source("", row(""), ("uses F", "uses F = ()", "")), None);

    // Only an empty row can disappear from the required method.
    check_reflection_request(&source("", row(uses), row(env)), None);
    check_reflection_request(&source("", row(uses), (uses, full, "")), None);
    assert_generation_waits(source("", row(uses), (uses, full, uses)));
    assert_generation_waits(source("", row(uses), row("")));
    assert_generation_waits(source("", row(""), row(uses)));
    assert_generation_waits(source("", row(uses), row(uses)));

    let external = |required, supplied, outer, inner| {
        let extra = format!(
            r#"
pub trait Nested {{ uses Inner }}
impl Nested for Target {{ uses Inner = {inner} }}
pub trait Has {{ uses E }}
impl Has for Target {{ uses E = {outer} }}
"#
        );
        source(&extra, ("", "", required), ("", "", supplied))
    };
    let key = "uses (<ingot::Target as ingot::Has>::E)";
    let direct = "(ingot::Env)";
    let nested = "(<Target as Nested>::Inner)";
    check_reflection_request(&external(key, "", direct, "()"), None);
    check_reflection_request(&external("", key, direct, "()"), None);
    assert_generation_waits(external(key, key, direct, "()"));
    assert_generation_waits(external(key, "", "()", "()"));
    check_reflection_request(&external(key, "", nested, direct), None);
    assert_generation_waits(external(key, "", nested, "()"));

    // A module can alias the row's only member, but not the row itself.
    let generated = "uses (ingot::generated::Env)";
    for (required, supplied) in [(key, generated), (generated, key)] {
        check_reflection_request(&external(required, supplied, direct, "()"), None);
    }

    // A row supplied under an already proved bound is still required.
    let guarded = |contents| {
        let extra = format!(
            r#"
pub trait Tag {{}}
impl Tag for u8 {{}}
pub trait Has {{ uses E }}
impl<T: Tag> Has for T {{ uses E = {contents} }}
"#
        );
        source(
            &extra,
            ("", "", "uses (<u8 as ingot::Has>::E)"),
            ("", "", ""),
        )
    };
    check_reflection_request(&guarded(direct), None);
    assert_generation_waits(guarded("()"));

    // Checking this row asks for Ready itself. The registered implementation
    // can supply that proof without consulting the unfinished path again.
    let feedback = |contents| {
        let extra = format!(
            r#"
pub trait Has {{ uses E }}
impl<T: Ready> Has for T {{ uses E = {contents} }}
"#
        );
        source(&extra, ("", "", key), ("", "", ""))
    };
    check_reflection_request(&feedback(direct), None);
    assert_generation_waits(feedback("()"));
}

#[test]
fn pending_effect_rows_visit_each_instantiation() {
    let source = |left, right, full| {
        let items = format!(
            r#"
pub struct Target {{}}
pub struct Env {{}}
pub struct Full {{}}
pub struct Empty {{}}
pub trait Leaf {{ uses E }}
impl Leaf for Full {{ uses E = {full} }}
impl Leaf for Empty {{ uses E = () }}
pub trait Forward {{ uses E }}
impl<T: Leaf> Forward for T {{ uses E = (<T as Leaf>::E) }}
pub trait Has {{ uses E }}
impl Has for Target {{
    uses E = (<{left} as Forward>::E, <{right} as Forward>::E)
}}
pub trait Ready {{ fn ready(self) -> bool uses (<Target as Has>::E) }}
impl Ready for Target {{ fn ready(self) -> bool uses (<Target as Has>::E) {{ true }} }}
const fn selected<T: Ready>() -> bool {{ true }}
impl generated::Marker for Target {{ fn ready(self) -> bool {{ true }} }}
"#
        );
        pending_lexical_source(
            "core::assert(selected<Target>())",
            &items,
            "pub trait Marker { fn ready(self) -> bool }",
        )
    };
    check_pending_revisions([
        (source("Full", "Empty", "(ingot::Env)"), false),
        (source("Empty", "Full", "(ingot::Env)"), false),
        (source("Full", "Empty", "()"), true),
        (source("Full", "Empty", "(ingot::Env)"), false),
    ]);

    // One argument exceeds the projection work limit as an expanded tree.
    // Full still proves the row nonempty independently of the other branch.
    let mut large = String::from("pub struct Pair<A, B> { a: A, b: B }\npub type D0 = u8");
    for i in 0..15 {
        large.push_str(&format!("\npub type D{} = Pair<D{i}, D{i}>", i + 1));
    }
    for (left, right) in [("D15", "Full"), ("Full", "D15")] {
        let program = source(left, right, "(ingot::Env)")
            .replace("pub struct Empty {}", &large)
            .replace("impl Leaf for Empty", "impl Leaf for D15");
        check_reflection_request(&program, None);
    }
}

#[test]
fn pending_effects_require_distinct_partners() {
    let source = |effects: &str| {
        let items = format!(
            r#"
pub trait Keyed {{ type Key }}
impl Keyed for u8 {{ type Key = u8 }}
pub struct Box<X> {{ pub x: X }}
pub struct Target<T> {{ pub t: T }}
pub struct Env {{}}
pub struct Other {{}}
pub struct Third {{}}
pub struct Fourth {{}}
pub trait Ready<T: Keyed> {{ fn ready(self) -> bool uses (a: ingot::Box<ingot::Env>, b: ingot::Box<ingot::Other>, c: ingot::Box<T::Key>) }}
impl<T: Keyed> Ready<T> for Target<T> {{
    fn ready(self) -> bool uses (a: ingot::Box<ingot::Env>, b: ingot::Box<ingot::Other>, c: ingot::Box<T::Key>) {{ true }}
}}
const fn selected<V: Ready<u8>>() -> bool {{ true }}
impl<T: Keyed> generated::Marker<T> for Target<T> {{
    fn ready(self) -> bool uses ({effects}) {{ true }}
}}
"#
        );
        let output = format!(
            "pub trait Marker<T: ingot::Keyed> {{ fn ready(self) -> bool uses ({effects}) }}"
        );
        pending_lexical_source("core::assert(selected<Target<u8>>())", &items, &output)
    };
    // Only x has an open projection. Both concrete requirements need it,
    // even though each supplied slot is individually compatible with a requirement.
    check_reflection_request(
        &source("x: ingot::Box<T::Key>, y: ingot::Box<ingot::Third>, z: ingot::Box<ingot::Fourth>"),
        None,
    );
    // Reserving x for the first requirement would miss this valid pairing.
    assert_generation_waits(source(
        "x: ingot::Box<T::Key>, y: ingot::Box<ingot::Env>, z: ingot::Box<ingot::Other>",
    ));
}

#[test]
fn pending_methods_match_universal_parameters_by_position() {
    let methods = |required: &str, supplied: &str| {
        let items = format!(
            r#"
pub struct Target {{}}
pub trait Ready {{ fn {required} -> bool }}
impl Ready for Target {{ fn {required} -> bool {{ true }} }}
const fn selected<T: Ready>() -> bool {{ true }}
impl generated::Marker for Target {{ fn {supplied} -> bool {{ true }} }}
"#
        );
        let output = format!("pub trait Marker {{ fn {supplied} -> bool }}");
        pending_lexical_source("core::assert(selected<Target>())", &items, &output)
    };
    for (required, supplied) in [
        ("ready(self)", "ready(self, _ n: u8)"),
        ("ready(self)", "ready<A>(self)"),
        ("ready(self, _ n: u8)", "ready(self, n: u8)"),
        ("ready(self, _ n: bool)", "ready(self, _ n: u8)"),
        ("ready<A>(self)", "ready<const N: usize>(self)"),
        ("ready<A>(self)", "ready<F: * -> *>(self)"),
        ("ready<A>(self, _ n: A)", "ready<B>(self, _ n: u8)"),
        ("ready<A>(self, _ n: bool)", "ready<B>(self, _ n: (B, B))"),
        ("ready<A>(self, _ n: [A; 2])", "ready<B>(self, _ n: [B; 3])"),
        (
            "ready<A, B>(self, _ n: (A, B))",
            "ready<X, Y>(self, _ n: (Y, X))",
        ),
        (
            "ready<A>(self, _ n: (A, u16))",
            "ready<B>(self, _ n: (B, bool))",
        ),
    ] {
        check_reflection_request(&methods(required, supplied), None);
    }
    assert_generation_waits(methods(
        "ready<A>(self, _ n: (A, A))",
        "ready<B>(self, _ n: (B, B))",
    ));

    // Unlike the method's own parameters, the trait parameter is fixed by
    // the written argument on the unresolved path.
    let applied = |ty| {
        let items = format!(
            r#"
pub struct Target {{}}
pub trait Ready<X> {{ fn ready(self, _ n: X) -> bool }}
impl Ready<u8> for Target {{ fn ready(self, _ n: u8) -> bool {{ true }} }}
const fn selected<T: Ready<u8>>() -> bool {{ true }}
impl generated::Marker<u8> for Target {{ fn ready(self, _ n: {ty}) -> bool {{ true }} }}
"#
        );
        let output = format!("pub trait Marker<X> {{ fn ready(self, _ n: {ty}) -> bool }}");
        pending_lexical_source("core::assert(selected<Target>())", &items, &output)
    };
    check_reflection_request(&applied("bool"), None);
    assert_generation_waits(applied("u8"));
}

#[test]
fn pending_spread_uses_known_shape_arguments() {
    let source = |parameters: &str| {
        let items = format!(
            r#"
pub struct Target {{}}
pub trait Ready<shape A> {{ fn ready(self, ..A) -> bool }}
impl Ready<(bool,)> for Target {{ fn ready(self, _ value: bool) -> bool {{ value }} }}
const fn selected<T: Ready<(bool,)>>() -> bool {{ true }}
impl generated::Marker<(bool,)> for Target {{
    fn ready(self{parameters}) -> bool {{ true }}
}}
"#
        );
        pending_lexical_source(
            "core::assert(selected<Target>())",
            &items,
            &format!("pub trait Marker<shape A> {{ fn ready(self{parameters}) -> bool }}"),
        )
    };

    check_reflection_request(&source(""), None);
    check_reflection_request(&source(", _ first: bool, _ second: bool"), None);
    check_reflection_request(&source(", _ value: u8"), None);
    assert_generation_waits(source(", _ value: bool"));
}

#[test]
fn pending_member_types_use_the_candidate_associated_types() {
    let source = |header, declared, settled, member, body, step| {
        let items = format!(
            r#"
pub struct Target {{}}
pub trait Ready {{
    type Step
    {declared}
}}
impl Ready for Target {{
    type Step = bool
    {settled}
}}
const fn selected<T: Ready>() -> bool {{ true }}
{header} {{
    type Step = {step}
    {member} {body}
}}
"#
        );
        let output = format!("pub trait Marker {{ type Step\n    {member} }}");
        pending_lexical_source("core::assert(selected<Target>())", &items, &output)
    };
    for (declared, settled, member, body) in [
        (
            "fn ready(self, _ n: Self::Step) -> bool",
            "fn ready(self, _ n: bool) -> bool { true }",
            "fn ready(self, _ n: u8) -> bool",
            "{ true }",
        ),
        (
            "const FLAG: Self::Step",
            "const FLAG: bool = true",
            "const FLAG: u8",
            "= 1",
        ),
    ] {
        for header in [
            "impl generated::Marker for Target",
            "impl<T> generated::Marker for T",
        ] {
            let with_step = |step| source(header, declared, settled, member, body, step);
            check_reflection_request(&with_step("bool"), None);
            assert_generation_waits(with_step("u8"));
        }
    }
}

#[test]
fn pending_associated_type_bounds_need_matching_support() {
    let applied = |arg| {
        let items = format!(
            r#"
pub struct Good {{}}
pub struct Target {{}}
pub trait Gate<A> {{}}
impl Gate<u8> for Good {{}}
impl Gate<{arg}> for bool {{}}
pub trait Ready<T> {{ type Step: Gate<T> }}
impl Ready<u8> for Target {{ type Step = Good }}
const fn selected<T: Ready<u8>>() -> bool {{ true }}
impl generated::Marker<u8> for Target {{ type Step = bool }}
"#
        );
        pending_lexical_source(
            "core::assert(selected<Target>())",
            &items,
            "pub trait Marker<T> { type Step }",
        )
    };
    check_reflection_request(&applied("u16"), None);
    assert_generation_waits(applied("u8"));

    let subject = |parent, parameter, step, extra| {
        let items = format!(
            r#"
pub struct Target<T> {{ pub t: T }}
pub struct Box<X> {{ pub x: X }}
pub trait Gate {{}}
impl Gate for u8 {{}}
{extra}
pub trait Ready<T>{parent} {{ type Step: Gate }}
impl Ready<u8> for Target<u8> {{ type Step = u8 }}
const fn selected<V: Ready<u8>>() -> bool {{ true }}
impl<{parameter}> generated::Marker<T> for Target<T> {{ type Step = {step} }}
"#
        );
        pending_lexical_source(
            "core::assert(selected<Target<u8>>())",
            &items,
            "pub trait Marker<T> { type Step }",
        )
    };
    // A bound satisfied at the call is insufficient for a generic impl.
    check_reflection_request(&subject("", "T", "T", ""), None);
    assert_generation_waits(subject("", "T: Gate", "T", ""));
    check_reflection_request(
        &subject(": Gate", "T", "u8", "impl Gate for Target<u8> {}"),
        None,
    );
    assert_generation_waits(subject(
        ": Gate",
        "T",
        "u8",
        "impl<T> Gate for Target<T> {}",
    ));

    // The registered impl can itself support the associated type's bound,
    // but only if the rule asks for that same instance.
    let via = |rule| subject("", "T", "Box<Target<T>>", rule);
    check_reflection_request(&via("impl<T> Gate for Box<T> where T: Ready<u8> {}"), None);
    assert_generation_waits(via(
        "impl<T> Gate for Box<Target<T>> where Target<T>: Ready<T> {}",
    ));
}

#[test]
fn pending_method_bounds_use_the_trait_methods_assumptions() {
    let source = |body: &str, required: &str, supplied: &str, extra: &str| {
        let items = format!(
            r#"
pub trait Gate {{ type Out }}
pub trait Need {{}}
{extra}
pub struct Target {{}}
pub trait Ready {{
    const VALUE: usize
    const fn read(self) -> bool
    fn ready<A{required}>(self) -> bool
}}
impl Ready for Target {{
    const VALUE: usize = 1
    const fn read(self) -> bool {{ true }}
    fn ready<A{required}>(self) -> bool {{ true }}
}}
const fn selected<T: Ready>() -> bool {{ true }}
impl generated::Marker for Target {{
    const VALUE: usize = 2
    const fn read(self) -> bool {{ false }}
    fn ready<B{supplied}>(self) -> bool {{ true }}
}}
"#
        );
        let output = format!(
            r#"pub trait Marker {{
    const VALUE: usize
    const fn read(self) -> bool
    fn ready<B{supplied}>(self) -> bool
}}"#
        );
        pending_lexical_source(body, &items, &output)
    };

    let gate_u8 = ": ingot::Gate<Out = u8>";
    let gate_bool = ": ingot::Gate<Out = bool>";
    let gate = ": ingot::Gate";
    let need = ": ingot::Need";
    let selected = "core::assert(selected<Target>())";
    // A conflicting requirement disqualifies the whole implementation,
    // including members that never call the constrained method.
    for body in [
        selected,
        "core::assert(Target {}.read())",
        "core::assert(Target::VALUE == 1)",
        "core::assert(<Target as Ready>::VALUE == 1)",
    ] {
        check_reflection_request(&source(body, gate_u8, gate_bool, ""), None);
        assert_generation_waits(source(body, gate_u8, gate_u8, ""));
    }
    check_reflection_request(&source(selected, "", need, ""), None);
    check_reflection_request(
        &source(selected, gate, ": ingot::Gate + ingot::Need", ""),
        None,
    );
    check_reflection_request(&source(selected, gate, gate_u8, ""), None);

    // A weaker requirement or an independently proved one remains possible.
    assert_generation_waits(source(selected, gate_u8, gate, ""));
    assert_generation_waits(source(selected, "", need, "impl<T> Need for T {}"));
}

#[test]
fn pending_impl_parameters_keep_their_declaration_identity() {
    let source = |expected: &str, supplied: &str| {
        let items = format!(
            r#"
pub struct Target<T> {{ pub t: T }}
pub trait Ready<T> {{ fn ready{expected} -> bool }}
impl<T> Ready<T> for Target<T> {{ fn ready{expected} -> bool {{ true }} }}
const fn selected<V: Ready<u8>>() -> bool {{ true }}
impl<T> generated::Marker<T> for Target<T> {{ fn ready{supplied} -> bool {{ true }} }}
"#
        );
        let output = format!("pub trait Marker<T> {{ fn ready{supplied} -> bool }}");
        pending_lexical_source("core::assert(selected<Target<u8>>())", &items, &output)
    };
    // An impl must work for every T, even when this call fixes T to u8.
    for (declared, supplied) in [
        ("(self, _ n: (u8, bool))", "(self, _ n: (T, T))"),
        ("(self, _ n: T)", "(self, _ n: u8)"),
        ("<V>(self, _ n: (T, V))", "<X>(self, _ n: (X, T))"),
    ] {
        check_reflection_request(&source(declared, supplied), None);
    }
    assert_generation_waits(source("<V>(self, _ n: (T, V))", "<X>(self, _ n: (T, X))"));
    assert_generation_waits(source("(self, _ n: Self)", "(self, _ n: ingot::Target<T>)"));
}

#[test]
fn pending_impl_bounds_use_the_arguments_that_matched_the_goal() {
    for (header, required) in [
        (
            "generated::Other<u16> for Wrap<T, bool> where T: Gate",
            "u8",
        ),
        (
            "generated::Other<T> for Wrap<u8, bool> where T: Gate",
            "u16",
        ),
        ("Ready<u16> for Wrap<T, generated::X> where T: Gate", "u8"),
        (
            "Ready<u16> for Wrap<T, bool> where T: Gate + generated::Needed",
            "u8",
        ),
        (
            "Ready<u16> for Wrap<T, bool> where T: generated::Needed + Gate",
            "u8",
        ),
    ] {
        let source = |gate| {
            let items = format!(
                r#"
pub struct Wrap<T, U> {{}}
pub trait Gate {{ fn required(self) -> bool }}
impl Gate for {gate} {{ fn required(self) -> bool {{ true }} }}
pub trait Ready<A> {{}}
impl Ready<u16> for Wrap<u8, bool> {{}}
impl<T> {header} {{}}
const fn selected<T: Ready<u16>>() -> bool {{ true }}
"#
            );
            pending_lexical_source(
                "core::assert(selected<Wrap<u8, bool>>())",
                &items,
                "pub trait Other<A> {}\npub type X = u32\npub trait Needed {}",
            )
        };
        let other = if required == "u8" { "u16" } else { "u8" };
        check_reflection_request(&source(other), None);
        assert_generation_waits(source(required));
    }
}

#[test]
fn a_nested_pending_impl_can_be_ruled_out_by_its_leaf_bound() {
    let source = |input: &str, providers: &str| {
        let items = format!(
            r#"
pub struct Wrap<T> {{}}
pub struct Cell<T> {{}}
pub trait Ready {{}}
pub trait Gate {{}}
pub trait Leaf {{}}
impl Ready for Wrap<{input}> {{}}
impl<T: Gate> generated::Other for Wrap<T> {{}}
{providers}
const fn selected<T: Ready>() -> bool {{ true }}
"#
        );
        pending_lexical_source(
            &format!("core::assert(selected<Wrap<{input}>>())"),
            &items,
            "pub trait Other {}\npub trait Second {}",
        )
    };
    let nested = |input, leaf| {
        source(
            input,
            &format!("impl<U: Leaf> generated::Second for Cell<U> {{}}\nimpl Leaf for {leaf} {{}}"),
        )
    };
    // Even a re-export of Gate could not prove its own prerequisite.
    let cycle = "impl<U> generated::Second for Cell<U> where Cell<U>: Gate {}";
    // Change an unrelated implementation, supply the missing prerequisite,
    // then remove it again on the same database.
    check_pending_revisions([
        (nested("Cell<Cell<u8>>", "bool"), false),
        (nested("Cell<u8>", "bool"), false),
        (nested("Cell<u8>", "u16"), false),
        (nested("Cell<u8>", "u8"), true),
        (nested("Cell<u8>", "bool"), false),
        (source("Cell<u8>", cycle), false),
        (
            source("Cell<u8>", &format!("{cycle}\nimpl Gate for Cell<u8> {{}}")),
            true,
        ),
        (source("Cell<u8>", cycle), false),
    ]);
}

#[test]
fn an_impossible_sibling_rules_out_the_whole_provider() {
    for bounds in ["Missing + Leaf", "Leaf + Missing"] {
        let providers = format!(
            r#"
pub struct Cell<T> {{}}
pub trait Gate {{}}
pub trait Missing {{ fn required(self) }}
pub trait Leaf {{}}
impl<T: {bounds}> Gate for Cell<T> {{}}
impl generated::Second for u8 {{}}
"#
        );
        // Second could supply Leaf, but does not supply Missing's method.
        let direct = format!(
            "{providers}\nimpl Gate for Cell<u8> {{}}\nconst fn selected<T: Gate>() -> bool {{ true }}"
        );
        check_reflection_request(
            &pending_lexical_source(
                "core::assert(selected<Cell<u8>>())",
                &direct,
                "pub trait Second {}",
            ),
            None,
        );
        let nested = format!(
            r#"
{providers}
pub struct Wrap<T> {{}}
pub trait Ready {{}}
impl Ready for Wrap<Cell<u8>> {{}}
impl<T: Gate> generated::Other for Wrap<T> {{}}
const fn selected<T: Ready>() -> bool {{ true }}
"#
        );
        let source = |items: &str| {
            pending_lexical_source(
                "core::assert(selected<Wrap<Cell<u8>>>())",
                items,
                "pub trait Other {}\npub trait Second {}",
            )
        };
        check_reflection_request(&source(&nested), None);
        assert_generation_waits(source(&format!(
            "{nested}\nimpl Missing for u8 {{ fn required(self) {{}} }}"
        )));
    }
}

#[test]
fn an_operator_can_depend_on_a_reexported_trait() {
    for (trait_name, expression, signature) in [
        ("Not", "!Target {}", "not(own self)"),
        (
            "Add",
            "(Target {}) + (Target {})",
            "add(own self, _ rhs: own Target)",
        ),
    ] {
        let body = format!("let answer: bool = {expression}\ncore::assert(answer)");
        let items = format!(
            r#"
pub struct Target {{}}
impl generated::Selected for Target {{
    type Output = bool
    fn {signature} -> bool {{ true }}
}}
"#
        );
        let path = format!("core::ops::{trait_name}");
        let output = format!("pub use {path} as Selected");
        let settled = items.replace("generated::Selected", &path);
        check_reflection_request(&pending_lexical_source(&body, &settled, &output), None);
        assert_generation_waits(pending_lexical_source(&body, &items, &output));
    }
    // Only the known overload accepts the right operand.
    let items = r#"
pub struct Target {}
impl core::ops::Add<bool> for Target {
    type Output = bool
    fn add(own self, _ x: own bool) -> bool { x }
}
impl generated::Selected<u8> for Target {
    type Output = bool
    fn add(own self, _ x: own u8) -> bool { false }
}
"#;
    check_reflection_request(
        &pending_lexical_source(
            "core::assert((Target {}) + true)",
            items,
            "pub use core::ops::Add as Selected",
        ),
        None,
    );
}

#[test]
fn a_pending_trait_can_displace_a_constant_from_a_different_trait() {
    let output = "pub use ingot::Chosen as Origin";
    for (default, definition) in [("", "const VALUE: usize = 2"), (" = 2", "")] {
        let items = format!(
            r#"
pub struct Target {{}}
pub trait Chosen<A> {{ const VALUE: usize{default} }}
impl generated::Origin<u8> for Target {{ {definition} }}
pub mod left {{
    pub trait Old {{ const VALUE: usize }}
    impl Old for super::Target {{ const VALUE: usize = 1 }}
}}
"#
        );
        let source = |read: &str, items: &str| pending_lexical_source(read, items, output);
        let settled = items.replace("generated::Origin", "Chosen");
        check_reflection_request(&source("core::assert(Target::VALUE == 2)", &settled), None);
        check_reflection_request(
            &source("core::assert(<Target as left::Old>::VALUE == 1)", &items),
            None,
        );
        assert_generation_waits(source("core::assert(Target::VALUE == 1)", &items));
    }
}

#[test]
fn const_argument_checks_the_known_parts_of_a_pending_enum() {
    for alias in [false, true] {
        for second in ["bool", "u8"] {
            let applied = format!("Choice<generated::Part, {second}>");
            let mut items = String::from(
                "enum Choice<A, B> { One }\ntype Expected = Choice<u256, bool>\nconst fn accept<const N: Expected>() -> bool { true }",
            );
            let receiver = if alias {
                items.push_str(&format!("\ntype Given = {applied}"));
                "Given"
            } else {
                &applied
            };
            let source = pending_lexical_source(
                &format!("core::assert(accept<{receiver}::One>())"),
                &items,
                "pub type Part = u256",
            );
            if second == "bool" {
                assert_generation_waits(source);
                continue;
            }
            let mut db = DriverDataBase::default();
            let file = db.workspace().touch(
                &mut db,
                Url::parse("file:///pending_const_argument.fe").unwrap(),
                Some(source),
            );
            let generation = file_gen_diags(&db, file);
            assert!(
                !generation
                    .iter()
                    .any(|diag| diag.error_code.to_string() == "19-0000"),
                "{}",
                db.format_complete_diagnostics(&generation),
            );
            let view = hir::core::hir_def::IngotView::new(
                &db,
                file.containing_ingot(&db).unwrap(),
                common::ingot::Stage::InterfaceInput,
            );
            let diagnostics = db.run_on_top_mod(view.root_mod_at(&db)).finalize(&db);
            assert!(
                diagnostics
                    .iter()
                    .any(|diag| diag.error_code.to_string() == "3-0011"),
                "{}",
                db.format_complete_diagnostics(&diagnostics),
            );
        }
    }
}

#[test]
fn a_pending_constant_can_change_a_refutable_pattern() {
    let source = |import: &str, pattern: &str| {
        let helper = format!("const fn selected() -> bool {{\n{import}\n{pattern}\n}}");
        pending_lexical_source(
            "core::assert(selected())",
            &helper,
            "pub const VALUE: bool = true",
        )
    };
    let constant = "let VALUE = false else { return true }\nfalse";
    let closed = "pub mod available { pub const VALUE: bool = true }";
    let settled = format!("{closed}\n{}", source("use available::*", constant));
    check_reflection_request(&settled, None);

    for pattern in [
        constant,
        "match false { VALUE => false, _ => true }",
        "if let VALUE = false { false } else { true }",
    ] {
        for import in ["use generated::*", "use generated::VALUE"] {
            let message = assert_generation_waits(source(import, pattern));
            assert!(
                message.contains("`VALUE`") && message.contains("`generated`"),
                "{message}"
            );
        }
    }
    check_reflection_request(&source("use generated::*", "let local = true\nlocal"), None);

    // The local module also settles the prefix of the named import. Its
    // constant takes precedence over the opposite value from the glob.
    let named = r#"
    mod available { pub const VALUE: bool = false }
    use available::VALUE
    use generated::*
"#;
    let selected = source(named, "let VALUE = true else { return true }\nfalse");
    check_reflection_request(&selected, None);
}

#[test]
fn a_completed_glob_cannot_hide_a_refutable_plain_let() {
    let helper = "const fn selected() -> bool {\nuse generated::*\nlet VALUE = false\ntrue\n}";
    let item = "pub const VALUE: bool = true";
    for source in [
        pending_lexical_source("core::assert(selected())", helper, item),
        format!("pub mod generated {{ {item} }}\n{helper}\nstatic_assert(selected())"),
    ] {
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///plain_let.fe").unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let errors = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        assert!(
            matches!(errors.as_slice(), [d] if d.message.contains("refutable pattern in `let`")),
            "{}",
            db.format_complete_diagnostics(&errors)
        );
    }
}

#[test]
fn ordinary_bound_waits_only_for_the_matching_derive() {
    let declarations = r#"
use core::derive::Derive
use core::meta::Where
pub trait Other {}
pub trait Mark {}
pub trait Outer {}
pub struct Wrap<T> { pub x: T }
pub struct Holder<T> { pub inner: T }
pub struct NoOther {}
pub struct Ready {}
const fn selected<T: Outer>() -> bool { true }

pub struct DeriveWithRequires {}
impl Derive<trait Mark> for DeriveWithRequires {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        let t = core::meta::ident_of([84])
        quote { where ${t}: Other }
    }
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        core::meta::empty<Item>()
    }
}

impl<T> Mark for Wrap<T> with (DeriveWithRequires)
impl<T> Outer for Holder<T> where T: Mark {}
"#;
    let with_ready = format!("{declarations}\nimpl Mark for Ready {{}}");
    let source = |subject: &str, items: &str| {
        pending_lexical_source(
            &format!("core::assert(selected<{subject}>())"),
            items,
            "pub const VALUE: u256 = 7",
        )
    };

    check_reflection_request(&source("Holder<Ready>", &with_ready), None);
    assert_generation_waits(source("Holder<Wrap<NoOther>>", &with_ready));

    let missing = source("Holder<Ready>", declarations);
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///ordinary_missing_bound.fe").unwrap(),
        Some(missing),
    );
    let generation = file_gen_diags(&db, file);
    let diagnostics = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&diagnostics);
    assert!(
        !generation
            .iter()
            .chain(diagnostics.iter())
            .any(|diag| diag.error_code.to_string() == "19-0000"),
        "missing direct bound was classified as pending:\n{formatted}\n{}",
        db.format_complete_diagnostics(&generation)
    );
    assert!(
        diagnostics
            .iter()
            .any(|diag| diag.error_code.to_string() == "6-0003")
            && formatted.contains("`Ready: Mark`"),
        "expected the direct `Ready: Mark` bound failure:\n{formatted}"
    );
}

#[test]
fn incompatible_receiver_does_not_wait_for_an_unrelated_bound() {
    for (competing, selected) in [("T, bool", "u256, u256"), ("T, T", "u256, bool")] {
        let source = pending_lexical_source(
            &format!("core::assert(Helper<{selected}>::check())"),
            &format!(
                r#"
struct Helper<T, U> {{}}
impl<T: generated::Gate> Helper<{competing}> {{
    const fn check() -> bool {{ false }}
}}
impl Helper<{selected}> {{
    const fn check() -> bool {{ true }}
}}
static_assert(generated::VALUE == 7)
"#,
            ),
            "pub trait Gate {}\npub const VALUE: u256 = 7",
        );
        check_reflection_request(&source, None);
    }
}

#[test]
fn pending_inherent_const_precedes_trait_fallback() {
    let items = r#"
pub struct Target {}
trait Fallback { const VALUE: u256 }
impl Fallback for Target { const VALUE: u256 = 1 }
impl generated::Alias { const VALUE: u256 = 2 }
"#;
    let settled = format!(
        "pub mod generated {{ pub type Alias = super::Target }}\n{items}\nstatic_assert(Target::VALUE == 2)"
    );
    check_reflection_request(&settled, None);
    let read_fallback = |items| {
        pending_lexical_source(
            "core::assert(Target::VALUE == 1)",
            items,
            "pub type Alias = Target",
        )
    };
    assert_generation_waits(read_fallback(items));
    let unrelated = items.replace("Alias { const VALUE", "Alias { const OTHER");
    check_reflection_request(&read_fallback(&unrelated), None);

    let known = format!("{items}\nimpl Target {{ const VALUE: u256 = 3 }}\npub struct Other {{}}");
    check_reflection_request(
        &pending_lexical_source(
            "core::assert(Target::VALUE == 3)",
            &known,
            "pub type Alias = Other",
        ),
        None,
    );
}

#[test]
fn pending_inherent_const_checks_the_known_receiver_arguments() {
    let source = |second| {
        let items = format!(
            r#"
pub struct Target<A, B> {{ pub x: A, pub y: B }}
trait Fallback {{ const VALUE: u256 }}
impl Fallback for Target<u8, bool> {{ const VALUE: u256 = 1 }}
impl Target<generated::Alias, {second}> {{ const VALUE: u256 = 2 }}
"#
        );
        pending_lexical_source(
            "core::assert(Target<u8, bool>::VALUE == 1)",
            &items,
            "pub type Alias = u8",
        )
    };
    check_reflection_request(&source("u8"), None);
    assert_generation_waits(source("bool"));
}

#[test]
fn an_import_can_change_the_meaning_of_a_primitive_name() {
    let consumer = r#"
mod consumer {
    use super::generated::*
    pub const YES: u256 = true
}
"#;
    let settled = format!(
        "pub mod generated {{ pub type u256 = bool }}\n{consumer}\nstatic_assert(consumer::YES)"
    );
    check_reflection_request(&settled, None);
    let source = pending_lexical_source("let _ = consumer::YES", consumer, "pub type u256 = bool");
    assert_generation_waits(source);
}

#[test]
fn generation_waits_for_glob_value_despite_local_type() {
    assert_generation_waits(pending_lexical_source(
        "use generated::*\nlet _ = VALUE",
        "struct VALUE { x: u256 }",
        "pub const VALUE: u256 = 7",
    ));
}

#[test]
fn local_definition_precedes_a_pending_named_import() {
    let errors = pending_lexical_errors(
        "core::assert(VALUE == 1)",
        "const VALUE: u256 = 1\nuse generated::VALUE",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn pending_inner_import_precedes_an_outer_local() {
    for import in ["VALUE", "*"] {
        let body = format!("let VALUE: u256 = 1\nlet _ = {{ use generated::{import}\nVALUE }}");
        let errors = pending_lexical_errors(&body, "");
        assert!(errors.contains("19-0000"), "{import}: {errors}");
    }
}

#[test]
fn unrelated_missing_bound_is_not_pending() {
    let source = pending_lexical_source(
        "let _ = helper<u256>()",
        "const fn helper<T: MissingGate>() -> bool { true }",
        "pub const VALUE: u256 = 7",
    );
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///pending_missing_bound.fe").unwrap(),
        Some(source.clone()),
    );
    let generation = file_gen_diags(&db, file);
    let diagnostics = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&diagnostics);
    assert!(
        !generation
            .iter()
            .chain(diagnostics.iter())
            .any(|diag| diag.error_code.to_string() == "19-0000"),
        "missing bound classified as pending:\n{formatted}\n{}",
        db.format_complete_diagnostics(&generation)
    );
    let span = diagnostics
        .iter()
        .find(|diag| diag.error_code.to_string() == "2-0002")
        .and_then(CompleteDiagnostic::primary_span)
        .unwrap_or_else(|| panic!("missing bound was not diagnosed:\n{formatted}"));
    let start = source.find("MissingGate").expect("bound in source");
    assert_eq!(span.file, file);
    assert_eq!(
        std::ops::Range::<usize>::from(span.range),
        start..start + "MissingGate".len(),
        "{formatted}"
    );
}
