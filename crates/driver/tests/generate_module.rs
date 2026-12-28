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
    // 1. Glob `use a::*` alongside an independent `mod b with (GenB)` whose hook
    //    mentions `u256`, `Code`, `Item`, locals, and params must NOT false-positive.
    let benign_glob = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use a::*

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const FROM_A: u256 = 1 }
    }
}

pub struct GenB {}
impl Generate for GenB {
    fn generate() -> Code<Item> uses (Reflect) {
        let local_val: u256 = 42
        quote { pub const FROM_B: u256 = ${local_val} }
    }
}

pub mod a with (GenA)
pub mod b with (GenB)

static_assert(FROM_A == 1)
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

    // 3. Const generic param `N` in `fn helper<const N: usize>() -> usize { N }`
    // must NOT false-positive 19-0000 under `use a::*`.
    let const_generic_glob_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use a::*

pub struct GenA {}
impl Generate for GenA {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const OTHER: u256 = 1 }
    }
}
pub mod a with (GenA)

fn helper<const N: usize>() -> usize { N }

pub struct GenB {}
impl Generate for GenB {
    fn generate() -> Code<Item> uses (Reflect) {
        let _n: usize = helper<4>()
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
pub mod helpers {
    use super::generated::*
    pub const VALUE: u256 = 42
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
        let answer = VALUE
        let VALUE: u256 = 5
        quote { pub const RESULT: u256 = ${answer} }
    "#,
        "use generated::*",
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

fn pending_lexical_errors(body: &str, extra: &str) -> String {
    let source = format!(
        r#"
use core::meta::{{Generate, Code, Item}}
use core::reflect::Reflect
pub struct Factory {{}}
impl Generate for Factory {{
    fn generate() -> Code<Item> uses (Reflect) {{
        {body}
        quote {{ pub const VALUE: u256 = 7 }}
    }}
}}
pub mod generated with (Factory)
{extra}
"#
    );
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
    let errors = pending_lexical_errors(
        "let answer = VALUE\nlet VALUE: u256 = 5",
        "use generated::*",
    );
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
