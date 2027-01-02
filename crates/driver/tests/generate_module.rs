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
fn pending_dependency_test3_distinguishes_ground_and_pending_receivers() {
    let ground_receiver = r#"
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

fn has_a(_ value: a::GenB) {}
fn has_b(_ value: b::GenB) {}
"#;

    check_reflection_request(ground_receiver, None);

    let pending_receiver = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct Factory {}
impl Generate for generated::Alias {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub type Alias = ingot::Factory }
    }
}

pub mod generated with (Factory)
"#;
    assert_generation_waits(pending_receiver.to_owned());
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
        check_derive_failure_case(declaration, target, site, primary, "");
    }
}

#[test]
fn constructor_derive_failure_selects_original_declarations() {
    for (declaration, site, primary) in [
        ("pub struct Bad<A> { pub value: A }", "Type(subject)", "Bad"),
        (
            "pub struct Bad<A> { pub value: A }",
            "Field(field(subject, 0))",
            "pub value: A",
        ),
        (
            "pub enum Bad<A> { V((u8, A)), }",
            "Field(variant_field(variant(subject, 0), 0))",
            "(u8, A)",
        ),
    ] {
        check_derive_failure_case(declaration, "Bad", site, primary, " where Self: * -> *");
    }
}

fn check_derive_failure_case(
    declaration: &str,
    target: &str,
    site: &str,
    primary: &str,
    trait_bound_suffix: &str,
) {
    let call = format!("fail(DiagSite::{site}, [98, 97, 100])");
    let request = format!("impl Check for {target} with (Reject)");
    let source = format!(
        r#"
use core::derive::Derive
use core::meta::*
use core::reflect::*
{declaration}
pub trait Check{trait_bound_suffix} {{}}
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
fn quoted_item_attribute_diagnostics_use_authored_spans() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    std::fs::create_dir(root.join("src")).unwrap();
    std::fs::write(
        root.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let lib_source = r#"
use ingot::provider::Provider

pub mod generated with (Provider)

#[payable]
pub struct Handwritten {}
"#;
    let helper_source = r#"
use core::meta::{Code, Item}
use core::reflect::Reflect

pub const fn nested_item() -> Code<Item> uses (Reflect) {
    quote {
        #[payable]
        pub struct Amount {}
    }
}
"#;
    let provider_source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use ingot::helper::nested_item

pub struct Provider {}

impl Generate for Provider {
    fn generate() -> Code<Item> uses (Reflect) {
        let items: Code<Item> = nested_item()
        quote {
            #[unsafe(cold)]
            pub fn read() -> u256 { 7 }
            pub mod nested { ${..items} }
        }
    }
}
"#;
    std::fs::write(root.join("src/lib.fe"), lib_source).unwrap();
    std::fs::write(root.join("src/helper.fe"), helper_source).unwrap();
    std::fs::write(root.join("src/provider.fe"), provider_source).unwrap();
    let url = Url::from_directory_path(root).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &url));
    let file = |path: &str| db.workspace().get(&db, &url.join(path).unwrap()).unwrap();
    let lib = file("src/lib.fe");
    let helper = file("src/helper.fe");
    let provider = file("src/provider.fe");
    let diagnostics = db.run_on_top_mod(db.top_mod(lib)).finalize(&db);
    let expected = [
        (
            "invalid `#[cold]` attribute form on item",
            provider,
            provider_source,
            "#[unsafe(cold)]",
        ),
        (
            "unsupported `#[payable]` attribute on struct `Amount`",
            helper,
            helper_source,
            "#[payable]",
        ),
        (
            "unsupported `#[payable]` attribute on struct `Handwritten`",
            lib,
            lib_source,
            "#[payable]",
        ),
    ];
    assert_eq!(diagnostics.len(), expected.len(), "{diagnostics:#?}");
    for (message, file, source, attr) in expected {
        let diagnostic = diagnostics
            .iter()
            .find(|diagnostic| diagnostic.message == message)
            .unwrap_or_else(|| panic!("missing {message:?}: {diagnostics:#?}"));
        let span = diagnostic.primary_span().expect("located attribute");
        let start = source.find(attr).unwrap();
        assert_eq!(span.file, file, "{diagnostic:?}");
        assert_eq!(
            std::ops::Range::<usize>::from(span.range),
            start..start + attr.len(),
            "{diagnostic:?}"
        );
    }
}

#[test]
fn quoted_lowering_sibling_diagnostics_use_authored_spans() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    std::fs::create_dir(root.join("src")).unwrap();
    std::fs::write(
        root.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let lib_source = r#"
use ingot::provider::Provider

pub mod generated with (Provider)
"#;
    let provider_source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct Provider {}

impl Generate for Provider {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub struct HasMut { mut x: u256 }
            #[abi]
            pub struct GenAbi<T> { x: T }
            #[event]
            pub struct GenEvt<U> { x: U }
            #[error]
            pub struct GenErr<V> { x: V }
            #[event]
            #[error]
            #[abi]
            pub struct Conflict {}
            msg Calls {
                Ping {}
                #[selector(1)]
                Pong {}
            }
        }
    }
}
"#;
    std::fs::write(root.join("src/lib.fe"), lib_source).unwrap();
    std::fs::write(root.join("src/provider.fe"), provider_source).unwrap();
    let url = Url::from_directory_path(root).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &url));
    let file = |path: &str| db.workspace().get(&db, &url.join(path).unwrap()).unwrap();
    let lib = file("src/lib.fe");
    let provider = file("src/provider.fe");
    let diagnostics = db.run_on_top_mod(db.top_mod(lib)).finalize(&db);
    let expected = [
        (
            "unsupported `mut` modifier on struct field `x`",
            "mut x",
            "mut",
        ),
        ("`#[abi]` structs must be non-generic", "<T>", "<T>"),
        ("`#[event]` structs must be non-generic", "<U>", "<U>"),
        ("`#[error]` structs must be non-generic", "<V>", "<V>"),
        (
            "`#[error]` cannot be combined with `#[event]`",
            "#[error]\n            #[abi]",
            "#[error]",
        ),
        (
            "`#[abi]` cannot be combined with `#[event]` or `#[error]`",
            "#[abi]\n            pub struct Conflict",
            "#[abi]",
        ),
        ("missing selector for msg variant `Ping`", "Ping", "Ping"),
        (
            "invalid selector attribute form for msg variant `Pong`",
            "#[selector(1)]",
            "#[selector(1)]",
        ),
    ];
    assert_eq!(diagnostics.len(), expected.len(), "{diagnostics:#?}");
    for (message, needle, slice) in expected {
        let diagnostic = diagnostics
            .iter()
            .find(|diag| diag.message == message)
            .unwrap_or_else(|| panic!("missing {message:?}: {diagnostics:#?}"));
        let span = diagnostic.primary_span().expect("located diagnostic");
        let start = provider_source.find(needle).unwrap() + needle.find(slice).unwrap();
        assert_eq!(span.file, provider, "{diagnostic:?}");
        assert_eq!(
            std::ops::Range::<usize>::from(span.range),
            start..start + slice.len(),
            "{diagnostic:?}"
        );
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
fn derive_dispatches_on_constructor_and_applied_type() {
    let src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub struct Pair<A> { pub left: A, pub right: A }
pub trait Width where Self: * -> * { const WIDTH: usize }
pub trait Tag { const TAG: usize }
pub struct Provider {}

impl Derive<trait Width> for Provider {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { const WIDTH: usize = 2 }
    }
}
impl Derive<trait Tag> for Provider {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { const TAG: usize = 7 }
    }
}

impl Width for Pair with (Provider)
impl Tag for Pair<u8> with (Provider)
static_assert(Pair::WIDTH == 2)
static_assert(<Pair<u8> as Tag>::TAG == 7)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///derive_kinds.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(src.to_string()));
    let generated = file_gen_diags(&db, file);
    assert!(
        generated.is_empty(),
        "{}",
        db.format_complete_diagnostics(&generated)
    );
    let diagnostics = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !diagnostics.has_errors(&db),
        "{}",
        diagnostics.format_diags(&db)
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
fn quoted_const_argument_distinguishes_capture_from_destination() {
    let errors = check_generated(
        r#"
        let captured = quote type { Slot<x> }
        let name = ident_of([120])
        let local = quote type { Slot<${name}> }
        quote {
            pub fn keep<const x: u256>(_ value: own Slot<x>) -> ${local} { value }
            pub type Captured = ${captured}
        }
    "#,
        r#"
pub struct Slot<const N: u256> {}
pub fn check_method(_ value: own Slot<7>) -> Slot<7> { generated::keep<7>(value) }
pub fn check_alias(_ value: own generated::Captured) -> Slot<99> { value }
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

fn generated_source(body: &str, extra: &str, output: &str) -> String {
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
    let source = generated_source(body, extra, "pub const VALUE: u256 = 7");
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///pending_lexical.fe").unwrap(),
        Some(source),
    );
    db.format_complete_diagnostics(&file_gen_diags(&db, file))
}

#[test]
fn generated_lookup_distinguishes_proof_from_choice() {
    let bound = |receiver: &str| {
        let items = format!(
            r#"
pub struct Target {{}}
pub struct Spare {{}}
pub trait Ready {{}}
impl Ready for {receiver} {{}}
impl generated::Marker for Target {{}}
const fn selected<T: Ready>() -> bool {{ true }}
"#
        );
        generated_source(
            "core::assert(selected<Target>())",
            &items,
            "pub trait Marker {}",
        )
    };
    let constant = |read: &str| {
        let items = r#"
pub struct Target {}
pub trait Chosen { const VALUE: usize }
impl Chosen for generated::Alias { const VALUE: usize = 2 }
pub mod left {
    pub trait Old { const VALUE: usize }
    impl Old for super::Target { const VALUE: usize = 1 }
}
static_assert(Target::VALUE == 2)
"#;
        generated_source(read, items, "pub type Alias = ingot::Target")
    };

    // Only change the receiver of an authored impl, or qualification of a
    // read. Each edit and restoration must agree with a fresh compilation.
    let proved = bound("Target");
    let missing = bound("Spare");
    let unqualified = constant("core::assert(Target::VALUE == 1)");
    let qualified = constant("core::assert(<Target as left::Old>::VALUE == 1)");
    check_lookup_edits(&[
        (&proved, false),
        (&missing, true),
        (&proved, false),
        (&unqualified, true),
        (&qualified, false),
        (&unqualified, true),
    ]);
}

fn check_lookup_edits(edits: &[(&str, bool)]) {
    let url = Url::parse("file:///lookup.fe").unwrap();
    let mut db = DriverDataBase::default();
    for &(source, waits) in edits {
        let file = db
            .workspace()
            .update(&mut db, url.clone(), source.to_owned());
        let diags = file_gen_diags(&db, file);
        let rendered = db.format_complete_diagnostics(&diags);

        let mut fresh = DriverDataBase::default();
        let clean_file = fresh
            .workspace()
            .touch(&mut fresh, url.clone(), Some(source.to_owned()));
        let clean = file_gen_diags(&fresh, clean_file);
        assert_eq!(
            rendered,
            fresh.format_complete_diagnostics(&clean),
            "{source}"
        );

        if waits {
            assert!(
                matches!(diags.as_slice(), [d] if d.error_code.to_string() == "19-0000"),
                "{source}\n{rendered}"
            );
        } else {
            assert!(diags.is_empty(), "{source}\n{rendered}");
            let hir = db.run_on_top_mod(db.top_mod(file));
            assert!(!hir.has_errors(&db), "{source}\n{}", hir.format_diags(&db));
        }
    }
}

#[test]
fn a_fixed_goal_can_depend_on_inference_in_a_prerequisite() {
    let items = r#"
pub struct Target {}
pub trait Codec<W> { const TAG: usize }
pub trait Dispatch { const TAG: usize }
impl<T, W> Dispatch for T where T: Codec<W> {
    const TAG: usize = <T as Codec<W>>::TAG
}
impl Codec<u8> for Target { const TAG: usize = 1 }
impl Codec<generated::Wire> for Target { const TAG: usize = 2 }
"#;
    let source = |read| generated_source(read, items, "pub type Wire = u16");
    // The Dispatch header supplies no W. A second Codec with a different W
    // would be coherent even though Target and Dispatch are fixed.
    assert_generation_waits(source("core::assert(<Target as Dispatch>::TAG == 1)"));
    check_reflection_request(
        &source("core::assert(<Target as Codec<u8>>::TAG == 1)"),
        None,
    );
}

#[test]
fn a_derived_codec_stays_pending_through_an_open_dispatch_argument() {
    let source = |read| {
        format!(
            r#"
use core::derive::Derive
use core::meta::{{Code, Item, empty}}
use core::reflect::Reflect

pub struct Target {{}}
pub trait Codec<W> {{ const TAG: usize = 2 }}
pub trait Dispatch {{ const TAG: usize }}
impl<T, W> Dispatch for T where T: Codec<W> {{
    const TAG: usize = <T as Codec<W>>::TAG
}}
impl Codec<u8> for Target {{ const TAG: usize = 1 }}
pub struct D {{}}
impl<W> Derive<trait Codec<W>> for D {{
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        empty<Item>()
    }}
}}
impl Codec<u16> for Target with (D)
pub struct Make {{}}
pub trait Check {{}}
impl Derive<trait Check> for Make {{
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        {read}
        empty<Item>()
    }}
}}
impl Check for Target with (Make)
"#
        )
    };

    assert_generation_waits(source("core::assert(<Target as Dispatch>::TAG == 1)"));
    check_reflection_request(
        &source("core::assert(<Target as Codec<u8>>::TAG == 1)"),
        None,
    );
}

#[test]
fn never_is_not_a_fixed_trait_argument() {
    let items = r#"
pub type Nvr = !
pub struct Target {}
pub struct Wrap<T> {}
pub trait Pick<A> {
    type Out
    const TAG: usize
}
impl Pick<Wrap<u8>> for Target {
    type Out = bool
    const TAG: usize = 1
}
"#;
    let authored = format!(
        "{items}\nimpl generated::Marker<Wrap<bool>> for Target {{ type Out = u8\n    const TAG: usize = 2 }}"
    );
    let fresh = r#"
pub struct Fresh {}
impl ingot::Pick<ingot::Wrap<Fresh>> for ingot::Target {
    type Out = u8
    const TAG: usize = 2
}
"#;
    for read in [
        "core::assert(<Target as Pick<Wrap<Nvr>>>::TAG == 1)",
        "let x: <Target as Pick<Wrap<Nvr>>>::Out = true\n        core::assert(x)",
    ] {
        // Both u8 and a different argument can match !, even when only
        // the generated module supplies the second implementation.
        for (input, output) in [
            (authored.as_str(), "pub use ingot::Pick as Marker"),
            (items, fresh),
        ] {
            assert_generation_waits(generated_source(read, input, output));
            check_reflection_request(
                &generated_source(&read.replace("Nvr", "u8"), input, output),
                None,
            );
        }
        // An implementation written for ! itself overlaps every rival.
        let literal = items.replace("Pick<Wrap<u8>>", "Pick<Wrap<Nvr>>");
        check_reflection_request(
            &generated_source(read, &literal, "pub struct Fresh {}"),
            None,
        );
    }

    // Independent positions may take different types. A repeated
    // parameter supplies no evidence about such a pair.
    let pair = |header: &str| {
        let items = format!(
            "pub type Nvr = !\npub struct Target {{}}\npub trait Pick<A> {{ const TAG: usize }}\n{header} for Target {{ const TAG: usize = 1 }}"
        );
        generated_source(
            "core::assert(<Target as Pick<(Nvr, Nvr)>>::TAG == 1)",
            &items,
            "pub struct Fresh {}",
        )
    };
    check_reflection_request(&pair("impl<T, U> Pick<(T, U)>"), None);
    assert_generation_waits(pair("impl<T> Pick<(T, T)>"));
}

#[test]
fn a_missing_prerequisite_excludes_an_impl_in_either_order() {
    for leaf in ["Leaf", "generated::Marker"] {
        for bounds in [format!("Missing + {leaf}"), format!("{leaf} + Missing")] {
            let items = format!(
                r#"
pub struct Cell<T> {{}}
pub trait Gate {{ type Out }}
pub trait Leaf {{}}
pub trait Missing {{ fn required() }}
impl<T: {bounds}> Gate for Cell<T> {{ type Out = usize }}
impl generated::Marker for u8 {{}}
const fn chosen<T: Gate>() -> bool {{ true }}
"#
            );
            // The empty impl could supply Leaf, but not Missing. Check both
            // trait selection and normalization of an associated type.
            for read in [
                "core::assert(chosen<Cell<u8>>())",
                "let a: <Cell<u8> as Gate>::Out = 1\n        core::assert(a == 1)",
            ] {
                let source = |extra: &str| {
                    generated_source(
                        read,
                        &format!("{items}\n{extra}"),
                        "pub use ingot::Leaf as Marker",
                    )
                };
                let mut db = DriverDataBase::default();
                let input = source("");
                let file = db.workspace().touch(
                    &mut db,
                    Url::parse("file:///premises.fe").unwrap(),
                    Some(input.clone()),
                );
                let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
                diags.extend(file_gen_diags(&db, file));
                assert!(
                    diags.iter().any(|d| d.error_code.to_string() == "6-0003")
                        && diags.iter().all(|d| d.error_code.to_string() != "19-0000"),
                    "{input}\n{}",
                    db.format_complete_diagnostics(&diags)
                );
                assert_generation_waits(source("impl Missing for u8 { fn required() {} }"));
            }
        }
    }
}

#[test]
fn false_prerequisite_does_not_hide_the_only_applicable_method() {
    let source = r#"
use core::meta::{Generate, Code, Item}
use core::reflect::Reflect

pub struct Cell<T> {}
pub trait Leaf {}
pub trait Missing { fn absent(self) }
impl<T: Missing> generated::Marker for Cell<T> {}
pub trait Winner {
    const fn check(self) -> bool { false }
}
impl<T: Leaf> Winner for Cell<T> {}
pub mod fallback {
    pub trait Earlier {
        const fn check(self) -> bool { true }
    }
    impl Earlier for ingot::Cell<ingot::Cell<u8>> {}
}

pub struct Factory {}
impl Generate for Factory {
    fn generate() -> Code<Item> uses (Reflect) {
        core::assert(Cell<Cell<u8>> {}.check())
        quote { pub use ingot::Leaf as Marker }
    }
}
pub mod generated with (Factory)
"#;

    check_reflection_request(source, None);
    assert_generation_waits(source.replace(
        "pub trait Missing { fn absent(self) }",
        "impl Missing for u8 { fn absent(self) {} }\npub trait Missing { fn absent(self) }",
    ));
}

#[test]
fn refuted_derived_bound_does_not_delay_an_indirect_method_probe() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, empty}
use core::reflect::Reflect

pub struct Wrap<T> {}
pub trait Enabled { fn enable(self) }
pub trait Ready { const fn ready(self) -> bool { true } }
impl Ready for Wrap<bool> {}
pub trait Other {}
pub trait Choice { const fn ready(self) -> bool { false } }
impl<T: Other> Choice for T {}
pub struct Provider {}
impl Derive<trait Other> for Provider {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        core::assert(Wrap<bool> {}.ready())
        empty<Item>()
    }
}
impl<T: Enabled> Other for Wrap<T> with (Provider)
"#;

    check_reflection_request(source, None);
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
        let source = generated_source(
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
fn inferred_method_receiver_waits_for_pending_trait_impl() {
    let source = r#"
use core::meta::{Generate, Code, Item}
use core::reflect::Reflect
pub struct Factory {}
impl Generate for Factory {
    fn generate() -> Code<Item> uses (Reflect) {
        core::assert(!Box::ready(Box<bool> {}))
        quote { pub use ingot::Values as Alias }
    }
}
pub mod generated with (Factory)
pub struct Box<T> {}
pub trait Values { const fn ready(_ arg: Self) -> bool { true } }
impl generated::Alias for Box<bool> {}
pub mod hidden {
    pub trait Earlier { const fn ready(_ arg: Self) -> bool { false } }
    impl Earlier for ingot::Box<bool> {}
}
static_assert(Box::ready(Box<bool> {}))
"#;
    assert_generation_waits(source.to_string());

    let settled = source
        .replace("!Box::ready", "Box::ready")
        .replace("impl generated::Alias", "impl Values");
    check_reflection_request(&settled, None);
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

#[test]
fn pending_method_probe_freshens_impl_kind_parameters() {
    let body = "S {}.pick<u8>(Wrap<u8> { x: 1 })";
    let items = r#"
pub struct S {}
pub struct Wrap<A> { pub x: A }
pub trait T<kind K, F: K -> *> {
    fn pick<X: (K)>(self, _ x: F<X>)
}
impl<kind L, G: L -> *> generated::Alias<G> for S {
    fn pick<X: (L)>(self, _ x: G<X>) {}
}
"#;
    let alias = "pub use ingot::T as Alias";
    let settled = items.replace("generated::Alias<G>", "T<G>");
    check_reflection_request(&generated_source(body, &settled, alias), None);
    assert_generation_waits(generated_source(body, items, alias));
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
fn generation_waits_for_unavailable_body_in_either_operand() {
    let items = r#"
use core::reflect::field_type
struct Known { value: u256 }
impl core::ops::Drop for Known { fn drop(own self) {} }
fn release() -> usize {
    let _single = Known { value: 1 }
    1
}
extern {
    fn forbidden() -> usize
}
fn bad_extern() -> usize {
    unsafe { forbidden() }
}
const fn unavailable() -> usize { generated::N }
fn width(_ first: bool) -> usize {
    if first { 1 } else { ADDITION }
}
pub struct Container { pub data: [u8; width(true)] }
"#;
    let read = "let _ = field_type(Container, 0)";
    let output = "pub const N: usize = 1";
    for addition in [
        "unavailable() + release()",
        "release() + unavailable()",
        "unavailable() + bad_extern()",
        "bad_extern() + unavailable()",
    ] {
        let pending = items.replace("ADDITION", addition);
        let settled = pending.replace("generated::N", "1");
        check_reflection_request(&generated_source(read, &settled, output), None);
        assert_generation_waits(generated_source(read, &pending, output));
    }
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
    let source = |vis| generated_source(body, &items.replace("VIS", vis), "pub struct Ready {}");
    check_reflection_request(&source(""), None);
    assert_generation_waits(source("pub"));
}

#[test]
fn a_closed_member_lookup_compares_the_whole_trait_application() {
    let items = r#"
pub struct Wrap<T> { pub x: T }
pub trait Read<A> {
    const fn read(self) -> usize
    const VALUE: usize
    type Item
}
impl Read<u8> for Wrap<u8> {
    const fn read(self) -> usize { 1 }
    const VALUE: usize = 1
    type Item = bool
}
impl<T> generated::Other<T> for Wrap<T> {
    const fn read(self) -> usize { 2 }
    const VALUE: usize = 2
    type Item = u8
}
"#;
    let hidden = "pub trait Other<A> { const fn read(self) -> usize\n    const VALUE: usize\n    type Item }";
    let written = items.replace(
        "impl<T> generated::Other<T> for Wrap<T>",
        "impl generated::Other<u8> for Wrap<u8>",
    );
    for read in [
        "core::assert(Wrap<u8> { x: 1 }.read() == 1)",
        "core::assert(Wrap<u8>::VALUE == 1)",
        "let x: Wrap<u8>::Item = true\n        core::assert(x)",
    ] {
        // Matching the receiver fixes T to u8. A second Read<u8> would
        // overlap, while Read<u16> could introduce another choice.
        for header in [items, &written] {
            check_reflection_request(&generated_source(read, header, hidden), None);
        }
        assert_generation_waits(generated_source(
            read,
            &items.replace("Other<T>", "Other<u16>"),
            "pub use ingot::Read as Other",
        ));
    }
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
        let source = |items: &str| generated_source(body, &format!("{known}\n{items}"), other);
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
        assert_generation_waits(generated_source(
            body,
            &format!("{known}\n{other}"),
            "pub use ingot::Other",
        ));
        // The implementations can both be known before an import makes
        // the second trait visible.
        let settled = known.replace("generated::Other", "ready::Other");
        let items = format!("pub mod ready {{ {other} }}\n{settled}");
        check_reflection_request(&generated_source(body, &items, other), None);
        assert_generation_waits(generated_source(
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
        check_reflection_request(&generated_source(before, providers, unrelated), None);
        assert_generation_waits(generated_source(before, &pending, output));
        check_reflection_request(&generated_source(after, &settled, unrelated), None);
        // With Prior imported, Fresh would tie rather than replace it.
        assert_generation_waits(generated_source(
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
            assert_generation_waits(generated_source(body, &pending, output));
        }
        for import in [
            "pub mod sibling { use ingot::generated::Alias }",
            "pub mod fixed { pub struct Alias {} }\nuse fixed::Alias",
        ] {
            check_reflection_request(
                &generated_source(body, &format!("{items}\n{import}"), harmless),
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
        assert_generation_waits(generated_source(body, &open, output));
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
        check_reflection_request(&generated_source(&read, &items, fresh), None);
    }
    let pending = format!(
        "{known}\npub trait Other {{ type Item }}\nimpl generated::Other for Target {{ type Item = u8 }}"
    );
    let output = "pub use ingot::Other";
    assert_generation_waits(generated_source(body, &pending, output));
    let disjoint = format!(
        "pub struct Different {{}}\n{}",
        pending.replace(
            "generated::Other for Target",
            "generated::Other for Different"
        )
    );
    check_reflection_request(&generated_source(body, &disjoint, output), None);
}

const CALLABLE_READY: &str = r#"
pub struct Target {}
pub struct Pick {}
impl core::functional::Fn<()> for Pick {
    uses E = ()
    type Out = bool
    fn call(self) -> bool { true }
}
impl Target { pub const fn ready() -> bool { false } }
"#;

#[test]
fn pending_default_constant_can_precede_a_method_call() {
    let items = format!("{CALLABLE_READY}\npub trait Values {{ const ready: Pick = Pick {{}} }}");
    let output = "pub use ingot::Values as Alias";
    let positive = "core::assert(Target::ready())";
    let negative = "core::assert(!Target::ready())";
    let after = "static_assert(Target::ready())";
    let pending = format!("{items}\nimpl generated::Alias for Target {{}}\n{after}");
    assert_generation_waits(generated_source(negative, &pending, output));

    let settled = format!("{items}\nimpl Values for Target {{}}\n{after}");
    check_reflection_request(&generated_source(positive, &settled, output), None);
    let disjoint = format!(
        "{items}\npub struct Other {{}}\nimpl generated::Alias for Other {{}}\nstatic_assert(!Target::ready())"
    );
    check_reflection_request(&generated_source(negative, &disjoint, output), None);
}

#[test]
fn a_generated_trait_and_impl_can_precede_a_method_call() {
    let output = r#"
pub trait Values { const ready: ingot::Pick = ingot::Pick {} }
impl Values for ingot::Target {}
"#;
    let read = "core::assert(!Target::ready())";
    let after = format!("{CALLABLE_READY}\nstatic_assert(Target::ready())");
    // Without the earlier read the generated constant wins. Without
    // checking the fallback the two opposite assertions would both pass.
    check_reflection_request(&generated_source("", &after, output), None);
    assert_generation_waits(generated_source(read, &after, output));

    // The helper stays unchanged across edits to the generated receiver.
    // Both callable values return false, so observing just the result
    // would miss the change in which declaration is selected.
    let items = format!(
        "{}\npub struct Other {{}}\nconst fn helper() -> bool {{ Target::ready() }}",
        CALLABLE_READY.replace("{ true }", "{ false }"),
    );
    let via_helper = |output: &str| generated_source("core::assert(!helper())", &items, output);
    let disjoint = via_helper(&output.replace("ingot::Target", "ingot::Other"));
    let competing = via_helper(output);
    check_lookup_edits(&[(&disjoint, false), (&competing, true), (&disjoint, false)]);

    // A separate request can observe the fallback in any derive hook.
    let derive = r#"
use core::derive::Derive
use core::meta::empty
pub trait Check {}
pub struct Make {}
impl Derive<trait Check> for Make {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        core::assert(!Target::ready())
        empty<Item>()
    }
}
impl Check for Target with (Make)
"#;
    assert_generation_waits(generated_source("", &format!("{after}\n{derive}"), output));
}

#[test]
fn associated_type_lookup_waits_for_an_inherited_default() {
    let body = "let x: Target::Item = true\ncore::assert(x)";
    let target = "pub struct Target {}";
    let values = "pub trait Values { type Item = bool }";
    let reexport = "pub use ingot::Values as Alias";
    let settled = format!("{target}\n{values}\nimpl Values for Target {{}}");
    check_reflection_request(&generated_source(body, &settled, reexport), None);

    let pending = "impl generated::Alias for Target {}";
    assert_generation_waits(generated_source(
        body,
        &format!("{target}\n{values}\n{pending}"),
        reexport,
    ));
    assert_generation_waits(generated_source(
        body,
        &format!("{target}\n{pending}"),
        "pub trait Alias { type Item = bool }",
    ));

    let disjoint =
        format!("{settled}\npub struct Other {{}}\nimpl generated::Alias for Other {{}}");
    check_reflection_request(&generated_source(body, &disjoint, reexport), None);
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
        check_reflection_request(&generated_source(&body, &settled, output), None);
        assert_generation_waits(generated_source(&body, items, output));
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
            check_reflection_request(&generated_source(&body, declarations, output), None);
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
        generated_source(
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
        generated_source(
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
fn a_ground_proof_survives_a_pending_trait_path_but_overlap_is_still_an_error() {
    let items = r#"
pub struct Target {}
pub trait Ready { fn ready(self) -> bool { true } }
impl Ready for Target {}
const fn selected<T: Ready>() -> bool { true }
impl generated::Marker for Target {}
"#;
    let source = |output: &str| generated_source("core::assert(selected<Target>())", items, output);

    check_reflection_request(&source("pub trait Marker {}"), None);

    let conflicting = source("pub use ingot::Ready as Marker");
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///conflicting_generated_trait.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(conflicting));
    let gen_diags = file_gen_diags(&db, file);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        gen_diags.is_empty(),
        "conflict is reported after expansion:\n{formatted}"
    );
    let hir = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&hir);
    assert!(
        formatted.contains("5-0001"),
        "expected ordinary duplicate impl diagnostic 5-0001, got:\n{formatted}"
    );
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
        check_reflection_request(&generated_source(&body, &settled, &output), None);
        assert_generation_waits(generated_source(&body, &items, &output));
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
        &generated_source(
            "core::assert((Target {}) + true)",
            items,
            "pub use core::ops::Add as Selected",
        ),
        None,
    );
}

#[test]
fn established_bound_survives_pending_method_binders() {
    let source = |binder: &str, include_ready: bool| {
        let ready_impl = if include_ready {
            "impl Ready<Wrap> for Target { fn ready<X: * -> *>(self) -> bool { true } }"
        } else {
            ""
        };
        let items = format!(
            r#"
pub struct Wrap<T> {{}}
pub struct Target {{}}
pub trait Ready<kind K, F: (K)> {{ fn ready<X: (K)>(self) -> bool }}
{ready_impl}
const fn selected<T: Ready<Wrap>>() -> bool {{ true }}
impl generated::Marker<Wrap> for Target {{ fn ready<{binder}>(self) -> bool {{ true }} }}
"#
        );
        let output = format!("pub trait Marker<F: * -> *> {{ fn ready<{binder}>(self) -> bool }}");
        generated_source("core::assert(selected<Target>())", &items, &output)
    };

    check_reflection_request(&source("Y", true), None);
    check_reflection_request(&source("Y: * -> *", true), None);
    assert_generation_waits(source("Y: * -> *", false));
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
        let source = |read: &str, items: &str| generated_source(read, items, output);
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
            let source = generated_source(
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
        generated_source(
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
        generated_source("core::assert(selected())", helper, item),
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
        generated_source(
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
        let source = generated_source(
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
        generated_source(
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
        &generated_source(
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
        generated_source(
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
    let source = generated_source("let _ = consumer::YES", consumer, "pub type u256 = bool");
    assert_generation_waits(source);
}

#[test]
fn generation_waits_for_glob_value_despite_local_type() {
    assert_generation_waits(generated_source(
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
    let source = generated_source(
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

#[test]
fn assumption_only_derive_provider_reports_diagnostic_at_with_clause_and_bound() {
    for (name, source, bound_text) in [
        (
            "param_bound",
            r#"
use core::derive::Derive

pub trait Mark {}
pub struct Wrapper<P> { pub inner: P }
impl<P: Derive<trait Mark>> Mark for Wrapper<P> with (P)
"#,
            "Derive<trait Mark>",
        ),
        (
            "where_bound",
            r#"
use core::derive::Derive

pub trait Mark {}
pub struct Wrapper<P> { pub inner: P }
impl<P> Mark for Wrapper<P> with (P) where P: Derive<trait Mark>
"#,
            "Derive<trait Mark>",
        ),
        (
            "multi_derive_bounds",
            r#"
use core::derive::Derive

pub trait Other {}
pub trait Mark {}
pub struct Wrapper<P> { pub inner: P }
impl<P: Derive<trait Other> + Derive<trait Mark>> Mark for Wrapper<P> with (P)
"#,
            "Derive<trait Mark>",
        ),
        (
            "multi_derive_bounds_normalized",
            r#"
use core::derive::Derive

pub trait ParamMark<A> {}
pub trait Id { type Out }
pub struct Key {}
impl Id for Key { type Out = u8 }
pub struct Wrapper<P> { pub inner: P }
impl<P: Derive<trait ParamMark<u16>> + Derive<trait ParamMark<u8>>> ParamMark<Key::Out> for Wrapper<P> with (P)
"#,
            "Derive<trait ParamMark<u8>>",
        ),
    ] {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(
            &mut db,
            Url::parse(&format!("file:///assumption_only_{name}.fe")).unwrap(),
            Some(source.to_string()),
        );
        let generation = file_gen_diags(&db, file);
        let formatted = db.format_complete_diagnostics(&generation);
        let diag = generation
            .iter()
            .find(|diag| diag.message.contains("generation needs an implementation"))
            .unwrap_or_else(|| panic!("{name}: missing executable provider error:\n{formatted}"));
        let primary = diag
            .primary_span()
            .unwrap_or_else(|| panic!("{name}: missing primary span:\n{formatted}"));
        let with_start = source.find("with (P)").expect("with (P) clause in source");
        assert_eq!(primary.file, file, "{name}: {formatted}");
        assert_eq!(
            std::ops::Range::<usize>::from(primary.range),
            with_start..with_start + "with (P)".len(),
            "{name}: primary span should point at with (P):\n{formatted}"
        );
        let secondary = diag
            .sub_diagnostics
            .iter()
            .find(|sub| sub.style == common::diagnostics::LabelStyle::Secondary)
            .and_then(|sub| sub.span.as_ref())
            .unwrap_or_else(|| panic!("{name}: missing secondary bound label:\n{formatted}"));
        let bound_start = source.find(bound_text).expect("bound in source");
        assert_eq!(secondary.file, file, "{name}: {formatted}");
        assert_eq!(
            std::ops::Range::<usize>::from(secondary.range),
            bound_start..bound_start + bound_text.len(),
            "{name}: secondary label should point at bound:\n{formatted}"
        );
    }
}

#[test]
fn concrete_derive_provider_with_redundant_assumption_and_header_prerequisite_passes() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Helper {}
pub trait Mark {
    fn tag() -> usize
}
pub struct RealProv {}
impl Derive<trait Mark> for RealProv {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn tag() -> usize { 1 }
        }
    }
}

pub struct S<T> { pub x: T }
impl<T> Mark for S<T> with (RealProv) where RealProv: Derive<trait Mark>

pub struct ParamProv<T> {}
impl<T: Helper> Derive<trait Mark> for ParamProv<T> {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn tag() -> usize { 2 }
        }
    }
}

pub struct Boxed<T> { pub x: T }
impl<T: Helper> Mark for Boxed<T> with (ParamProv<T>)

pub struct Good {}
impl Helper for Good {}
static_assert(S<u8>::tag() == 1)
static_assert(Boxed<Good>::tag() == 2)
"#;
    check_reflection_request(source, None);
}

#[test]
fn unresolved_generated_alias_derive_provider_stays_pending() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}

pub trait Mark {}
pub struct RealProv {}
impl Derive<trait Mark> for RealProv {}

pub struct MakeAlias {}
impl Generate for MakeAlias {
    fn generate() -> Code<Item> uses (core::reflect::Reflect) {
        quote { pub type Chosen = RealProv }
    }
}

pub mod generated with (MakeAlias)
pub struct Subject {}
impl Mark for Subject with (generated::Chosen)
"#;
    let message = assert_generation_waits(source.to_string());
    assert!(
        message.contains("pending") || message.contains("generated"),
        "expected pending diagnostic for generated alias provider:\n{message}"
    );
}

#[test]
fn ambiguous_derive_providers_report_ambiguity_diagnostic() {
    let source = r#"
use core::derive::Derive

pub trait Mark {}
pub struct Prov {}
impl Derive<trait Mark> for Prov {}
impl Derive<trait Mark> for Prov {}

pub struct Subject {}
impl Mark for Subject with (Prov)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///ambiguous_provider.fe").unwrap(),
        Some(source.to_string()),
    );
    let generation = file_gen_diags(&db, file);
    let formatted = db.format_complete_diagnostics(&generation);
    assert!(
        generation.iter().any(|diag| diag
            .message
            .contains("ambiguous `Derive<trait Mark>` provider")),
        "expected ambiguity diagnostic:\n{formatted}"
    );
}
#[test]
fn projected_derive_provider_normalizes_and_runs() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait TagVal {
    const VAL: usize
}
pub trait HasRepr {
    type Repr: TagVal
}
pub trait Mark {
    fn tag() -> usize
}
pub struct Make<R: TagVal> {}
impl<R: TagVal> Derive<trait Mark> for Make<R> {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn tag() -> usize { R::VAL }
        }
    }
}
pub struct TagA {}
impl TagVal for TagA {
    const VAL: usize = 7
}
pub struct TagB {}
impl TagVal for TagB {
    const VAL: usize = 11
}
pub struct HolderA {}
impl HasRepr for HolderA {
    type Repr = TagA
}
pub struct HolderB {}
impl HasRepr for HolderB {
    type Repr = TagB
}
pub struct Subject<T> { pub x: T }
impl<T: HasRepr> Mark for Subject<T> with (Make<T::Repr>)

static_assert(Subject<HolderA>::tag() == 7)
static_assert(Subject<HolderB>::tag() == 11)
"#;
    check_reflection_request(source, None);
}

#[test]
fn typed_code_depth_exhaustion_labels_innermost_producing_quotation() {
    let source = r#"
use core::meta::{Code, Expr, Generate, Item}

pub struct Deep {}
impl Generate for Deep {
    fn generate() -> Code<Item> {
        let e0: Code<Expr> = quote { 1 }
        let e1: Code<Expr> = quote { ${e0} + 1 }
        let e2: Code<Expr> = quote { ${e1} + 1 }
        let e3: Code<Expr> = quote { ${e2} + 1 }
        quote { pub const X: usize = ${e3} }
    }
}
pub mod generated with (Deep)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///typed_code_depth.fe").unwrap(),
        Some(source.to_string()),
    );
    let (generation, metrics) = hir::analysis::semantic::ctfe::with_generation_metrics(|| {
        hir::analysis::semantic::ctfe::with_generation_budgets(
            hir::analysis::semantic::ctfe::GenerationBudgets {
                max_code_depth: 2,
                ..hir::analysis::semantic::ctfe::GenerationBudgets::default()
            },
            || file_gen_diags(&db, file),
        )
    });
    let formatted = db.format_complete_diagnostics(&generation);
    assert!(metrics.quote_constructions >= 4 && metrics.code_checks >= 1);
    let diag = generation
        .iter()
        .find(|d| d.message.contains("metric: code depth, used 3, allowed 2"))
        .unwrap_or_else(|| panic!("expected typed CodeDepth diagnostic:\n{formatted}"));
    assert!(
        diag.message.contains("phase: code check")
            && diag.message.contains("quotation expansion limit exceeded"),
        "{formatted}"
    );
    assert!(!diag.message.contains("step limit"), "{formatted}");
    let secondary = diag
        .sub_diagnostics
        .iter()
        .find(|sub| {
            sub.style == common::diagnostics::LabelStyle::Secondary
                && sub.message.contains("innermost producing quotation")
        })
        .and_then(|sub| sub.span.as_ref())
        .unwrap_or_else(|| panic!("expected secondary quote_site label:\n{formatted}"));
    let expected_quote = "quote { ${e0} + 1 }";
    let start = source.find(expected_quote).expect("e1 quote in source");
    assert_eq!(secondary.file, file, "{formatted}");
    assert_eq!(
        std::ops::Range::<usize>::from(secondary.range),
        start..start + expected_quote.len(),
        "secondary label must point at e1 (depth 3), not e2:\n{formatted}"
    );
}

#[test]
fn typed_root_code_nodes_exhaustion_labels_root_quotation() {
    let source = r#"
use core::meta::{Code, Generate, Item}

pub struct Big {}
impl Generate for Big {
    fn generate() -> Code<Item> {
        quote { pub const X: usize = 1 }
    }
}
pub mod generated with (Big)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///typed_root_nodes.fe").unwrap(),
        Some(source.to_string()),
    );
    let generation = hir::analysis::semantic::ctfe::with_generation_budgets(
        hir::analysis::semantic::ctfe::GenerationBudgets {
            max_code_nodes: 1,
            ..hir::analysis::semantic::ctfe::GenerationBudgets::default()
        },
        || file_gen_diags(&db, file),
    );
    let formatted = db.format_complete_diagnostics(&generation);
    let diag = generation
        .iter()
        .find(|d| d.message.contains("metric: code nodes") && d.message.contains("allowed 1"))
        .unwrap_or_else(|| panic!("expected typed CodeNodes diagnostic:\n{formatted}"));
    let secondary = diag
        .sub_diagnostics
        .iter()
        .find(|sub| {
            sub.style == common::diagnostics::LabelStyle::Secondary
                && sub.message.contains("innermost producing quotation")
        })
        .and_then(|sub| sub.span.as_ref())
        .unwrap_or_else(|| panic!("expected secondary quote_site label:\n{formatted}"));
    let expected_quote = "quote { pub const X: usize = 1 }";
    let start = source.find(expected_quote).expect("root quote in source");
    assert_eq!(secondary.file, file, "{formatted}");
    assert_eq!(
        std::ops::Range::<usize>::from(secondary.range),
        start..start + expected_quote.len(),
        "secondary label must point at root quote:\n{formatted}"
    );
}

#[test]
fn typed_quoted_owner_code_nodes_exhaustion_labels_owner_quote() {
    let source = r#"
use core::meta::{Code, Generate, Item, Ty, construct_applied, ident_of, init}
use core::reflect::{self, Reflect}

pub struct Box<T = u8> { pub x: T }
pub struct BigOwner {}
impl Generate for BigOwner {
    fn generate() -> Code<Item> uses (Reflect) {
        let head = reflect::app_head(Box<u16>)
        let t = ident_of("T")
        let owner_ty: Code<Ty> = quote type { ${t} }
        let body = construct_applied(head, owner_ty, init(quote { 1 }))
        quote { pub fn f<T>() -> Box<T> { ${body} } }
    }
}
pub mod generated with (BigOwner)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///typed_quoted_owner_nodes.fe").unwrap(),
        Some(source.to_string()),
    );
    let generation = hir::analysis::semantic::ctfe::with_generation_budgets(
        hir::analysis::semantic::ctfe::GenerationBudgets {
            max_code_nodes: 25,
            ..hir::analysis::semantic::ctfe::GenerationBudgets::default()
        },
        || file_gen_diags(&db, file),
    );
    let formatted = db.format_complete_diagnostics(&generation);
    let diag = generation
        .iter()
        .find(|d| d.message.contains("metric: code nodes") && d.message.contains("allowed 25"))
        .unwrap_or_else(|| panic!("expected typed CodeNodes diagnostic:\n{formatted}"));
    let secondary = diag
        .sub_diagnostics
        .iter()
        .find(|sub| {
            sub.style == common::diagnostics::LabelStyle::Secondary
                && sub.message.contains("innermost producing quotation")
        })
        .and_then(|sub| sub.span.as_ref())
        .unwrap_or_else(|| panic!("expected secondary quote_site label:\n{formatted}"));
    let expected_quote = "quote type { ${t} }";
    let start = source.find(expected_quote).expect("owner quote in source");
    assert_eq!(secondary.file, file, "{formatted}");
    assert_eq!(
        std::ops::Range::<usize>::from(secondary.range),
        start..start + expected_quote.len(),
        "secondary label must point at owner quote:\n{formatted}"
    );
}

#[test]
fn invalid_record_init_in_generate_provider_reports_diagnostic_without_panic() {
    let cases = [
        (
            "missing_first",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair { a: u32, b: u32 }
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair { b: 7 }
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "8-0011",
        ),
        (
            "missing_trailing",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair { a: u32, b: u32 }
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair { a: 7 }
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "8-0011",
        ),
        (
            "duplicate_field",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair { a: u32, b: u32 }
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair { a: 1, a: 2 }
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "8-0008",
        ),
        (
            "unknown_field",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair { a: u32, b: u32 }
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair { c: 1, b: 2 }
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "8-0009",
        ),
        (
            "unlabeled_field",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair { a: u32, b: u32 }
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair { 1, b: 2 }
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "8-0010",
        ),
        (
            "enum_variant_missing_first",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
enum Choice { Pair { a: u32, b: u32 } }
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Choice::Pair { b: 7 }
        empty<Item>()
    }
}
mod generated with (Make)
"#,
            "8-0011",
        ),
        (
            "generic_struct_missing_first",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair<T> { a: T, b: u32 }
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair<u32> { b: 7 }
        empty<Item>()
    }
}
mod generated with (Make)
"#,
            "8-0011",
        ),
        (
            "nested_record_missing_first",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair { a: u32, b: u32 }
struct Outer { inner: Pair }
impl Generate for Outer {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Outer { inner: Pair { b: 7 } }
        empty<Item>()
    }
}
mod generated with (Outer)
"#,
            "8-0011",
        ),
        (
            "duplicate_declared_struct_field",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair { a: u32, a: u32, b: u32 }
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair { a: 1, b: 2 }
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "3-0017",
        ),
        (
            "duplicate_declared_variant_field",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
enum Choice { Pair { a: u32, a: u32, b: u32 } }
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Choice::Pair { a: 1, b: 2 }
        empty<Item>()
    }
}
mod generated with (Make)
"#,
            "3-0017",
        ),
        (
            "invalid_instantiated_record_field_type",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct BadArr<const N: usize> { a: [u8; N - 1], b: u32 }
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = BadArr<0> { a: [0], b: 2 }
        empty<Item>()
    }
}
mod generated with (Make)
"#,
            "8-0163",
        ),
        (
            "invalid_instantiated_tuple_field_type",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct BadTuple<const N: usize>(pub [u8; N - 1], pub u32)
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = BadTuple<0>([0], 2)
        empty<Item>()
    }
}
mod generated with (Make)
"#,
            "8-0096",
        ),
        (
            "tuple_struct_too_few_args",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair(pub u32, pub u32)
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair()
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "8-0023",
        ),
        (
            "tuple_struct_too_many_args",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Pair(pub u32, pub u32)
impl Generate for Pair {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Pair(1, 2, 3)
        empty<Item>()
    }
}
mod generated with (Pair)
"#,
            "8-0023",
        ),
        (
            "tuple_variant_too_few_args",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
enum Choice { Pair(u32, u32) }
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Choice::Pair()
        empty<Item>()
    }
}
mod generated with (Make)
"#,
            "8-0023",
        ),
        (
            "tuple_variant_too_many_args",
            r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
enum Choice { Pair(u32, u32) }
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Choice::Pair(1, 2, 3)
        empty<Item>()
    }
}
mod generated with (Make)
"#,
            "8-0023",
        ),
    ];

    for (name, source, expected_code) in cases {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(
            &mut db,
            Url::parse(&format!("file:///invalid_record_init_{name}.fe")).unwrap(),
            Some(source.to_string()),
        );
        let hir_diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        let gen_diags = file_gen_diags(&db, file);
        let hir_formatted = db.format_complete_diagnostics(&hir_diags);
        let all_diags: Vec<_> = hir_diags.iter().chain(&gen_diags).cloned().collect();
        let formatted = db.format_complete_diagnostics(&all_diags);
        assert!(
            hir_diags
                .iter()
                .any(|diag| diag.error_code.to_string() == expected_code),
            "case `{name}` expected HIR diagnostic {expected_code}, got HIR:\n{hir_formatted}\nall:\n{formatted}"
        );
        if name == "invalid_instantiated_tuple_field_type" {
            let param_faults: Vec<_> = hir_diags
                .iter()
                .filter(|diag| diag.error_code.to_string() == "8-0096")
                .cloned()
                .collect();
            assert_eq!(
                param_faults.len(),
                1,
                "case `{name}` expected exactly one 8-0096 diagnostic, got:\n{hir_formatted}"
            );
            let fault_formatted = db.format_complete_diagnostics(&param_faults);
            assert!(
                fault_formatted.contains("in a parameter type of this call"),
                "case `{name}` expected parameter-type fault attribution, got:\n{fault_formatted}"
            );
        }
        assert!(
            all_diags
                .iter()
                .any(|diag| diag.error_code.to_string() == "8-0090"),
            "case `{name}` expected failed generation diagnostic 8-0090, got:\n{formatted}"
        );
    }

    // Invisible field across a module boundary.
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    std::fs::create_dir(root.join("src")).unwrap();
    std::fs::write(
        root.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        root.join("src/secret.fe"),
        "pub struct Secret { a: u32, pub b: u32 }\n",
    )
    .unwrap();
    std::fs::write(
        root.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
use ingot::secret::Secret
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Secret { a: 1, b: 2 }
        empty<Item>()
    }
}
mod generated with (Make)
"#,
    )
    .unwrap();
    let url = Url::from_directory_path(root).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &url));
    let lib = db
        .workspace()
        .get(&db, &url.join("src/lib.fe").unwrap())
        .unwrap();
    let hir_diags = db.run_on_top_mod(db.top_mod(lib)).finalize(&db);
    let gen_diags = file_gen_diags(&db, lib);
    let hir_formatted = db.format_complete_diagnostics(&hir_diags);
    let all_diags: Vec<_> = hir_diags.iter().chain(&gen_diags).cloned().collect();
    let formatted = db.format_complete_diagnostics(&all_diags);
    assert!(
        hir_diags
            .iter()
            .any(|diag| diag.error_code.to_string() == "2-0003"),
        "case `invisible_field` expected HIR diagnostic 2-0003, got HIR:\n{hir_formatted}\nall:\n{formatted}"
    );
    assert!(
        all_diags
            .iter()
            .any(|diag| diag.error_code.to_string() == "8-0090"),
        "case `invisible_field` expected failed generation diagnostic 8-0090, got:\n{formatted}"
    );
}

#[test]
fn valid_record_and_positional_constructors_in_generate_provider() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct Empty {}
struct Pair { a: u32, b: u32 }
struct TuplePair(pub u32, pub u32)
enum Choice {
    Rec { a: u32, b: u32 },
    Tup(u32, u32),
}
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = Empty {}
        let _ = Pair { b: 2, a: 1 }
        let _ = Choice::Rec { b: 4, a: 3 }
        let _ = TuplePair(5, 6)
        let _ = Choice::Tup(7, 8)
        quote { pub fn generated_ok() -> u32 { 1 } }
    }
}
pub mod generated with (Make)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///valid_record_and_positional_ctors.fe").unwrap(),
        Some(source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics for valid constructors in generate provider, got:\n{formatted}"
    );
}

#[test]
fn generated_module_interpolates_msg_variant_types_and_preserves_identity() {
    let tmp = tempfile::tempdir().unwrap();
    let dep_dir = tmp.path().join("dep_msgs");
    let app_dir = tmp.path().join("app_msgs");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep_msgs\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct MakeMsgs {}
impl Generate for MakeMsgs {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub msg GeneratedOps {
                #[selector = 0x33]
                Pong { y: u32 } -> u32,
            }
        }
    }
}
pub mod gen_msgs with (MakeMsgs)
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_msgs\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_msgs = { path = \"../dep_msgs\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/left.fe"),
        r#"
pub msg Ops {
    #[selector = 0x11]
    Ping { x: u32 } -> u32,
}
"#,
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/right.fe"),
        r#"
pub msg Ops {
    #[selector = 0x22]
    Ping { x: u32 } -> u32,
}
"#,
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, field}
use std::abi::Sol
use dep_msgs::gen_msgs
use ingot::left::Ops::Ping as FirstPing
use ingot::right::Ops::Ping as SecondPing

pub msg Requests {
    #[selector = 1]
    Read {} -> u32,
}

#[abi]
pub struct AbiRec {
    pub value: u256,
}

#[event]
pub struct Logged {
    pub value: u256,
}

#[error]
pub struct Failed {
    pub code: u256,
}

pub struct ApiGen {}
impl Generate for ApiGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let request: Type = Requests::Read
        let first: Type = FirstPing
        let second: Type = SecondPing
        let gen_pong: Type = gen_msgs::GeneratedOps::Pong
        let abi_ty: Type = AbiRec
        let event_ty: Type = Logged
        let error_ty: Type = Failed
        let first_x = field(FirstPing, 0)
        quote {
            pub fn echo(_ value: own ${request}) -> ${request} { value }
            pub const FIRST_SEL: u32 = <${first} as core::MsgVariant<Sol>>::SELECTOR
            pub const SECOND_SEL: u32 = <${second} as core::MsgVariant<Sol>>::SELECTOR
            pub const GEN_SEL: u32 = <${gen_pong} as core::MsgVariant<Sol>>::SELECTOR
            pub fn get_first_x(_ value: own ${first}) -> u32 { value.${first_x} }
            pub fn echo_abi(_ value: own ${abi_ty}) -> ${abi_ty} { value }
            pub fn echo_event(_ value: own ${event_ty}) -> ${event_ty} { value }
            pub fn echo_error(_ value: own ${error_ty}) -> ${error_ty} { value }
        }
    }
}

pub mod api with (ApiGen)

static_assert(api::FIRST_SEL == 0x11)
static_assert(api::SECOND_SEL == 0x22)
static_assert(api::GEN_SEL == 0x33)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let lib = db
        .workspace()
        .get(&db, &app_url.join("src/lib.fe").unwrap())
        .unwrap();
    let mut diags = db.run_on_top_mod(db.top_mod(lib)).finalize(&db);
    diags.extend(file_gen_diags(&db, lib));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics when interpolating msg variants and desugared structs, got:\n{formatted}"
    );
}

#[test]
fn contract_derive_interpolates_msg_variants_from_receiver_tuple() {
    let source = r#"
use core::derive::Derive
use core::meta::{Arm, Code, DiagSite, Item, append, empty, fail}
use core::option::Option
use core::reflect::{Reflect, field_count, field_type, kind_of, type_eq, TypeKind}
use std::abi::Sol

pub msg Read {
    #[selector = 0x12345600]
    At { index: u32 } -> u32,
    #[selector = 0x01234567]
    Size -> u32,
}

pub contract Source {
    recv Read {
        At { index } -> u32 { index }
        Size -> u32 { 42 }
    }
}

trait Routes {
    fn route(_ selector: u32) -> Option<usize>
}

trait Interface {
    type Receivers
}

impl Interface for Source {
    type Receivers = (Read::At, Read::Size)
}

struct Publish<C> {}
impl<C: Interface> Derive<trait Routes> for Publish<C> {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        if kind_of(subject) != TypeKind::Contract || !type_eq(subject, C) {
            fail(DiagSite::Type(subject), "expected a contract")
        }
        let methods: Type = <C as Interface>::Receivers
        var cases = empty<Arm>()
        var i: usize = 0
        while i < field_count(methods) {
            let request = field_type(methods, i)
            let arm: Code<Arm> = quote {
                <${request} as core::MsgVariant<Sol>>::SELECTOR => Option::Some(${i})
            }
            cases = append<Arm>(cases, arm)
            i += 1
        }
        quote {
            fn route(_ selector: u32) -> Option<usize> {
                match selector {
                    ${cases}
                    _ => Option::None,
                }
            }
        }
    }
}

impl Routes for Source with (Publish<Source>)
"#;

    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///contract_derive_msg_tuple.fe").unwrap(),
        Some(source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics for contract derive interpolating msg tuple, got:\n{formatted}"
    );

    // Check DiagSite::Type and DiagSite::Field point at the actual msg variant declaration.
    let diag_source = r#"
use core::meta::{Code, Generate, Item, DiagSite, fail}
use core::reflect::{Reflect, field}

pub msg Read {
    #[selector = 0x12345600]
    At { index: u32 } -> u32,
}

pub struct TypeProbe {}
impl Generate for TypeProbe {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Type(Read::At), [98, 97, 100])
    }
}
pub mod bad_type with (TypeProbe)

pub struct FieldProbe {}
impl Generate for FieldProbe {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Field(field(Read::At, 0)), [98, 97, 100])
    }
}
pub mod bad_field with (FieldProbe)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///msg_diag_site_spans.fe").unwrap(),
        Some(diag_source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    let at_start = diag_source.find("At { index: u32 }").unwrap();
    let field_start = diag_source.find("index: u32").unwrap();
    let ranges: Vec<std::ops::Range<usize>> = diags
        .iter()
        .filter_map(|d| d.sub_diagnostics.first()?.span.as_ref())
        .map(|s| s.range.into())
        .collect();
    assert!(
        ranges.contains(&(at_start..at_start + "At".len())),
        "expected DiagSite::Type(Read::At) span at `At` ({at_start}..{}), got ranges={ranges:?}:\n{formatted}",
        at_start + "At".len()
    );
    assert!(
        ranges.contains(&(field_start..field_start + "index: u32".len())),
        "expected DiagSite::Field(field(Read::At, 0)) span at `index: u32` ({field_start}..{}), got ranges={ranges:?}:\n{formatted}",
        field_start + "index: u32".len()
    );
}

#[test]
fn generated_msg_variant_identity_survives_edits_and_reordering() {
    let source_for = |first_msg: &str, second_msg: &str, variants: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect
use std::abi::Sol

{first_msg}
{second_msg}

pub msg Ops {{
{variants}
}}

pub struct ApiGen {{}}
impl Generate for ApiGen {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let alpha: Type = Ops::Alpha
        let beta: Type = Ops::Beta
        let left_ping: Type = LeftMsg::Ping
        let right_ping: Type = RightMsg::Ping
        quote {{
            pub const ALPHA_SEL: u32 = <${{alpha}} as core::MsgVariant<Sol>>::SELECTOR
            pub const BETA_SEL: u32 = <${{beta}} as core::MsgVariant<Sol>>::SELECTOR
            pub const LEFT_SEL: u32 = <${{left_ping}} as core::MsgVariant<Sol>>::SELECTOR
            pub const RIGHT_SEL: u32 = <${{right_ping}} as core::MsgVariant<Sol>>::SELECTOR
        }}
    }}
}}

pub mod api with (ApiGen)

static_assert(api::ALPHA_SEL == 0x101)
static_assert(api::BETA_SEL == 0x202)
static_assert(api::LEFT_SEL == 0x303)
static_assert(api::RIGHT_SEL == 0x404)
"#
        )
    };
    let left_msg = "pub msg LeftMsg {\n    #[selector = 0x303]\n    Ping { x: u32 } -> u32,\n}";
    let right_msg = "pub msg RightMsg {\n    #[selector = 0x404]\n    Ping { x: u32 } -> u32,\n}";
    let v1 = source_for(
        left_msg,
        right_msg,
        "    #[selector = 0x101]\n    Alpha { x: u32 } -> u32,\n    #[selector = 0x202]\n    Beta { x: u32 } -> u32,",
    );
    let v2 = source_for(
        right_msg,
        left_msg,
        "    #[selector = 0x202]\n    Beta { x: u32 } -> u32,\n    #[selector = 0x101]\n    Alpha { x: u32 } -> u32,",
    );

    let url = Url::parse("file:///msg_variant_reorder.fe").unwrap();
    let mut db = DriverDataBase::default();
    for (label, src) in [("before_reorder", v1), ("after_reorder", v2)] {
        let file = db.workspace().touch(&mut db, url.clone(), Some(src));
        let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        diags.extend(file_gen_diags(&db, file));
        let formatted = db.format_complete_diagnostics(&diags);
        assert!(
            diags.is_empty(),
            "case `{label}` expected no diagnostics, got:\n{formatted}"
        );
    }
}

#[test]
fn generated_contract_diagnostics_preserve_expanded_spans() {
    use common::compilation::Target;
    use common::diagnostics::{SpanKind, cmp_complete_diagnostics};
    use salsa::Setter;

    let check_expanded_spans = |name: &str,
                                source: &str,
                                target: Target,
                                expected_code: &str,
                                expected_final_count: usize,
                                expected_contract_pass_count: Option<usize>,
                                request_text: &str| {
        use hir::analysis::analysis_pass::ModuleAnalysisPass;
        let mut db = DriverDataBase::default();
        db.compilation_settings().set_target(&mut db).to(target);
        let file = db.workspace().touch(
            &mut db,
            Url::parse(&format!("file:///generated_diag_{name}.fe")).unwrap(),
            Some(source.to_string()),
        );
        let top_mod = db.top_mod(file);
        let req_start = source
            .find(request_text)
            .expect("request snippet in source");
        let req_range = req_start..req_start + request_text.len();
        let mut diags = db.run_on_top_mod(top_mod).finalize(&db);
        diags.sort_by(cmp_complete_diagnostics);
        let formatted = db.format_complete_diagnostics(&diags);
        if let Some(expected_raw) = expected_contract_pass_count {
            let raw_matching: Vec<_> = hir::analysis::ty::ContractAnalysisPass {}
                .run_on_module(&db, top_mod)
                .into_iter()
                .map(|diag| diag.to_complete(&db))
                .filter(|diag| diag.error_code.to_string() == expected_code)
                .collect();
            assert_eq!(
                raw_matching.len(),
                expected_raw,
                "case `{name}` expected {expected_raw}x raw {expected_code}, got:\n{formatted}"
            );
            for diag in &raw_matching {
                let span = diag
                    .primary_span()
                    .unwrap_or_else(|| panic!("case `{name}` lost raw primary span:\n{formatted}"));
                assert_eq!(span.file, file, "case `{name}`:\n{formatted}");
                assert_eq!(span.kind, SpanKind::Expanded, "case `{name}`:\n{formatted}");
                assert_eq!(
                    std::ops::Range::<usize>::from(span.range),
                    req_range,
                    "case `{name}` raw span must point at request site:\n{formatted}"
                );
            }
        }
        let matching: Vec<_> = diags
            .iter()
            .filter(|diag| diag.error_code.to_string() == expected_code)
            .collect();
        assert_eq!(
            matching.len(),
            expected_final_count,
            "case `{name}` expected {expected_final_count}x final {expected_code}, got:\n{formatted}"
        );
        for diag in matching {
            let span = diag
                .primary_span()
                .unwrap_or_else(|| panic!("case `{name}` lost primary span:\n{formatted}"));
            assert_eq!(span.file, file, "case `{name}`:\n{formatted}");
            assert_eq!(span.kind, SpanKind::Expanded, "case `{name}`:\n{formatted}");
            assert_eq!(
                std::ops::Range::<usize>::from(span.range),
                req_range,
                "case `{name}` span must point at request site:\n{formatted}"
            );
        }
    };

    check_expanded_spans(
        "recv_one_missing_effect",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct Entry {}
impl Generate for Entry {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub contract C {
                recv {
                    _ uses (missing) {}
                }
            }
        }
    }
}
pub mod api with (Entry)
"#,
        Target::Evm,
        "8-0051",
        1,
        None,
        "pub mod api with (Entry)",
    );

    check_expanded_spans(
        "recv_two_missing_effects",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct Entry {}
impl Generate for Entry {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub contract C {
                recv {
                    _ uses (missing, also_missing) {}
                }
            }
        }
    }
}
pub mod api with (Entry)
"#,
        Target::Evm,
        "8-0051",
        2,
        None,
        "pub mod api with (Entry)",
    );

    check_expanded_spans(
        "init_two_missing_effects",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct Entry {}
impl Generate for Entry {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub contract C {
                init() uses (missing, also_missing) {}
            }
        }
    }
}
pub mod api with (Entry)
"#,
        Target::Evm,
        "8-0051",
        2,
        None,
        "pub mod api with (Entry)",
    );

    check_expanded_spans(
        "native_one_contract",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub contract First {} }
    }
}
pub mod api with (Make)
"#,
        Target::Native,
        "8-0170",
        1,
        Some(1),
        "pub mod api with (Make)",
    );

    check_expanded_spans(
        "native_two_contracts",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct Make {}
impl Generate for Make {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub contract First {}
            pub contract Second {}
        }
    }
}
pub mod api with (Make)
"#,
        Target::Native,
        "8-0170",
        1,
        Some(2),
        "pub mod api with (Make)",
    );

    check_expanded_spans(
        "generated_uses",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct UseGen {}
impl Generate for UseGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            use missing_one
            use missing_two::{a, b}
        }
    }
}
pub mod api with (UseGen)
"#,
        Target::Evm,
        "2-0002",
        2,
        None,
        "pub mod api with (UseGen)",
    );
}

#[test]
fn generated_contract_and_use_spans_generalize() {
    use common::diagnostics::{SpanKind, cmp_complete_diagnostics};

    let check_cases = |name: &str, source: &str, expected: &[(&str, usize)], request_text: &str| {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(
            &mut db,
            Url::parse(&format!("file:///generated_diag_var_{name}.fe")).unwrap(),
            Some(source.to_string()),
        );
        let top_mod = db.top_mod(file);
        let req_start = source
            .find(request_text)
            .expect("request snippet in source");
        let req_range = req_start..req_start + request_text.len();
        let mut diags = db.run_on_top_mod(top_mod).finalize(&db);
        diags.sort_by(cmp_complete_diagnostics);
        let formatted = db.format_complete_diagnostics(&diags);
        for &(expected_code, expected_count) in expected {
            let matching: Vec<_> = diags
                .iter()
                .filter(|diag| diag.error_code.to_string() == expected_code)
                .collect();
            assert_eq!(
                matching.len(),
                expected_count,
                "case `{name}` expected {expected_count}x {expected_code}, got:\n{formatted}"
            );
            for diag in matching {
                let span = diag.primary_span().unwrap_or_else(|| {
                    panic!("case `{name}` lost primary span for {expected_code}:\n{formatted}")
                });
                assert_eq!(span.file, file, "case `{name}`:\n{formatted}");
                assert_eq!(span.kind, SpanKind::Expanded, "case `{name}`:\n{formatted}");
                assert_eq!(
                    std::ops::Range::<usize>::from(span.range),
                    req_range,
                    "case `{name}` span for {expected_code} must point at request site:\n{formatted}"
                );
            }
        }
    };

    check_cases(
        "generated_desugared_use_leaves",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub mod ok_mod {}
struct UseLeafGen {}
impl Generate for UseLeafGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            use super::ok_mod::{missing_a, missing_b}
        }
    }
}
pub mod api with (UseLeafGen)
"#,
        &[("2-0002", 2)],
        "pub mod api with (UseLeafGen)",
    );

    check_cases(
        "nested_mod_generated_contract_and_use",
        r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
struct NestedGen {}
impl Generate for NestedGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub mod inner {
                pub contract C uses (missing_ctx) {}
                use missing_nested::{a, b}
            }
        }
    }
}
pub mod api with (NestedGen)
"#,
        &[("8-0051", 1), ("2-0002", 1)],
        "pub mod api with (NestedGen)",
    );

    check_cases(
        "derived_impl_generated_uses",
        r#"use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect
pub mod ok_mod {}
trait Check {
    fn check()
}
struct Target {}
struct BadUseDerive {}
impl Derive<trait Check> for BadUseDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            fn check() {
                use missing_plain
                use ingot::ok_mod::{missing_x, missing_y}
            }
        }
    }
}
impl Check for Target with (BadUseDerive)
"#,
        &[("2-0002", 3)],
        "impl Check for Target with (BadUseDerive)",
    );
}

#[test]
fn generated_attr_ident_splices_for_contract_roots_inline_and_slot() {
    use hir::hir_def::{ManualContractRootAttr, StringId};

    let source = r#"use core::contracts::ContractHost
use core::meta::{Code, Expr, Generate, Item, ident_of}
use core::reflect::Reflect
use std::evm::Evm

const OUTER_SLOT: u256 = 7

struct Entries {}
impl Generate for Entries {
    fn generate() -> Code<Item> uses (Reflect) {
        let object = ident_of("Example")
        let inline_mode = ident_of("always")
        quote {
            #[inline(${inline_mode})]
            fn helper() {}

            #[contract_init(${object})]
            fn install() uses (evm: mut Evm) {
                helper()
                evm.create_contract(dispatch)
            }

            #[contract_runtime(${object})]
            fn dispatch() uses (evm: mut Evm) {
                evm.return_unit()
            }
        }
    }
}

struct PairA {}
impl Generate for PairA {
    fn generate() -> Code<Item> uses (Reflect) {
        let object = ident_of("First")
        quote {
            #[contract_init(${object})]
            fn install() uses (evm: mut Evm) { evm.create_contract(dispatch) }
            #[contract_runtime(${object})]
            fn dispatch() uses (evm: mut Evm) { evm.return_unit() }
        }
    }
}

struct PairB {}
impl Generate for PairB {
    fn generate() -> Code<Item> uses (Reflect) {
        let object = ident_of("Second")
        quote {
            #[contract_init(${object})]
            fn install() uses (evm: mut Evm) { evm.create_contract(dispatch) }
            #[contract_runtime(${object})]
            fn dispatch() uses (evm: mut Evm) { evm.return_unit() }
        }
    }
}

struct SlotGen {}
impl Generate for SlotGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let slot_num: u256 = 3
        let slot_ident = ident_of("LOCAL_SLOT")
        let slot_expr: Code<Expr> = quote { OUTER_SLOT + 1 }
        quote {
            const LOCAL_SLOT: u256 = 5
            pub contract Store {
                #[slot(${slot_num})]
                mut a: u256,
                #[slot(${slot_ident})]
                mut b: u256,
                #[slot(${slot_expr})]
                mut c: u256,
            }
        }
    }
}

pub mod published with (Entries)
pub mod first with (PairA)
pub mod second with (PairB)
pub mod slotted with (SlotGen)
"#;

    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_attr_ident_splices.fe").unwrap(),
        Some(source.to_string()),
    );
    let top_mod = db.top_mod(file);
    let mut diags = db.run_on_top_mod(top_mod).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics for generated ident/slot attribute splices, got:\n{formatted}"
    );

    let init_names: Vec<_> = top_mod
        .all_funcs(&db)
        .iter()
        .filter_map(|func| match func.manual_contract_root_attr(&db) {
            Some(ManualContractRootAttr::Init { contract_name }) => {
                Some(contract_name.data(&db).to_string())
            }
            _ => None,
        })
        .collect();
    assert!(init_names.contains(&"Example".to_string()));
    assert!(init_names.contains(&"First".to_string()));
    assert!(init_names.contains(&"Second".to_string()));
    assert_eq!(
        top_mod
            .all_funcs(&db)
            .iter()
            .filter(|func| {
                func.manual_contract_root_attr(&db)
                    == Some(ManualContractRootAttr::Runtime {
                        contract_name: StringId::new(&db, "Example".to_string()),
                    })
            })
            .count(),
        1
    );

    let bad_inline_source = r#"use core::meta::{Code, Generate, Item, ident_of}
use core::reflect::Reflect
struct BadInline {}
impl Generate for BadInline {
    fn generate() -> Code<Item> uses (Reflect) {
        let mode = ident_of("bogus")
        quote {
            #[inline(${mode})]
            fn helper() {}
        }
    }
}
pub mod bad_inline with (BadInline)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_bad_inline_attr.fe").unwrap(),
        Some(bad_inline_source.to_string()),
    );
    let diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("invalid `#[inline]`")),
        "expected invalid #[inline] diagnostic, got:\n{formatted}"
    );
}

#[test]
fn generated_attr_non_ident_splice_for_contract_root_reports_diagnostic_without_panic() {
    use common::diagnostics::SpanKind;

    let source = r#"use core::contracts::ContractHost
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use std::evm::Evm

struct BadEntries {}
impl Generate for BadEntries {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            #[contract_init(${123 as u256})]
            fn install() uses (evm: mut Evm) {
                evm.create_contract(dispatch)
            }

            #[contract_runtime(${123 as u256})]
            fn dispatch() uses (evm: mut Evm) {
                evm.return_unit()
            }
        }
    }
}

pub mod api with (BadEntries)
"#;
    let request = "pub mod api with (BadEntries)";
    let req_start = source.find(request).expect("request site");
    let req_range = req_start..req_start + request.len();

    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_non_ident_contract_attr.fe").unwrap(),
        Some(source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    let attr_diags: Vec<_> = diags
        .iter()
        .filter(|d| d.message.contains("contract_init") || d.message.contains("contract_runtime"))
        .collect();
    assert_eq!(
        attr_diags.len(),
        2,
        "expected two invalid manual contract root diagnostics, got:\n{formatted}"
    );
    for diag in attr_diags {
        let span = diag.primary_span().expect("primary span");
        assert_eq!(span.file, file, "{formatted}");
        assert_eq!(span.kind, SpanKind::Expanded, "{formatted}");
        assert_eq!(
            std::ops::Range::<usize>::from(span.range),
            req_range,
            "diagnostic should point at expansion request:\n{formatted}"
        );
    }
}

#[test]
fn generated_attr_invalid_manual_contract_root_targets_report_diagnostics() {
    use common::diagnostics::SpanKind;

    let source = r#"use core::contracts::ContractHost
use core::meta::{Code, Generate, Item, ident_of}
use core::reflect::Reflect

struct BadTargets {}
impl Generate for BadTargets {
    fn generate() -> Code<Item> uses (Reflect) {
        let object = ident_of("Example")
        quote {
            #[contract_init(${object})]
            struct Accidental {}

            #[unsafe(contract_runtime(${object}))]
            fn wrapped() {}

            #[contract_runtime(${object})]
            fn non_unit() -> u256 {
                42
            }
        }
    }
}

pub mod api with (BadTargets)
"#;
    let request = "pub mod api with (BadTargets)";
    let req_start = source.find(request).expect("request site");
    let req_range = req_start..req_start + request.len();

    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_invalid_contract_root_targets.fe").unwrap(),
        Some(source.to_string()),
    );
    let top_mod = db.top_mod(file);
    for &func in top_mod.all_funcs(&db) {
        assert!(!func.is_manual_contract_root(&db));
    }

    let mut diags = db.run_on_top_mod(top_mod).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    let attr_diags: Vec<_> = diags
        .iter()
        .filter(|d| d.message.contains("contract_init") || d.message.contains("contract_runtime"))
        .collect();
    assert_eq!(
        attr_diags.len(),
        3,
        "expected struct, unsafe wrapper, and non-unit diagnostics, got:\n{formatted}"
    );
    let struct_diag = attr_diags
        .iter()
        .find(|d| d.error_code.to_string().ends_with("-0001") && d.message.contains("Accidental"))
        .unwrap_or_else(|| panic!("missing struct diagnostic:\n{formatted}"));
    let unsafe_diag = attr_diags
        .iter()
        .find(|d| {
            d.error_code.to_string().ends_with("-0002") && d.message.contains("contract_runtime")
        })
        .unwrap_or_else(|| panic!("missing unsafe wrapper diagnostic:\n{formatted}"));
    let non_unit_diag = attr_diags
        .iter()
        .find(|d| d.error_code.to_string().ends_with("-0001") && d.message.contains("non_unit"))
        .unwrap_or_else(|| panic!("missing non-unit return diagnostic:\n{formatted}"));

    let struct_attr = "#[contract_init(${object})]";
    let struct_start = source.find(struct_attr).expect("struct attr site");
    let struct_span = struct_diag.primary_span().expect("struct primary span");
    assert_eq!(struct_span.file, file, "{formatted}");
    assert_eq!(struct_span.kind, SpanKind::Original, "{formatted}");
    assert_eq!(
        std::ops::Range::<usize>::from(struct_span.range),
        struct_start..struct_start + struct_attr.len(),
        "{formatted}"
    );

    let unsafe_attr = "#[unsafe(contract_runtime(${object}))]";
    let unsafe_start = source.find(unsafe_attr).expect("unsafe attr site");
    let unsafe_span = unsafe_diag.primary_span().expect("unsafe primary span");
    assert_eq!(unsafe_span.file, file, "{formatted}");
    assert_eq!(unsafe_span.kind, SpanKind::Original, "{formatted}");
    assert_eq!(
        std::ops::Range::<usize>::from(unsafe_span.range),
        unsafe_start..unsafe_start + unsafe_attr.len(),
        "{formatted}"
    );

    let non_unit_span = non_unit_diag.primary_span().expect("non-unit primary span");
    assert_eq!(non_unit_span.file, file, "{formatted}");
    assert_eq!(non_unit_span.kind, SpanKind::Expanded, "{formatted}");
    assert_eq!(
        std::ops::Range::<usize>::from(non_unit_span.range),
        req_range,
        "diagnostic should point at expansion request:\n{formatted}"
    );
}

#[test]
fn generated_attr_invalid_event_and_error_field_root_attrs_report_diagnostics() {
    use common::diagnostics::SpanKind;

    let source = r#"use core::meta::{Code, Generate, Item, ident_of}
use core::reflect::Reflect

struct BadEventErrorFields {}
impl Generate for BadEventErrorFields {
    fn generate() -> Code<Item> uses (Reflect) {
        let object = ident_of("Example")
        quote {
            #[event]
            struct Transfer {
                #[contract_init(${object})]
                amount: u256,
                #[contract_runtime(${object})]
                sender: u256,
            }

            #[error]
            struct Failed {
                #[contract_init(${object})]
                code: u256,
                #[contract_runtime(${object})]
                reason: u256,
            }
        }
    }
}

pub mod api with (BadEventErrorFields)
"#;

    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_invalid_event_error_field_root_attrs.fe").unwrap(),
        Some(source.to_string()),
    );
    let top_mod = db.top_mod(file);
    let mut diags = db.run_on_top_mod(top_mod).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    let attr_diags: Vec<_> = diags
        .iter()
        .filter(|d| d.message.contains("contract_init") || d.message.contains("contract_runtime"))
        .collect();
    assert_eq!(
        attr_diags.len(),
        4,
        "expected 4 event/error field root diagnostics, got:\n{formatted}"
    );

    let init_attr = "#[contract_init(${object})]";
    let runtime_attr = "#[contract_runtime(${object})]";
    let init_positions: Vec<_> = source.match_indices(init_attr).map(|(i, _)| i).collect();
    let runtime_positions: Vec<_> = source.match_indices(runtime_attr).map(|(i, _)| i).collect();
    assert_eq!(init_positions.len(), 2);
    assert_eq!(runtime_positions.len(), 2);

    for (label, expected_range) in [
        (
            "event field `amount`",
            init_positions[0]..init_positions[0] + init_attr.len(),
        ),
        (
            "event field `sender`",
            runtime_positions[0]..runtime_positions[0] + runtime_attr.len(),
        ),
        (
            "error field `code`",
            init_positions[1]..init_positions[1] + init_attr.len(),
        ),
        (
            "error field `reason`",
            runtime_positions[1]..runtime_positions[1] + runtime_attr.len(),
        ),
    ] {
        let diag = attr_diags
            .iter()
            .find(|d| d.error_code.to_string().ends_with("-0001") && d.message.contains(label))
            .unwrap_or_else(|| panic!("missing -0001 diagnostic for {label}:\n{formatted}"));
        let span = diag.primary_span().expect("primary span");
        assert_eq!(span.file, file, "{formatted}");
        assert_eq!(span.kind, SpanKind::Original, "{formatted}");
        assert_eq!(
            std::ops::Range::<usize>::from(span.range),
            expected_range,
            "unexpected span for {label}:\n{formatted}"
        );
    }
}

#[test]
fn generated_contract_type_splice_preserves_identity_and_visibility_parity() {
    let source = r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub contract Inbox {}
pub contract Other {}

struct Echo {}
impl Generate for Echo {
    fn generate() -> Code<Item> uses (Reflect) {
        let subject: Type = Inbox
        quote { pub type Recipient = ${subject} }
    }
}

pub mod api with (Echo)

trait Same<T> {
    fn ok() {}
}
impl<T> Same<T> for T {}

pub fn verify() {
    <api::Recipient as Same<Inbox>>::ok()
}
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_type_splice_identity.fe").unwrap(),
        Some(source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics for contract type splice, got:\n{formatted}"
    );

    let wrong_source = source.replace("Same<Inbox>", "Same<Other>");
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_type_splice_identity_wrong.fe").unwrap(),
        Some(wrong_source),
    );
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "expected alias generation to succeed before negative trait check, got:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.iter().any(
            |d| d.error_code.to_string() == "6-0003" && formatted.contains("doesn't implement")
        ),
        "expected 6-0003 unsatisfied trait bound when comparing api::Recipient to Other, got:\n{formatted}"
    );

    let nested_source = r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub contract Inbox {}
pub mod nested {
    pub contract DeepInbox {}
}

struct EchoNested {}
impl Generate for EchoNested {
    fn generate() -> Code<Item> uses (Reflect) {
        let subject: Type = nested::DeepInbox
        quote { pub type DeepRecipient = ${subject} }
    }
}

pub mod api with (EchoNested)

trait Same<T> {
    fn ok() {}
}
impl<T> Same<T> for T {}

pub fn verify() {
    <api::DeepRecipient as Same<nested::DeepInbox>>::ok()
}
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_type_splice_nested.fe").unwrap(),
        Some(nested_source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics for nested authored contract splice, got:\n{formatted}"
    );

    let nested_wrong = nested_source.replace("Same<nested::DeepInbox>", "Same<Inbox>");
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_type_splice_nested_wrong.fe").unwrap(),
        Some(nested_wrong),
    );
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "expected nested alias generation to succeed, got:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.iter().any(
            |d| d.error_code.to_string() == "6-0003" && formatted.contains("doesn't implement")
        ),
        "expected 6-0003 comparing nested::DeepInbox alias to Inbox, got:\n{formatted}"
    );

    let vis_case = |decl: &str, sibling: bool| {
        let mod_block = if sibling {
            r#"
mod sibling {
    pub mod api with (super::inner::Echo)
}"#
        } else {
            ""
        };
        let inner_api = if sibling {
            ""
        } else {
            "    pub mod api with (Echo)"
        };
        let src = format!(
            r#"mod inner {{
    use core::meta::{{Code, Generate, Item}}
    use core::reflect::Reflect

    {decl}
    pub struct Echo {{}}
    impl Generate for Echo {{
        fn generate() -> Code<Item> uses (Reflect) {{
            let subject: Type = Secret
            quote {{ pub type Exposed = ${{subject}} }}
        }}
    }}
{inner_api}
}}
{mod_block}
"#
        );
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(
            &mut db,
            Url::parse("file:///generated_private_type_vis_parity.fe").unwrap(),
            Some(src),
        );
        let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        diags.extend(file_gen_diags(&db, file));
        let summary: Vec<_> = diags.iter().map(|d| d.error_code.to_string()).collect();
        (summary, db.format_complete_diagnostics(&diags))
    };

    for sibling in [false, true] {
        let (contract_codes, contract_fmt) = vis_case("contract Secret {}", sibling);
        let (struct_codes, struct_fmt) = vis_case("struct Secret {}", sibling);
        assert_eq!(
            contract_codes, struct_codes,
            "private contract visibility diagnostics should match private struct (sibling={sibling}):\ncontract:\n{contract_fmt}\nstruct:\n{struct_fmt}"
        );
        if !sibling {
            assert!(
                contract_codes.is_empty(),
                "expected no diagnostics for private contract alias inside enclosing module, got:\n{contract_fmt}"
            );
        }
    }
}

#[test]
fn generated_contract_type_splice_same_file_overlapping_range() {
    let prefix = "use core::meta::{Code, Generate, Item}\nuse core::reflect::Reflect\n\npub mod g with (Make)\n";
    let a_offset = prefix.len();
    let quote_prefix = "quote {";
    let pad = " ".repeat(a_offset - quote_prefix.len());
    let quote_expr = format!("{quote_prefix}{pad}pub contract B {{}}}}");
    assert_eq!(
        quote_expr.find("pub contract B {}").unwrap(),
        a_offset,
        "quote-relative range of B must equal file-relative range of A"
    );
    let source = format!(
        r#"{prefix}pub contract A {{}}

struct Make {{}}
impl Generate for Make {{
    fn generate() -> Code<Item> uses (Reflect) {{
        {quote_expr}
    }}
}}

struct Echo {{}}
impl Generate for Echo {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let subject: Type = A
        quote {{ pub type Recipient = ${{subject}} }}
    }}
}}

pub mod api with (Echo)

trait Same<T> {{
    fn ok() {{}}
}}
impl<T> Same<T> for T {{}}

pub fn verify() {{
    <api::Recipient as Same<A>>::ok()
}}
"#
    );
    assert_eq!(source.find("pub contract A {}").unwrap(), a_offset);

    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_type_splice_overlap.fe").unwrap(),
        Some(source.clone()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics for overlapping-range authored contract splice, got:\n{formatted}"
    );

    let wrong_source = source.replace("Same<A>", "Same<g::B>");
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_type_splice_overlap_wrong.fe").unwrap(),
        Some(wrong_source),
    );
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "expected alias generation to succeed before negative overlap check, got:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.iter().any(
            |d| d.error_code.to_string() == "6-0003" && formatted.contains("doesn't implement")
        ),
        "expected 6-0003 when comparing api::Recipient (A) to overlapping g::B, got:\n{formatted}"
    );
}

#[test]
fn generated_contract_type_splice_generic_projection_impl_and_derive() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait ContractMeta {
    type Messages
}

pub trait Marker {
    fn tag() -> u32
}

pub struct Wrap<T> {}

pub contract Inbox {}

impl ContractMeta for Inbox {
    type Messages = u32
}

struct DeriveMarker {}
impl Derive<trait Marker> for DeriveMarker {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn tag() -> u32 { 7 }
        }
    }
}

impl Marker for Inbox with (DeriveMarker)

struct Publish<C> {}
impl<C: ContractMeta> Generate for Publish<C> {
    fn generate() -> Code<Item> uses (Reflect) {
        let source: Type = C
        quote {
            pub type Spliced = <${source} as ContractMeta>::Messages
            pub type Direct = <C as ContractMeta>::Messages
            pub type Wrapped = Wrap<${source}>
            pub type Captured = C
        }
    }
}

pub mod published with (Publish<Inbox>)

struct ImplExtra {}
impl Generate for ImplExtra {
    fn generate() -> Code<Item> uses (Reflect) {
        let source: Type = Inbox
        quote {
            pub trait Extra {
                fn id() -> u32
            }
            impl Extra for ${source} {
                fn id() -> u32 { 42 }
            }
        }
    }
}

pub mod extra with (ImplExtra)

trait Same<T> {
    fn ok() {}
}
impl<T> Same<T> for T {}

pub fn verify() {
    <published::Spliced as Same<u32>>::ok()
    <published::Direct as Same<u32>>::ok()
    <published::Captured as Same<Inbox>>::ok()
    <published::Wrapped as Same<Wrap<Inbox>>>::ok()
    let _a: u32 = <Inbox as Marker>::tag()
    let _b: u32 = <Inbox as extra::Extra>::id()
}
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_type_splice_generic.fe").unwrap(),
        Some(source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no diagnostics for generic/derive/impl contract splice, got:\n{formatted}"
    );
}

#[test]
fn generated_contract_type_splice_from_completed_generated_contract() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep_contract");
    let app_dir = tmp.path().join("app_contract");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep_contract\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct MakeContract {}
impl Generate for MakeContract {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub contract GenInbox {} }
    }
}

pub mod left with (MakeContract)
pub mod right with (MakeContract)
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_contract\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_contract = { path = \"../dep_contract\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use dep_contract::{left, right}

struct Echo<T> {}
impl<T> Generate for Echo<T> {
    fn generate() -> Code<Item> uses (Reflect) {
        let subject: Type = T
        quote { pub type Recipient = ${subject} }
    }
}

pub mod api_left with (Echo<left::GenInbox>)
pub mod api_right with (Echo<right::GenInbox>)

trait Same<T> {
    fn ok() {}
}
impl<T> Same<T> for T {}

pub fn verify() {
    <api_left::Recipient as Same<left::GenInbox>>::ok()
    <api_right::Recipient as Same<right::GenInbox>>::ok()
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
        "unexpected cross-package contract gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app_contract ingot");
    let hir_diags = db.run_on_ingot(app_ingot);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected cross-package contract HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );

    let wrong_app_dir = tmp.path().join("app_contract_wrong");
    std::fs::create_dir_all(wrong_app_dir.join("src")).unwrap();
    std::fs::write(
        wrong_app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_contract_wrong\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_contract = { path = \"../dep_contract\" }\n",
    )
    .unwrap();
    std::fs::write(
        wrong_app_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
use dep_contract::{left, right}

struct Echo<T> {}
impl<T> Generate for Echo<T> {
    fn generate() -> Code<Item> uses (Reflect) {
        let subject: Type = T
        quote { pub type Recipient = ${subject} }
    }
}

pub mod api_left with (Echo<left::GenInbox>)

trait Same<T> {
    fn ok() {}
}
impl<T> Same<T> for T {}

pub fn verify() {
    <api_left::Recipient as Same<right::GenInbox>>::ok()
}
"#,
    )
    .unwrap();
    let wrong_url = Url::from_directory_path(&wrong_app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &wrong_url));
    let wrong_ingot = db
        .workspace()
        .containing_ingot(&db, wrong_url.clone())
        .expect("app_contract_wrong ingot");
    let wrong_gen_diags = ingot_gen_diags(&db, &wrong_url);
    assert!(
        wrong_gen_diags.is_empty(),
        "expected cross-package alias generation to succeed before negative trait check, got:\n{}",
        db.format_complete_diagnostics(&wrong_gen_diags)
    );
    let wrong_diags = db.run_on_ingot(wrong_ingot);
    let wrong_formatted = wrong_diags.format_diags(&db);
    assert!(
        wrong_diags.has_errors(&db)
            && wrong_formatted.contains("6-0003")
            && wrong_formatted.contains("doesn't implement"),
        "expected 6-0003 when comparing left::GenInbox alias against right::GenInbox, got:\n{wrong_formatted}"
    );
}

#[test]
fn generated_contract_type_splice_rejects_generic_args_and_construct() {
    let generic_arg_source = r#"use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub contract Inbox {}

struct BadGeneric {}
impl Generate for BadGeneric {
    fn generate() -> Code<Item> uses (Reflect) {
        let subject: Type = Inbox
        quote { pub type Bad = ${subject}<u256> }
    }
}

pub mod api with (BadGeneric)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_bad_generic_args.fe").unwrap(),
        Some(generic_arg_source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let generic_formatted = db.format_complete_diagnostics(&diags);
    assert!(
        generic_formatted.contains("type application splice requires a constructor"),
        "expected constructor diagnostic when applying generic args to spliced contract type, got:\n{generic_formatted}"
    );

    let construct_source = r#"use core::meta::{Code, Generate, Init, Item, construct, empty}
use core::reflect::Reflect

pub contract Inbox {}

struct BadConstruct {}
impl Generate for BadConstruct {
    fn generate() -> Code<Item> uses (Reflect) {
        let inits: Code<Init> = empty<Init>()
        let expr = construct(Inbox, inits)
        quote {
            pub fn bad() {
                let _x = ${expr}
            }
        }
    }
}

pub mod api with (BadConstruct)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_bad_construct.fe").unwrap(),
        Some(construct_source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let construct_formatted = db.format_complete_diagnostics(&diags);
    assert!(
        construct_formatted.contains("expected a struct or tuple type"),
        "expected struct/tuple diagnostic when calling construct on a contract type, got:\n{construct_formatted}"
    );

    let pattern_source = r#"use core::meta::{BindMode, Code, Generate, Item, empty, with_type_pat}
use core::reflect::Reflect

pub contract Inbox {}

struct BadPattern {}
impl Generate for BadPattern {
    fn generate() -> Code<Item> uses (Reflect) {
        let _pat = with_type_pat<Item>(Inbox, BindMode::Ref, |_pat, _scope| {
            empty<Item>()
        })
        empty<Item>()
    }
}

pub mod api with (BadPattern)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///generated_contract_bad_pattern.fe").unwrap(),
        Some(pattern_source.to_string()),
    );
    let mut diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    diags.extend(file_gen_diags(&db, file));
    let pattern_formatted = db.format_complete_diagnostics(&diags);
    assert!(
        pattern_formatted.contains("expected a struct or tuple type"),
        "expected struct/tuple diagnostic when calling with_type_pat on a contract type, got:\n{pattern_formatted}"
    );
}

fn collect_all_diags(db: &mut DriverDataBase, name: &str, source: &str) -> (Vec<String>, String) {
    let file = db.workspace().touch(
        db,
        Url::parse(&format!("file:///{name}.fe")).unwrap(),
        Some(source.to_string()),
    );
    let diags = db.run_on_top_mod(db.top_mod(file)).finalize(db);
    let codes = diags.iter().map(|d| d.error_code.to_string()).collect();
    let formatted = db.format_complete_diagnostics(&diags);
    (codes, formatted)
}

#[test]
fn failed_derive_omits_secondary_missing_member_errors_while_completed_impls_report_them() {
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "failed_layout_only_8_0090",
        r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Item, fail}
use core::reflect::Reflect

trait Layout { const WIDTH: usize }
struct Refuse {}
impl Derive<trait Layout> for Refuse {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        fail(DiagSite::Type(subject), "layout is unavailable")
    }
}
struct Empty {}
impl Layout for Empty with (Refuse)
"#,
    );
    assert_eq!(codes, vec!["8-0090"], "{formatted}");
    assert!(formatted.contains("layout is unavailable"), "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "empty_derive_still_reports_missing_const",
        r#"
use core::derive::Derive
use core::meta::{Code, Item, empty}
use core::reflect::Reflect

trait Layout { const WIDTH: usize }
struct Blank {}
impl Derive<trait Layout> for Blank {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        empty<Item>()
    }
}
struct Empty {}
impl Layout for Empty with (Blank)
"#,
    );
    assert!(codes.contains(&"6-0015".to_string()), "{formatted}");
    assert!(!codes.contains(&"8-0090".to_string()), "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "handwritten_impl_still_reports_missing_const",
        r#"
trait Layout { const WIDTH: usize }
struct Empty {}
impl Layout for Empty {}
"#,
    );
    assert_eq!(codes, vec!["6-0015"], "{formatted}");
}

#[test]
fn rejected_derive_does_not_report_missing_members_on_independent_valid_sibling() {
    let header = r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Item, Where, empty, fail}
use core::reflect::{Reflect, type_eq}

trait Layout { const WIDTH: usize }
struct Bad {}
struct Good {}
struct Provider {}
impl Derive<trait Layout> for Provider {
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) {
        if type_eq(t, Bad) { fail(DiagSite::Type(t), "bad payload") }
        empty<Where>()
    }
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote { const WIDTH: usize = 4 }
    }
}
"#;
    for (name, tail) in [
        (
            "bad_first",
            "impl Layout for Bad with (Provider)\nimpl Layout for Good with (Provider)\nstatic_assert(Good::WIDTH == 4)\nconst W: usize = Good::WIDTH\n",
        ),
        (
            "good_first",
            "impl Layout for Good with (Provider)\nimpl Layout for Bad with (Provider)\nstatic_assert(Good::WIDTH == 4)\nconst W: usize = Good::WIDTH\n",
        ),
    ] {
        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(&mut db, name, &format!("{header}{tail}"));
        assert_eq!(codes, vec!["8-0090"], "{name}:\n{formatted}");
        assert!(formatted.contains("bad payload"), "{name}:\n{formatted}");
    }

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "good_only_passes",
        &format!(
            "{header}impl Layout for Good with (Provider)\nstatic_assert(Good::WIDTH == 4)\nconst W: usize = Good::WIDTH\n"
        ),
    );
    assert!(codes.is_empty(), "{formatted}");
}

#[test]
fn failing_requires_and_failing_derive_both_report_in_source_order() {
    let defs = r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Item, Where, fail}
use core::reflect::Reflect

trait Encode { fn size(self) -> usize }
struct Empty {}
struct Refuse {}
impl Derive<trait Encode> for Refuse {
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) {
        fail(DiagSite::Type(t), "bad payload")
    }
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote { fn size(self) -> usize { 0 } }
    }
}

trait Layout { const WIDTH: usize }
struct Other {}
struct Reject {}
impl Derive<trait Layout> for Reject {
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        fail(DiagSite::Type(t), "bad layout")
    }
}
"#;
    for (name, tail, expected_first, expected_second) in [
        (
            "req_then_derive",
            "impl Encode for Empty with (Refuse)\nimpl Layout for Other with (Reject)\n",
            "bad payload",
            "bad layout",
        ),
        (
            "derive_then_req",
            "impl Layout for Other with (Reject)\nimpl Encode for Empty with (Refuse)\n",
            "bad layout",
            "bad payload",
        ),
    ] {
        let mut db = DriverDataBase::default();
        let src = format!("{defs}{tail}");
        let file = db.workspace().touch(
            &mut db,
            Url::parse(&format!("file:///{name}.fe")).unwrap(),
            Some(src),
        );
        let gen_diags = file_gen_diags(&db, file);
        let gen_formatted = db.format_complete_diagnostics(&gen_diags);
        assert_eq!(gen_diags.len(), 2, "{name}:\n{gen_formatted}");
        assert!(
            gen_diags[0].message.contains(expected_first)
                && gen_diags[1].message.contains(expected_second),
            "{name}: expected request source order ({expected_first}, {expected_second}), got:\n{gen_formatted}"
        );
        let diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
        let codes: Vec<_> = diags.iter().map(|d| d.error_code.to_string()).collect();
        let formatted = db.format_complete_diagnostics(&diags);
        assert_eq!(codes, vec!["8-0090", "8-0090"], "{name}:\n{formatted}");
    }

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "both_valid_controls",
        r#"
use core::derive::Derive
use core::meta::{Code, Item, Where, empty}
use core::reflect::Reflect

trait Encode { fn size(self) -> usize }
struct Empty {}
struct OkEncode {}
impl Derive<trait Encode> for OkEncode {
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) { empty<Where>() }
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote { fn size(self) -> usize { 0 } }
    }
}
trait Layout { const WIDTH: usize }
struct Other {}
struct OkLayout {}
impl Derive<trait Layout> for OkLayout {
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote { const WIDTH: usize = 4 }
    }
}
impl Encode for Empty with (OkEncode)
impl Layout for Other with (OkLayout)
static_assert(Other::WIDTH == 4)
"#,
    );
    assert!(codes.is_empty(), "{formatted}");
}

#[test]
fn failing_sibling_request_hides_unresolved_generated_module_items_only() {
    let base = r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const ANSWER: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
"#;
    for (name, tail) in [
        (
            "qualified_sibling",
            "static_assert(generated::ANSWER == 42)\n",
        ),
        (
            "named_use_sibling",
            "use generated::ANSWER\nstatic_assert(ANSWER == 42)\n",
        ),
        (
            "curable_ambiguity_with_named_pending",
            "mod a { pub const ANSWER: usize = 1 }\nmod b { pub const ANSWER: usize = 2 }\nuse a::*\nuse b::*\nuse generated::ANSWER\nstatic_assert(ANSWER == 42)\n",
        ),
        (
            "glob_use_sibling",
            "mod consumer {\n    use super::generated::*\n    static_assert(ANSWER == 42)\n}\n",
        ),
        (
            "nested_use_sibling",
            "mod consumer {\n    use super::generated::sub::Item\n}\n",
        ),
        (
            "mixed_derive_and_module",
            r#"
use core::derive::Derive
trait Layout { const WIDTH: usize }
struct Refuse {}
impl Derive<trait Layout> for Refuse {
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        fail(DiagSite::Type(t), "layout unavailable")
    }
}
struct Subject {}
impl Layout for Subject with (Refuse)
static_assert(generated::ANSWER == 42)
"#,
        ),
    ] {
        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(&mut db, name, &format!("{base}{tail}"));
        let expected = if name == "mixed_derive_and_module" {
            vec!["8-0090", "8-0090"]
        } else {
            vec!["8-0090"]
        };
        assert_eq!(codes, expected, "{name}:\n{formatted}");
        assert!(formatted.contains("unavailable"), "{name}:\n{formatted}");
    }

    // Completed module emitting no items still reports missing declaration.
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "empty_generated_mod_reports_missing",
        r#"
use core::meta::{Code, Generate, Item, empty}
use core::reflect::Reflect
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) { empty<Item>() }
}
pub mod generated with (Values)
static_assert(generated::ANSWER == 42)
"#,
    );
    assert!(codes.contains(&"2-0002".to_string()), "{formatted}");

    // Unrelated missing name and import alongside a failing generator still report 2-0002.
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "unrelated_missing_still_reported",
        &format!("{base}use missing::Item\nstatic_assert(NO_SUCH == 1)\n"),
    );
    assert!(codes.contains(&"8-0090".to_string()), "{formatted}");
    assert!(codes.contains(&"2-0002".to_string()), "{formatted}");
    assert!(codes.contains(&"8-0012".to_string()), "{formatted}");
    assert_eq!(codes.len(), 3, "{formatted}");
}

#[test]
fn displaced_prefix_alias_hides_pending_import_in_both_orders() {
    let base = r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub mod replacement { pub const ANSWER: usize = 42 } }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
mod fallback {
    pub mod selected {}
}
"#;
    for (name, imports) in [
        (
            "fallback_then_pending",
            "    use super::fallback::*\n    use super::generated::replacement as selected\n",
        ),
        (
            "pending_then_fallback",
            "    use super::generated::replacement as selected\n    use super::fallback::*\n",
        ),
    ] {
        let mut db = DriverDataBase::default();
        let src = format!("{base}mod consumer {{\n{imports}    use selected::ANSWER\n}}\n");
        let (codes, formatted) = collect_all_diags(&mut db, name, &src);
        assert_eq!(codes, vec!["8-0090"], "{name}:\n{formatted}");
        assert!(formatted.contains("unavailable"), "{name}:\n{formatted}");
    }
}

#[test]
fn reexported_curable_vs_incurable_glob_ambiguity() {
    let base = r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
mod a { pub const VALUE: usize = 1 }
mod b { pub const VALUE: usize = 2 }
"#;
    let mut db = DriverDataBase::default();
    let curable = format!(
        "{base}mod facade {{\n    pub use super::a::*\n    pub use super::b::*\n    pub use super::generated::VALUE\n}}\nmod consumer {{\n    use super::facade::*\n    static_assert(VALUE == 42)\n}}\n"
    );
    let (codes, formatted) = collect_all_diags(&mut db, "curable_reexport_glob", &curable);
    assert_eq!(codes, vec!["8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let incurable = format!(
        "{base}mod facade {{\n    pub use super::a::*\n    pub use super::b::*\n    pub use super::generated::*\n}}\nmod consumer {{\n    use super::facade::*\n    static_assert(VALUE == 42)\n}}\n"
    );
    let (codes, formatted) = collect_all_diags(&mut db, "incurable_reexport_glob", &incurable);
    assert!(codes.contains(&"8-0090".to_string()), "{formatted}");
    assert!(formatted.contains("is ambiguous"), "{formatted}");

    let mut db = DriverDataBase::default();
    let distributed_curable = format!(
        "{base}mod c {{ pub const VALUE: usize = 3 }}\nmod x {{ pub use super::a::*\n    pub use super::generated::VALUE }}\nmod y {{ pub use super::b::*\n    pub use super::generated::VALUE }}\nmod z {{ pub use super::c::*\n    pub use super::generated::VALUE }}\nmod consumer {{\n    use super::x::*\n    use super::y::*\n    use super::z::*\n    static_assert(VALUE == 42)\n}}\n"
    );
    let (codes, formatted) =
        collect_all_diags(&mut db, "distributed_curable_glob", &distributed_curable);
    assert_eq!(codes, vec!["8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let distributed_incurable = format!(
        "{base}mod facade {{\n    pub use super::a::*\n    pub use super::generated::*\n}}\nmod consumer {{\n    use super::facade::*\n    use super::b::*\n    static_assert(VALUE == 42)\n}}\n"
    );
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "distributed_incurable_glob",
        &distributed_incurable,
    );
    assert!(codes.contains(&"8-0090".to_string()), "{formatted}");
    assert!(formatted.contains("is ambiguous"), "{formatted}");

    // Duplicate supplying routes must keep ambiguity regardless of import order or nesting.
    for (name, body) in [
        (
            "dup_route_facade_first",
            "mod facade {\n    pub use super::a::*\n    pub use super::generated::VALUE\n}\nmod consumer {\n    use super::facade::*\n    use super::a::*\n    use super::b::*\n    static_assert(VALUE == 42)\n}\n",
        ),
        (
            "dup_route_direct_first",
            "mod facade {\n    pub use super::a::*\n    pub use super::generated::VALUE\n}\nmod consumer {\n    use super::a::*\n    use super::facade::*\n    use super::b::*\n    static_assert(VALUE == 42)\n}\n",
        ),
        (
            "dup_route_nested_facade",
            "mod facade {\n    pub use super::a::*\n    pub use super::generated::VALUE\n}\nmod outer {\n    pub use super::facade::*\n    pub use super::a::*\n}\nmod consumer {\n    use super::outer::*\n    use super::b::*\n    static_assert(VALUE == 42)\n}\n",
        ),
    ] {
        let mut db = DriverDataBase::default();
        let src = format!("{base}{body}");
        let (codes, formatted) = collect_all_diags(&mut db, name, &src);
        assert!(
            codes.contains(&"8-0090".to_string()),
            "{name}:\n{formatted}"
        );
        assert!(formatted.contains("is ambiguous"), "{name}:\n{formatted}");
    }
}

#[test]
fn cross_ingot_pending_reexport_suppresses_consumer_missing_name() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep");
    let app_dir = tmp.path().join("app");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const ANSWER: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
pub mod facade {
    pub use super::generated::*
}
"#,
    )
    .unwrap();
    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use dep::facade::ANSWER
static_assert(ANSWER == 42)
static_assert(dep::facade::ANSWER == 42)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let app_lib = db
        .workspace()
        .get(&db, &app_url.join("src/lib.fe").unwrap())
        .expect("app lib");
    let diags = db.run_on_top_mod(db.top_mod(app_lib)).finalize(&db);
    let formatted = db.format_complete_diagnostics(&diags);
    assert!(
        diags.is_empty(),
        "expected no secondary diagnostics in consumer ingot, got:\n{formatted}"
    );
}

#[test]
fn cross_ingot_private_generated_module_and_private_reexport_report_errors() {
    for (name, dep_tail, app_src, expected_code) in [
        (
            "private_generated_mod",
            "mod generated with (Values)\n",
            "use dep::generated::ANSWER\n",
            "2-0003",
        ),
        (
            "private_facade_reexport",
            "pub mod generated with (Values)\npub mod facade {\n    use super::generated::ANSWER\n}\n",
            "use dep::facade::ANSWER\nstatic_assert(dep::facade::ANSWER == 42)\n",
            "2-0002",
        ),
        (
            "private_generated_type_path",
            "mod generated with (Values)\n",
            "struct Wrapper {\n    value: dep::generated::MissingType,\n}\n",
            "2-0003",
        ),
        (
            "private_generated_trait_bound",
            "mod generated with (Values)\n",
            "fn f<T: dep::generated::MissingTrait>() {}\n",
            "2-0003",
        ),
    ] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let dep_dir = tmp.path().join("dep");
        let app_dir = tmp.path().join("app");
        std::fs::create_dir_all(dep_dir.join("src")).unwrap();
        std::fs::create_dir_all(app_dir.join("src")).unwrap();
        std::fs::write(
            dep_dir.join("fe.toml"),
            "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(
            dep_dir.join("src/lib.fe"),
            format!(
                r#"
use core::meta::{{Code, DiagSite, Generate, Item, fail}}
use core::reflect::Reflect
struct Broken {{}}
impl Generate for Broken {{
    fn generate() -> Code<Item> uses (Reflect) {{
        fail(DiagSite::Call, "unavailable")
    }}
}}
struct Values {{}}
impl Generate for Values {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{ pub const ANSWER: usize = 42 }}
    }}
}}
pub mod broken with (Broken)
{dep_tail}"#
            ),
        )
        .unwrap();
        std::fs::write(
            app_dir.join("fe.toml"),
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
        )
        .unwrap();
        std::fs::write(app_dir.join("src/lib.fe"), app_src).unwrap();

        let app_url = Url::from_directory_path(&app_dir).unwrap();
        let mut db = DriverDataBase::default();
        assert!(!fe_driver::init_ingot(&mut db, &app_url));
        let app_lib = db
            .workspace()
            .get(&db, &app_url.join("src/lib.fe").unwrap())
            .expect("app lib");
        let diags = db.run_on_top_mod(db.top_mod(app_lib)).finalize(&db);
        let formatted = db.format_complete_diagnostics(&diags);
        assert!(
            diags
                .iter()
                .any(|d| d.error_code.to_string() == expected_code),
            "{name}: expected {expected_code}, got:\n{formatted}"
        );
    }
}

#[test]
fn closed_interface_issue_preserves_source_order_with_earlier_derive_failure() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect

trait Layout { const WIDTH: usize }
struct Other {}
struct Reject {}
impl Derive<trait Layout> for Reject {
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        fail(DiagSite::Type(t), "bad layout")
    }
}

pub trait ForeignTrait { fn val(self) -> u256 }
pub struct ForeignType {}
struct BadLocality {}
impl Generate for BadLocality {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            impl ForeignTrait for ForeignType {
                fn val(self) -> u256 { 9 }
            }
        }
    }
}

impl Layout for Other with (Reject)
pub mod bad_loc with (BadLocality)
"#;
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///closed_order.fe").unwrap(),
        Some(source.to_string()),
    );
    let gen_diags = file_gen_diags(&db, file);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert_eq!(gen_diags.len(), 2, "{formatted}");
    assert!(
        gen_diags[0].message.contains("bad layout"),
        "expected derive failure first, got:\n{formatted}"
    );
    assert!(
        gen_diags[1].message.contains("rigid occurrence"),
        "expected locality error second, got:\n{formatted}"
    );
}

#[test]
fn generic_and_concrete_const_requirements_referencing_pending_derive_do_not_cascade() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Item, Where, empty, fail}
use core::reflect::{Reflect, type_eq}

trait Layout { const WIDTH: usize }
struct Bad {}
struct Good {}
struct Provider {}
impl Derive<trait Layout> for Provider {
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) {
        if type_eq(t, Bad) { fail(DiagSite::Type(t), "bad payload") }
        empty<Where>()
    }
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote { const WIDTH: usize = 4 }
    }
}
impl Layout for Bad with (Provider)
impl Layout for Good with (Provider)

struct Bounded<const N: usize>
where
    N <= Good::WIDTH
{}

fn wrap<const N: usize>(_ x: Bounded<N>) -> Bounded<N> {
    x
}

fn use_both() {
    let concrete: Bounded<4> = Bounded {}
    let _ = wrap(concrete)
}
"#;
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "pending_const_req_generic", source);
    assert_eq!(codes, vec!["8-0090"], "{formatted}");
    assert!(formatted.contains("bad payload"), "{formatted}");
}

#[test]
fn one_segment_renamed_alias_through_local_glob_suppresses_curable_ambiguity() {
    let source = r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
mod a { pub const VALUE: usize = 1 }
mod b { pub const VALUE: usize = 2 }
mod x {
    use super::a::*
    use super::generated::VALUE
    pub use VALUE as RESULT
}
mod y {
    use super::b::*
    use super::generated::VALUE
    pub use VALUE as RESULT
}
mod consumer {
    use super::x::*
    use super::y::*
    static_assert(RESULT == 42)
}
"#;
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "renamed_local_glob_alias", source);
    assert_eq!(codes, vec!["8-0090"], "{formatted}");

    let underscore_source = r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
mod a { pub const VALUE: usize = 1 }
mod b { pub const VALUE: usize = 2 }
mod x {
    use super::a::*
    use super::a::VALUE as _
    use super::generated::VALUE
    pub use VALUE as RESULT
}
mod y {
    use super::b::*
    use super::b::VALUE as _
    use super::generated::VALUE
    pub use VALUE as RESULT
}
mod consumer {
    use super::x::*
    use super::y::*
    static_assert(RESULT == 42)
}
"#;
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "renamed_local_glob_alias_underscore",
        underscore_source,
    );
    assert_eq!(codes, vec!["8-0090"], "{formatted}");
}

#[test]
fn pending_outer_type_path_still_reports_missing_generic_arg() {
    let source = r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct Container<T> { pub inner: T } }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
struct Wrapper {
    value: generated::Container<NoSuchType>,
}
"#;
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "pending_outer_type_arg_error", source);
    assert_eq!(codes.len(), 2, "{formatted}");
    assert!(codes.contains(&"8-0090".to_string()), "{formatted}");
    assert!(codes.contains(&"2-0002".to_string()), "{formatted}");
    assert!(
        formatted.contains("`NoSuchType` is not found"),
        "expected missing arg diagnostic:\n{formatted}"
    );
    assert!(
        !formatted.contains("`Container`"),
        "pending outer path segment should remain suppressed:\n{formatted}"
    );
}

#[test]
fn layered_diamond_glob_reexports_suppress_ambiguity_quickly() {
    let mut src = String::from(
        r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
mod a { pub const VALUE: usize = 1 }
mod b { pub const VALUE: usize = 2 }
mod d0a {
    pub use super::a::*
    pub use super::generated::VALUE
}
mod d0b {
    pub use super::b::*
    pub use super::generated::VALUE
}
"#,
    );
    let layers = 8usize;
    for i in 1..layers {
        let prev = i - 1;
        src.push_str(&format!(
            "mod d{i}a {{\n    pub use super::d{prev}a::*\n    pub use super::d{prev}b::*\n}}\nmod d{i}b {{\n    pub use super::d{prev}a::*\n    pub use super::d{prev}b::*\n}}\n"
        ));
    }
    let last = layers - 1;
    src.push_str(&format!(
        "mod consumer {{\n    use super::d{last}a::*\n    use super::d{last}b::*\n    static_assert(VALUE == 42)\n}}\n"
    ));
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "layered_diamond_globs", &src);
    assert_eq!(codes, vec!["8-0090"], "{formatted}");

    let mut alias_src = String::from(
        r#"
use core::meta::{Code, DiagSite, Generate, Item, fail}
use core::reflect::Reflect
struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unavailable")
    }
}
struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: usize = 42 }
    }
}
pub mod broken with (Broken)
pub mod generated with (Values)
mod a { pub const VALUE: usize = 1 }
mod b { pub const VALUE: usize = 2 }
mod d0a {
    use super::a::*
    use super::generated::VALUE
    pub use VALUE as RESULT
}
mod d0b {
    use super::b::*
    use super::generated::VALUE
    pub use VALUE as RESULT
}
"#,
    );
    for i in 1..layers {
        let prev = i - 1;
        alias_src.push_str(&format!(
            "mod d{i}a {{\n    pub use super::d{prev}a::*\n    pub use super::d{prev}b::*\n}}\nmod d{i}b {{\n    pub use super::d{prev}a::*\n    pub use super::d{prev}b::*\n}}\n"
        ));
    }
    alias_src.push_str(&format!(
        "mod consumer {{\n    use super::d{last}a::*\n    use super::d{last}b::*\n    static_assert(RESULT == 42)\n}}\n"
    ));
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "layered_alias_diamond_globs", &alias_src);
    assert_eq!(codes, vec!["8-0090"], "{formatted}");
}

#[test]
fn ctfe_dynamic_type_construction_does_not_escape_pending_const_requirements() {
    let make_src = |limits_mod: &str, alias_decl: &str, expr: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item, empty}}
use core::reflect::Reflect

{limits_mod}

struct Bounded<const N: usize>
where
    N <= limits::MAX
{{}}

{alias_decl}

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let n: usize = 1
        let _ = {expr}
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let generated_limits_zero = r#"
struct MakeLimits {}
impl Generate for MakeLimits {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const MAX: usize = 0 }
    }
}
pub mod limits with (MakeLimits)
"#;

    for (name, alias_decl, expr, expect_exact_settled_bad) in [
        ("direct_bounded", "", "Bounded<n>", true),
        (
            "erased_bounded",
            "type ErasedBounded<const N: usize, T = Bounded<1>> = u256",
            "ErasedBounded<n>",
            false,
        ),
    ] {
        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(
            &mut db,
            name,
            &make_src(generated_limits_zero, alias_decl, expr),
        );
        assert_eq!(codes, vec!["19-0000"], "{name}:\n{formatted}");

        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(
            &mut db,
            &format!("{name}_settled_bad"),
            &make_src("mod limits { pub const MAX: usize = 0 }", alias_decl, expr),
        );
        if expect_exact_settled_bad {
            assert_eq!(codes, vec!["8-0090"], "{name}_settled_bad:\n{formatted}");
        } else {
            assert!(
                codes.contains(&"8-0090".to_string()),
                "{name}_settled_bad:\n{formatted}"
            );
        }
        assert!(
            formatted.contains("declaration requirements")
                || formatted.contains("invalid type formed")
                || formatted.contains("invalid compile-time type application"),
            "{name}_settled_bad:\n{formatted}"
        );

        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(
            &mut db,
            &format!("{name}_ok"),
            &make_src("mod limits { pub const MAX: usize = 2 }", alias_decl, expr),
        );
        assert!(codes.is_empty(), "{name}_ok:\n{formatted}");
    }
}

#[test]
fn ctfe_dynamic_type_construction_does_not_escape_pending_trait_bounds() {
    let make_src = |marker_impl: &str| {
        format!(
            r#"
use core::derive::Derive
use core::meta::{{Code, Generate, Item, Where, empty}}
use core::reflect::Reflect

trait Unsatisfied {{}}
trait Marker {{}}
struct NeedsMarker<T: Marker> {{}}
struct Plain {{}}

{marker_impl}

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let t: Type = Plain
        let _ = NeedsMarker<t>
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let pending_derive = r#"
struct MarkerDerive {}
impl Derive<trait Marker> for MarkerDerive {
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) {
        quote { where Plain: Unsatisfied }
    }
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        empty<Item>()
    }
}
impl Marker for Plain with (MarkerDerive)
"#;

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "pending_trait_bound_fail",
        &make_src(pending_derive),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "settled_trait_bound_fail",
        &make_src("impl Marker for Plain where Plain: Unsatisfied {}"),
    );
    assert_eq!(codes, vec!["8-0090"], "{formatted}");
    assert!(
        formatted.contains("declaration requirements"),
        "{formatted}"
    );

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "settled_trait_bound_ok",
        &make_src("impl Marker for Plain {}"),
    );
    assert!(codes.is_empty(), "{formatted}");
}

#[test]
fn pending_derive_keeps_authored_header_checks_and_defers_member_cascades() {
    let base = r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Generate, Item, Where, empty, fail}
use core::reflect::Reflect

struct Broken {}
impl Generate for Broken {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unrelated failure")
    }
}
pub mod broken with (Broken)

mod dep {
    struct PrivateType {}
}

trait Bound {}
struct NoBound {}
struct NeedsBound<T: Bound> { inner: T }
struct Good {}
struct Wrap<T> { inner: T }

trait LocalTrait {
    type Assoc
    const K: usize
    fn f(self) -> usize
}
trait LocalParamTrait<T> {
    type Assoc
    const K: usize
    fn f(self) -> usize
}
struct GoodProvider {}
impl Derive<trait LocalTrait> for GoodProvider {
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote {
            type Assoc = usize
            const K: usize = 1
            fn f(self) -> usize { 1 }
        }
    }
}
impl<A> Derive<trait LocalParamTrait<A>> for GoodProvider {
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote {
            type Assoc = usize
            const K: usize = 1
            fn f(self) -> usize { 1 }
        }
    }
}
"#;

    let cases = [
        (
            "private_target",
            "impl LocalTrait for dep::PrivateType with (GoodProvider)",
            "2-0003",
        ),
        (
            "private_trait_arg",
            "impl LocalParamTrait<dep::PrivateType> for Good with (GoodProvider)",
            "2-0003",
        ),
        (
            "missing_generic_param_bound",
            "impl<T: MissingTrait> LocalTrait for Wrap<T> with (GoodProvider)",
            "2-0002",
        ),
        (
            "missing_where_clause_bound",
            "impl<T> LocalTrait for Wrap<T> with (GoodProvider) where T: MissingTrait",
            "2-0002",
        ),
        (
            "unsatisfied_target_bound",
            "impl LocalTrait for NeedsBound<NoBound> with (GoodProvider)",
            "6-0003",
        ),
    ];

    for (name, item, expected_header_code) in cases {
        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(&mut db, name, &format!("{base}\n{item}\n"));
        assert!(
            codes.contains(&"8-0090".to_string())
                && codes.contains(&expected_header_code.to_string()),
            "{name}: expected 8-0090 and {expected_header_code}, got {codes:?}:\n{formatted}"
        );
        for cascade in ["6-0015", "6-0016", "6-0017"] {
            assert!(
                !codes.contains(&cascade.to_string()),
                "{name}: unexpected missing-member cascade {cascade} in {codes:?}:\n{formatted}"
            );
        }
    }

    let control_body = r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Item, Where, empty, fail}
use core::reflect::{Reflect, field, field_ty}

trait Super {}
trait Sub: Super {
    fn g(self) -> usize
}
struct Wrap<T> { inner: T }
impl<T: Super> Super for Wrap<T> {}
struct DeriveSub {}
impl Derive<trait Sub> for DeriveSub {
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) {
        let ft = field_ty(field(t, 0))
        quote { where ${ft}: Super }
    }
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        quote { fn g(self) -> usize { 0 } }
    }
}
impl<T> Sub for Wrap<T> with (DeriveSub)
"#;
    let failing_sibling = r#"
struct FailGen {}
impl core::meta::Generate for FailGen {
    fn generate() -> Code<Item> uses (Reflect) {
        fail(DiagSite::Call, "unrelated failure")
    }
}
pub mod broken with (FailGen)
"#;

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "pending_derive_supertrait_control_with_sibling",
        &format!("{control_body}\n{failing_sibling}\n"),
    );
    assert_eq!(codes, vec!["8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "pending_derive_supertrait_control_ok",
        control_body,
    );
    assert!(codes.is_empty(), "{formatted}");
}

#[test]
fn ctfe_dynamic_type_construction_enforces_ground_predicates_nested_defaults_and_rhs_precedence() {
    // 1. Ground const requirement independent of generic params.
    let ground_src = |limits_mod: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item, empty}}
use core::reflect::Reflect

{limits_mod}

struct GroundBounded<const N: usize>
where
    limits::MAX > 0
{{}}

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let n: usize = 1
        let _ = GroundBounded<n>
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let generated_limits_zero = r#"
struct MakeLimits {}
impl Generate for MakeLimits {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const MAX: usize = 0 }
    }
}
pub mod limits with (MakeLimits)
"#;

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "ground_bounded_pending",
        &ground_src(generated_limits_zero),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "ground_bounded_settled_bad",
        &ground_src("mod limits { pub const MAX: usize = 0 }"),
    );
    assert_eq!(codes, vec!["8-0090", "8-0091"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "ground_bounded_settled_ok",
        &ground_src("mod limits { pub const MAX: usize = 2 }"),
    );
    assert!(codes.is_empty(), "{formatted}");

    // 2. Nested erased defaults, alias defaults, and erased alias parameter bounds.
    let marker_nested_src = |marker_impl: &str, alias_defs: &str, expr: &str| {
        format!(
            r#"
use core::derive::Derive
use core::meta::{{Code, Generate, Item, Where, empty}}
use core::reflect::Reflect

trait Unsatisfied {{}}
trait Marker {{}}
struct NeedsMarker<T: Marker> {{}}
struct Plain {{}}

{marker_impl}
{alias_defs}

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let n: usize = 1
        let _ = {expr}
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let pending_derive = r#"
struct MarkerDerive {}
impl Derive<trait Marker> for MarkerDerive {
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) {
        quote { where Plain: Unsatisfied }
    }
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {
        empty<Item>()
    }
}
impl Marker for Plain with (MarkerDerive)
"#;

    let erase_defs =
        "type Erase<T> = u256\ntype Outer<const N: usize, T = Erase<NeedsMarker<Plain>>> = u256";
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_marker_pending",
        &marker_nested_src(pending_derive, erase_defs, "Outer<n>"),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_marker_bad",
        &marker_nested_src(
            "impl Marker for Plain where Plain: Unsatisfied {}",
            erase_defs,
            "Outer<n>",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_marker_ok",
        &marker_nested_src("impl Marker for Plain {}", erase_defs, "Outer<n>"),
    );
    assert!(codes.is_empty(), "{formatted}");

    let wrap_defs = "type WrapNeeds<T = NeedsMarker<Plain>> = u256\ntype Outer2<const N: usize, T = WrapNeeds> = u256";
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_alias_default_marker_pending",
        &marker_nested_src(pending_derive, wrap_defs, "Outer2<n>"),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_alias_default_marker_bad",
        &marker_nested_src(
            "impl Marker for Plain where Plain: Unsatisfied {}",
            wrap_defs,
            "Outer2<n>",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_alias_default_marker_ok",
        &marker_nested_src("impl Marker for Plain {}", wrap_defs, "Outer2<n>"),
    );
    assert!(codes.is_empty(), "{formatted}");

    let erased_alias_bound_defs = "type EraseBound<T: Marker> = u256\ntype OuterBound<const N: usize, T = EraseBound<Plain>> = u256";
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_alias_bound_pending",
        &marker_nested_src(pending_derive, erased_alias_bound_defs, "OuterBound<n>"),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_alias_bound_bad",
        &marker_nested_src(
            "impl Marker for Plain where Plain: Unsatisfied {}",
            erased_alias_bound_defs,
            "OuterBound<n>",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_alias_bound_ok",
        &marker_nested_src(
            "impl Marker for Plain {}",
            erased_alias_bound_defs,
            "OuterBound<n>",
        ),
    );
    assert!(codes.is_empty(), "{formatted}");

    let deep_alias_bound_defs = "type EraseBound1<T: Marker> = u256\ntype EraseBound2<U> = EraseBound1<Plain>\ntype OuterDeep<const N: usize, T = EraseBound2<u256>> = u256";
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "deep_erased_alias_bound_pending",
        &marker_nested_src(pending_derive, deep_alias_bound_defs, "OuterDeep<n>"),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "deep_erased_alias_bound_bad",
        &marker_nested_src(
            "impl Marker for Plain where Plain: Unsatisfied {}",
            deep_alias_bound_defs,
            "OuterDeep<n>",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "deep_erased_alias_bound_ok",
        &marker_nested_src(
            "impl Marker for Plain {}",
            deep_alias_bound_defs,
            "OuterDeep<n>",
        ),
    );
    assert!(codes.is_empty(), "{formatted}");

    let struct_erased_alias_bound_defs = "type EraseBound<T: Marker> = u256\nstruct OuterStruct<const N: usize, T = EraseBound<Plain>> {}";
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "struct_erased_alias_bound_pending",
        &marker_nested_src(
            pending_derive,
            struct_erased_alias_bound_defs,
            "OuterStruct<n>",
        ),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "struct_erased_alias_bound_bad",
        &marker_nested_src(
            "impl Marker for Plain where Plain: Unsatisfied {}",
            struct_erased_alias_bound_defs,
            "OuterStruct<n>",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "struct_erased_alias_bound_ok",
        &marker_nested_src(
            "impl Marker for Plain {}",
            struct_erased_alias_bound_defs,
            "OuterStruct<n>",
        ),
    );
    assert!(codes.is_empty(), "{formatted}");

    let static_default_erased_defs = "type EraseBound<T: Marker> = u256\nstruct Inner<U, T = EraseBound<Plain>> {}\ntype OuterStatic<const N: usize, T> = u256";
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_default_erased_alias_bound_pending",
        &marker_nested_src(
            pending_derive,
            static_default_erased_defs,
            "OuterStatic<n, Inner<u256>>",
        ),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_default_erased_alias_bound_bad",
        &marker_nested_src(
            "impl Marker for Plain where Plain: Unsatisfied {}",
            static_default_erased_defs,
            "OuterStatic<n, Inner<u256>>",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_default_erased_alias_bound_ok",
        &marker_nested_src(
            "impl Marker for Plain {}",
            static_default_erased_defs,
            "OuterStatic<n, Inner<u256>>",
        ),
    );
    assert!(codes.is_empty(), "{formatted}");

    let static_direct_erased_defs =
        "type EraseBound<T: Marker> = u256\ntype OuterStatic<const N: usize, T> = u256";
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_direct_erased_alias_bound_pending",
        &marker_nested_src(
            pending_derive,
            static_direct_erased_defs,
            "OuterStatic<n, EraseBound<Plain>>",
        ),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_direct_erased_alias_bound_bad",
        &marker_nested_src(
            "impl Marker for Plain where Plain: Unsatisfied {}",
            static_direct_erased_defs,
            "OuterStatic<n, EraseBound<Plain>>",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_direct_erased_alias_bound_ok",
        &marker_nested_src(
            "impl Marker for Plain {}",
            static_direct_erased_defs,
            "OuterStatic<n, EraseBound<Plain>>",
        ),
    );
    assert!(codes.is_empty(), "{formatted}");

    let const_nested_src = |limits_mod: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item, empty}}
use core::reflect::Reflect

{limits_mod}

struct Bounded<const N: usize>
where
    N <= limits::MAX
{{}}
type Erase<T> = u256
type OuterConst<const N: usize, T = Erase<Bounded<1>>> = u256

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let n: usize = 1
        let _ = OuterConst<n>
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_const_pending",
        &const_nested_src(generated_limits_zero),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_const_bad",
        &const_nested_src("mod limits { pub const MAX: usize = 0 }"),
    );
    assert_eq!(codes, vec!["8-0090", "8-0093"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "nested_erased_const_ok",
        &const_nested_src("mod limits { pub const MAX: usize = 2 }"),
    );
    assert!(codes.is_empty(), "{formatted}");

    let const_static_operand_src = |limits_mod: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item, empty}}
use core::reflect::Reflect

{limits_mod}

struct Bounded<const N: usize>
where
    N <= limits::MAX
{{}}
type Erase<T> = u256
type OuterConstArg<const N: usize, T> = u256

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let n: usize = 1
        let _ = OuterConstArg<n, Erase<Bounded<1>>>
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_erased_const_pending",
        &const_static_operand_src(generated_limits_zero),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_erased_const_bad",
        &const_static_operand_src("mod limits { pub const MAX: usize = 0 }"),
    );
    assert_eq!(codes, vec!["8-0090", "8-0093"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "static_operand_erased_const_ok",
        &const_static_operand_src("mod limits { pub const MAX: usize = 2 }"),
    );
    assert!(codes.is_empty(), "{formatted}");

    // 3. Definite RHS failure beats pending alias bound.
    let mixed_src = format!(
        r#"
use core::derive::Derive
use core::meta::{{Code, Generate, Item, Where, empty}}
use core::reflect::Reflect

trait Unsatisfied {{}}
trait Marker {{}}
struct Plain {{}}
{pending_derive}

struct Pos<const N: usize>
where
    N > 0
{{}}
type Mixed<T: Marker> = Pos<0>

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let t: Type = Plain
        let _ = Mixed<t>
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
    );
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "mixed_rhs_beats_pending", &mixed_src);
    assert_eq!(codes, vec!["8-0090", "8-0093"], "{formatted}");

    // 4. Composite RHS with pending component and definite failure in both orders.
    for (name, rhs) in [
        (
            "composite_pending_first",
            "(generated::PendingType, Pos<N>)",
        ),
        (
            "composite_invalid_first",
            "(Pos<N>, generated::PendingType)",
        ),
    ] {
        let composite_src = format!(
            r#"
use core::meta::{{Code, Generate, Item, empty}}
use core::reflect::Reflect

struct MakePending {{}}
impl Generate for MakePending {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{ pub struct PendingType {{}} }}
    }}
}}
pub mod generated with (MakePending)

struct Pos<const N: usize>
where
    N > 0
{{}}
type Mixed<const N: usize> = {rhs}

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let n: usize = 0
        let _ = Mixed<n>
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        );
        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(&mut db, name, &composite_src);
        assert_eq!(codes, vec!["8-0090"], "{name}:\n{formatted}");
    }

    // 5. Captured enclosing generics in local alias bounds (static operand + local default).
    let captured_rel_src = |impl_block: &str, helper_defs: &str, body_expr: &str| {
        format!(
            r#"
use core::derive::Derive
use core::meta::{{Code, Generate, Item, Where, empty}}
use core::reflect::Reflect

trait Unsatisfied {{}}
trait Rel<T> {{}}
struct Plain {{}}
struct RelDerive {{}}
impl Derive<trait Rel<u256>> for RelDerive {{
    fn requires(_ t: Type) -> Code<Where> uses (Reflect) {{ empty<Where>() }}
    fn derive(_ t: Type) -> Code<Item> uses (Reflect) {{ empty<Item>() }}
}}
{impl_block}

{helper_defs}

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let _ = {body_expr}
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let static_helper_defs = r#"
type OuterStatic<const N: usize, A> = u256
fn f_static<T, U: Rel<T>>() -> Type {
    type E<V: Rel<T>> = u256
    let n: usize = 1
    OuterStatic<n, E<U>>
}
"#;
    let default_helper_defs = r#"
fn f_default<T, U: Rel<T>>() -> Type {
    type E<V: Rel<T>> = u256
    type OuterDefault<const N: usize, X: Rel<T>, A = E<X>> = u256
    let n: usize = 1
    OuterDefault<n, U>
}
"#;
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "captured_generic_static_alias_bound_ok",
        &captured_rel_src(
            "impl Rel<u256> for Plain {}",
            static_helper_defs,
            "f_static<u256, Plain>()",
        ),
    );
    assert!(codes.is_empty(), "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "captured_generic_static_alias_bound_pending",
        &captured_rel_src(
            "impl Rel<u256> for Plain with (RelDerive)",
            static_helper_defs,
            "f_static<u256, Plain>()",
        ),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "captured_generic_static_alias_bound_bad",
        &captured_rel_src(
            "impl Rel<u256> for Plain where Plain: Unsatisfied {}",
            static_helper_defs,
            "f_static<u256, Plain>()",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "captured_generic_default_alias_bound_ok",
        &captured_rel_src(
            "impl Rel<u256> for Plain {}",
            default_helper_defs,
            "f_default<u256, Plain>()",
        ),
    );
    assert!(codes.is_empty(), "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "captured_generic_default_alias_bound_pending",
        &captured_rel_src(
            "impl Rel<u256> for Plain with (RelDerive)",
            default_helper_defs,
            "f_default<u256, Plain>()",
        ),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "captured_generic_default_alias_bound_bad",
        &captured_rel_src(
            "impl Rel<u256> for Plain where Plain: Unsatisfied {}",
            default_helper_defs,
            "f_default<u256, Plain>()",
        ),
    );
    assert_eq!(codes, vec!["6-0003", "8-0090"], "{formatted}");

    // 6. Enclosing generic parameter specialized inside a static erased alias application.
    let specialized_static_src = |impl_block: &str| {
        format!(
            r#"
use core::derive::Derive
use core::meta::{{Code, Generate, Item, Where, empty}}
use core::reflect::Reflect

trait Unsatisfied {{}}
trait Marker {{}}
struct Plain {{}}
{impl_block}

type EraseBound<T: Marker> = u256
type OuterStatic<const N: usize, T> = u256
fn helper<T: Marker>() -> Type {{
    let n: usize = 1
    OuterStatic<n, EraseBound<T>>
}}

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let _ = helper<Plain>()
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
        )
    };
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "specialized_static_alias_bound_ok",
        &specialized_static_src("impl Marker for Plain {}"),
    );
    assert!(codes.is_empty(), "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "specialized_static_alias_bound_pending",
        &specialized_static_src(pending_derive),
    );
    assert_eq!(codes, vec!["19-0000"], "{formatted}");
}

#[test]
fn generated_contract_handles_manual_contract_impls_without_panicking() {
    let source = |manual_target: &str| {
        format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect
use std::evm::Contract

struct DeclGen {{}}
impl Generate for DeclGen {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{ pub contract Declared {{}} }}
    }}
}}

pub mod generated with (DeclGen)

pub struct Image {{}}

impl Contract for {manual_target} {{
    type InitArgs = ()
    fn init_code_offset() -> u256 {{ 0 }}
    fn init_code_len() -> u256 {{ 0 }}
}}
"#
        )
    };

    let mut db = DriverDataBase::default();
    let (codes, formatted) =
        collect_all_diags(&mut db, "gen_contract_other_impl_ok", &source("Image"));
    assert!(codes.is_empty(), "{formatted}");

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "gen_contract_dup_impl_err",
        &source("generated::Declared"),
    );
    assert_eq!(codes, vec!["5-0001"], "{formatted}");
    assert!(
        formatted
            .contains("conflicts with the implicit `Contract` implementation for this contract"),
        "{formatted}"
    );
}

#[test]
fn quote_splice_in_attr_arg_value_resolves_cfg_and_hir_attrs() {
    use hir::core::hir_def::{Attr, AttrArgValue, LitKind};

    let source = r#"
use core::meta::{Code, Expr, Generate, Ident, Item, ident_of}
use core::reflect::Reflect

struct CfgGen {}
impl Generate for CfgGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let on_evm: Code<Expr> = quote { "evm" }
        let on_wasm: Code<Expr> = quote { "wasm" }
        let via_scalar = "evm"
        let nested_evm: Code<Expr> = quote { ${via_scalar} }
        let flag_name: Ident = ident_of("always")
        quote {
            #[cfg(target = ${on_evm})]
            #[inline(${flag_name})]
            pub fn evm_code_fn() -> u256 { 1 }

            #[cfg(target = ${via_scalar})]
            pub fn evm_scalar_fn() -> u256 { 2 }

            #[cfg(target = ${nested_evm})]
            pub fn evm_nested_fn() -> u256 { 4 }

            #[cfg(target = ${on_wasm})]
            pub fn wasm_only_fn() -> u256 { 3 }
        }
    }
}

pub mod gated with (CfgGen)

static_assert(gated::evm_code_fn() == 1)
static_assert(gated::evm_scalar_fn() == 2)
static_assert(gated::evm_nested_fn() == 4)
"#;

    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "quote_attr_arg_value_cfg", source);
    assert!(codes.is_empty(), "{formatted}");
    let cfg_url = Url::parse("file:///quote_attr_arg_value_cfg.fe").unwrap();
    let cfg_file = db.workspace().get(&db, &cfg_url).expect("cfg file");
    let cfg_top = db.top_mod(cfg_file);
    assert!(
        cfg_top.all_funcs(&db).iter().all(|f| f
            .name(&db)
            .to_opt()
            .is_none_or(|n| n.data(&db) != "wasm_only_fn")),
        "wasm_only_fn must be excluded on evm target"
    );

    // Verify HIR lowers spliced `#[cfg(target = ${code_expr})]` and bare `#[inline(${ident})]`.
    let url = Url::parse("file:///quote_attr_arg_value_hir.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        url,
        Some(
            r#"
use core::meta::{Code, Expr, Generate, Ident, Item, ident_of}
use core::reflect::Reflect

struct AttrGen {}
impl Generate for AttrGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let on_evm: Code<Expr> = quote { "evm" }
        let flag_name: Ident = ident_of("always")
        quote {
            #[cfg(target = ${on_evm})]
            #[inline(${flag_name})]
            pub fn kept() -> u256 { 1 }
        }
    }
}

pub mod m with (AttrGen)
"#
            .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    let kept = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|f| f.name(&db).to_opt().is_some_and(|n| n.data(&db) == "kept"))
        .expect("kept func");
    let attrs = hir::hir_def::ItemKind::Func(kept)
        .attrs(&db)
        .expect("kept attrs")
        .data(&db);
    let saw_cfg_string = attrs.iter().any(|attr| match attr {
        Attr::Normal(n) => {
            n.path
                .to_opt()
                .is_some_and(|p| p.pretty_print(&db) == "cfg")
                && n.args.iter().any(|arg| {
                    arg.key
                        .to_opt()
                        .is_some_and(|k| k.pretty_print(&db) == "target")
                        && matches!(arg.value, Some(AttrArgValue::Lit(LitKind::String(_))))
                })
        }
        Attr::DocComment(_) => false,
    });
    let saw_inline_ident = attrs.iter().any(|attr| match attr {
        Attr::Normal(n) => {
            n.path
                .to_opt()
                .is_some_and(|p| p.pretty_print(&db) == "inline")
                && n.args.iter().any(|arg| {
                    arg.key
                        .to_opt()
                        .is_some_and(|k| k.pretty_print(&db) == "always")
                        && arg.value.is_none()
                })
        }
        Attr::DocComment(_) => false,
    });
    assert!(saw_cfg_string, "expected lowered String literal on cfg");
    assert!(saw_inline_ident, "expected lowered ident flag on inline");

    // Non-string and complex-expression splices fail closed in `#[cfg(...)]`.
    for (name, expr) in [
        ("quote_attr_bad_bool", "let bad = true"),
        ("quote_attr_bad_ident", "let bad: Ident = ident_of(\"evm\")"),
        (
            "quote_attr_bad_expr",
            "let bad: Code<Expr> = quote { 1 + 2 }",
        ),
        (
            "quote_attr_bad_multi_stmt",
            "let bad: Code<Expr> = quote { let _ = 1\n\"evm\" }",
        ),
        ("quote_attr_bad_neg", "let bad: Code<Expr> = quote { -1 }"),
    ] {
        let bad_src = format!(
            r#"
use core::meta::{{Code, Expr, Generate, Ident, Item, ident_of}}
use core::reflect::Reflect

struct BadGen {{}}
impl Generate for BadGen {{
    fn generate() -> Code<Item> uses (Reflect) {{
        {expr}
        quote {{
            #[cfg(target = ${{bad}})]
            pub fn f() -> u256 {{ 0 }}
        }}
    }}
}}

pub mod bad with (BadGen)
"#
        );
        let mut db = DriverDataBase::default();
        let (codes, formatted) = collect_all_diags(&mut db, name, &bad_src);
        assert!(
            codes == vec!["12-0002"]
                && formatted.contains("invalid `#[cfg]` attribute form")
                && formatted.contains("expected `#[cfg(target ="),
            "expected cfg invalid-form diagnostic for {name}, got codes={codes:?}\n{formatted}"
        );
    }
}

#[test]
fn import_attr_validation_splicing_and_pretty_print() {
    use salsa::Setter;

    // 1. Valid forms, block inheritance, function-level override, reversed key order,
    //    `#[cfg(target = "wasm")]` interaction, and HIR pretty-print round-trip.
    let valid_src = r#"
#[import(module = "Canvas2D")]
extern {
    #[import(name = "fillRect")]
    pub fn fill_rect(_ ctx: u32, _ x: u32)

    #[import(module = "AudioNode", name = "stop")]
    pub fn stop_audio(_ node: u32)

    #[import(name = "clearRect", module = "Canvas2D")]
    pub fn clear_rect(_ ctx: u32)

    pub fn release(_ ctx: u32)
}

#[import(module = "AudioNode")]
extern {
    pub fn release_audio(_ node: u32)
}

#[cfg(target = "wasm")]
#[import(module = "WasmOnly")]
extern {
    pub fn wasm_only(_ x: u32)
}

extern {
    #[import(name = "putchar")]
    pub fn put_char(_ c: i32) -> i32

    pub fn bare_fn(_ x: i32) -> i32
}
"#;
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(&mut db, "import_attr_valid", valid_src);
    assert!(
        codes.is_empty(),
        "expected no diagnostics, got {codes:?}\n{formatted}"
    );

    let url = Url::parse("file:///import_attr_valid.fe").unwrap();
    let file = db.workspace().get(&db, &url).unwrap();
    let top_mod = db.top_mod(file);
    let lookup = |name: &str| {
        top_mod
            .all_funcs(&db)
            .iter()
            .copied()
            .find(|f| f.name(&db).to_opt().is_some_and(|n| n.data(&db) == name))
            .unwrap_or_else(|| panic!("missing func `{name}`"))
            .extern_import(&db)
            .map(|imp| {
                (
                    imp.module.map(|s| s.data(&db).to_string()),
                    imp.name.map(|s| s.data(&db).to_string()),
                )
            })
    };
    assert_eq!(
        lookup("fill_rect"),
        Some((Some("Canvas2D".into()), Some("fillRect".into())))
    );
    assert_eq!(
        lookup("stop_audio"),
        Some((Some("AudioNode".into()), Some("stop".into())))
    );
    assert_eq!(
        lookup("clear_rect"),
        Some((Some("Canvas2D".into()), Some("clearRect".into())))
    );
    assert_eq!(lookup("release"), Some((Some("Canvas2D".into()), None)));
    assert_eq!(
        lookup("release_audio"),
        Some((Some("AudioNode".into()), None))
    );
    assert_eq!(lookup("put_char"), Some((None, Some("putchar".into()))));
    assert_eq!(lookup("bare_fn"), None);
    assert!(
        top_mod.all_funcs(&db).iter().all(|f| f
            .name(&db)
            .to_opt()
            .is_none_or(|n| n.data(&db) != "wasm_only")),
        "cfg(target = \"wasm\") extern block must be excluded on evm"
    );

    let printed = top_mod.pretty_print(&db);
    assert!(
        printed.contains("#[import(module = \"Canvas2D\")]\nextern {\n    #[import(name = \"fillRect\")]\n    pub fn fill_rect("),
        "unexpected pretty_print:\n{printed}"
    );
    assert!(
        printed.contains("#[import(module = \"AudioNode\")]\nextern {\n    pub fn release_audio("),
        "unexpected pretty_print:\n{printed}"
    );
    let mut rt_db = DriverDataBase::default();
    let (rt_codes, rt_diags) = collect_all_diags(&mut rt_db, "import_attr_rt", &printed);
    assert!(
        rt_codes.is_empty(),
        "pretty-printed output must re-check cleanly, got {rt_codes:?}\n{rt_diags}\n{printed}"
    );
    let rt_url = Url::parse("file:///import_attr_rt.fe").unwrap();
    let rt_file = rt_db.workspace().get(&rt_db, &rt_url).unwrap();
    let rt_top = rt_db.top_mod(rt_file);
    let rt_lookup = |name: &str| {
        rt_top
            .all_funcs(&rt_db)
            .iter()
            .copied()
            .find(|f| {
                f.name(&rt_db)
                    .to_opt()
                    .is_some_and(|n| n.data(&rt_db) == name)
            })
            .unwrap()
            .extern_import(&rt_db)
            .map(|imp| {
                (
                    imp.module.map(|s| s.data(&rt_db).to_string()),
                    imp.name.map(|s| s.data(&rt_db).to_string()),
                )
            })
    };
    for name in [
        "fill_rect",
        "stop_audio",
        "clear_rect",
        "release",
        "release_audio",
        "put_char",
        "bare_fn",
    ] {
        assert_eq!(
            rt_lookup(name),
            lookup(name),
            "round-trip mismatch for {name}:\n{printed}"
        );
    }

    // Also verify Wasm target keeps `#[cfg(target = "wasm")] #[import(...)] extern`.
    let mut wasm_db = DriverDataBase::default();
    wasm_db
        .compilation_settings()
        .set_target(&mut wasm_db)
        .to(common::compilation::Target::Wasm);
    let (w_codes, w_diags) = collect_all_diags(&mut wasm_db, "import_attr_wasm_cfg", valid_src);
    assert!(w_codes.is_empty(), "got {w_codes:?}\n{w_diags}");
    let w_top = wasm_db.top_mod(
        wasm_db
            .workspace()
            .get(
                &wasm_db,
                &Url::parse("file:///import_attr_wasm_cfg.fe").unwrap(),
            )
            .unwrap(),
    );
    assert!(
        w_top.all_funcs(&wasm_db).iter().any(|f| f
            .name(&wasm_db)
            .to_opt()
            .is_some_and(|n| n.data(&wasm_db) == "wasm_only")
            && f.extern_import(&wasm_db)
                .and_then(|i| i.module)
                .is_some_and(|m| m.data(&wasm_db) == "WasmOnly")),
        "cfg(target = \"wasm\") extern block must be active on wasm"
    );

    // 2. Quote-spliced `#[import(...)]` and spliced `extern fn` items (nested Concat).
    let gen_src = r#"
use core::meta::{Code, Expr, Item}

pub mod api = {
    let mod_expr: Code<Expr> = quote { "Canvas2D" }
    let mod_scalar = "Canvas2D"
    let nested_name: Code<Expr> = quote { ${"clearRect"} }
    let dyn_name: Code<Expr> = quote { "fillRect" }
    let part1: Code<Item> = quote {
        #[import(name = ${dyn_name})]
        pub fn fill_rect(_ ctx: u32)
    }
    let part2: Code<Item> = quote {
        #[import(name = ${nested_name})]
        pub fn clear_rect(_ ctx: u32)
        #[import(module = "OverrideMod", name = "ping")]
        pub fn ping(_ ctx: u32)
        pub fn release(_ ctx: u32)
    }
    quote {
        #[import(module = ${mod_expr})]
        extern {
            ${part1}
            ${part2}
        }
        #[import(module = ${mod_scalar})]
        extern {
            pub fn scalar_mod(_ ctx: u32)
        }
    }
}
"#;
    let mut gen_db = DriverDataBase::default();
    let (g_codes, g_diags) = collect_all_diags(&mut gen_db, "import_attr_gen", gen_src);
    assert!(g_codes.is_empty(), "got {g_codes:?}\n{g_diags}");
    let g_top = gen_db.top_mod(
        gen_db
            .workspace()
            .get(&gen_db, &Url::parse("file:///import_attr_gen.fe").unwrap())
            .unwrap(),
    );
    let g_lookup = |name: &str| {
        g_top
            .all_funcs(&gen_db)
            .iter()
            .copied()
            .find(|f| {
                f.name(&gen_db)
                    .to_opt()
                    .is_some_and(|n| n.data(&gen_db) == name)
            })
            .unwrap_or_else(|| panic!("missing generated func `{name}`"))
            .extern_import(&gen_db)
            .map(|imp| {
                (
                    imp.module.map(|s| s.data(&gen_db).to_string()),
                    imp.name.map(|s| s.data(&gen_db).to_string()),
                )
            })
    };
    assert_eq!(
        g_lookup("fill_rect"),
        Some((Some("Canvas2D".into()), Some("fillRect".into())))
    );
    assert_eq!(
        g_lookup("clear_rect"),
        Some((Some("Canvas2D".into()), Some("clearRect".into())))
    );
    assert_eq!(
        g_lookup("ping"),
        Some((Some("OverrideMod".into()), Some("ping".into())))
    );
    assert_eq!(g_lookup("release"), Some((Some("Canvas2D".into()), None)));
    assert_eq!(
        g_lookup("scalar_mod"),
        Some((Some("Canvas2D".into()), None))
    );

    // 3. Invalid forms (12-0002), exact count = 1 for `#[unsafe(import(...))]`.
    for (label, src) in [
        ("bare_block", "#[import]\nextern { fn f() }\n"),
        ("empty_block", "#[import()]\nextern { fn f() }\n"),
        ("eq_block", "#[import = \"x\"]\nextern { fn f() }\n"),
        (
            "empty_mod_block",
            "#[import(module = \"\")]\nextern { fn f() }\n",
        ),
        (
            "name_on_block",
            "#[import(name = \"x\")]\nextern { fn f() }\n",
        ),
        (
            "mod_and_name_on_block",
            "#[import(module = \"a\", name = \"b\")]\nextern { fn f() }\n",
        ),
        (
            "dup_key_block",
            "#[import(module = \"a\", module = \"b\")]\nextern { fn f() }\n",
        ),
        (
            "unknown_key_block",
            "#[import(foo = \"bar\")]\nextern { fn f() }\n",
        ),
        ("pos_arg_block", "#[import(\"x\")]\nextern { fn f() }\n"),
        (
            "missing_val_block",
            "#[import(module)]\nextern { fn f() }\n",
        ),
        (
            "int_val_block",
            "#[import(module = 42)]\nextern { fn f() }\n",
        ),
        (
            "bool_val_block",
            "#[import(module = true)]\nextern { fn f() }\n",
        ),
        (
            "ident_val_block",
            "#[import(module = Foo)]\nextern { fn f() }\n",
        ),
        (
            "byte_val_block",
            "#[import(module = b'a')]\nextern { fn f() }\n",
        ),
        (
            "unsafe_block",
            "#[unsafe(import(module = \"a\"))]\nextern { fn f() }\n",
        ),
        ("bare_fn", "extern { #[import]\n fn f() }\n"),
        ("empty_fn", "extern { #[import()]\n fn f() }\n"),
        ("eq_fn", "extern { #[import = \"x\"]\n fn f() }\n"),
        (
            "empty_name_fn",
            "extern { #[import(name = \"\")]\n fn f() }\n",
        ),
        (
            "empty_mod_fn",
            "extern { #[import(module = \"\")]\n fn f() }\n",
        ),
        (
            "dup_name_fn",
            "extern { #[import(name = \"a\", name = \"b\")]\n fn f() }\n",
        ),
        (
            "dup_mod_fn",
            "extern { #[import(module = \"a\", module = \"b\")]\n fn f() }\n",
        ),
        (
            "unknown_key_fn",
            "extern { #[import(foo = \"bar\")]\n fn f() }\n",
        ),
        ("pos_arg_fn", "extern { #[import(\"x\")]\n fn f() }\n"),
        ("missing_val_fn", "extern { #[import(name)]\n fn f() }\n"),
        ("non_str_fn", "extern { #[import(name = 123)]\n fn f() }\n"),
        (
            "unsafe_fn",
            "extern { #[unsafe(import(name = \"a\"))]\n fn f() }\n",
        ),
        (
            "unsafe_malformed_fn",
            "extern {\n    #[unsafe(import(name = \"\"))]\n    fn f()\n}\n",
        ),
    ] {
        let mut bad_db = DriverDataBase::default();
        let (codes, diags) = collect_all_diags(&mut bad_db, label, src);
        assert_eq!(
            codes,
            vec!["12-0002"],
            "case `{label}` expected single 12-0002, got {codes:?}\n{diags}"
        );
    }

    // 4. Duplicate `#[import(...)]` attributes (12-0003).
    for (label, src) in [
        (
            "dup_attr_block",
            "#[import(module = \"a\")]\n#[import(module = \"b\")]\nextern { fn f() }\n",
        ),
        (
            "dup_attr_fn",
            "extern {\n    #[import(name = \"a\")]\n    #[import(name = \"b\")]\n    fn f()\n}\n",
        ),
    ] {
        let mut bad_db = DriverDataBase::default();
        let (codes, diags) = collect_all_diags(&mut bad_db, label, src);
        assert!(
            codes.contains(&"12-0003".to_string()),
            "case `{label}` expected 12-0003, got {codes:?}\n{diags}"
        );
    }

    // 5. Unsupported targets (12-0001).
    for (label, src) in [
        ("free_fn", "#[import(name = \"x\")]\nfn f() {}\n"),
        (
            "method",
            "struct S {}\nimpl S { #[import(name = \"x\")]\n fn m(self) {} }\n",
        ),
        (
            "trait_fn",
            "trait T { #[import(name = \"x\")]\n fn m(self) }\n",
        ),
        ("struct_item", "#[import(module = \"x\")]\nstruct S {}\n"),
        ("enum_item", "#[import(module = \"x\")]\nenum E { A }\n"),
        ("mod_item", "#[import(module = \"x\")]\nmod m {}\n"),
        ("inner_attr", "#![import(module = \"x\")]\n"),
        ("const_item", "#[import(name = \"x\")]\nconst C: u256 = 1\n"),
        ("type_alias", "#[import(name = \"x\")]\ntype T = u256\n"),
        ("trait_item", "#[import(module = \"x\")]\ntrait T {}\n"),
        (
            "impl_item",
            "struct S {}\n#[import(module = \"x\")]\nimpl S {}\n",
        ),
        ("use_item", "#[import(module = \"x\")]\nuse core::mem\n"),
        (
            "for_loop",
            "fn f() { #[import(name = \"x\")]\n for i in 0..1 {} }\n",
        ),
        (
            "struct_field",
            "struct S { #[import(name = \"x\")]\n x: u256 }\n",
        ),
        ("enum_variant", "enum E { #[import(name = \"x\")]\n A }\n"),
        (
            "contract_init",
            "contract C {\n    #[import(name = \"x\")]\n    init() {}\n}\n",
        ),
        (
            "contract_recv_arm",
            "msg M { #[selector = 1]\n Go }\ncontract C {\n    recv M {\n        #[import(name = \"x\")]\n        Go {}\n    }\n}\n",
        ),
    ] {
        let mut bad_db = DriverDataBase::default();
        let (codes, diags) = collect_all_diags(&mut bad_db, label, src);
        assert!(
            codes.contains(&"12-0001".to_string()),
            "case `{label}` expected 12-0001, got {codes:?}\n{diags}"
        );
    }

    // 6. Invalid / empty spliced values fail closed with 12-0002.
    for (label, binding) in [
        ("splice_empty", "let v = \"\""),
        ("splice_bool", "let v = true"),
        ("splice_int", "let v: Code<Expr> = quote { 1 }"),
    ] {
        let src = format!(
            r#"
use core::meta::{{Code, Expr, Item}}
pub mod bad = {{
    {binding}
    quote {{
        #[import(module = ${{v}})]
        extern {{
            fn f()
        }}
    }}
}}
"#
        );
        let mut bad_db = DriverDataBase::default();
        let (codes, diags) = collect_all_diags(&mut bad_db, label, &src);
        assert_eq!(
            codes,
            vec!["12-0002"],
            "case `{label}` expected 12-0002, got {codes:?}\n{diags}"
        );
    }
}

#[test]
fn mod_expr_generate_pure_reflect_closure_and_cfg() {
    let source = r#"
use core::meta::{BindMode, Code, Item, Pat, PatScope, ident_of, with_type_pat}
use core::reflect::{Reflect, field, field_count}

pub struct Seed {
    pub a: u256,
    pub b: u256,
}

fn make_api() -> Code<Item> uses (Reflect) {
    let n: usize = field_count(Seed)
    quote {
        pub const FIELDS: usize = ${n}
    }
}

pub mod inline = quote {
    pub const ANSWER: u256 = 42
}

pub mod api = make_api()

pub mod with_closure = {
    let getter_name = ident_of("sum_fields")
    with_type_pat<Item>(Seed, BindMode::Own, |pat: Code<Pat>, scope: PatScope| {
        let f0 = scope.field(field(Seed, 0))
        let f1 = scope.field(field(Seed, 1))
        quote {
            pub fn ${getter_name}(_ s: Seed) -> u256 {
                let ${pat} = s
                ${f0} + ${f1}
            }
        }
    })
}

#[cfg(target = "wasm")]
pub mod wasm_only = core::meta::fail(core::meta::DiagSite::Call, "must not run on evm")

#[cfg(target = "evm")]
pub mod evm_only = quote {
    pub const ON_EVM: bool = true
}

static_assert(inline::ANSWER == 42)
static_assert(api::FIELDS == 2)
static_assert(with_closure::sum_fields(Seed { a: 10, b: 32 }) == 42)
static_assert(evm_only::ON_EVM)
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///mod_expr_generate_smoke.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let slots = file_generation_requests(&db, file);
    assert_eq!(slots.len(), 4);
    let ingot = file.containing_ingot(&db).expect("standalone ingot");
    let RequestEvalOutcome::Ok(plan) = eval_module_request(&db, ingot, slots[1]) else {
        panic!("expected api module plan");
    };
    assert!(
        !plan.reflected_ingots.is_empty(),
        "expected reflected_ingots evidence to be recorded for mod expr"
    );

    let top_mod = db.top_mod(file);
    let hir_diags = db.run_on_top_mod(top_mod);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn mod_expr_generate_diagnostics_and_effect_isolation() {
    // 1. Type mismatch: `42` instead of `Code<Item>` — reported ONCE, no duplicate wrapper error.
    let mut db = DriverDataBase::default();
    let (codes, formatted) =
        collect_all_diags(&mut db, "mod_expr_type_mismatch", "pub mod bad = 42\n");
    assert_eq!(
        codes.len(),
        1,
        "expected single type mismatch diag:\n{formatted}"
    );
    assert!(
        (formatted.contains("expected `Code<Item>`") || formatted.contains("type mismatch"))
            && !formatted.contains("module generator expression failed"),
        "unexpected type mismatch diag:\n{formatted}"
    );

    // 2. Missing non-compile-time effect.
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "mod_expr_missing_effect",
        r#"
use core::meta::{Code, Item}
pub struct Custom {}
fn needs_custom() -> Code<Item> uses (Custom) {
    core::meta::empty<Item>()
}
pub mod bad = needs_custom()
"#,
    );
    assert!(!codes.is_empty(), "expected missing-effect error");
    assert!(
        formatted.contains("missing effect `Custom`")
            && formatted
                .contains("generated module expressions only receive compile-time root effects"),
        "unexpected missing-effect diag:\n{formatted}"
    );

    // 3. Mutable compile-time effect rejected.
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "mod_expr_mut_assets",
        r#"
use core::asset::Assets
use core::meta::{Code, Item}
fn needs_mut_assets() -> Code<Item> uses (mut Assets) {
    core::meta::empty<Item>()
}
pub mod bad = needs_mut_assets()
"#,
    );
    assert!(!codes.is_empty(), "expected mutable-Assets rejection");
    assert!(
        formatted.contains("Assets") || formatted.contains("missing effect"),
        "unexpected mut-Assets diag:\n{formatted}"
    );

    // 4. Unrelated trait implemented for `CompileTime` must NOT leak into `mod = <expr>`.
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "mod_expr_no_trait_leak",
        r#"
use core::meta::{Code, Item}
use core::reflect::CompileTime
pub trait Sneaky {}
impl Sneaky for CompileTime {}
fn needs_sneaky() -> Code<Item> uses (Sneaky) {
    core::meta::empty<Item>()
}
pub mod bad = needs_sneaky()
"#,
    );
    assert!(
        !codes.is_empty(),
        "unrelated trait on CompileTime must not leak"
    );
    assert!(
        formatted.contains("missing effect `Sneaky`"),
        "unexpected trait-leak diag:\n{formatted}"
    );

    // 5. `core::meta::fail(...)` preserves located user diagnostic.
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "mod_expr_meta_fail",
        r#"
use core::meta::{DiagSite, fail}
pub mod bad = fail(DiagSite::Call, "custom mod error")
"#,
    );
    assert!(!codes.is_empty(), "expected fail() diagnostic");
    assert!(
        formatted.contains("custom mod error"),
        "expected preserved fail() message, got:\n{formatted}"
    );

    // 6. Nested `mod inner = ...` inside generated output rejected.
    let mut db = DriverDataBase::default();
    let (codes, formatted) = collect_all_diags(
        &mut db,
        "mod_expr_nested_rejected",
        r#"
pub mod outer = quote {
    pub mod inner = quote {
        pub const X: u256 = 1
    }
}
"#,
    );
    assert!(!codes.is_empty(), "nested mod expr must be rejected");
    assert!(
        formatted.contains("nested generated module `mod ... = ...`"),
        "unexpected nested-mod diag:\n{formatted}"
    );
}

#[test]
fn mod_expr_generate_rejects_untrusted_dependency_unsafe() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep");
    let app_dir = tmp.path().join("app");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Item}
pub fn unsafe_gen() -> Code<Item> {
    let _x: u256 = unsafe { 1 }
    quote {
        pub const X: u256 = 1
    }
}
"#,
    )
    .unwrap();
    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        "pub mod bad = dep::unsafe_gen()\n",
    )
    .unwrap();

    let mut db = DriverDataBase::default();
    let app_url = Url::from_directory_path(&app_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app ingot");
    let diags = db.run_on_ingot(app_ingot);
    assert!(
        diags.has_errors(&db),
        "untrusted dependency unsafe code must be rejected"
    );
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("unsafe"),
        "expected unsafe trust diagnostic, got:\n{formatted}"
    );
}

#[test]
fn mod_expr_generate_review_regressions() {
    // 1. HIR pretty_print on top-level and nested expression-bodied modules does not panic.
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///mod_expr_pretty_print.fe").unwrap();
    let file = db.workspace().touch(
        &mut db,
        url,
        Some(
            r#"
pub mod top_gen = quote {
    pub const A: u256 = 1
}
pub mod outer {
    pub mod inner_gen = quote {
        pub const B: u256 = 2
    }
}
"#
            .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    let printed = top_mod.pretty_print(&db);
    assert!(printed.contains("mod top_gen = "), "{printed}");
    assert!(printed.contains("mod inner_gen = "), "{printed}");

    // 2. `typed_body_for_body` recovers the generator expression's TypedBody.
    let gen_mod = top_mod
        .children_non_nested(&db)
        .find_map(|item| match item {
            hir::hir_def::ItemKind::Mod(m)
                if m.name(&db)
                    .to_opt()
                    .is_some_and(|n| n.data(&db) == "top_gen") =>
            {
                Some(m)
            }
            _ => None,
        })
        .expect("top_gen module");
    let gen_body = gen_mod.generate_body_item(&db).expect("top_gen body");
    assert!(
        hir::core::semantic::reference::typed_body_for_body(&db, gen_body).is_some(),
        "expected typed_body_for_body to recover ModGenerate body"
    );

    // 3. Warning-only generator body still succeeds (matches `with (Provider)`).
    let mut db = DriverDataBase::default();
    let warn_src = r#"
struct Cell {
    word: u256,
}
impl Cell {
    fn get_mut(mut self) -> mut u256 {
        mut self.word
    }
}
pub mod warned = {
    var cell = Cell { word: 1 }
    var copy = cell.get_mut()
    copy += 1
    quote {
        pub const VAL: u256 = ${copy}
    }
}
static_assert(warned::VAL == 2)
"#;
    let url = Url::parse("file:///mod_expr_warning_ok.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(warn_src.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "warning must not block generation:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let top_mod = db.top_mod(file);
    let hir_diags = db.run_on_top_mod(top_mod);
    let formatted_warn = hir_diags.format_diags(&db);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected error for warning-only mod expr:\n{formatted_warn}"
    );
    assert!(
        formatted_warn.contains("8-0121"),
        "expected warning 8-0121 to be emitted:\n{formatted_warn}"
    );

    // 4. Function-local expression-bodied module with closure (`with_type_pat`) succeeds.
    let mut db = DriverDataBase::default();
    let local_src = r#"
use core::meta::{BindMode, Code, Item, Pat, PatScope, with_type_pat}
use core::reflect::Reflect

pub struct Pair {
    pub x: u256,
    pub y: u256,
}

pub fn host() -> u256 {
    mod local = {
        with_type_pat<Item>(Pair, BindMode::Own, |_pat: Code<Pat>, _scope: PatScope| {
            quote {
                pub const LOCAL_VAL: u256 = 9
            }
        })
    }
    local::LOCAL_VAL
}

static_assert(host() == 9)
"#;
    let (codes, formatted) = collect_all_diags(&mut db, "mod_expr_func_local_closure", local_src);
    assert!(
        codes.is_empty(),
        "function-local mod expr with closure should succeed:\n{formatted}"
    );

    // 5. Semantic access error inside generator body reports the original actionable
    //    diagnostic without a duplicate generic wrapper error.
    let mut db = DriverDataBase::default();
    let access_src = r#"
use core::meta::{Code, Item}
struct Linear {
    x: u256,
}
impl Linear {
    fn get(self) -> u256 {
        self.x
    }
}
fn take(_ v: own Linear, _ k: u256) -> u256 {
    v.x + k
}
pub mod bad = {
    let v = Linear { x: 1 }
    let _a = take(v, v.get())
    core::meta::empty<Item>()
}
"#;
    let (codes, formatted) = collect_all_diags(&mut db, "mod_expr_access_error", access_src);
    assert!(
        codes.iter().any(|c| c == "16-0002"),
        "expected semantic access error 16-0002, got codes={codes:?}:\n{formatted}"
    );
    assert!(
        !formatted.contains("body failed semantic checks before const evaluation"),
        "expected original semantic access diagnostic without generic wrapper:\n{formatted}"
    );

    // 6. Function-local expression-bodied module followed on the next line by a `with`
    //    effect-provider expression parses and evaluates cleanly.
    let mut db = DriverDataBase::default();
    let next_line_with_src = r#"
fn read_effect() -> u256 uses (v: u256) {
    v
}

pub fn host() -> u256 {
    mod m = quote {
        pub const X: u256 = 41
    }
    with (u256 = 1) {
        m::X + read_effect()
    }
}

static_assert(host() == 42)
"#;
    let (codes, formatted) =
        collect_all_diags(&mut db, "mod_expr_next_line_with_expr", next_line_with_src);
    assert!(
        codes.is_empty(),
        "next-line `with (...) {{ ... }}` after function-local mod expr should succeed:\n{formatted}"
    );
}

#[test]
fn open_non_nominal_trait_goals_resolve_during_module_generation() {
    // min5: unsuffixed integer literal unified by annotated closure during mod expr evaluation.
    check_reflection_request(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
fn apply<A: Copy, F: Fn(A) -> A>(_ n: A, _ f: F) -> A uses F::E {
    f(n)
}
fn check() -> Code<Item> {
    let visit = |n: usize| n
    let _ = apply(7, visit)
    empty<Item>()
}
pub mod witness = check()
"#,
        None,
    );

    // min6: explicit cast control.
    check_reflection_request(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
fn apply<A: Copy, F: Fn(A) -> A>(_ n: A, _ f: F) -> A uses F::E {
    f(n)
}
fn check() -> Code<Item> {
    let visit = |n: usize| n
    let _ = apply(7 as usize, visit)
    empty<Item>()
}
pub mod witness = check()
"#,
        None,
    );

    // min7: without generated module request.
    check_reflection_request(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
fn apply<A: Copy, F: Fn(A) -> A>(_ n: A, _ f: F) -> A uses F::E {
    f(n)
}
fn check() -> Code<Item> {
    let visit = |n: usize| n
    let _ = apply(7, visit)
    empty<Item>()
}
"#,
        None,
    );

    // min3: fold with Reflect and unsuffixed integer literals.
    check_reflection_request(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
use core::reflect::{Reflect, type_eq}
fn fold<A: Copy, F: Fn(A, Type) -> A>(_ subject: Type, _ n: A, _ f: F) -> A uses (Reflect, F::E) {
    f(n, subject)
}
pub mod left { pub struct Read {} }
pub mod right { pub struct Read {} }
type Ordered = (right::Read, left::Read)
type Single = (left::Read,)
type Empty = ()

fn check() -> Code<Item> uses (Reflect) {
    let visit = |n: usize, t: Type| {
        if type_eq(t, left::Read) { n * 10 + 1 } else { n * 10 + 2 }
    }
    let _ = fold(Empty, 7, visit)
    let _ = fold(Single, 0, visit)
    let _ = fold(Ordered, 0, visit)
    empty<Item>()
}

pub mod witness = check()
"#,
        None,
    );

    // Closure + general var (Option::None unified by |o: Option<bool>| o).
    check_reflection_request(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
fn apply<A: Copy, F: Fn(A) -> A>(_ x: A, _ f: F) -> A uses F::E {
    f(x)
}
fn check() -> Code<Item> {
    let visit = |o: Option<bool>| o
    let _ = apply(Option::None, visit)
    empty<Item>()
}
pub mod witness = check()
"#,
        None,
    );

    // Local function item + unsuffixed integer literal (integral var cannot match a generated nominal).
    check_reflection_request(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
fn apply<A: Copy, F: Fn(A) -> A>(_ x: A, _ f: F) -> A uses F::E {
    f(x)
}
fn id_usize(_ n: usize) -> usize {
    n
}
fn check() -> Code<Item> {
    let _ = apply(7, id_usize)
    empty<Item>()
}
pub mod witness = check()
"#,
        None,
    );

    // Local trait + unsuffixed integer literal.
    check_reflection_request(
        r#"
use core::meta::{Code, Item, empty}
pub trait Handler<T> {
    fn handle(self, _ x: T) -> T
}
pub struct MyHandler {}
impl Handler<usize> for MyHandler {
    fn handle(self, _ x: usize) -> usize {
        x
    }
}
fn apply_handler<T, H: Handler<T>>(_ x: T, _ h: H) -> T {
    h.handle(x)
}
fn check() -> Code<Item> {
    let _ = apply_handler(7, MyHandler {})
    empty<Item>()
}
pub mod witness = check()
"#,
        None,
    );

    // Unconstrained id(7) with A: Copy reports 8-0031 (type annotation needed), not 19-0000.
    let mut db = DriverDataBase::default();
    let unconstrained_src = r#"
use core::meta::{Code, Item, empty}
fn id<A: Copy>(_ x: A) -> A {
    x
}
fn check() -> Code<Item> {
    let _ = id(7)
    empty<Item>()
}
pub mod witness = check()
"#;
    let url = Url::parse("file:///unconstrained_int_copy.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(unconstrained_src.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    let hir_diags = db.run_on_top_mod(db.top_mod(file)).finalize(&db);
    let gen_fmt = db.format_complete_diagnostics(&gen_diags);
    let hir_fmt = db.format_complete_diagnostics(&hir_diags);
    assert!(
        gen_diags
            .iter()
            .all(|d| d.error_code.to_string() != "19-0000")
            && hir_diags
                .iter()
                .all(|d| d.error_code.to_string() != "19-0000"),
        "expected no 19-0000 for unconstrained id(7), got gen:\n{gen_fmt}\nhir:\n{hir_fmt}"
    );
    assert!(
        hir_diags
            .iter()
            .any(|d| d.error_code.to_string() == "8-0031"),
        "expected 8-0031 for unconstrained id(7), got gen:\n{gen_fmt}\nhir:\n{hir_fmt}"
    );

    // Closure returning an unsuffixed integer literal through an associated type projection
    // (T: Pick<F::Out> where F is || 7) still resolves cleanly.
    check_reflection_request(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
pub struct Target {}
pub trait Pick<U> {
    fn tag() -> bool
}
impl Pick<usize> for Target {
    fn tag() -> bool {
        true
    }
}
fn pick_out<T, F: Fn() -> _>(_ target: T, _ f: F) -> bool
    where T: Pick<F::Out>
{
    <T as Pick<F::Out>>::tag()
}
fn check() -> Code<Item> {
    core::assert(pick_out(Target {}, || 7))
    empty<Item>()
}
pub mod witness = check()
"#,
        None,
    );
}

#[test]
fn pending_generated_modules_still_block_potentially_matching_open_goals() {
    // 1. Local trait + general var (Option::None).
    assert_generation_waits(
        r#"
use core::meta::{Code, Item, empty}
pub struct Target {}
pub trait Codec<T> {
    fn tag(self, _ x: T) -> usize
}
impl Codec<Option<bool>> for Target {
    fn tag(self, _ x: Option<bool>) -> usize { 1 }
}
fn call<T, C: Codec<T>>(_ c: C, _ x: T) -> usize { c.tag(x) }
fn check() -> Code<Item> {
    let _ = call(Target {}, Option::None)
    empty<Item>()
}
pub mod witness = check()
"#
        .to_string(),
    );

    // 2. External trait (core::functional::Fn) + local struct Self + general var (Option::None).
    assert_generation_waits(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
pub struct LocalFn {}
fn call<A, F: Fn(A) -> A>(_ f: F, _ x: A) -> A uses F::E { f(x) }
fn check() -> Code<Item> {
    let _ = call(LocalFn {}, Option::None)
    empty<Item>()
}
pub mod witness = check()
"#
        .to_string(),
    );

    // 3. Local trait + unsuffixed integer literal + competing authored impl generated::Alias<u16>.
    assert_generation_waits(generated_source(
        "let _ = apply_handler(7, MyHandler {})",
        r#"
pub trait Handler<T> {
    fn handle(self, _ x: T) -> T
}
pub struct MyHandler {}
impl Handler<usize> for MyHandler {
    fn handle(self, _ x: usize) -> usize { x }
}
impl generated::Alias<u16> for MyHandler {
    fn handle(self, _ x: u16) -> u16 { x }
}
fn apply_handler<T, H: Handler<T>>(_ x: T, _ h: H) -> T { h.handle(x) }
"#,
        "pub use ingot::Handler as Alias",
    ));

    // 4. Nested subgoal: Option::None passed to need_copy<T: Copy> (?T0: Copy must wait).
    assert_generation_waits(
        r#"
use core::meta::{Code, Item, empty}
fn need_copy<T: Copy>(_ x: T) {}
fn check() -> Code<Item> {
    need_copy(Option::None)
    empty<Item>()
}
pub mod witness = check()
"#
        .to_string(),
    );

    // 5. Local function item recovered via compile-time type expression can receive a generated
    //    external-trait impl, so open general args must remain pending.
    assert_generation_waits(
        r#"
use core::ops::Eq
use core::meta::{Code, Item}
pub fn f() {}
fn ty_of<T>(_ x: T) -> Type { T }
pub type F = ty_of(f)
impl Eq<Option<bool>> for F { fn eq(self, _ other: Option<bool>) -> bool { true } }
fn pick<T, C: Eq<T>>(_ c: C, _ x: T) -> bool { c.eq(x) }
fn check() -> Code<Item> {
    core::assert(pick(f, Option::None))
    quote { pub struct Fresh {}
        impl core::ops::Eq<Option<Fresh>> for ingot::F {
            fn eq(self, _ other: Option<Fresh>) -> bool { false }
        } }
}
pub mod witness = check()
"#
        .to_string(),
    );

    // 6. Local function item + Option::None under Fn also waits while generated modules are pending.
    assert_generation_waits(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
fn apply<A: Copy, F: Fn(A) -> A>(_ x: A, _ f: F) -> A uses F::E {
    f(x)
}
fn id_opt(_ o: Option<bool>) -> Option<bool> {
    o
}
fn check() -> Code<Item> {
    let _ = apply(Option::None, id_opt)
    empty<Item>()
}
pub mod witness = check()
"#
        .to_string(),
    );

    // 7. Generic local function item passed as a callable whose type parameter is an open general var.
    assert_generation_waits(
        r#"
use core::functional::Fn
use core::meta::{Code, Item, empty}
fn apply<A: Copy, F: Fn(A) -> A>(_ x: A, _ f: F) -> A uses F::E {
    f(x)
}
fn my_id<T: Copy>(_ x: T) -> T {
    x
}
fn check() -> Code<Item> {
    let _ = apply(7 as usize, my_id)
    empty<Item>()
}
pub mod witness = check()
"#
        .to_string(),
    );

    // 8. Hidden general variable inside a closure's return type referenced through an impl
    //    subgoal projection (T: Pick<F::Out> where F is || Option::None) must stay pending.
    assert_generation_waits(
        r#"
use core::functional::Fn
use core::meta::{Code, Item}
pub struct Target {}
pub trait Pick<U> {
    fn tag() -> bool
}
impl Pick<Option<bool>> for Target {
    fn tag() -> bool {
        true
    }
}
pub trait Gate<T> {
    fn run() -> bool
}
impl<T, F: Fn() -> _> Gate<F> for T
    where T: Pick<F::Out>
{
    fn run() -> bool {
        <T as Pick<F::Out>>::tag()
    }
}
fn invoke<T, G: Gate<T>>(_ t: T, _ g: G) -> bool {
    <G as Gate<T>>::run()
}
fn check() -> Code<Item> {
    core::assert(invoke(|| Option::None, Target {}))
    quote {
        pub struct Fresh {}
        impl ingot::Pick<Option<Fresh>> for ingot::Target {
            fn tag() -> bool {
                false
            }
        }
    }
}
pub mod witness = check()
"#
        .to_string(),
    );

    // 9. Hidden general variable captured by a closure and returned through an impl subgoal
    //    projection (let x = Option::None; invoke(|| x, Target {})) must stay pending.
    assert_generation_waits(
        r#"
use core::functional::Fn
use core::meta::{Code, Item}
pub struct Target {}
pub trait Pick<U> {
    fn tag() -> bool
}
impl Pick<Option<bool>> for Target {
    fn tag() -> bool {
        true
    }
}
pub trait Gate<T> {
    fn run() -> bool
}
impl<T, F: Fn() -> _> Gate<F> for T
    where T: Pick<F::Out>
{
    fn run() -> bool {
        <T as Pick<F::Out>>::tag()
    }
}
fn invoke<T, G: Gate<T>>(_ t: T, _ g: G) -> bool {
    <G as Gate<T>>::run()
}
fn check() -> Code<Item> {
    let x = Option::None
    core::assert(invoke(|| x, Target {}))
    quote {
        pub struct Fresh {}
        impl ingot::Pick<Option<Fresh>> for ingot::Target {
            fn tag() -> bool {
                false
            }
        }
    }
}
pub mod witness = check()
"#
        .to_string(),
    );
}
