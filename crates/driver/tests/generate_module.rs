use std::collections::BTreeSet;

use common::{InputDb, diagnostics::CompleteDiagnostic, file::File, stdlib::is_embedded_builtin};
use fe_driver::DriverDataBase;
use hir::{
    analysis::{analysis_pass::GenerationDiag, diagnostics::DiagnosticVoucher},
    core::generation::{
        RequestEvalOutcome, eval_derive_interface, eval_module_request, file_generation_requests,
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
        .map(|d| GenerationDiag(d.clone()).to_complete(db))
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
                    .map(|d| GenerationDiag(d.clone()).to_complete(db)),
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
fn where_hole_cond_let_and_type_param_const_shadow_regressions() {
    let source = r#"
use core::meta::{Code, Generate, Item, Where, ident_of}
use core::reflect::Reflect

pub struct Boxed<T> {
    pub value: T,
}

pub enum Opt {
    None,
    Some(u256),
}

pub trait Mark {
    fn tag() -> u256
}

pub struct Good {}
impl Mark for Good {
    fn tag() -> u256 { 7 }
}

pub struct QuoteLoweringGen<const N: usize> {}

impl<const N: usize> Generate for QuoteLoweringGen<N> {
    fn generate() -> Code<Item> uses (Reflect) {
        let t = ident_of([84])
        let w: Code<Where> = quote { where ${t}: Mark }
        quote {
            // Non-spread `where ${w}` splice must lower and enforce its predicate.
            pub fn with_where<T>() -> u256 where ${w} {
                T::tag()
            }

            // `if let` and `while let` bind `N`, shadowing captured `const N`.
            pub fn cond_let_shadow(_ opt: Opt) -> u256 {
                var acc: u256 = 0
                if let Opt::Some(N) = opt && N > 0 {
                    acc += N
                }
                var cur = opt
                while let Opt::Some(N) = cur {
                    acc += N
                    cur = Opt::None
                }
                acc
            }

            // Type parameter `N` in `Boxed<N>` is not rewritten to captured `const N`.
            pub struct Wrap<N> {
                pub inner: Boxed<N>,
            }
        }
    }
}

pub mod m_where with (QuoteLoweringGen<4>)
static_assert(m_where::with_where<Good>() == 7)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///where_hole_positive.fe").unwrap();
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
    drop(hir_diags);

    // Negative check: calling `with_where<Bad>()` without `impl Mark for Bad` must fail.
    let neg_source = format!(
        "{source}\npub struct Bad {{}}\npub fn call_bad() -> u256 {{ m_where::with_where<Bad>() }}\n"
    );
    let neg_url = Url::parse("file:///where_hole_negative.fe").unwrap();
    let neg_file = db.workspace().touch(&mut db, neg_url, Some(neg_source));
    let neg_gen_diags = file_gen_diags(&db, neg_file);
    assert!(
        neg_gen_diags.is_empty(),
        "unexpected gen diags on negative where test:\n{}",
        db.format_complete_diagnostics(&neg_gen_diags)
    );
    let neg_hir_diags = db.run_on_top_mod(db.top_mod(neg_file));
    assert!(
        neg_hir_diags.has_errors(&db),
        "expected missing trait bound error when calling `with_where<Bad>()`"
    );
}

#[test]
fn attr_reflection_ident_eq_variant_vis_and_located_fail() {
    // 1. Attribute reflection on Type, Field, Variant + doc-comment exclusion + ident_eq + non-nominal 0.
    let attr_src = r#"
use core::meta::{Code, Expr, Generate, Item, ident_eq, ident_of}
use core::reflect::{
    AttrValueKind, Reflect, attr_arg_count, attr_arg_has_key, attr_arg_key, attr_arg_value_bool,
    attr_arg_value_ident, attr_arg_value_int, attr_arg_value_kind, attr_arg_value_str, attr_name,
    attr_value_bool, attr_value_ident, attr_value_int, attr_value_kind, attr_value_str, field,
    field_attr, field_attr_count, type_attr, type_attr_count, variant, variant_attr,
    variant_attr_count,
}

/// Doc comment must be excluded from reflection.
#[tag = "hello"]
#[ver = 7]
#[flag = true]
#[mode = fast]
#[opts(indexed, max = 100, label = "ok", active = false, fmt = raw, 1 + 2)]
pub struct Annotated {
    /// Field doc excluded.
    #[marker]
    pub id: u256,
}

pub enum Msg {
    /// Variant doc excluded.
    #[selector = 42]
    Ping { pub x: u256 },
}

pub struct AttrCheckGen {}
impl Generate for AttrCheckGen {
    fn generate() -> Code<Item> uses (Reflect) {
        // Non-nominal type returns 0 attributes.
        core::assert(type_attr_count(u256) == 0)
        core::assert(type_attr_count(Annotated) == 5)

        let a0 = type_attr(Annotated, 0)
        core::assert(ident_eq(attr_name(a0), ident_of([116, 97, 103])))
        core::assert(attr_name(a0) == ident_of([116, 97, 103]))
        core::assert(attr_value_kind(a0) == AttrValueKind::Str)
        let tag_lit: Code<Expr> = attr_value_str(a0)

        let a1 = type_attr(Annotated, 1)
        core::assert(attr_value_kind(a1) == AttrValueKind::Int)
        let ver: u256 = attr_value_int(a1)
        core::assert(ver == 7)

        let a2 = type_attr(Annotated, 2)
        core::assert(attr_value_kind(a2) == AttrValueKind::Bool)
        core::assert(attr_value_bool(a2))

        let a3 = type_attr(Annotated, 3)
        core::assert(attr_value_kind(a3) == AttrValueKind::Ident)
        core::assert(attr_value_ident(a3) == ident_of([102, 97, 115, 116]))

        let a4 = type_attr(Annotated, 4)
        core::assert(attr_value_kind(a4) == AttrValueKind::None)
        core::assert(attr_arg_count(a4) == 6)
        core::assert(attr_arg_has_key(a4, 0))
        core::assert(attr_arg_value_kind(a4, 0) == AttrValueKind::None)
        core::assert(attr_arg_value_kind(a4, 1) == AttrValueKind::Int)
        core::assert(attr_arg_value_int(a4, 1) == 100)
        core::assert(attr_arg_value_kind(a4, 2) == AttrValueKind::Str)
        let _lbl: Code<Expr> = attr_arg_value_str(a4, 2)
        core::assert(attr_arg_value_kind(a4, 3) == AttrValueKind::Bool)
        core::assert(!attr_arg_value_bool(a4, 3))
        core::assert(attr_arg_value_kind(a4, 4) == AttrValueKind::Ident)
        core::assert(attr_arg_value_ident(a4, 4) == ident_of([114, 97, 119]))
        core::assert(!attr_arg_has_key(a4, 5))
        core::assert(attr_arg_value_kind(a4, 5) == AttrValueKind::Opaque)
        core::assert(attr_arg_key(a4, 1) == ident_of([109, 97, 120]))

        let f0 = field(Annotated, 0)
        core::assert(field_attr_count(f0) == 1)
        let fa0 = field_attr(f0, 0)
        core::assert(attr_name(fa0) == ident_of([109, 97, 114, 107, 101, 114]))

        let v0 = variant(Msg, 0)
        core::assert(variant_attr_count(v0) == 1)
        let va0 = variant_attr(v0, 0)
        core::assert(attr_value_int(va0) == 42)

        quote {
            pub const VER: u256 = ${ver}
            pub fn tag_str() -> String<5> { ${tag_lit} }
        }
    }
}

pub mod attr_out with (AttrCheckGen)
static_assert(attr_out::VER == 7)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///attr_reflection.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(attr_src.to_string()));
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
    drop(hir_diags);

    // 2. Located `DiagSite::Attr` failure in `Derive` with call-expression secondary label.
    let fail_src = r#"
use core::derive::Derive
use core::meta::{Code, DiagSite, Item, fail}
use core::reflect::{Reflect, field, field_attr, field_attr_count}

pub trait Check {}
pub struct RejectAttr {}
impl Derive<trait Check> for RejectAttr {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let f = field(subject, 0)
        if field_attr_count(f) > 0 {
            let a = field_attr(f, 0)
            fail(DiagSite::Attr(a), [98, 97, 100, 32, 97, 116, 116, 114])
        }
        core::meta::empty<Item>()
    }
}

pub struct Bad {
    #[forbidden]
    pub x: u256,
}

impl Check for Bad with (RejectAttr)
"#;
    let url2 = Url::parse("file:///located_fail.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(fail_src.to_string()));
    let gen_diags2 = file_gen_diags(&db, file2);
    assert!(!gen_diags2.is_empty(), "expected located fail diagnostic");
    let formatted = db.format_complete_diagnostics(&gen_diags2);
    assert!(
        formatted.contains("bad attr") && formatted.contains("#[forbidden]"),
        "expected diagnostic anchored at `#[forbidden]` with message `bad attr`, got:\n{formatted}"
    );
    assert!(
        formatted.contains("while expanding this derive request"),
        "expected request-header secondary label, got:\n{formatted}"
    );
    assert!(
        formatted.contains("reported here") && formatted.contains("fail(DiagSite::Attr(a)"),
        "expected secondary label anchored at `fail(...)` call expression, got:\n{formatted}"
    );

    // 3. Enum record-variant field visibility filtering.
    let var_vis_src = r#"
use core::reflect::{Reflect, variant, variant_field_count}

mod secret_mod {
    pub enum Hidden {
        Rec { pub visible: u256, private_f: u256 },
    }
}

const VISIBLE_COUNT: usize uses (Reflect) = variant_field_count(variant(secret_mod::Hidden, 0))
static_assert(VISIBLE_COUNT == 1)
const DESCRIBED: usize uses (Reflect) = core::reflect::describe(secret_mod::Hidden).variants[0].field_count
static_assert(DESCRIBED == VISIBLE_COUNT)
"#;
    let url3 = Url::parse("file:///variant_field_vis.fe").unwrap();
    let file3 = db
        .workspace()
        .touch(&mut db, url3, Some(var_vis_src.to_string()));
    let gen_diags3 = file_gen_diags(&db, file3);
    assert!(
        gen_diags3.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags3)
    );
    let hir_diags3 = db.run_on_top_mod(db.top_mod(file3));
    assert!(
        !hir_diags3.has_errors(&db),
        "unexpected HIR diags:\n{}",
        hir_diags3.format_diags(&db)
    );
}

#[test]
fn implements_trait_membership_reflection_and_soundness_guards() {
    // 1. Ground positive and negative `implements<P>` queries in `const` and `Derive`.
    let ground_src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{Reflect, implements}

pub trait Mark {}
pub struct Yes {}
pub struct No {}
impl Mark for Yes {}

const YES_IMPL: bool uses (Reflect) = implements<trait Mark>(Yes)
const NO_IMPL: bool uses (Reflect) = implements<trait Mark>(No)
static_assert(YES_IMPL)
static_assert(!NO_IMPL)

pub trait Score {
    fn score() -> u256
}
pub struct ScoreDerive {}
impl Derive<trait Score> for ScoreDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        if implements<trait Mark>(subject) {
            quote { fn score() -> u256 { 10 } }
        } else {
            quote { fn score() -> u256 { 1 } }
        }
    }
}

impl Score for Yes with (ScoreDerive)
impl Score for No with (ScoreDerive)

const CHECK_SCORES: bool = Yes::score() == 10 && No::score() == 1
static_assert(CHECK_SCORES)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///implements_ground.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url, Some(ground_src.to_string()));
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
    drop(hir_diags);

    // 2. Open generic parameter in `implements<P>(Wrap<T>)` must fail (never return `false`).
    let open_param_src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{Reflect, implements}

pub trait Mark {}
pub trait Check {}
pub struct Wrap<T> { pub x: T }

pub struct BadOpenImplDerive {}
impl Derive<trait Check> for BadOpenImplDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>(subject)
        core::meta::empty<Item>()
    }
}

impl<T> Check for Wrap<T> with (BadOpenImplDerive)
"#;
    let url2 = Url::parse("file:///implements_open_param.fe").unwrap();
    let file2 = db
        .workspace()
        .touch(&mut db, url2, Some(open_param_src.to_string()));
    let gen_diags2 = file_gen_diags(&db, file2);
    assert!(
        !gen_diags2.is_empty(),
        "expected error when `implements` is called on open generic subject `Wrap<T>`"
    );
    let formatted2 = db.format_complete_diagnostics(&gen_diags2);
    assert!(
        formatted2.contains("fully concrete type"),
        "expected concrete-type error, got:\n{formatted2}"
    );

    // 3. Direct pending `Derive::requires` rejection in `Stage::InterfaceInput`.
    let pending_direct_src = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item, Where}
use core::reflect::{Reflect, implements}

pub trait Other {}
pub trait Mark {}
pub struct Wrap<T> { pub x: T }
pub struct NoOther {}

pub struct DeriveWithRequires {}
impl Derive<trait Mark> for DeriveWithRequires {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        quote { where T: Other }
    }
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        core::meta::empty<Item>()
    }
}

impl<T> Mark for Wrap<T> with (DeriveWithRequires)

pub struct ProbeDirectGen {}
impl Generate for ProbeDirectGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>(Wrap<NoOther>)
        core::meta::empty<Item>()
    }
}

pub mod probe_direct with (ProbeDirectGen)
"#;
    let url3 = Url::parse("file:///implements_pending_derive_direct.fe").unwrap();
    let file3 = db
        .workspace()
        .touch(&mut db, url3, Some(pending_direct_src.to_string()));
    let gen_diags3 = file_gen_diags(&db, file3);
    assert!(
        !gen_diags3.is_empty(),
        "expected error for `implements` matching a pending derive with unsettled `requires`"
    );
    let formatted3 = db.format_complete_diagnostics(&gen_diags3);
    assert!(
        formatted3.contains("unsettled `requires` bounds"),
        "expected unsettled requires error, got:\n{formatted3}"
    );

    // 4. Subgoal pending `Derive::requires` rejection in `Stage::InterfaceInput`.
    let url4 = Url::parse("file:///implements_pending_derive_subgoal.fe").unwrap();
    let file4 = db
        .workspace()
        .touch(&mut db, url4, Some(PENDING_SUBGOAL.to_string()));
    let gen_diags4 = file_gen_diags(&db, file4);
    assert!(
        !gen_diags4.is_empty(),
        "expected error for `implements` subgoal reaching a pending derive with unsettled `requires`"
    );
    let formatted4 = db.format_complete_diagnostics(&gen_diags4);
    assert!(
        formatted4.contains("unsettled `requires` bounds"),
        "expected unsettled requires subgoal error, got:\n{formatted4}"
    );

    // 6. Ambiguous trait resolution (`NeedsConfirmation`) rejection.
    let ambig_src = r#"
use core::reflect::{Reflect, implements}

pub trait Amb {}
pub struct Target {}
impl<T> Amb for T {}
impl Amb for Target {}

const AMBIG: bool uses (Reflect) = implements<trait Amb>(Target)
"#;
    let url6 = Url::parse("file:///implements_ambiguous.fe").unwrap();
    let file6 = db
        .workspace()
        .touch(&mut db, url6, Some(ambig_src.to_string()));
    let _ = file_gen_diags(&db, file6);
    let hir_diags6 = db.run_on_top_mod(db.top_mod(file6));
    let formatted6 = hir_diags6.format_diags(&db);
    assert!(
        hir_diags6.has_errors(&db)
            && formatted6.contains("ambiguous or incomplete trait resolution"),
        "expected ambiguous trait resolution error, got:\n{formatted6}"
    );
    drop(hir_diags6);

    // 7. Unnormalized associated type in `implements<P>` rejected as non-concrete.
    let assoc_src = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{Reflect, field, field_ty, implements}

pub trait HasAssoc {
    type Out
}
pub trait Mark {}
pub trait Check {}
pub struct AssocWrap<T: HasAssoc> {
    pub x: T::Out,
}

pub struct AssocCheckDerive {}
impl Derive<trait Check> for AssocCheckDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let f = field(subject, 0)
        let _ = implements<trait Mark>(field_ty(f))
        core::meta::empty<Item>()
    }
}

impl<T: HasAssoc> Check for AssocWrap<T> with (AssocCheckDerive)
"#;
    let url7 = Url::parse("file:///implements_unnormalized_assoc.fe").unwrap();
    let file7 = db
        .workspace()
        .touch(&mut db, url7, Some(assoc_src.to_string()));
    let gen_diags7 = file_gen_diags(&db, file7);
    assert!(
        db.format_complete_diagnostics(&gen_diags7)
            .contains("`implements` requires a fully concrete type"),
        "{}",
        db.format_complete_diagnostics(&gen_diags7)
    );

    check_cross_ingot_witness("Holder<DepYes>");
}

#[test]
fn generation_dependency_projection_witness() {
    check_cross_ingot_witness("<Holder<DepYes> as Pick>::Out");
}

#[test]
fn provider_unqualified_witness() {
    check_cross_ingot_witness("Holder<DepYes>::Out");
}

#[test]
fn provider_constructed_witness() {
    check_witness(
        "type Get<T: Pick> = T::Out",
        "let t: Type = Holder<DepYes>",
        "Get<t>",
    );
}

fn check_cross_ingot_witness(subject: &str) {
    check_witness("", "", subject);
}

fn check_witness(extra: &str, setup: &str, subject: &str) {
    check_witness_dependency(extra, setup, subject, true);
}

// impl_ingots is a monotone read log of evaluated proofs. Discarding a value
// keeps its witnesses, while skipped code and rejected candidates add none.
fn check_witness_dependency(extra: &str, setup: &str, subject: &str, expect_dep: bool) {
    check_predicate_dependency(extra, setup, "Outer", subject, expect_dep);
}

fn check_predicate_dependency(
    extra: &str,
    setup: &str,
    predicate: &str,
    subject: &str,
    expect_dep: bool,
) {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
use dep_impl::{DepYes, Mark}

pub trait Outer {}
pub struct Holder<T> { pub value: T }
impl<T: Mark> Outer for Holder<T> {}
pub trait Pick { type Out }
impl<T: Mark> Pick for Holder<T> { type Out = bool }
impl Outer for bool {}
EXTRA

pub struct CrossProbeGen {}
impl Generate for CrossProbeGen {
    fn generate() -> Code<Item> uses (Reflect) {
        SETUP
        if implements<trait PREDICATE>(SUBJECT) {
            quote { pub const FOUND: bool = true }
        } else {
            quote { pub const FOUND: bool = false }
        }
    }
}

pub mod cross_probe with (CrossProbeGen)
static_assert(cross_probe::FOUND)
"#
    .replace("PREDICATE", predicate)
    .replace("EXTRA", extra)
    .replace("SETUP", setup)
    .replace("SUBJECT", subject);
    check_request_dependency(&source, expect_dep);
}

fn check_request_dependency(source: &str, expect_dep: bool) {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep_impl");
    let app_dir = tmp.path().join("app_probe");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep_impl\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
pub trait Mark {}
pub struct DepYes {}
impl Mark for DepYes {}
"#,
    )
    .unwrap();
    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_probe\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_impl = { path = \"../dep_impl\" }\n",
    )
    .unwrap();
    std::fs::write(app_dir.join("src/lib.fe"), source).unwrap();
    let dep_url = Url::from_directory_path(&dep_dir).unwrap();
    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut cross_db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut cross_db, &app_url));
    let cross_gen_diags = ingot_gen_diags(&cross_db, &app_url);
    assert!(
        cross_gen_diags.is_empty(),
        "unexpected cross-ingot gen diags:\n{}",
        cross_db.format_complete_diagnostics(&cross_gen_diags)
    );
    let app_ingot = cross_db
        .workspace()
        .containing_ingot(&cross_db, app_url.clone())
        .expect("app_probe ingot");
    let lib_url = Url::from_file_path(app_dir.join("src/lib.fe")).unwrap();
    let lib_file = cross_db
        .workspace()
        .get(&cross_db, &lib_url)
        .expect("app_probe src/lib.fe");
    let slots = file_generation_requests(&cross_db, lib_file);
    let matching_plan = slots.iter().any(|&slot| {
        use common::generation::RequestKind;
        let ingots = match slot.kind {
            RequestKind::Module => match eval_module_request(&cross_db, app_ingot, slot) {
                RequestEvalOutcome::Ok(plan) => &plan.impl_ingots,
                _ => return false,
            },
            RequestKind::Derive => match eval_derive_interface(&cross_db, app_ingot, slot) {
                RequestEvalOutcome::Ok(plan) => &plan.impl_ingots,
                _ => return false,
            },
        };
        ingots.contains(&dep_url) == expect_dep && ingots.contains(&app_url)
    });
    assert!(
        matching_plan,
        "expected impl witnesses for {source} to include {app_url}, dependency {dep_url} expected = {expect_dep}"
    );
}

const PENDING_SUBGOAL: &str = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item, Where}
use core::reflect::{Reflect, implements}

pub trait Other {}
pub trait Mark {}
pub trait Outer {}
pub struct Wrap<T> { pub x: T }
pub struct Holder<T> { pub inner: T }
pub struct NoOther {}

pub struct DeriveWithRequires {}
impl Derive<trait Mark> for DeriveWithRequires {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        quote { where T: Other }
    }
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        core::meta::empty<Item>()
    }
}

impl<T> Mark for Wrap<T> with (DeriveWithRequires)
impl<T> Outer for Holder<T> where T: Mark {}

pub struct ProbeSubgoalGen {}
impl Generate for ProbeSubgoalGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Outer>(Holder<Wrap<NoOther>>)
        core::meta::empty<Item>()
    }
}

pub mod probe_subgoal with (ProbeSubgoalGen)
"#;

#[test]
fn implements_unrelated_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub struct NoOther {}",
            "pub struct Ready {}\nimpl Mark for Ready {}",
        )
        .replace("Holder<Wrap<NoOther>>", "Holder<Ready>");
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///implements_ready.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let errors = file_gen_diags(&db, file);
    assert!(
        errors.is_empty(),
        "{}",
        db.format_complete_diagnostics(&errors)
    );
}

#[test]
fn implements_unrelated_pending_module() {
    let mut db = DriverDataBase::default();
    let pending_mod_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}

pub trait Mark {}
pub struct No {}
pub struct Wrap<T> { pub inner: T }
impl Mark for Wrap<other_mod::Ready> {}
pub struct Pair<A, B> { pub first: A, pub second: B }
impl Mark for Pair<bool, other_mod::Ready> {}
pub trait Typed<A> {}
impl Typed<other_mod::Ready> for No {}
impl<T> Typed<bool> for Wrap<T> where T: other_mod::Gate {}
pub trait Same {}
impl<T> Same for Pair<T, T> where T: other_mod::Gate {}
pub struct Buffer<T, const N: usize> { pub data: T }
impl<T> Same for Buffer<T, 4> where T: other_mod::Gate {}
impl Mark for Buffer<other_mod::Ready, 4> {}
pub struct Triple<A, B, C> { pub a: A, pub b: B, pub c: C }
impl<T> Mark for Triple<T, T, other_mod::Ready> {}
impl other_mod::Extra<u8> for EmptyGen {}
pub trait Project<A> { type Out }
impl Project<other_mod::Ready> for No { type Out = bool }
impl<T> Same for [T; 4] where T: other_mod::Gate {}

pub struct EmptyGen {}
impl Generate for EmptyGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct Ready {}
 pub trait Gate {}
 pub trait Extra<T> {} }
    }
}

pub struct ProbeNegGen {}
impl Generate for ProbeNegGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>(u256)
        let _ = implements<trait Mark>(Pair<u256, u256>)
        let _ = implements<trait Mark>(Buffer<bool, 8>)
        let _ = implements<trait Mark>(Triple<bool, u256, bool>)
        let _ = implements<trait Project<u256, Out = u256>>(No)
        let _ = implements<trait Typed<u256>>(Wrap<No>)
        let _ = implements<trait Same>(Pair<bool, u256>)
        let _ = implements<trait Same>(Buffer<u256, 8>)
        let _ = implements<trait Same>([u256; 8])
        let _ = implements<trait Mark>((u256, bool))
        let _ = implements<trait Mark>([u256; 2])
        if implements<trait Mark>(No) {
            quote { pub const FOUND: bool = true }
        } else {
            quote { pub const FOUND: bool = false }
        }
    }
}

pub mod other_mod with (EmptyGen)
pub mod probe_neg with (ProbeNegGen)
static_assert(!probe_neg::FOUND)
"#;
    let url5 = Url::parse("file:///implements_pending_mod.fe").unwrap();
    let file5 = db
        .workspace()
        .touch(&mut db, url5, Some(pending_mod_src.to_string()));
    let gen_diags5 = db.run_on_top_mod(db.top_mod(file5));
    assert!(
        !gen_diags5.has_errors(&db),
        "{}",
        gen_diags5.format_diags(&db)
    );
}

#[test]
fn reflected_tuple_field_fail_preserves_message() {
    let errors = check_generated(
        "let t: Type = (u256, bool)\n fail(DiagSite::Field(field(t, 0)), [98, 97, 100])",
        "",
    );
    assert!(errors.contains("bad"), "{errors}");
}

#[test]
fn reflected_const_fail_labels_user_call() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///located_const_failure.fe").unwrap();
    let source = r#"
use core::meta::{fail, DiagSite}
use core::reflect::{Reflect, field}
pub struct Bad { pub value: u256 }
const BAD: u256 uses (Reflect) = fail(DiagSite::Field(field(Bad, 0)), [98, 97, 100])
"#;
    let file = db.workspace().touch(&mut db, url, Some(source.to_owned()));
    let errors = db.run_on_top_mod(db.top_mod(file)).format_diags(&db);
    assert!(
        errors.contains("reported here")
            && errors.contains("fail(DiagSite::Field")
            && !errors.contains("__meta_fail"),
        "{errors}"
    );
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
fn implements_pending_authored_bound() {
    for target in ["Wrap<NoGate>", "Holder<Wrap<NoGate>>"] {
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///implements_pending_header.fe").unwrap();
        let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
pub struct NoGate {}
pub trait Mark {}
pub struct Wrap<T> { pub value: T }
pub struct Holder<T> { pub inner: T }
impl<T> Mark for Wrap<T> where T: generated::Gate {}
impl<T: Mark> Mark for Holder<T> {}
pub struct Gates {}
impl Generate for Gates {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub trait Gate {} }
    }
}
pub mod generated with (Gates)
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>(TARGET)
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#
        .replace("TARGET", target);
        let file = db.workspace().touch(&mut db, url, Some(source));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        assert!(
            errors.contains("19-0000") && errors.contains("pending") && errors.contains("authored"),
            "{target}: {errors}"
        );
    }
}

const PENDING_ASSOCIATED_BINDING: &str = r#"
use core::derive::Derive
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
pub trait HasItem { type Item }
pub struct Target {}
pub struct Provider {}
impl Derive<trait HasItem> for Provider {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote { type Item = u256 }
    }
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        core::meta::empty<Item>()
    }
}
impl HasItem for Target with (Provider)
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait HasItem<Item = u256>>(Target)
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#;

fn projected_header_query() -> String {
    PENDING_ASSOCIATED_BINDING
        .replace("type Item }", "type Item = u256 }")
        .replace("quote { type Item = u256 }", "quote { type Item = bool }")
        .replace(
            "pub struct Probe {}",
            "pub trait Mark {}\nimpl Mark for <Target as HasItem>::Item {}\npub struct Probe {}",
        )
        .replace(
            "implements<trait HasItem<Item = u256>>(Target)",
            "implements<trait Mark>(bool)",
        )
}

fn projected_argument_query() -> String {
    projected_header_query()
        .replace("trait Mark {}", "trait Mark<T> {}")
        .replace(
            "impl Mark for <Target as HasItem>::Item",
            "impl Mark<<Target as HasItem>::Item> for Target",
        )
        .replace(
            "implements<trait Mark>(bool)",
            "implements<trait Mark<bool>>(Target)",
        )
}

#[test]
fn implements_disjoint_projected_header() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///disjoint_header.fe").unwrap();
    let source = projected_argument_query().replace("Mark<bool>>(Target)", "Mark<bool>>(u256)");
    let file = db.workspace().touch(&mut db, url, Some(source));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_selected_projected_header() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///selected_header.fe").unwrap();
    let source = projected_header_query().replace("Mark>(bool)", "Mark>(u256)");
    let file = db.workspace().touch(&mut db, url, Some(source));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(
        errors.contains("unsettled") && errors.contains("derive"),
        "{errors}"
    );
}

#[test]
fn implements_pending_associated_binding() {
    let url = Url::parse("file:///pending_associated_binding.fe").unwrap();
    let source = PENDING_ASSOCIATED_BINDING;
    for source in [
        projected_argument_query(),
        projected_header_query(),
        source
            .replace(
                "pub struct Probe {}",
                r#"
pub trait Mark {}
impl Mark for u256 {}
pub trait Outer {}
impl<T: HasItem> Outer for T where T::Item: Mark {}
pub struct Probe {}"#,
            )
            .replace(
                "implements<trait HasItem<Item = u256>>(Target)",
                "implements<trait Outer>(Target)",
            ),
        source.to_owned(),
        source
            .replace(
                "pub struct Probe {}",
                r#"
pub trait Middle {}
pub trait Outer {}
pub struct Boxed<T> { pub inner: T }
impl<T: HasItem<Item = u256>> Middle for T {}
impl<T: Middle> Outer for Boxed<T> {}
pub trait Missing {}
impl<T: Missing> Outer for T {}
pub struct Probe {}"#,
            )
            .replace(
                "implements<trait HasItem<Item = u256>>(Target)",
                "implements<trait Outer>(Boxed<Target>)",
            ),
    ] {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(&mut db, url.clone(), Some(source));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        assert!(
            errors.contains("unsettled") && errors.contains("derive"),
            "{errors}"
        );
    }
}

#[test]
fn implements_nested_normalization_header_dependency() {
    let url = Url::parse("file:///nested_pending_header.fe").unwrap();
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
pub trait Bound {}
pub trait HasItem { type Item }
pub trait Mark {}
impl Mark for u256 {}
pub struct Target {}
impl<T: Bound> HasItem for Target { type Item = u256 }
pub trait Outer {}
impl<T> Outer for T where <T as HasItem>::Item: Mark {}
impl Bound for generated::Ready {}
pub struct Maker {}
impl Generate for Maker {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct Ready {} }
    }
}
pub mod generated with (Maker)
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Outer>(Target)
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#;
    let generated = source
        .replace("impl Bound for generated::Ready {}", "")
        .replace(
            "pub struct Ready {}",
            "pub struct Ready {}\n impl Bound for Ready {}",
        );
    for input in [generated, source.to_owned()] {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(&mut db, url.clone(), Some(input));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        assert!(errors.contains("generated modules are pending"), "{errors}");
    }
}

#[test]
fn implements_positive_projection_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait HasItem { type Item }
pub trait Valid {}
impl Valid for u256 {}
impl<T: Mark> HasItem for Holder<T> { type Item = u256 }
pub trait Outer {}"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl<T> Outer for T where <T as HasItem>::Item: Valid {}",
        );
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///positive_projection.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(errors.contains("unsettled `requires`"), "{errors}");
}

#[test]
fn implements_ambiguous_projection_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait HasItem { type Item }
pub trait Valid {}
impl Valid for u256 {}
impl<T> Mark for Holder<T> with (DeriveWithRequires)
impl<T: Mark> HasItem for Holder<Wrap<NoOther>> { type Item = u256 }
pub trait Outer {}"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl<T> Outer for T where <T as HasItem>::Item: Valid {}",
        );
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///positive_projection.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(errors.contains("unsettled `requires`"), "{errors}");
}

#[test]
fn hook_trait_method_pending_receiver() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub trait Check {
    fn check(_ value: Self) -> bool
}
impl Check for u256 where u256: generated::Gate {
    fn check(_ value: u256) -> bool { true }
}
pub struct Gates {}
impl Generate for Gates {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub trait Gate {} }
    }
}
pub mod generated with (Gates)
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let value: u256 = 1
        let _ = Check::check(value)
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///hook_pending_receiver.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.into()));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(
        errors.contains("19-0000") && errors.contains("authored"),
        "{errors}"
    );
}

#[test]
fn implements_input_projection_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait HasItem { type Item }
impl<T: Mark> HasItem for Holder<T> { type Item = u256 }
pub trait Outer<A> {}"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl Outer<u256> for bool {}",
        )
        .replace(
            "implements<trait Outer>(Holder<Wrap<NoOther>>)",
            "implements<trait Outer<<Holder<Wrap<NoOther>> as HasItem>::Item>>(bool)",
        );
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///input_projection.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(errors.contains("unsettled `requires`"), "{errors}");
}

#[test]
fn implements_field_projection_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait HasItem { type Item }
impl<T: Mark> HasItem for Holder<T> { type Item = u256 }
pub struct Container { pub item: <Holder<Wrap<NoOther>> as HasItem>::Item }
pub struct Nested { pub inner: Container }
pub trait Outer<A> {}"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl Outer<u256> for bool {}",
        )
        .replace(
            "implements<trait Outer>(Holder<Wrap<NoOther>>)",
            "implements<trait Outer<u256>>(core::reflect::field_type(Container, 0))",
        );
    let query = "implements<trait Outer<u256>>(core::reflect::field_type(Container, 0))";
    for source in [
        source.replace(query, "core::reflect::size_of(Container)"),
        source.replace(query, "core::reflect::describe(Container)"),
        source.replace(query, "core::reflect::size_of(Nested)"),
        source.replace(query, "core::reflect::describe(Nested)"),
        source.replace(
            "field_type(Container, 0)",
            "field_ty(core::reflect::field(Container, 0))",
        ),
        source,
    ] {
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///field_projection.fe").unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        assert!(errors.contains("unsettled `requires`"), "{errors}");
    }
}

#[test]
fn implements_helper_projection_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait HasItem { type Item }
impl<T: Mark> HasItem for Holder<T> { type Item = u256 }
pub trait Outer<A> {}
pub fn give<T>() -> Type { T }
pub struct Carrier<T> { pub inner: T }
impl<T> Carrier<T> {
    pub fn get() -> Type { T }
    pub fn take_type(self) -> Type { T }
}
pub struct Helper {}
impl Helper {
    pub fn check<T>(self) -> bool uses (Reflect) { implements<trait Outer<u256>>(T) }
}"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl Outer<u256> for bool {}",
        )
        .replace("implements<trait Outer>(Holder<Wrap<NoOther>>)", "QUERY");
    for query in [
        "{ let carrier: Carrier<<Holder<Wrap<NoOther>> as HasItem>::Item> = Carrier { inner: 1 }\n implements<trait Outer<u256>>(carrier.take_type()) }",
        "implements<trait Outer<u256>>(give<<Holder<Wrap<NoOther>> as HasItem>::Item>())",
        "Helper {}.check<<Holder<Wrap<NoOther>> as HasItem>::Item>()",
        "implements<trait Outer<u256>>(Carrier<<Holder<Wrap<NoOther>> as HasItem>::Item>::get())",
    ] {
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///helper_projection.fe").unwrap();
        let file = db
            .workspace()
            .touch(&mut db, url, Some(source.replace("QUERY", query)));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        assert!(errors.contains("unsettled `requires`"), "{query}: {errors}");
    }
}

#[test]
fn implements_signature_projection_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait HasItem { type Item }
impl<T: Mark> HasItem for Holder<T> { type Item = u256 }
pub trait Outer<A> {}
pub fn give<T>() -> Type { T }
pub struct Carrier<T> { pub inner: T }
impl<T> Carrier<T> {
    pub fn get() -> Type { T }
    pub fn take_type(self) -> Type { T }
}
pub fn make_carrier() -> Carrier<<Holder<Wrap<NoOther>> as HasItem>::Item> {
    Carrier { inner: 1 }
}
pub trait Give<A> {
    fn obtain() -> Type
}
pub struct Helper {}
impl<A> Give<A> for Helper {
    fn obtain() -> Type { A }
}
impl Helper {
    pub fn check<T>(self) -> bool uses (Reflect) { implements<trait Outer<u256>>(T) }
}"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl Outer<u256> for bool {}",
        )
        .replace("implements<trait Outer>(Holder<Wrap<NoOther>>)", "QUERY");
    let mut missing = Vec::new();
    for query in [
        "{ let c = if false { make_carrier() } else { Carrier { inner: 1 } }\n implements<trait Outer<u256>>(c.take_type()) }",
        "implements<trait Outer<u256>>(make_carrier().take_type())",
        "implements<trait Outer<u256>>(<Helper as Give<<Holder<Wrap<NoOther>> as HasItem>::Item>>::obtain())",
    ] {
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///helper_projection.fe").unwrap();
        let file = db
            .workspace()
            .touch(&mut db, url, Some(source.replace("QUERY", query)));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        if !errors.contains("unsettled `requires`") {
            missing.push((query, errors));
        }
    }
    assert!(missing.is_empty(), "{missing:?}");
}

#[test]
fn implements_inferred_projection_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait HasItem { type Item }
impl<T: Mark> HasItem for Holder<T> { type Item = u256 }
pub trait Outer<A> {}
pub struct Container { pub item: <Holder<Wrap<NoOther>> as HasItem>::Item }
pub fn infer<T>(_ value: T) -> Type { T }
pub const VALUE: <Holder<Wrap<NoOther>> as HasItem>::Item = 1
pub struct Source {}
impl Source { pub const NUMBER: <Holder<Wrap<NoOther>> as HasItem>::Item = 1 }
pub trait Value { const CODE: <Holder<Wrap<NoOther>> as HasItem>::Item }
impl Value for Source { const CODE: <Holder<Wrap<NoOther>> as HasItem>::Item = 1 }
"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl Outer<u256> for bool {}",
        )
        .replace("implements<trait Outer>(Holder<Wrap<NoOther>>)", "QUERY");
    let mut missing = Vec::new();
    for query in [
        "implements<trait Outer<u256>>(infer(Source::NUMBER))",
        "implements<trait Outer<u256>>(infer(<Source as Value>::CODE))",
        "{ let n = 1\n let c = Container { item: n }\n implements<trait Outer<u256>>(infer(n)) }",
        "implements<trait Outer<u256>>(infer(VALUE))",
        "{ let container = Container { item: 1 }\n let Container { item } = container\n implements<trait Outer<u256>>(infer(item)) }",
        "implements<trait Outer<u256>>(infer(1 as <Holder<Wrap<NoOther>> as HasItem>::Item))",
        "{ let container = Container { item: 1 }\n implements<trait Outer<u256>>(infer(container.item)) }",
    ] {
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///helper_projection.fe").unwrap();
        let file = db
            .workspace()
            .touch(&mut db, url, Some(source.replace("QUERY", query)));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        if !errors.contains("unsettled `requires`") {
            missing.push((query, errors));
        }
    }
    assert!(missing.is_empty(), "{missing:?}");
}

#[test]
fn implements_pending_qualified_receiver() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
pub trait HasItem { type Item }
pub trait Gate {}
pub trait Mark {}
pub struct Target {}
impl Mark for Target where <generated::Ready as HasItem>::Item: Gate {}
pub struct Maker {}
impl Generate for Maker {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub struct Ready {} }
    }
}
pub mod generated with (Maker)
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>(Target)
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///qualified_receiver.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.into()));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(
        errors.contains("pending") && errors.contains("authored"),
        "{errors}"
    );
}

#[test]
fn implements_dispatch_pending_derive() {
    let source = PENDING_SUBGOAL
        .replace(
            "pub trait Outer {}",
            r#"
pub trait Give {
    fn obtain() -> Type
}
impl<T: Mark> Give for Holder<T> {
    fn obtain() -> Type { u256 }
}
pub trait Outer {}"#,
        )
        .replace(
            "impl<T> Outer for Holder<T> where T: Mark {}",
            "impl Outer for u256 {}",
        )
        .replace(
            "implements<trait Outer>(Holder<Wrap<NoOther>>)",
            "implements<trait Outer>(<Holder<Wrap<NoOther>> as Give>::obtain())",
        );
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///dispatch.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(errors.contains("unsettled `requires`"), "{errors}");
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
fn reflected_invalid_field_preserves_located_failure() {
    for query in ["size_of(Container)", "field_type(Container, 0)"] {
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///located_field_failure.fe").unwrap();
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
pub mod probe with (Probe)
"#
        .replace("QUERY", query);
        let file = db.workspace().touch(&mut db, url, Some(source));
        let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
        assert!(
            errors.contains("bad")
                && errors.contains("pub value")
                && errors.contains("fail(DiagSite")
                && !errors.contains("ConstEvalUserFail"),
            "{query}: {errors}"
        );
    }
}

#[test]
fn implements_header_projection_prerequisites() {
    let source = projected_header_query()
        .replace(
            "impl Mark for <Target as HasItem>::Item {}",
            r#"
pub trait Pick { type Out }
impl Pick for Target where Target: HasItem<Item = u256> { type Out = u256 }
impl Pick for Target where Target: HasItem<Item = bool> { type Out = bool }
impl Mark for <Target as Pick>::Out {}"#,
        )
        .replace("Mark>(bool)", "Mark>(u256)");
    assert_pending_header(&source);
    assert_pending_header(&source.replace("Mark>(u256)", "Mark>(bool)"));
}

fn assoc_const_query() -> String {
    projected_header_query()
        .replace("type Item = u256", "const N: usize = 1")
        .replace("type Item = bool", "const N: usize = 2")
        .replace("<Target as HasItem>::Item", "[u8; <Target as HasItem>::N]")
        .replace("Mark>(bool)", "Mark>([u8; 1])")
}

#[test]
fn implements_input_assoc_const() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N]",
            "impl Mark for [u8; 1]",
        )
        .replace("Mark>([u8; 1])", "Mark>([u8; <Target as HasItem>::N])");
    assert_pending_header(&source);
}

#[test]
fn implements_header_collection_loop() {
    let source = assoc_const_query()
        .replace("[u8; <Target as HasItem>::N]", "[u8; length()]")
        .replace("Mark>([u8; 1])", "Mark>([u8; 2])")
        .replace(
            "pub trait Mark {}",
            r#"
use core::iter::Collection
struct Bag { item: usize }
impl Collection for Bag {
    type Cursor = usize
    type Item = usize
    const fn start(self) -> usize { 0 }
    const fn has(self, _ cursor: usize) -> bool { cursor < <Target as HasItem>::N }
    const fn next(self, _ cursor: usize) -> usize { cursor + 1 }
    const fn at(self, _ cursor: usize) -> ref usize { ref self.item }
}
const fn length() -> usize {
    var count: usize = 0
    let bag = Bag { item: 0 }
    for _ in bag {
        count += 1
    }
    count
}
pub trait Mark {}"#,
        );
    assert_pending_header(&source);
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target { const N: usize = 2 }",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
}

fn assert_pending_then_settled(source: &str) {
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target { const N: usize = 2 }",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
    assert_pending_header(source);
}

#[test]
fn implements_indirect_function_item() {
    let source = assoc_const_query()
        .replace("[u8; <Target as HasItem>::N]", "[u8; length()]")
        .replace("Mark>([u8; 1])", "Mark>([u8; 2])")
        .replace(
            "pub trait Mark {}",
            r#"const fn read() -> usize { <Target as HasItem>::N }
const fn length() -> usize {
    let f = read;
    f()
}
pub trait Mark {}"#,
        );
    assert_pending_then_settled(&source);
    // The local call resolves directly. A generic parameter forces Fn::call.
    let generic = source
        .replace(
            "const fn length",
            "const fn invoke<F: Fn() -> usize>(_ f: F) -> usize uses F::E { f() }\nconst fn length",
        )
        .replace("    f()", "    invoke(f)");
    assert_pending_then_settled(&generic);
}

#[test]
fn implements_indirect_const_annotation() {
    let source = assoc_const_query()
        .replace("[u8; <Target as HasItem>::N]", "u8")
        .replace("Mark>([u8; 1])", "Mark>(type_of(V))")
        .replace(
            "pub trait Mark {}",
            r#"const V: if <Target as HasItem>::N == 1 { u8 } else { u16 } = 0
const fn type_of<T>(_: T) -> Type { T }
pub trait Mark {}"#,
        );
    assert_pending_then_settled(&source);
    let inherent = source
        .replace("const V:", "struct Holder {}\nimpl Holder { const V:")
        .replace("u16 } = 0", "u16 } = 0 }")
        .replace("type_of(V)", "type_of(Holder::V)");
    assert_pending_then_settled(&inherent);
}

#[test]
fn implements_header_const_fn() {
    let source = assoc_const_query()
        .replace("[u8; <Target as HasItem>::N]", "[u8; length()]")
        .replace(
            "pub trait Mark {}",
            "const fn length() -> usize { <Target as HasItem>::N }\npub trait Mark {}",
        );
    assert_pending_header(&source);
}

#[test]
fn implements_header_assoc_const() {
    let source = assoc_const_query();
    assert_pending_header(&source);
    assert_pending_header(&source.replace("Mark>([u8; 1])", "Mark>([u8; 2])"));
    assert_pending_header(
        &source
            .replace("[u8; <Target as HasItem>::N]", "[u8; LENGTH]")
            .replace(
                "pub trait Mark {}",
                "const LENGTH: usize = <Target as HasItem>::N\npub trait Mark {}",
            ),
    );
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
}

fn header_diagnostics(source: &str) -> String {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///pending_header.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_owned()));
    db.format_complete_diagnostics(&file_gen_diags(&db, file))
}

fn assert_pending_header(source: &str) {
    let errors = header_diagnostics(source);
    assert!(
        errors.contains("unsettled") && errors.contains("derive"),
        "{errors}"
    );
}

#[test]
fn implements_header_specialized_trait_method() {
    let source = assoc_const_query()
        .replace("[u8; <Target as HasItem>::N]", "[u8; length<Target>()]")
        .replace(
            "pub trait Mark {}",
            r#"
pub trait Length { const fn len() -> usize }
impl Length for Target {
    const fn len() -> usize { <Target as HasItem>::N }
}
const fn length<T: Length>() -> usize { T::len() }
pub trait Mark {}"#,
        );
    assert_pending_header(&source);
}

#[test]
fn implements_header_recursive_specialization() {
    let source = assoc_const_query()
        .replace("[u8; <Target as HasItem>::N]", "[u8; length<Other>(false)]")
        .replace(
            "pub trait Mark {}",
            r#"
pub struct Other {}
impl HasItem for Other {}
const fn length<T: HasItem>(_ done: bool) -> usize {
    if done { T::N } else { length<Target>(true) }
}
pub trait Mark {}"#,
        );
    assert_pending_header(&source);
}

#[test]
fn reflected_layout_assoc_const() {
    let source = assoc_const_query().replace(
        "impl Mark for [u8; <Target as HasItem>::N] {}",
        "pub struct Container { pub data: [u8; <Target as HasItem>::N] }",
    );
    for query in [
        "size_of(Container)",
        "describe(Container)",
        "field_type(Container, 0)",
    ] {
        assert_pending_header(&source.replace(
            "implements<trait Mark>([u8; 1])",
            &format!("core::reflect::{query}"),
        ));
    }
}

#[test]
fn implements_header_const_fn_projection_argument() {
    let source = projected_header_query()
        .replace(
            "impl Mark for <Target as HasItem>::Item {}",
            r#"
pub trait Length { const N: usize }
impl Length for u256 { const N: usize = 1 }
impl Length for bool { const N: usize = 2 }
const fn len_for<T: Length>() -> usize { T::N }
const fn length() -> usize { len_for<<Target as HasItem>::Item>() }
impl Mark for [u8; length()] {}"#,
        )
        .replace("Mark>(bool)", "Mark>([u8; 1])");
    assert_pending_header(&source);
}

#[test]
fn reflected_layout_long_named_constant_chain() {
    let mut constants = String::from("const N0: usize = 1\n");
    for index in 1..=70 {
        constants.push_str(&format!("const N{index}: usize = N{}\n", index - 1));
    }
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            &format!("{constants}pub struct Container {{ pub data: [u8; N70] }}"),
        )
        .replace(
            "implements<trait Mark>([u8; 1])",
            "core::reflect::size_of(Container)",
        );
    let errors = header_diagnostics(&source);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_constraint_assoc_const() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            r#"
pub trait Supported {}
impl Supported for [u8; 1] {}
impl Mark for Target where [u8; <Target as HasItem>::N]: Supported {}"#,
        )
        .replace("Mark>([u8; 1])", "Mark>(Target)");
    assert_pending_header(&source);
}

#[test]
fn implements_const_helper_field_projection() {
    let source = projected_header_query()
        .replace(
            "impl Mark for <Target as HasItem>::Item {}",
            r#"
pub trait Length { const N: usize }
impl Length for u256 { const N: usize = 1 }
impl Length for bool { const N: usize = 2 }
pub struct Container { pub value: <Target as HasItem>::Item }
const fn len_for<T: Length>(_ x: T) -> usize { T::N }
const fn length() -> usize { len_for(Container { value: 0 }.value) }
impl Mark for [u8; length()] {}"#,
        )
        .replace("Mark>(bool)", "Mark>([u8; 1])");
    assert_pending_header(&source);
}

#[test]
fn implements_projected_header_assoc_const_rhs() {
    let source = assoc_const_query().replace(
        "impl Mark for [u8; <Target as HasItem>::N] {}",
        r#"
pub trait Pick { type Out }
impl Pick for Target { type Out = [u8; <Target as HasItem>::N] }
impl Mark for <Target as Pick>::Out {}"#,
    );
    assert_pending_header(&source);
}

#[test]
fn implements_binding_assoc_const_rhs() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            r#"
pub trait Pick { type Out }
impl Pick for Target { type Out = [u8; <Target as HasItem>::N] }"#,
        )
        .replace("Mark>([u8; 1])", "Pick<Out = [u8; 1]>>(Target)");
    assert_pending_header(&source.replace("Out = [u8; 1]", "Out = [u8; 2]"));
    assert_pending_header(&source);
}

#[test]
fn implements_explicit_const_argument() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            r#"
impl Mark for [u8; 1] {}
pub fn give<const N: usize>() -> Type { [u8; N] }"#,
        )
        .replace(
            "Mark>([u8; 1])",
            "Mark>(give<{ <Target as HasItem>::N }>())",
        );
    assert_pending_header(&source);
}

#[test]
fn implements_bare_constant_header() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            "pub struct Slot<const N: usize> {}\nimpl Mark for Slot<Target::N> {}",
        )
        .replace("Mark>([u8; 1])", "Mark>(Slot<1>)");
    assert_pending_header(&source);
    assert_pending_header(&source.replace("Mark>(Slot<1>)", "Mark>(Slot<2>)"));
}

#[test]
fn implements_rejected_generic_constant_header() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            "impl<T: HasItem> Mark for (T, [u8; T::N]) {}",
        )
        .replace("Mark>([u8; 1])", "Mark>((Target, [u8; 2]))");
    assert_pending_header(&source);
}

#[test]
fn implements_header_const_fn_bound() {
    let source = projected_header_query()
        .replace(
            "impl Mark for <Target as HasItem>::Item {}",
            r#"
const fn length<T: HasItem<Item = u256>>() -> usize { 1 }
impl Mark for [u8; length<Target>()] {}"#,
        )
        .replace("Mark>(bool)", "Mark>([u8; 1])");
    assert_pending_header(&source);
}

#[test]
fn implements_trace_computed_header() {
    let source = assoc_const_query()
        .replace("impl Mark for [u8; <Target as HasItem>::N]", "type Chosen = if <Target as HasItem>::N == 1 { u256 } else { bool }\nimpl Mark for Chosen")
        .replace("Mark>([u8; 1])", "Mark>(bool)");
    assert_pending_header(&source);
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_trace_predicate_header() {
    let source = assoc_const_query()
        .replace("impl Mark for [u8; <Target as HasItem>::N]", "pub struct Slot<const N: usize> {}\npub trait Supported {}\nimpl Supported for Slot<1> {}\nimpl Mark for Target where Slot<Target::N>: Supported")
        .replace("Mark>([u8; 1])", "Mark>(Target)");
    assert_pending_header(&source);
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_trace_generated_header() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
pub trait Mark {}
const fn length() -> usize { generated::N }
impl Mark for [u8; length()] {}
pub struct Values {}
impl Generate for Values {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const N: usize = 2 }
    }
}
pub mod generated with (Values)
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>([u8; 2])
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#;
    let errors = header_diagnostics(source);
    assert!(errors.contains("pending"), "{errors}");
    let indirect = source.replace(
        "const fn length() -> usize { generated::N }",
        "const SIZE: usize = generated::N\nconst fn length() -> usize { SIZE }",
    );
    let errors = header_diagnostics(&indirect);
    assert!(errors.contains("pending"), "{errors}");
    let errors = header_diagnostics(&indirect.replace("generated::N", "2"));
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_trace_indirect_bare_header() {
    for definition in [
        "pub trait Outer { const N: usize }\nimpl Outer for Holder { const N: usize = <Target as HasItem>::N }",
        "impl Holder { pub const N: usize = <Target as HasItem>::N }",
    ] {
        let source = assoc_const_query()
            .replace("impl Mark for [u8; <Target as HasItem>::N]", &format!("pub struct Holder {{}}\n{definition}\npub struct Slot<const N: usize> {{}}\nimpl Mark for Slot<Holder::N>"))
            .replace("Mark>([u8; 1])", "Mark>(Slot<2>)");
        assert_pending_header(&source);
        let settled = source.replace(
            "impl HasItem for Target with (Provider)",
            "impl HasItem for Target {}",
        );
        let errors = header_diagnostics(&settled);
        assert!(errors.is_empty(), "{errors}");
    }
}

#[test]
fn implements_trace_hook_helper_binding() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            r#"
pub trait Give { type Item }
impl Give for Target { type Item = [u8; <Target as HasItem>::N] }
pub fn helper<T: Give<Item = [u8; 1]>>() -> bool { true }"#,
        )
        .replace("implements<trait Mark>([u8; 1])", "helper<Target>()");
    assert_pending_header(&source);
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_bare_constant_input() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            "pub struct Slot<const N: usize> {}\nimpl Mark for Slot<1> {}",
        )
        .replace("Mark>([u8; 1])", "Mark>(Slot<Target::N>)");
    assert_pending_header(&source);
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_bare_constant_nested_inputs() {
    let base = assoc_const_query().replace(
        "impl Mark for [u8; <Target as HasItem>::N] {}",
        "pub struct Slot<const N: usize> {}\nimpl Mark for Slot<1> {}\nEXTRA",
    );
    let mut failures = Vec::new();
    for (decl, query) in [
        (
            "const COUNT: usize = Target::N\ntype Named = Slot<COUNT>",
            "implements<trait Mark>(Named)",
        ),
        (
            "type Alias = Slot<Target::N>",
            "implements<trait Mark>(Alias)",
        ),
        (
            "pub struct Container { pub data: Slot<Target::N> }",
            "implements<trait Mark>(core::reflect::field_type(Container, 0))",
        ),
        (
            "pub trait Pick { type Out }\nimpl Pick for Target { type Out = Slot<Target::N> }",
            "implements<trait Pick<Out = Slot<1>>>(Target)",
        ),
        (
            "pub fn give<T: HasItem>() -> Type { Slot<T::N> }",
            "implements<trait Mark>(give<Target>())",
        ),
    ] {
        let source = base
            .replace("EXTRA", decl)
            .replace("implements<trait Mark>([u8; 1])", query);
        let errors = header_diagnostics(&source);
        if !errors.contains("unsettled") || !errors.contains("derive") {
            failures.push(format!("{query}: {errors}"));
        }
        let settled = source.replace(
            "impl HasItem for Target with (Provider)",
            "impl HasItem for Target {}",
        );
        let errors = header_diagnostics(&settled);
        assert!(errors.is_empty(), "{query}: {errors}");
    }
    assert!(failures.is_empty(), "{failures:?}");
}

#[test]
fn implements_closed_helper_bound() {
    let source = assoc_const_query()
        .replace(
            "impl Mark for [u8; <Target as HasItem>::N] {}",
            "pub fn helper<T: HasItem>() -> bool { true }",
        )
        .replace("implements<trait Mark>([u8; 1])", "helper<Target>()");
    assert_pending_header(&source);
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_pending_constant_pattern() {
    let source = assoc_const_query()
        .replace("[u8; <Target as HasItem>::N]", "[u8; length(1)]")
        .replace(
            "pub trait Mark {}",
            r#"
const fn length(_ x: usize) -> usize {
    match x {
        <Target as HasItem>::N => 1,
        _ => 2,
    }
}
pub trait Mark {}"#,
        );
    assert_pending_then_settled(&source);
}

#[test]
fn implements_pending_default_overlap() {
    let source = assoc_const_query().replace(
        "pub trait Mark {}",
        "pub trait Mark {}\nimpl Mark for [u8; 1] {}",
    );
    assert_pending_then_settled(&source);
    let errors = header_diagnostics(&source);
    assert!(
        errors.contains("19-0000") && !errors.contains("ambiguous or incomplete"),
        "{errors}"
    );
}

#[test]
fn implements_generated_array_header() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
pub trait Mark {}
impl Mark for [u8; generated::N] {}
pub struct Maker {}
impl Generate for Maker {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const N: usize = 2 }
    }
}
pub mod generated with (Maker)
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>([u8; 2])
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#;
    let errors = header_diagnostics(&source.replace("generated::N", "2"));
    assert!(errors.is_empty(), "{errors}");
    let errors = header_diagnostics(source);
    assert!(errors.contains("19-0000"), "{errors}");
}

#[test]
fn implements_generic_alias_pending_calls() {
    for (alias, target) in [
        (
            "const fn length<T>() -> usize { <Target as HasItem>::N }\ntype Buf<T> = [u8; length<T>()]",
            "Buf<bool>",
        ),
        (
            "const fn choose(_ t: Type) -> Type { if <Target as HasItem>::N == 1 { t } else { bool } }\ntype Picked<T> = choose(T)",
            "Picked<u256>",
        ),
    ] {
        let source = assoc_const_query()
            .replace(
                "impl Mark for [u8; <Target as HasItem>::N] {}",
                &format!("{alias}\nimpl Mark for {target} {{}}"),
            )
            .replace(
                "Mark>([u8; 1])",
                if target == "Buf<bool>" {
                    "Mark>([u8; 2])"
                } else {
                    "Mark>(bool)"
                },
            );
        let settled = source.replace(
            "impl HasItem for Target with (Provider)",
            "impl HasItem for Target { const N: usize = 2 }",
        );
        let errors = header_diagnostics(&settled);
        assert!(errors.is_empty(), "{alias}: {errors}");
        let errors = header_diagnostics(&source);
        assert!(errors.contains("19-0000"), "{alias}: {errors}");
    }
}

#[test]
fn implements_closure_written_types() {
    for body in [
        "let f = |x: Slot<Target::N>| -> usize { 1 }\n f(Slot {})",
        "let f = |x: usize| -> Slot<Target::N> { Slot {} }\n let _ = f(1)\n 1",
    ] {
        let source = assoc_const_query()
            .replace("[u8; <Target as HasItem>::N]", "[u8; length()]")
            .replace("pub trait Mark {}", &format!("struct Slot<const N: usize> {{}}\nconst fn length() -> usize {{ {body} }}\npub trait Mark {{}}"));
        assert_pending_then_settled(&source);
    }
}

#[test]
fn derive_pending_subject_and_provider() {
    for (subject, provider) in [
        ("Slot<Target::N>", "Inspector<2>"),
        ("Slot<2>", "Inspector<Target::N>"),
    ] {
        let source = assoc_const_query()
            .split("pub trait Mark")
            .next()
            .unwrap()
            .to_owned()
            + &format!(
                r#"
pub struct Slot<const N: usize> {{}}
pub trait Pick {{ type Out }}
pub struct Inspector<const N: usize> {{}}
impl<const N: usize> Derive<trait Pick> for Inspector<N> {{
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let _ = core::reflect::size_of(subject)
        let _ = core::reflect::type_eq(subject, Slot<2>)
        quote {{ type Out = bool }}
    }}
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {{
        core::meta::empty<Item>()
    }}
}}
impl Pick for {subject} with ({provider})
"#
            );
        assert_pending_then_settled(&source);
    }
}

#[test]
fn generate_loop_pending_bound() {
    let source = projected_header_query()
        .replace(
            "impl Mark for <Target as HasItem>::Item {}",
            r#"
use core::iter::Collection
struct Bag { item: usize }
impl Collection for Bag where Target: HasItem<Item = bool> {
    type Cursor = usize
    type Item = usize
    const fn start(self) -> usize { 0 }
    const fn has(self, _ cursor: usize) -> bool { cursor < 1 }
    const fn next(self, _ cursor: usize) -> usize { cursor + 1 }
    const fn at(self, _ cursor: usize) -> ref usize { ref self.item }
}
"#,
        )
        .replace(
            "let _ = implements<trait Mark>(bool)",
            "let bag = Bag { item: 0 }\n        for _ in bag {}",
        );
    let errors = header_diagnostics(&source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target { type Item = bool }",
    ));
    assert!(errors.is_empty(), "{errors}");
    assert_pending_header(&source);
}

#[test]
fn derive_pending_request_bound() {
    let source = PENDING_ASSOCIATED_BINDING
        .replace("pub struct Target {}", "pub struct Wrap<T> { inner: T }\npub trait Ready {}")
        .replace("impl HasItem for Target with (Provider)", "impl<T: probe::Gate> HasItem for Wrap<T> with (Provider)")
        .replace("let _ = implements<trait HasItem<Item = u256>>(Target)\n        core::meta::empty<Item>()", "quote { pub trait Gate {} }");
    let errors = header_diagnostics(&source.replace("probe::Gate", "Ready"));
    assert!(errors.is_empty(), "{errors}");
    let errors = header_diagnostics(&source);
    assert!(errors.contains("19-0000"), "{errors}");
}

#[test]
fn implements_pending_trait_arguments() {
    for (header, goal, subject) in [
        (
            "impl Typed<generated::Ready> for No {}",
            "Typed<u256>",
            "No",
        ),
        (
            "impl Mark for No where No: Typed<generated::Ready> {}",
            "Mark",
            "No",
        ),
        (
            "pub struct Pair<A, B = bool> { first: A, second: B }\nimpl Mark for Pair<generated::Ready> {}",
            "Mark",
            "Pair<u256, bool>",
        ),
        (
            r#"
pub struct Wrapper<T> { value: T }
pub trait First { const fn read(self) -> usize }
pub trait Second { const fn read(self) -> usize }
impl First for Wrapper<bool> { const fn read(self) -> usize { 1 } }
impl Second for Wrapper<generated::Ready> { const fn read(self) -> usize { 2 } }
const fn length() -> usize {
    let w: Wrapper<bool> = Wrapper { value: false }
    w.read()
}
impl Mark for [u8; length()] {}
"#,
            "Mark",
            "[u8; 1]",
        ),
        (
            r#"
pub struct Wrapper<T> { value: T }
pub trait First { const fn read(self) -> usize }
impl First for Wrapper<bool> { const fn read(self) -> usize { 1 } }
impl Wrapper<generated::Ready> { const fn read(self) -> usize { 2 } }
const fn length() -> usize {
    let w: Wrapper<bool> = Wrapper { value: false }
    w.read()
}
impl Mark for [u8; length()] {}
"#,
            "Mark",
            "[u8; 1]",
        ),
    ] {
        let source = format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::{{Reflect, implements}}
pub struct No {{}}
pub trait Mark {{}}
pub trait Typed<T> {{}}
{header}
pub struct Maker {{}}
impl Generate for Maker {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{ pub type Ready = u256 }}
    }}
}}
pub mod generated with (Maker)
pub struct Probe {{}}
impl Generate for Probe {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let _ = implements<trait {goal}>({subject})
        core::meta::empty<Item>()
    }}
}}
pub mod probe with (Probe)
"#
        );
        let settled = header_diagnostics(&source.replace("generated::Ready", "u256"));
        assert!(settled.is_empty(), "{header}: {settled}");
        let errors = header_diagnostics(&source);
        assert!(errors.contains("19-0000"), "{header}: {errors}");
    }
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
fn generation_waits_for_method_impl() {
    let source = assoc_const_query()
        .replace("const N: usize = 1", "const fn size(self) -> usize { 1 }")
        .replace("const N: usize = 2", "const fn size(self) -> usize { 2 }")
        .replace("<Target as HasItem>::N", "Target {}.size()");
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
    assert_pending_header(&source);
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
fn generation_waits_for_bound_projection() {
    let source = projected_header_query()
        .replace("pub trait Mark {}", "struct Holder<T> {}\nimpl<T: HasItem<Item = u256>> Holder<T> { pub const N: usize = 1 }\npub trait Mark {}")
        .replace("<Target as HasItem>::Item", "[u8; Holder<Target>::N]")
        .replace("Mark>(bool)", "Mark>([u8; 1])");
    let errors = header_diagnostics(&source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target {}",
    ));
    assert!(errors.is_empty(), "{errors}");
    assert_pending_header(&source);
}

#[test]
fn generation_waits_for_glob_value_despite_local_type() {
    let errors = pending_lexical_errors(
        "use generated::*\nlet _ = VALUE",
        "struct VALUE { x: u256 }",
    );
    assert!(errors.contains("19-0000"), "{errors}");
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
fn generation_waits_for_trait_default() {
    let body = "let _ = core::reflect::implements<trait Check>(u256)";
    let extra = "trait Check<const N: generated::IntTy = 1> {}";
    let settled = pending_lexical_errors(body, &extra.replace("generated::IntTy", "usize"));
    assert!(settled.is_empty(), "{settled}");
    let errors = pending_lexical_errors(body, extra);
    assert!(errors.contains("19-0000"), "{errors}");
}

#[test]
fn generation_waits_for_effect_key() {
    let errors = pending_lexical_errors("with (generated::Eff = 1) { true }", "");
    assert!(errors.contains("19-0000"), "{errors}");
}

#[test]
fn generation_waits_cycle_sibling() {
    let errors = pending_lexical_errors(
        "let _ = core::reflect::size_of(<S as Tr>::A)",
        "trait Tr { type A }\nstruct S {}\nimpl Tr for S { type A = (generated::G, Self::A) }",
    );
    assert!(errors.contains("cyclic const evaluation"), "{errors}");
}

#[test]
fn generation_waits_for_blanket_impl_anchor() {
    let body = "let _ = core::reflect::implements<trait core::Default>(Local)";
    for anchor in [
        "impl<T: generated::Marker> core::Default for T { fn default() -> Self { loop {} } }",
        "impl Marker for generated::Other {}\nimpl<T: Marker> core::Default for T { fn default() -> Self { loop {} } }",
    ] {
        let extra = format!("struct Local {{}}\ntrait Marker {{}}\n{anchor}");
        let settled = pending_lexical_errors(
            body,
            &extra
                .replace("generated::Marker", "Marker")
                .replace("generated::Other", "Local"),
        );
        assert!(settled.is_empty(), "{anchor}: {settled}");
        let errors = pending_lexical_errors(body, &extra);
        assert!(errors.contains("19-0000"), "{anchor}: {errors}");
    }
}

#[test]
fn generation_waits_for_value_with_builtin_type_spelling() {
    for import in ["VALUE as String", "*"] {
        let errors = pending_lexical_errors(
            "let _ = helpers::String",
            &format!("mod helpers {{ pub use super::generated::{import} }}"),
        );
        assert!(errors.contains("19-0000"), "{import}: {errors}");
    }
}

#[test]
fn pending_glob_preserves_declared_type_arguments() {
    let errors = pending_lexical_errors(
        "let _ = core::reflect::implements<trait Check<helpers::Local>>(Subject)\nlet _ = helper<helpers::Local>()",
        r#"
mod helpers {
    pub use super::generated::*
    pub struct Local {}
}
struct Subject {}
trait Check<T> {}
const fn helper<T>() -> bool { true }
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

fn method_header_query(methods: &str) -> String {
    projected_header_query()
        .replace("<Target as HasItem>::Item", "[u8; length()]")
        .replace("Mark>(bool)", "Mark>([u8; 2])")
        .replace(
            "pub trait Mark {}",
            &format!("{methods}\npub trait Mark {{}}"),
        )
}

#[test]
fn implements_pending_method_ambiguity() {
    let source = method_header_query(
        r#"
pub trait First { const fn read(self) -> usize }
pub trait Second { const fn read(self) -> usize }
impl First for Target where Target: HasItem<Item = u256> {
    const fn read(self) -> usize { 1 }
}
impl Second for Target where Target: HasItem<Item = bool> {
    const fn read(self) -> usize { 2 }
}
const fn length() -> usize { Target {}.read() }
"#,
    );
    let settled = source.replace(
        "impl HasItem for Target with (Provider)",
        "impl HasItem for Target { type Item = bool }",
    );
    let errors = header_diagnostics(&settled);
    assert!(errors.is_empty(), "{errors}");
    assert_pending_header(&source);
}

#[test]
fn implements_pending_method_rejected_overload() {
    let source = method_header_query(
        r#"
pub trait Number { const fn choose(self) -> usize }
pub trait Flag { const fn choose(self) -> bool where Self: HasItem<Item = bool> }
impl Number for Target {
    const fn choose(self) -> usize { 2 }
}
impl Flag for Target {
    const fn choose(self) -> bool where Self: HasItem<Item = bool> { true }
}
const fn length() -> usize { Target {}.choose() }
"#,
    );
    let errors = header_diagnostics(&source);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_pending_method_signature() {
    let source = method_header_query(
        r#"
pub trait Number { const fn choose(self) -> usize }
pub trait Other { const fn choose(self) -> <Target as HasItem>::Item }
impl Number for Target {
    const fn choose(self) -> usize { 2 }
}
impl Other for Target {
    const fn choose(self) -> <Target as HasItem>::Item { true }
}
const fn length() -> usize { Target {}.choose() }
"#,
    );
    assert_pending_header(&source);
}

#[test]
fn implements_pending_method_spread() {
    let source = method_header_query(
        r#"
pub struct Maker {}
impl Generate for Maker {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub type Args = (bool,) }
    }
}
pub mod generated with (Maker)
pub trait Number { const fn choose(self) -> usize }
pub trait Other<shape A> { const fn choose(self, ..A) -> usize }
impl Number for Target {
    const fn choose(self) -> usize { 1 }
}
impl Other<generated::Args> for Target {
    const fn choose(self, _ flag: bool) -> usize { 2 }
}
const fn length() -> usize {
    let flag = true
    Target {}.choose(flag)
}
"#,
    );
    let settled = header_diagnostics(&source.replace("generated::Args", "(bool,)"));
    assert!(settled.is_empty(), "{settled}");
    let errors = header_diagnostics(&source);
    assert!(errors.contains("19-0000"), "{errors}");

    // The zero-argument overload fits, but the spread could also be empty.
    let competing = source.replace("choose(flag)", "choose()");
    let errors = header_diagnostics(&competing);
    assert!(errors.contains("19-0000"), "{errors}");

    // A known return type can rule out the spread without expanding it.
    let rejected = competing
        .replace("..A) -> usize", "..A) -> bool")
        .replace("flag: bool) -> usize { 2 }", "flag: bool) -> bool { flag }");
    let errors = header_diagnostics(&rejected);
    assert!(errors.is_empty(), "{errors}");

    let required = competing
        .replace("..A", "_ first: bool, ..A")
        .replace("_ flag: bool", "_ first: bool, _ flag: bool");
    let errors = header_diagnostics(&required);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn implements_pending_method_pattern_imports() {
    for import in ["use generated::VALUE", "use generated::*"] {
        let errors = pending_lexical_errors(
            &format!("{import}\nlet _ = match 0 {{ VALUE => 1, _ => 2 }}"),
            "",
        );
        assert!(errors.contains("19-0000"), "{import}: {errors}");
    }
    let errors = pending_lexical_errors(
        "use generated::VALUE\nlet _ = VALUE",
        "const VALUE: u256 = 1",
    );
    assert!(errors.contains("19-0000"), "{errors}");
}

#[test]
fn implements_pending_method_pattern_imports_let_else() {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
pub struct Maker {}
impl Generate for Maker {
    fn generate() -> Code<Item> uses (Reflect) {
        quote { pub const VALUE: usize = 1 }
    }
}
pub mod generated with (Maker)
pub type Word = usize
const fn length() -> usize {
    use generated::*
    let VALUE: ingot::Word = 0 else { return 2 }
    1
}
pub trait Mark {}
impl Mark for [u8; length()] {}
"#;
    let probe = r#"
pub struct Probe {}
impl Generate for Probe {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>([u8; 2])
        core::meta::empty<Item>()
    }
}
pub mod probe with (Probe)
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///let_else.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, url.clone(), Some(format!("{source}{probe}")));
    let ingot = file.containing_ingot(&db).unwrap();
    let errors = ingot_generation_diagnostics(&db, ingot);
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(errors[0].frozen.is_pending_dependency, "{errors:?}");

    let closed = format!("{source}\nfn check<T: Mark>() {{}}\nfn verify() {{ check<[u8; 2]>() }}");
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(&mut db, url, Some(closed));
    let ingot = file.containing_ingot(&db).unwrap();
    let view = hir::hir_def::IngotView::new(&db, ingot, common::ingot::Stage::ClosedInterface);
    let diags = db.run_on_top_mod(view.root_mod_at(&db));
    assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
}

fn generation_query(items: &str, output: &str, goal: &str, subject: &str) -> String {
    generation_query_with_setup(items, output, goal, "", subject)
}

fn generation_query_with_setup(
    items: &str,
    output: &str,
    goal: &str,
    setup: &str,
    subject: &str,
) -> String {
    header_diagnostics(&format!(
        r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::{{Reflect, implements}}
pub struct Target {{}}
pub trait Mark {{}}
{items}
pub struct Maker {{}}
impl Generate for Maker {{
    fn generate() -> Code<Item> uses (Reflect) {{
        quote {{ {output} }}
    }}
}}
pub mod generated with (Maker)
pub struct Probe {{}}
impl Generate for Probe {{
    fn generate() -> Code<Item> uses (Reflect) {{
        {setup}
        let _ = implements<trait {goal}>({subject})
        core::meta::empty<Item>()
    }}
}}
pub mod probe with (Probe)
"#
    ))
}

fn pending_extent(items: &str, output: &str) {
    let errors = generation_query(items, output, "Mark", "[u8; 1]");
    assert!(
        errors.contains("19-0000") && errors.matches("error[").count() == 1,
        "{errors}"
    );
}

#[test]
fn generation_lookup_inherent_constant() {
    pending_extent(
        r#"
pub struct Wrapper<T> { value: T }
pub trait First { const N: usize }
impl First for Wrapper<bool> { const N: usize = 1 }
impl Wrapper<generated::Ready> { pub const N: usize = 2 }
impl Mark for [u8; Wrapper<bool>::N] {}
"#,
        "pub type Ready = bool",
    );

    // A known mismatch in a sibling argument rules out the inherent impl.
    let errors = generation_query(
        r#"
pub struct Pair<A, B> { x: A, y: B }
pub trait First { const N: usize }
impl First for Pair<bool, bool> { const N: usize = 1 }
impl Pair<generated::Ready, u256> { pub const N: usize = 2 }
impl Mark for [u8; Pair<bool, bool>::N] {}
"#,
        "pub type Ready = bool",
        "Mark",
        "[u8; 1]",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generation_lookup_trait_constant() {
    pending_extent(
        r#"
pub struct Wrapper<T> { value: T }
pub mod hidden { pub trait First { const N: usize } }
impl hidden::First for Wrapper<bool> { const N: usize = 1 }
pub trait Second { const N: usize }
impl Second for Wrapper<generated::Ready> { const N: usize = 2 }
impl Mark for [u8; Wrapper<bool>::N] {}
"#,
        "pub type Ready = bool",
    );
}

#[test]
fn generation_lookup_method_import() {
    pending_extent(
        r#"
use generated::Second
pub mod hidden { pub trait First { const fn read(self) -> usize } }
impl hidden::First for Target { const fn read(self) -> usize { 1 } }
const fn length() -> usize { Target {}.read() }
impl Mark for [u8; length()] {}
"#,
        r#"
pub trait Second { const fn read(self) -> usize }
impl self::Second for ingot::Target { const fn read(self) -> usize { 2 } }
"#,
    );
}

#[test]
fn generation_lookup_constant_import() {
    pending_extent(
        r#"
use generated::Second
pub mod hidden { pub trait First { const N: usize } }
impl hidden::First for Target { const N: usize = 1 }
impl Mark for [u8; Target::N] {}
"#,
        r#"
pub trait Second { const N: usize }
impl self::Second for ingot::Target { const N: usize = 2 }
"#,
    );
}

#[test]
fn generation_lookup_or_pattern() {
    pending_extent(
        r#"
const fn length() -> usize {
    use generated::*
    let (YES | false, _) = (true, false)
    1
}
impl Mark for [u8; length()] {}
"#,
        "pub const YES: bool = true",
    );
}

#[test]
fn generation_lookup_failed_bound() {
    let errors = generation_query(
        r#"
pub trait Missing {}
pub struct Wrap<T> { value: T }
impl<T: Missing> Mark for Wrap<T> where T: generated::Gate {}
"#,
        "pub trait Gate {}",
        "Mark",
        "Wrap<Target>",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generation_lookup_default() {
    let errors = generation_query(
        r#"
pub trait Typed<A = bool> {}
impl generated::Unknown for Target {}
"#,
        "pub trait Unknown {}",
        "Typed<u256>",
        "Target",
    );
    assert!(errors.is_empty(), "{errors}");

    let errors = generation_query(
        r#"
pub trait Typed<A = generated::Ready> {}
impl generated::Unknown for Target {}
"#,
        "pub trait Unknown {}
 pub type Ready = u256",
        "Typed<u256>",
        "Target",
    );
    assert!(errors.contains("19-0000"), "{errors}");
}

#[test]
fn generation_lookup_variant() {
    let errors = generation_query(
        r#"
pub enum E { A }
pub trait First { const fn choose(self, _ x: E) -> usize }
impl First for Target { const fn choose(self, _ x: E) -> usize { 1 } }
impl generated::Other for Target { const fn choose(self, _ x: bool) -> usize { 2 } }
const fn length() -> usize { Target {}.choose(E::A) }
impl Mark for [u8; length()] {}
"#,
        "pub trait Other { const fn choose(self, _ x: bool) -> usize }",
        "Mark",
        "[u8; 1]",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generation_lookup_family_head() {
    let errors = generation_query("", "pub trait Marker {}", "generated::Marker", "Target");
    assert!(
        errors.contains("19-0000") && errors.matches("error[").count() == 1,
        "{errors}"
    );
}

fn assert_pending_query(items: &str, output: &str, goal: &str, subject: &str) {
    let errors = generation_query(items, output, goal, subject);
    assert!(
        errors.contains("19-0000") && errors.matches("error[").count() == 1,
        "{errors}"
    );
}

#[test]
fn generation_dependency_projection_bound() {
    assert_pending_query(
        "pub struct W<T> { x: T }
pub trait Pick { type Out }
impl<T: generated::Gate> Pick for W<T> { type Out = bool }
impl Mark for bool {}",
        "pub trait Gate {}",
        "Mark",
        "W<Target>::Out",
    );
}

#[test]
fn generation_dependency_projection_header() {
    assert_pending_query(
        "impl generated::Pick for Target { type Out = bool }
impl Mark for Target::Out {}",
        "pub trait Pick { type Out }",
        "Mark",
        "bool",
    );
}

#[test]
fn generation_dependency_projection_import() {
    assert_pending_query(
        "use generated::Second
impl Mark for Target::Out {}",
        "pub trait Second { type Out }
impl self::Second for ingot::Target { type Out = bool }",
        "Mark",
        "bool",
    );
}

#[test]
fn generation_dependency_method_import() {
    pending_extent(
        "use generated::Second
const fn length() -> usize { Target {}.read() }
impl Mark for [u8; length()] {}",
        "pub trait Second { const fn read(self) -> usize }
impl self::Second for ingot::Target { const fn read(self) -> usize { 1 } }",
    );
}

#[test]
fn generation_dependency_const_argument() {
    assert_pending_query(
        "pub trait SizedN<const N: usize> {}
pub struct W<T> { x: T }
impl W<generated::Ready> { pub const N: usize = 1 }
impl SizedN<W<bool>::N> for Target {}",
        "pub type Ready = bool",
        "SizedN<1>",
        "Target",
    );
}

#[test]
fn generation_dependency_operator() {
    let errors = pending_lexical_errors(
        "let x = Flip {}\nlet _ = !x",
        "use generated::VALUE
struct Flip {}
impl core::ops::Not for Flip { const fn not(own self) -> Flip { self } }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generation_dependency_partial_header() {
    let errors = generation_query(
        "pub trait Missing {}
pub struct Pair<A, B> { x: A, y: B }
impl<T: Missing> Mark for Pair<T, generated::Ready> {}",
        "pub type Ready = bool",
        "Mark",
        "Pair<Target, bool>",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generation_dependency_bound_order() {
    for bounds in ["Missing + Gate", "Gate + Missing"] {
        let errors = generation_query(
            &format!(
                "pub trait Missing {{}}
pub trait Gate {{}}
impl Gate for generated::Ready {{}}
pub struct Wrap<T> {{ x: T }}
impl<T: {bounds}> Mark for Wrap<T> {{}}"
            ),
            "pub type Ready = Target",
            "Mark",
            "Wrap<Target>",
        );
        assert!(errors.is_empty(), "{bounds}: {errors}");
    }
}

#[test]
fn generation_dependency_alias() {
    let errors = generation_query(
        "pub struct Pair<A, B> { x: A, y: B }
pub type Alias<T> = Pair<T, u256>
impl Mark for Alias<generated::Ready> {}",
        "pub type Ready = bool",
        "Mark",
        "Pair<bool, bool>",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generation_dependency_unresolved_header_failed_bound() {
    let errors = generation_query(
        "pub trait Missing {}
pub struct Wrap<T> { x: T }
impl<T: Missing> generated::Other for Wrap<T> {}",
        "pub trait Other {}",
        "Mark",
        "Wrap<Target>",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn generation_dependency_multiple_hidden_methods() {
    pending_extent(
        "use generated::Third
pub mod hidden {
    pub trait First { const fn read(self) -> usize }
    pub trait Second { const fn read(self) -> usize }
}
impl hidden::First for Target { const fn read(self) -> usize { 2 } }
impl hidden::Second for Target { const fn read(self) -> usize { 3 } }
const fn length() -> usize { Target {}.read() }
impl Mark for [u8; length()] {}",
        "pub trait Third { const fn read(self) -> usize }
impl self::Third for ingot::Target { const fn read(self) -> usize { 1 } }",
    );
}

#[test]
fn generation_dependency_constant_header() {
    pending_extent(
        "impl generated::Size for Target { const N: usize = 1 }
impl Mark for [u8; Target::N] {}",
        "pub trait Size { const N: usize }",
    );
}

#[test]
fn provider_alias_type() {
    assert_pending_query(
        "type Chosen = generated::Ready
pub trait Pick { type Out }
impl Pick for Target { type Out = bool }
impl Mark for Chosen::Out {}",
        "pub type Ready = ingot::Target",
        "Mark",
        "bool",
    );
}

#[test]
fn provider_alias_const() {
    pending_extent(
        "type Chosen = generated::Ready
pub trait Pick { const N: usize }
impl Pick for Target { const N: usize = 1 }
impl Mark for [u8; Chosen::N] {}",
        "pub type Ready = ingot::Target",
    );
}

#[test]
fn provider_inherited_type() {
    assert_pending_query(
        "impl generated::Pick for Target {}
impl Mark for Target::Out {}",
        "pub trait Pick { type Out = bool }",
        "Mark",
        "bool",
    );
}

#[test]
fn provider_inherited_const() {
    pending_extent(
        "impl generated::Pick for Target {}
impl Mark for [u8; Target::N] {}",
        "pub trait Pick { const N: usize = 1 }",
    );
}

#[test]
fn provider_chained_projection() {
    assert_pending_query(
        "pub trait Wrap { type Inner }
impl Wrap for Target { type Inner = bool }
pub trait Pick { type Out }
impl<T: generated::Gate> Pick for T { type Out = u256 }
impl Mark for <Target as Wrap>::Inner::Out {}",
        "pub trait Gate {}
impl self::Gate for bool {}",
        "Mark",
        "u256",
    );
}

#[test]
fn provider_sole_type() {
    assert_pending_query(
        "impl Mark for Target::Out {}",
        "pub trait Second { type Out }
impl self::Second for ingot::Target { type Out = bool }",
        "Mark",
        "bool",
    );
}

#[test]
fn provider_sole_method() {
    pending_extent(
        "const fn length() -> usize { Target {}.read() }
impl Mark for [u8; length()] {}",
        "pub trait Second { const fn read(self) -> usize }
impl self::Second for ingot::Target { const fn read(self) -> usize { 1 } }",
    );
}

#[test]
fn provider_unsatisfied_method() {
    pending_extent(
        "use generated::Second
pub struct W<T> { pub x: T }
pub trait Missing {}
pub trait First { const fn read(self) -> usize }
impl<T: Missing> First for W<T> { const fn read(self) -> usize { 2 } }
const fn length() -> usize { W { x: Target {} }.read() }
impl Mark for [u8; length()] {}",
        "pub trait Second { const fn read(self) -> usize }
impl self::Second for ingot::W<ingot::Target> { const fn read(self) -> usize { 1 } }",
    );
}

#[test]
fn provider_selected_operator() {
    pending_extent(
        "impl generated::Not for Target { const fn not(own self) -> Target { self } }
const fn length() -> usize {
    let x = Target {}
    let _ = !x
    1
}
impl Mark for [u8; length()] {}",
        "pub use core::ops::Not",
    );
}

#[test]
fn provider_open_bound_order() {
    for predicates in [
        "T: Bind<Out = U>, U: Missing",
        "U: Missing, T: Bind<Out = U>",
    ] {
        let errors = generation_query(
            &format!(
                "pub trait Bind {{ type Out }}
impl Bind for Target {{ type Out = bool }}
pub trait Missing {{}}
pub struct W<T> {{ x: T }}
impl<T, U> Mark for W<T> where {predicates} {{}}"
            ),
            "pub struct Ready {}",
            "Mark",
            "W<Target>",
        );
        assert!(errors.is_empty(), "{predicates}: {errors}");
    }
}

#[test]
fn provider_rigid_binding() {
    let errors = generation_query(
        "pub trait Known { type Out }
impl generated::Pick for Target { type Out = bool }",
        "pub use ingot::Known as Pick",
        "Known<Out = u256>",
        "Target",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn provider_alias_default() {
    let errors = generation_query(
        "pub struct Pair<A, B> { x: A, y: B }
type Alias<T = Pair<generated::Ready, u256>> = T
impl Mark for Alias {}",
        "pub type Ready = bool",
        "Mark",
        "Pair<bool, bool>",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn provider_trait_default() {
    let errors = generation_query(
        "pub struct Pair<A, B> { x: A, y: B }
pub trait Typed<A = Pair<generated::Ready, u256>> {}
impl Typed for Target {}",
        "pub type Ready = bool",
        "Typed<Pair<bool, bool>>",
        "Target",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn provider_binding_shares_receiver_substitution() {
    let items = "pub struct W<T> { x: T }
pub trait Known { type Out }
impl<T> generated::Pick for W<T> { type Out = T }";
    let output = "pub use ingot::Known as Pick";
    let errors = generation_query(items, output, "Known<Out = u256>", "W<bool>");
    assert!(errors.is_empty(), "{errors}");
    assert_pending_query(items, output, "Known<Out = bool>", "W<bool>");
}

#[test]
fn provider_selected_operator_rejects_wrong_arity() {
    let errors = generation_query(
        "impl generated::Other<bool> for Target { const fn not(own self) -> Target { self } }
impl core::ops::Not for Target { const fn not(own self) -> Target { self } }
const fn length() -> usize {
    let x = Target {}
    let _ = !x
    1
}
impl Mark for [u8; length()] {}",
        "pub trait Other<T> { const fn not(own self) -> Self }",
        "Mark",
        "[u8; 1]",
    );
    assert!(errors.is_empty(), "{errors}");
}

const BINARY_ADD: &str = "impl generated::Add for Target { const fn add(own self, _ other: own Target) -> Target { self } }
const fn length() -> usize {
    let a = Target {}
    let b = Target {}
    let _ = a + b
    1
}
impl Mark for [u8; length()] {}";

#[test]
fn provider_selected_operator_binary() {
    let output = "pub use core::ops::Add";
    let errors = check_generated(
        &format!("quote {{ {output} }}"),
        &format!("pub struct Target {{}}\npub trait Mark {{}}\n{BINARY_ADD}"),
    );
    assert!(errors.is_empty(), "{errors}");
    pending_extent(BINARY_ADD, output);
}

#[test]
fn provider_overloaded_binary() {
    let items = format!(
        "impl core::ops::Add<bool> for Target {{ const fn add(own self, _ other: own bool) -> Target {{ self }} }}\n{BINARY_ADD}"
    );
    let output = "pub use core::ops::Add";
    pending_extent(&items, output);

    // Only the settled overload accepts a boolean RHS.
    let errors = generation_query(
        &items.replace("let b = Target {}", "let b = true"),
        output,
        "Mark",
        "[u8; 1]",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn provider_callable_value() {
    pending_extent(
        "impl generated::Fn<()> for Target {
    type Out = usize
    const fn call(self) -> usize { 1 }
}
const fn length() -> usize {
    let f = Target {}
    f()
}
impl Mark for [u8; length()] {}",
        "pub use core::functional::Fn",
    );
    pending_extent(
        "impl generated::FnMut<()> for Target {
    type Out = usize
    const fn call_mut(mut self) -> usize { 1 }
}
const fn length() -> usize {
    let mut f = Target {}
    f()
}
impl Mark for [u8; length()] {}",
        "pub use core::functional::FnMut",
    );
}

#[test]
fn provider_rejected_only_method() {
    pending_extent(
        "pub struct W<T> { pub x: T }
pub trait Missing {}
pub trait First { const fn read(self) -> usize }
impl<T: Missing> First for W<T> { const fn read(self) -> usize { 2 } }
const fn length() -> usize { W { x: Target {} }.read() }
impl Mark for [u8; length()] {}",
        "pub trait Second { const fn read(self) -> usize }
impl self::Second for ingot::W<ingot::Target> { const fn read(self) -> usize { 1 } }",
    );
}

#[test]
fn provider_import_prefix() {
    assert_pending_query(
        "use generated::sub\nuse sub::Known\nimpl Known for Target {}",
        "pub mod sub { pub use ingot::Mark as Known }",
        "Mark",
        "Target",
    );
    assert_pending_query(
        "use generated::sub\nuse sub::Known\nimpl Mark for Known {}",
        "pub mod sub { pub type Known = bool }",
        "Mark",
        "bool",
    );
}

#[test]
fn provider_method_sibling_bounds() {
    for predicates in [
        "T: Bind<Out = U>, U: Missing",
        "U: Missing, T: Bind<Out = U>",
    ] {
        let errors = generation_query(
            &format!(
                "pub struct W<T> {{ x: T }}
pub trait Bind {{ type Out }}
impl Bind for Target {{ type Out = bool }}
pub trait Missing {{}}
pub trait First {{ const fn read(self) -> usize }}
impl First for W<Target> {{ const fn read(self) -> usize {{ 1 }} }}
impl<T, U> generated::Second<T> for W<T> where {predicates} {{ const fn read(self) -> usize {{ 2 }} }}
const fn length() -> usize {{ W {{ x: Target {{}} }}.read() }}
impl Mark for [u8; length()] {{}}"
            ),
            "pub trait Second<T> { const fn read(self) -> usize }",
            "Mark",
            "[u8; 1]",
        );
        assert!(errors.is_empty(), "{errors}");
    }
}

fn ruled_out_header(items: &str, goal: &str) {
    let errors = generation_query(items, "pub use ingot::Known as Pick", goal, "Target");
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn provider_inherited_binding() {
    ruled_out_header(
        "pub trait Known { type Out = bool }\nimpl generated::Pick for Target {}",
        "Known<Out = u256>",
    );
}

#[test]
fn provider_const_binding() {
    ruled_out_header(
        "pub trait Known { type Out }\nimpl generated::Pick for Target { type Out = [u8; 1] }",
        "Known<Out = [u8; 2]>",
    );
    ruled_out_header(
        "pub trait Known<T> {}\nimpl generated::Pick<[u8; 1]> for Target {}",
        "Known<[u8; 2]>",
    );
}

#[test]
fn provider_normalized_binding() {
    ruled_out_header(
        "pub trait Pick { type Item }
impl Pick for Target { type Item = bool }
pub trait Known { type Out }
impl generated::Pick for Target { type Out = <Target as Pick>::Item }",
        "Known<Out = u256>",
    );
}

#[test]
fn provider_nested_witness() {
    check_witness("type Get = Holder<DepYes>::Out", "", "Get");
    check_witness(
        "pub struct Box<T> { value: T }\nimpl Outer for Box<bool> {}",
        "",
        "Box<Holder<DepYes>::Out>",
    );
    check_witness(
        "pub trait Next { type Item }\nimpl Next for bool { type Item = bool }",
        "",
        "Holder<DepYes>::Out::Item",
    );
    check_witness(
        "use core::reflect::{field, field_ty}\npub struct Record { x: Holder<DepYes>::Out }",
        "",
        "field_ty(field(Record, 0))",
    );
}

#[test]
fn provider_visible_reexport() {
    assert_pending_query(
        "pub trait First { type Out }
pub trait Second { type Out }
impl First for Target { type Out = bool }
impl generated::Other for Target { type Out = u256 }
impl Mark for Target::Out {}",
        "pub use ingot::Second as Other",
        "Mark",
        "bool",
    );
}

#[test]
fn provider_hidden_competitor() {
    pending_extent(
        "pub mod hidden {
    pub trait First { const fn read(self) -> usize }
    impl self::First for ingot::Target { const fn read(self) -> usize { 2 } }
}
const fn length() -> usize { Target {}.read() }
impl Mark for [u8; length()] {}",
        "pub trait Second { const fn read(self) -> usize }
impl self::Second for ingot::Target { const fn read(self) -> usize { 1 } }",
    );
}

#[test]
fn provider_projected_operator_rhs() {
    let items = BINARY_ADD.replace("generated::Add", "generated::Add<<Target as Pick>::Out>");
    pending_extent(
        &format!(
            "pub trait Pick {{ type Out }}\nimpl Pick for Target {{ type Out = Target }}\n{items}"
        ),
        "pub use core::ops::Add",
    );
}

#[test]
fn provider_enclosing_import() {
    pending_extent(
        "use generated::sub
const fn length() -> usize {
    use sub::N
    N
}
impl Mark for [u8; length()] {}",
        "pub mod sub { pub const N: usize = 1 }",
    );
}

#[test]
fn provider_import_alias() {
    assert_pending_query(
        "use generated::Known\nuse Known as Alias\nimpl Alias for Target {}",
        "pub use ingot::Mark as Known",
        "Mark",
        "Target",
    );
}

const FIRST_READ: &str = "pub trait First { const fn read(self) -> usize }
impl First for Target { const fn read(self) -> usize { 1 } }
const fn length() -> usize { Target {}.read() }
impl Mark for [u8; length()] {}";

#[test]
fn provider_visible_method_import() {
    pending_extent(
        &format!("use generated::Second\n{FIRST_READ}"),
        "pub trait Second { const fn read(self) -> usize }
impl self::Second for ingot::Target { const fn read(self) -> usize { 2 } }",
    );
}

const SECOND_OUT: &str = "pub trait Second { type Out }
impl self::Second for ingot::Target { type Out = u256 }";

#[test]
fn provider_visible_type_import() {
    assert_pending_query(
        "use generated::Second
pub trait First { type Out }
impl First for Target { type Out = bool }
impl Mark for Target::Out {}",
        SECOND_OUT,
        "Mark",
        "bool",
    );
}

#[test]
fn provider_hidden_type() {
    assert_pending_query(
        "pub mod hidden {
    pub trait First { type Out }
    impl self::First for ingot::Target { type Out = bool }
}
impl Mark for Target::Out {}",
        SECOND_OUT,
        "Mark",
        "bool",
    );
}

#[test]
fn provider_hidden_constant() {
    pending_extent(
        "pub mod hidden {
    pub trait First { const N: usize }
    impl self::First for ingot::Target { const N: usize = 1 }
}
impl Mark for [u8; Target::N] {}",
        "pub trait Second { const N: usize }
impl self::Second for ingot::Target { const N: usize = 2 }",
    );
}

fn resolved_provider_bounds(member: &str, first: &str, second: &str, usage: &str) {
    for predicates in [
        "U: Missing, T: Bind<Out = U>",
        "T: Bind<Out = U>, U: Missing",
    ] {
        let errors = generation_query(
            &format!(
                "pub struct W<T> {{ x: T }}
pub trait Bind {{ type Out }}
impl Bind for Target {{ type Out = bool }}
pub trait Missing {{}}
pub trait First {{ {member} }}
pub trait Second {{ {member} }}
impl First for W<Target> {{ {first} }}
impl<T, U> Second for W<T> where {predicates} {{ {second} }}
{usage}"
            ),
            "pub struct Ready {}",
            "Mark",
            "[u8; 1]",
        );
        assert!(errors.is_empty(), "{predicates}: {errors}");
    }
}

#[test]
fn provider_resolved_method_bounds() {
    resolved_provider_bounds(
        "const fn read(self) -> usize",
        "const fn read(self) -> usize { 1 }",
        "const fn read(self) -> usize { 2 }",
        "const fn length() -> usize { W { x: Target {} }.read() }\nimpl Mark for [u8; length()] {}",
    );
}

#[test]
fn provider_resolved_constant_bounds() {
    resolved_provider_bounds(
        "const N: usize",
        "const N: usize = 1",
        "const N: usize = 2",
        "impl Mark for [u8; W<Target>::N] {}",
    );
}

#[test]
fn provider_incompatible_members() {
    for (decl, member) in [
        (
            "const fn read(self) -> usize",
            "const fn read(self) -> usize { 1 }",
        ),
        ("const X: usize", "const X: usize = 1"),
    ] {
        let errors = generation_query(
            &format!("pub trait Known {{}}\nimpl generated::Pick for Target {{ {member} }}"),
            &format!("pub trait Pick {{ {decl} }}"),
            "Known",
            "Target",
        );
        assert!(errors.is_empty(), "{errors}");
    }
}

#[test]
fn provider_pending_inherent_method_visibility() {
    let items = r#"
impl Target { pub const fn read(self) -> usize { 1 } }
pub mod sibling {
    impl ingot::generated::Ready {
        VIS const fn read(self) -> usize { 2 }
    }
}
const fn length() -> usize { Target {}.read() }
impl Mark for [u8; length()] {}
"#;
    let output = "pub struct Ready {}";
    let errors = generation_query(&items.replace("VIS", ""), output, "Mark", "[u8; 1]");
    assert!(errors.is_empty(), "{errors}");

    pending_extent(&items.replace("VIS", "pub"), output);
}

#[test]
fn provider_unrelated_method() {
    let errors = generation_query(
        &format!(
            "{FIRST_READ}\nimpl generated::Second for Target {{ const fn other(self) -> usize {{ 2 }} }}"
        ),
        "pub trait Second { const fn other(self) -> usize }",
        "Mark",
        "[u8; 1]",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn provider_projection_rhs_witness() {
    let items = "pub trait Ident { type Item }
impl Ident for bool { type Item = bool }
pub trait More { type Inner }
impl<T: Mark> More for Holder<T> { type Inner = <bool as Ident>::Item }
impl More for bool { type Inner = <bool as Ident>::Item }";
    check_witness(items, "", "Holder<DepYes>::Inner");
    check_witness(items, "", "Holder<DepYes>::Out::Inner");
}

#[test]
fn provider_selected_header_witness() {
    check_witness(
        "pub struct Box<T> { x: T }\nimpl Outer for Box<Holder<DepYes>::Out> {}",
        "",
        "Box<bool>",
    );
}

#[test]
fn provider_rejected_header_witness() {
    check_witness_dependency(
        "pub struct Box<T> { x: T }
impl Outer for Box<Holder<DepYes>::Out> {}
impl Outer for Box<u256> {}",
        "",
        "Box<u256>",
        false,
    );
}

#[test]
fn provider_block_shadow() {
    pending_extent(
        "pub mod sub { pub const N: usize = 2 }
const fn length() -> usize {
    use generated::sub
    use sub::N
    N
}
impl Mark for [u8; length()] {}",
        "pub mod sub { pub const N: usize = 1 }",
    );
}

fn settled_extent(items: &str, output: &str) {
    let errors = generation_query(items, output, "Mark", "[u8; 1]");
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn provider_callable_shape() {
    for (trait_name, method, mutable) in [("Fn", "call", ""), ("FnMut", "call_mut", "mut ")] {
        for (args, params) in [("(u256,)", ", _ b: u256"), ("()", "")] {
            settled_extent(
                &format!(
                    "impl core::functional::{trait_name}<(bool,)> for Target {{
    type Out = usize
    const fn {method}({mutable}self, _ b: bool) -> usize {{ 1 }}
}}
impl generated::{trait_name}<{args}> for Target {{
    type Out = usize
    const fn {method}({mutable}self{params}) -> usize {{ 2 }}
}}
const fn length() -> usize {{
    let {mutable}f = Target {{}}
    f(true)
}}
impl Mark for [u8; length()] {{}}"
                ),
                &format!("pub use core::functional::{trait_name}"),
            );
        }
    }
}

#[test]
fn provider_hidden_override() {
    settled_extent(
        &format!(
            "{FIRST_READ}
impl generated::Second for Target {{
 const fn read(self) -> usize {{ 2 }}
 const X: usize = 1
}}"
        ),
        "pub trait Second { const fn read(self) -> usize
 const X: usize }",
    );
}

#[test]
fn provider_unrelated_associated_items() {
    for items in [
        "pub trait First { const N: usize }
impl First for Target { const N: usize = 1 }
impl Mark for [u8; Target::N] {}",
        "pub trait First { type Out }
impl First for Target { type Out = u8 }
impl Mark for [Target::Out; 1] {}",
    ] {
        settled_extent(
            &format!(
                "{items}
impl generated::Other for Target {{ const X: usize = 1 }}"
            ),
            "pub trait Other { const X: usize }",
        );
    }
}

#[test]
fn provider_required_members() {
    for (required, decl, member) in [
        ("const fn read(self) -> usize", "", ""),
        ("type Out", "", ""),
        ("const N: usize", "", ""),
        (
            "const fn read(self) -> usize",
            "const fn read(self) -> bool",
            "const fn read(self) -> bool { true }",
        ),
    ] {
        let errors = generation_query(
            &format!(
                "pub trait Known {{ {required} }}
impl generated::Other for Target {{ {member} }}"
            ),
            &format!("pub trait Other {{ {decl} }}"),
            "Known",
            "Target",
        );
        assert!(errors.is_empty(), "{errors}");
    }
}

#[test]
fn provider_inherent_constant_bounds() {
    for predicates in [
        "U: Missing, T: Bind<Out = U>",
        "T: Bind<Out = U>, U: Missing",
    ] {
        settled_extent(
            &format!(
                "pub trait Missing {{}}
pub struct W<T> {{ x:T }}
impl<T,U> W<T> where {predicates} {{ pub const N: usize = 2 }}
pub trait Bind {{ type Out }}
impl Bind for Target {{ type Out = bool }}
pub trait First {{ const N: usize }}
impl First for W<Target> {{ const N: usize = 1 }}
impl Mark for [u8; W<Target>::N] {{}}"
            ),
            "pub struct Ready {}",
        );
    }
}

#[test]
fn provider_trait_argument_witness() {
    check_witness(
        "pub trait Through<T> {}
impl Through<Holder<DepYes>::Out> for u256 {}
impl<T: Through<bool>> Outer for (T,) {}",
        "",
        "(u256,)",
    );
}

const EXTENT_IMPL: &str = "pub trait Through { const N: usize }
impl<T: Mark> Through for Holder<T> { const N: usize = 1 }";

#[test]
fn provider_subject_extent_witness() {
    check_witness(
        &format!("{EXTENT_IMPL}\nimpl Outer for [u8; 1] {{}}"),
        "",
        "[u8; Holder<DepYes>::N]",
    );
}

#[test]
fn provider_header_extent_witness() {
    check_witness(
        &format!("{EXTENT_IMPL}\nimpl Outer for [u8; Holder<DepYes>::N] {{}}"),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_inner_import_shadows_local() {
    for import in ["N", "*"] {
        assert_pending_query(
            &format!(
                "const fn length() -> usize {{
 let N: usize = 2
 {{ use generated::{import}
 N }}
}}
impl Mark for [u8; length()] {{}}"
            ),
            "pub const N: usize = 1",
            "Mark",
            "[u8; 2]",
        );
    }
}

#[test]
fn reflection_inner_import_shadows_parameter() {
    for import in ["N", "*"] {
        assert_pending_query(
            &format!(
                "const fn length<const N: usize>() -> usize {{
 use generated::{import}
 N
}}
impl Mark for [u8; length<2>()] {{}}"
            ),
            "pub const N: usize = 1",
            "Mark",
            "[u8; 2]",
        );
    }
}

#[test]
fn reflection_explicit_reexport_member() {
    settled_extent(
        "mod middle {
 pub const N: usize = 1
 pub use ingot::generated::*
}
use middle::N
impl Mark for [u8; N] {}",
        "pub const N: usize = 2",
    );
}

#[test]
fn reflection_solved_inherent_bounds() {
    for predicates in [
        "U: Missing, T: Bind<Out = U>",
        "T: Bind<Out = U>, U: Missing",
    ] {
        let errors = generation_query(
            &format!(
                "pub trait Missing {{}}
impl Missing for bool {{}}
pub struct W<T> {{ x:T }}
impl<T,U> W<T> where {predicates} {{ pub const N: usize = 2 }}
pub trait Bind {{ type Out }}
impl Bind for Target {{ type Out = bool }}
impl Mark for [u8; W<Target>::N] {{}}
static_assert(W<Target>::N == 2)"
            ),
            "pub struct Ready {}",
            "Mark",
            "[u8; 2]",
        );
        assert!(errors.is_empty(), "{errors}");
    }
}

#[test]
fn reflection_incompatible_default() {
    for method in [
        "read(self, _ n: bool) -> usize { 2 }",
        "read(self) -> bool { true }",
    ] {
        settled_extent(
            &format!(
                "{FIRST_READ}
pub trait Second {{ const fn {method} }}
impl generated::Pick for Target {{}}"
            ),
            "pub use ingot::Second as Pick",
        );
    }
}

#[test]
fn reflection_incompatible_methods() {
    for (params, required, decl, method, goal) in [
        (
            "",
            "read(self, _ n: [u8; 1])",
            "read(self, _ n: [u8; 2])",
            "read(self, _ n: [u8; 2]) {}",
            "Known",
        ),
        (
            "",
            "read(self)",
            "read<T>(self)",
            "read<T>(self) {}",
            "Known",
        ),
        (
            "<T>",
            "read(self) -> T",
            "read(self) -> usize",
            "read(self) -> usize { 1 }",
            "Known<bool>",
        ),
    ] {
        let errors = generation_query(
            &format!(
                "pub trait Known{params} {{ const fn {required} }}
impl generated::Other{} for Target {{ const fn {method} }}",
                if params.is_empty() { "" } else { "<bool>" }
            ),
            &format!("pub trait Other{params} {{ const fn {decl} }}"),
            goal,
            "Target",
        );
        assert!(errors.is_empty(), "{errors}");
    }
}

#[test]
fn reflection_incompatible_constant() {
    let errors = generation_query(
        "pub trait Known { const X: bool }
impl generated::Other for Target { const X: usize = 1 }",
        "pub trait Other { const X: usize }",
        "Known",
        "Target",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn reflection_nested_extent_witness() {
    for (items, extent, subject) in [
        ("const SIZE: usize = Holder<DepYes>::N", "SIZE", "[u8; 1]"),
        (
            "const fn size() -> usize { Holder<DepYes>::N }",
            "size()",
            "[u8; 1]",
        ),
        ("", "Holder<DepYes>::N + 1", "[u8; 2]"),
    ] {
        check_witness(
            &format!("{EXTENT_IMPL}\n{items}\nimpl Outer for [u8; {extent}] {{}}"),
            "",
            subject,
        );
    }
}

#[test]
fn reflection_predicate_extent_witness() {
    for items in [
        "pub trait Through2<A> {}
impl Through2<[u8; 1]> for u256 {}
impl<T: Through2<[u8; Holder<DepYes>::N]>> Outer for (T,) {}",
        "pub trait Through2 { type Out }
impl Through2 for u256 { type Out = [u8; 1] }
impl<T: Through2<Out = [u8; Holder<DepYes>::N]>> Outer for (T,) {}",
        "pub trait Through2 { type Item }
impl Through2 for u256 { type Item = [u8; Holder<DepYes>::N] }
impl<T: Through2<Item = [u8; 1]>> Outer for (T,) {}",
    ] {
        check_witness(&format!("{EXTENT_IMPL}\n{items}"), "", "(u256,)");
    }
}

#[test]
fn reflection_inherent_extent_witness() {
    check_witness(
        "impl<T: Mark> Holder<T> { pub const N: usize = 1 }
impl Outer for [u8; Holder<DepYes>::N] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_unused_binding_has_no_witness() {
    check_witness_dependency(
        &format!(
            "{EXTENT_IMPL}
pub trait Through2 {{ type Item }}
impl Through2 for u256 {{ type Item = [u8; Holder<DepYes>::N] }}
impl<T: Through2> Outer for (T,) {{}}"
        ),
        "",
        "(u256,)",
        false,
    );
}

#[test]
fn reflection_pending_primitive_shadow() {
    pending_extent(
        "pub trait Size { const N: usize }
impl Size for u8 { const N: usize = 1 }
impl Size for bool { const N: usize = 2 }
const fn length() -> usize {
 use generated::*
 <u8 as ingot::Size>::N
}
impl Mark for [u8; length()] {}
static_assert(length() == 2)",
        "pub type u8 = bool",
    );
}

#[test]
fn reflection_call_prerequisite_witness() {
    check_witness(
        "pub trait Measure { const fn size() -> usize }
impl<T: Mark> Measure for Holder<T> { const fn size() -> usize { 1 } }
impl Outer for [u8; Holder<DepYes>::size()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_rejected_inherent_sibling() {
    settled_extent(
        "pub trait Missing {}
pub struct W<T> { x: T }
impl<T: generated::Other + Missing> W<T> { pub const N: usize = 2 }
pub trait First { const N: usize }
impl First for W<Target> { const N: usize = 1 }
impl Mark for [u8; W<Target>::N] {}
static_assert(W<Target>::N == 1)",
        "pub trait Other {}",
    );
}

#[test]
fn reflection_glob_unrelated_reexport() {
    settled_extent(
        "mod sub {
 pub const X: usize = 1
 pub use ingot::generated::Y
}
use sub::*
impl Mark for [u8; X] {}",
        "pub const Y: usize = 2",
    );
}

#[test]
fn reflection_unnamed_binding() {
    settled_extent(
        "const X: usize = 1
const fn length() -> usize {
 use generated::X as _
 X
}
impl Mark for [u8; length()] {}",
        "pub trait X {}",
    );
}

#[test]
fn reflection_unrelated_const_witness() {
    check_witness_dependency(
        EXTENT_IMPL,
        "let unrelated = Holder<DepYes>::N",
        "bool",
        true,
    );
}

#[test]
fn reflection_unused_helper_operands() {
    check_witness_dependency(
        &format!(
            "{EXTENT_IMPL}
pub trait Measure {{ const fn size() -> usize }}
impl<T: Mark> Measure for Holder<T> {{ const fn size() -> usize {{ 1 }} }}
const fn length() -> usize {{
 let unused = Holder<DepYes>::N
 let another = Holder<DepYes>::size()
 1
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
        true,
    );
}

#[test]
fn reflection_private_import_cannot_hide_exported_glob() {
    pending_extent(
        "const N: usize = 1
mod defs { pub const N: usize = 1 }
mod sub {
 use ingot::defs::N
 pub use ingot::generated::*
}
const fn length() -> usize {
 use ingot::sub::*
 N
}
impl Mark for [u8; length()] {}
static_assert(length() == 2)",
        "pub const N: usize = 2",
    );
}

#[test]
fn reflection_definition_beats_pending_named_import() {
    settled_extent(
        "const N: usize = 1
use generated::N
impl Mark for [u8; N] {}
static_assert(N == 1)",
        "pub const N: usize = 2",
    );
}

#[test]
fn reflection_glob_excludes_itself_from_prefix() {
    settled_extent(
        "mod defs { pub const N: usize = 1 }
mod sub {
 pub use ingot::defs::N
 pub use ingot::generated::*
}
const fn length() -> usize {
 use sub::*
 N
}
impl Mark for [u8; length()] {}",
        "pub const N: usize = 2",
    );
}

#[test]
fn reflection_unnamed_trait_stays_local() {
    settled_extent(
        "pub trait First { const N: usize }
impl First for Target { const N: usize = 1 }
mod hidden { use ingot::generated::Other as _ }
use ingot::hidden::*
impl Mark for [u8; Target::N] {}",
        "pub trait Other {}",
    );
}

#[test]
fn reflection_free_call_bound() {
    check_witness(
        "const fn size<T: Mark>() -> usize { 1 }
impl Outer for [u8; size<DepYes>()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_inherent_call_bound() {
    check_witness(
        "impl Holder<bool> { pub const fn size<T: Mark>() -> usize { 1 } }
impl Outer for [u8; Holder<bool>::size<DepYes>()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_trait_call_bound() {
    check_witness(
        "pub trait Measure { const fn size<T: Mark>() -> usize }
impl Measure for bool { const fn size<T: Mark>() -> usize { 1 } }
impl Outer for [u8; bool::size<DepYes>()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_dispatch_associated_condition() {
    check_witness(
        "pub trait Through { type Out }
impl Through for bool { type Out = Holder<DepYes>::Out }
pub trait Measure { const fn size() -> usize }
impl<T: Through<Out = bool>> Measure for Holder<T> { const fn size() -> usize { 1 } }
impl Outer for [u8; Holder<bool>::size()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_inherent_receiver_projection() {
    check_witness(
        "impl Holder<Holder<DepYes>::Out> { pub const N: usize = 1 }
impl Outer for [u8; Holder<bool>::N] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_branch_subject() {
    check_witness(
        EXTENT_IMPL,
        "let subj: Type = if Holder<DepYes>::N == 1 { bool } else { u256 }",
        "subj",
    );
}

#[test]
fn reflection_unused_type_projection() {
    check_witness_dependency("", "let unused: Type = Holder<DepYes>::Out", "bool", true);
}

fn check_extent_dependency(body: &str, expected: bool) {
    check_witness_dependency(
        &format!(
            "{EXTENT_IMPL}
const fn length() -> usize {{
 {body}
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
        expected,
    );
}

#[test]
fn reflection_unevaluated_branch_has_no_witness() {
    check_extent_dependency("if false { Holder<DepYes>::N } else { 1 }", false);
}

#[test]
fn reflection_unused_branch() {
    check_extent_dependency(
        "let unused: usize = if Holder<DepYes>::N == 1 { 1 } else { 2 }
 1",
        true,
    );
}

#[test]
fn reflection_overwritten_field() {
    check_extent_dependency(
        "var vals: (usize, usize) = (Holder<DepYes>::N, 1)
 vals.0 = 1
 vals.0",
        true,
    );
}

#[test]
fn reflection_sibling_field() {
    check_extent_dependency(
        "let vals: (usize, usize) = (Holder<DepYes>::N, 1)
 vals.1",
        true,
    );
}

#[test]
fn reflection_nested_returned_fields() {
    for field in [0, 1] {
        check_witness_dependency(
            &format!(
                "{EXTENT_IMPL}
const fn pair() -> (usize, usize) {{ (Holder<DepYes>::N, 1) }}
const fn length() -> usize {{
 var vals: ((usize, usize), usize) = (pair(), 1)
 vals.1 = 1
 let inner = vals.0
 inner.{field}
}}
impl Outer for [u8; length()] {{}}"
            ),
            "",
            "[u8; 1]",
            true,
        );
    }
}

#[test]
fn reflection_shadowed_trait_glob() {
    settled_extent(
        "pub trait First { const N: usize }
impl First for Target { const N: usize = 1 }
mod sub {
 pub trait Other {}
 pub use ingot::generated::Other
}
use ingot::sub::*
impl Mark for [u8; Target::N] {}
static_assert(Target::N == 1)",
        "pub trait Other {}",
    );
}

#[test]
fn reflection_solved_default_signature() {
    settled_extent(
        "pub trait Bind { type Out }
impl Bind for Target { type Out = u256 }
pub struct W<T> { x: T }
pub trait First { const fn read(self, _ n: bool) -> usize }
impl First for W<Target> { const fn read(self, _ n: bool) -> usize { 1 } }
pub trait Second<U> { const fn read(self, _ n: U) -> usize { 2 } }
impl<T, U> generated::Pick<U> for W<T> where T: Bind<Out = U> {}
const fn length() -> usize { W { x: Target {} }.read(true) }
impl Mark for [u8; length()] {}
static_assert(length() == 1)",
        "pub use ingot::Second as Pick",
    );
}

#[test]
fn reflection_conditional_write() {
    check_extent_dependency(
        "var n: usize = 1
 if Holder<DepYes>::N == 2 { n = 2 }
 n",
        true,
    );
    check_extent_dependency(
        "var pair: (usize, usize) = (1, 1)
 if Holder<DepYes>::N == 2 { pair.0 = 2 }
 pair.1",
        true,
    );
}

#[test]
fn reflection_inherent_method_projection() {
    check_witness(
        "impl Holder<Holder<DepYes>::Out> { pub const fn size() -> usize { 1 } }
impl Outer for [u8; Holder<bool>::size()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_requested_binding_projection() {
    check_witness(
        "pub trait More { type Out }
impl More for bool { type Out = bool }
const fn length<T: More<Out = Holder<DepYes>::Out>>() -> usize { 1 }
impl Outer for [u8; length<bool>()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_const_argument() {
    for body in ["N", "1"] {
        check_witness_dependency(
            &format!(
                "{EXTENT_IMPL}
const fn measure<const N: usize>() -> usize {{ {body} }}
impl Outer for [u8; measure<{{ Holder<DepYes>::N }}>()] {{}}"
            ),
            "",
            "[u8; 1]",
            true,
        );
    }
}

#[test]
fn reflection_dynamic_store() {
    check_extent_dependency(
        "var vals: [usize; 2] = [1, 1]
 vals[Holder<DepYes>::N] = 2
 vals[0]",
        true,
    );
    check_extent_dependency(
        "var vals: [usize; 2] = [1, 1]
 vals[Holder<DepYes>::N] = 2
 vals[0] = 1
 vals[0]",
        true,
    );
}

#[test]
fn reflection_named_pair() {
    for field in [1, 0] {
        check_witness_dependency(
            &format!(
                "{EXTENT_IMPL}
const PAIR: (usize, usize) = (Holder<DepYes>::N, 1)
const fn length() -> usize {{
 let unused = PAIR.0
 PAIR.{field}
}}
impl Outer for [u8; length()] {{}}"
            ),
            "",
            "[u8; 1]",
            true,
        );
    }
}

#[test]
fn reflection_repeated_element() {
    for index in [0, 1] {
        check_extent_dependency(
            &format!(
                "var vals: [usize; 2] = [Holder<DepYes>::N; 2]
 vals[0] = 1
 vals[{index}]"
            ),
            true,
        );
    }
}

#[test]
fn reflection_enum_tag() {
    check_witness_dependency(
        &format!(
            "{EXTENT_IMPL}
pub enum E {{ A(usize), B }}
const fn length() -> usize {{
 match E::A(Holder<DepYes>::N) {{ E::A(_) => 1, E::B => 2 }}
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
        true,
    );
}

#[test]
fn reflection_input_type_projection() {
    check_witness(
        "pub fn give<T>() -> Type { T }",
        "",
        "give<Holder<DepYes>::Out>()",
    );
}

#[test]
fn reflection_input_forwarded_const() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
const fn inner<const N: usize>() -> usize {{ N }}
const fn outer<const N: usize>() -> usize {{ inner<N>() }}
impl Outer for [u8; outer<{{ Holder<DepYes>::N }}>()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_input_const_in_type() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
pub fn give<const N: usize>() -> Type {{ [u8; N] }}
impl Outer for [u8; 1] {{}}"
        ),
        "",
        "give<{ Holder<DepYes>::N }>()",
    );
}

#[test]
fn reflection_input_const_pattern() {
    check_extent_dependency(
        "let x: usize = 1
 match x { <Holder<DepYes> as Through>::N => 1, _ => 2 }",
        true,
    );
}

#[test]
fn reflection_input_dispatched_write() {
    check_witness(
        "pub trait Set { const fn write(_ n: mut usize) }
impl<T: Mark> Set for Holder<T> { const fn write(_ n: mut usize) { n = 1 } }
const fn length() -> usize {
 var n: usize = 2
 Holder<DepYes>::write(mut n)
 n
}
impl Outer for [u8; length()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_input_skipped_write() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
const fn write(_ n: mut usize) {{ n = 2 }}
const fn length() -> usize {{
 var n: usize = 1
 if Holder<DepYes>::N == 2 {{ write(mut n) }}
 n
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_input_predicate_projection() {
    check_predicate_dependency(
        "pub trait With<A> {}\nimpl With<bool> for bool {}",
        "",
        "With<Holder<DepYes>::Out>",
        "bool",
        true,
    );
}

#[test]
fn reflection_input_unused_formal() {
    check_witness_dependency(
        "pub fn give<T, U>() -> Type { U }",
        "",
        "give<Holder<DepYes>::Out, bool>()",
        true,
    );
}

#[test]
fn reflection_input_skipped_sibling_write() {
    check_witness_dependency(
        &format!(
            "{EXTENT_IMPL}
const fn write(_ n: mut usize) {{ n = 2 }}
const fn length() -> usize {{
 var pair: (usize, usize) = (1, 1)
 if Holder<DepYes>::N == 2 {{ write(mut pair.0) }}
 pair.1
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
        true,
    );
}

#[test]
fn reflection_alias_dynamic_index() {
    check_extent_dependency(
        "var vals: [usize; 2] = [1, 1]
 let slot = mut vals[Holder<DepYes>::N]
 slot = 2
 vals[0]",
        true,
    );
}

#[test]
fn reflection_alias_skipped_store() {
    check_extent_dependency(
        "var n: usize = 1
 if Holder<DepYes>::N == 2 {
     let alias = mut n
     alias = 2
 }
 n",
        true,
    );
}

#[test]
fn reflection_alias_materialized_after_store() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
const fn write(_ n: mut usize) -> usize {{
 n = Holder<DepYes>::N
 n
}}
const fn length() -> usize {{
 var n: usize = 2
 write(mut n)
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_effect_provider_mutable_output() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
struct Provider {{ value: usize }}
const fn write(_ n: mut usize) uses (p: Provider) {{ n = p.value }}
const fn length() -> usize {{
 var n: usize = 2
 with (Provider = Provider {{ value: Holder<DepYes>::N }}) {{ write(mut n) }}
 n
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_alias_skipped_loop_store() {
    check_extent_dependency(
        "var vals: [usize; 2] = [1, 1]
 var i: usize = 0
 while i < 2 {
     if i == 0 || Holder<DepYes>::N == 2 {
         let alias = mut vals[i]
         alias = 2
     }
     i += 1
 }
 vals[1]",
        true,
    );
}

#[test]
fn reflection_borrowed_match() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
const fn inspect(_ x: ref usize) -> usize {{
 match x {{ 1 => 1, _ => 2 }}
}}
const fn length() -> usize {{
 let n = Holder<DepYes>::N
 inspect(ref n)
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
    for (value, pattern) in [
        ("if Holder<DepYes>::N == 1 { E::A(1) } else { E::B }", "_"),
        ("E::A(Holder<DepYes>::N)", "_"),
        ("E::A(Holder<DepYes>::N)", "1"),
    ] {
        check_witness_dependency(
            &format!(
                "{EXTENT_IMPL}
pub enum E {{ A(usize), B }}
const fn inspect(_ x: ref E) -> usize {{
 match x {{ E::A({pattern}) => 1, _ => 2 }}
}}
const fn length() -> usize {{
 let e = {value}
 inspect(ref e)
}}
impl Outer for [u8; length()] {{}}"
            ),
            "",
            "[u8; 1]",
            true,
        );
    }
}

#[test]
fn reflection_dispatched_destination() {
    check_witness(
        "pub trait Project { const fn pick(_ pair: mut (usize, usize)) -> mut usize }
impl<T: Mark> Project for Holder<T> {
 const fn pick(_ pair: mut (usize, usize)) -> mut usize { mut pair.0 }
}
const fn length() -> usize {
 var pair: (usize, usize) = (1, 1)
 let slot = mut Holder<DepYes>::pick(mut pair)
 slot = 2
 pair.1
}
impl Outer for [u8; length()] {}",
        "",
        "[u8; 1]",
    );
    check_witness(
        "pub trait Project { const fn pick(_ x: mut usize, _ y: mut usize) -> mut usize }
impl<T: Mark> Project for Holder<T> {
 const fn pick(_ x: mut usize, _ y: mut usize) -> mut usize { mut x }
}
const fn length() -> usize {
 var x: usize = 1
 var y: usize = 1
 let slot = mut Holder<DepYes>::pick(mut x, mut y)
 slot = 2
 y
}
impl Outer for [u8; length()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_conditional_destination() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
const fn pick(_ pair: mut (usize, usize), _ first: bool) -> mut usize {{
 if first {{ mut pair.0 }} else {{ mut pair.1 }}
}}
const fn length() -> usize {{
 var pair: (usize, usize) = (1, 1)
 let slot = mut pick(mut pair, Holder<DepYes>::N == 1)
 slot = 2
 pair.1
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_unused_provider_field() {
    check_witness_dependency(
        &format!(
            "{EXTENT_IMPL}
struct Provider {{ first: usize, second: usize }}
const fn read_second() -> usize uses (p: Provider) {{ p.second }}
const fn length() -> usize {{
 with (Provider = Provider {{ first: Holder<DepYes>::N, second: 1 }}) {{ read_second() }}
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
        true,
    );
}

#[test]
fn reflection_constructed_bounds_record_witnesses() {
    check_witness(
        "type Identity<T: Mark> = T\nimpl Outer for DepYes {}",
        "let t: Type = DepYes",
        "Identity<t>",
    );
    check_witness(
        "pub struct Wrap<T: Mark> { x: T }\nimpl Outer for Wrap<DepYes> {}",
        "let t: Type = DepYes",
        "Wrap<t>",
    );
}

#[test]
fn reflection_constructed_bounds_defer_pending_providers() {
    for subject in ["Identity<t>", "Wrap<t>"] {
        let errors = generation_query_with_setup(
            "pub trait Gate {}
impl Gate for generated::Ready {}
type Identity<T: Gate> = T
pub struct Wrap<T: Gate> { x: T }",
            "pub type Ready = Target",
            "Mark",
            "let t: Type = Target",
            subject,
        );
        assert!(
            errors.contains("19-0000") && errors.matches("error[").count() == 1,
            "{subject}: {errors}"
        );
    }
}

#[test]
fn reflection_written_alias_extent() {
    check_witness(
        &format!("{EXTENT_IMPL}\ntype A = [u8; Holder<DepYes>::N]\nimpl Outer for [u8; 1] {{}}"),
        "",
        "A",
    );
}

#[test]
fn reflection_named_constant_pattern_records_witnesses() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
const ONE: usize = Holder<DepYes>::N
const fn length() -> usize {{
    let x: usize = 1
    match x {{ ONE => 1, _ => 2 }}
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_static_application_bounds_record_witnesses() {
    for subject in ["give<Identity<DepYes>>()", "give<Wrap<Identity<DepYes>>>()"] {
        check_witness(
            "type Identity<T: Mark> = T
type Wrap<T> = T
pub fn give<T>() -> Type { T }
impl Outer for DepYes {}",
            "",
            subject,
        );
    }
    check_witness(
        "type Identity<T: Mark> = T\nimpl Outer for DepYes {}",
        "",
        "Identity<DepYes>",
    );
}

#[test]
fn reflection_repeat_length_records_witnesses() {
    check_extent_dependency("let a = [1; Holder<DepYes>::N]\n a[0]", true);
}

#[test]
fn reflection_written_subject_computed_alias() {
    check_witness(
        &format!("{EXTENT_IMPL}\ntype Chosen = if Holder<DepYes>::N == 1 {{ bool }} else {{ u8 }}"),
        "",
        "Chosen",
    );
}

#[test]
fn reflection_written_subject_signature_bound() {
    // N keeps the call deferred until substitution. Only the signature needs Mark.
    check_witness(
        "pub fn pick<T: Mark>(_ n: usize) -> Type { if n == 1 { bool } else { u8 } }
type Chosen<T: Mark, const N: usize> = pick<T>(N)
pub fn give<T>() -> Type { T }",
        "",
        "give<Chosen<DepYes, 1>>()",
    );
}

#[test]
fn reflection_written_computed_type() {
    for chosen in [
        "if Holder<DepYes>::N == 1 { u8 } else { u16 }",
        "choose()",
        "select<{ Holder<DepYes>::N }>()",
        "pick<Holder<DepYes>::Out>()",
    ] {
        check_witness(
            &format!(
                "{EXTENT_IMPL}
pub fn choose() -> Type {{ if Holder<DepYes>::N == 1 {{ u8 }} else {{ u16 }} }}
pub fn select<const N: usize>() -> Type {{ if N == 1 {{ u8 }} else {{ u16 }} }}
pub fn pick<T>() -> Type {{ u8 }}
type Chosen = {chosen}
impl Outer for Chosen {{}}"
            ),
            "",
            "u8",
        );
    }
}

#[test]
fn reflection_written_function_item() {
    for call in ["f()", "invoke(f)"] {
        check_witness(
            &format!(
                "{EXTENT_IMPL}
const fn read<const N: usize>() -> usize {{ N }}
const fn invoke<F: Fn() -> usize>(_ f: F) -> usize uses F::E {{ f() }}
const fn length() -> usize {{
    let f = read<{{ Holder<DepYes>::N }}>
    {call}
}}
impl Outer for [u8; length()] {{}}"
            ),
            "",
            "[u8; 1]",
        );
    }
    check_witness(
        "pub fn give<T>() -> Type { T }",
        "let f = give<Holder<DepYes>::Out>",
        "f()",
    );
}

#[test]
fn reflection_computed_binding_support() {
    let extra =
        format!("{EXTENT_IMPL}\nimpl Outer for u8 {{}}\nconst fn type_of<T>(_: T) -> Type {{ T }}");
    let binding = "let n: if Holder<DepYes>::N == 1 { u8 } else { u16 } = 0";
    check_witness(&extra, binding, "type_of(n)");
    check_witness(
        &extra,
        "let n: if Holder<DepYes>::N == 1 { u8 } else { u16 }",
        "u8",
    );
    for taken in [true, false] {
        check_witness_dependency(
            &extra,
            &format!("if {taken} {{ {binding}\n let _ = type_of(n) }}"),
            "u8",
            taken,
        );
    }
}

#[test]
fn reflection_computed_constant_support() {
    let extra = format!(
        "{EXTENT_IMPL}\nimpl Outer for u8 {{}}\nconst fn type_of<T>(_: T) -> Type {{ T }}\nconst V: if Holder<DepYes>::N == 1 {{ u8 }} else {{ u16 }} = 0"
    );
    for setup in ["", "let _ = V"] {
        check_witness(&extra, setup, "type_of(V)");
    }
}

#[test]
fn reflection_computed_constant_pattern_support() {
    check_witness(
        &format!(
            "{EXTENT_IMPL}
const V: if Holder<DepYes>::N == 1 {{ u8 }} else {{ u16 }} = 0
const fn length() -> usize {{
    let x: u8 = 0
    match x {{ V => 1, _ => 2 }}
}}
impl Outer for [u8; length()] {{}}"
        ),
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_computed_signature_support() {
    let ty = "if Holder<DepYes>::N == 1 { u8 } else { u16 }";
    check_witness(
        &format!(
            "{EXTENT_IMPL}\nimpl Outer for u8 {{}}\nconst fn helper(_ x: {ty}) -> Type {{ u8 }}"
        ),
        "",
        "helper(0)",
    );
    check_witness(
        &format!("{EXTENT_IMPL}\nimpl Outer for u8 {{}}\nconst fn helper() -> {ty} {{ 0 }}"),
        "let _ = helper()",
        "u8",
    );
}

#[test]
fn reflection_computed_cast_support() {
    for taken in [true, false] {
        check_witness_dependency(
            &format!("{EXTENT_IMPL}\nimpl Outer for u8 {{}}"),
            &format!(
                "if {taken} {{ let _ = 0 as (if Holder<DepYes>::N == 1 {{ u8 }} else {{ u16 }}) }}"
            ),
            "u8",
            taken,
        );
    }
}

#[test]
fn reflection_computed_default_support() {
    let extra = format!(
        "{EXTENT_IMPL}\nimpl Outer for u8 {{}}\nimpl Outer for u16 {{}}\nconst fn f<T = if Holder<DepYes>::N == 1 {{ u8 }} else {{ u16 }}>() -> Type {{ T }}"
    );
    check_witness_dependency(&extra, "", "f<u16>()", false);
    check_witness(&extra, "", "f()");
}

#[test]
fn reflection_computed_associated_constant_support() {
    let ty = "if Holder<DepYes>::N == 1 { u8 } else { u16 }";
    for declaration in [
        format!("impl Foo {{ const V: {ty} = 0 }}"),
        format!("trait Value {{ const V: {ty} }}\nimpl Value for Foo {{ const V: u8 = 0 }}"),
        format!("trait Value {{ const V: u8 }}\nimpl Value for Foo {{ const V: {ty} = 0 }}"),
    ] {
        check_witness(
            &format!(
                "{EXTENT_IMPL}\nimpl Outer for u8 {{}}\nconst fn type_of<T>(_: T) -> Type {{ T }}\nstruct Foo {{}}\n{declaration}"
            ),
            "",
            "type_of(Foo::V)",
        );
    }
}

#[test]
fn reflection_computed_field_support() {
    let extra = format!(
        "{EXTENT_IMPL}\nimpl Outer for u8 {{}}\npub struct Container {{ pub plain: u8, pub computed: if Holder<DepYes>::N == 1 {{ u8 }} else {{ u16 }} }}"
    );
    check_witness_dependency(&extra, "", "core::reflect::field_type(Container, 0)", false);
    check_witness(&extra, "", "core::reflect::field_type(Container, 1)");
    for query in [
        "core::intrinsic::size_of<Container>()",
        "core::intrinsic::storage_slots<Container>()",
        "core::reflect::size_of(Container)",
    ] {
        let binding = format!("let _ = {query}");
        check_witness_dependency(&extra, &format!("if false {{ {binding} }}"), "u8", false);
        check_witness(&extra, &binding, "u8");
    }
}

#[test]
fn reflection_alias_declaration_support() {
    let extra = "type Identity<T: Mark> = T
const V: Identity<DepYes> = DepYes {}
const fn type_of<T>(_: T) -> Type { T }
impl Outer for DepYes {}";
    let binding = "let n: Identity<DepYes> = DepYes {}";
    check_witness(extra, binding, "type_of(n)");
    check_witness(extra, "", "type_of(V)");
    check_witness_dependency(extra, &format!("if false {{ {binding} }}"), "DepYes", false);
}

#[test]
fn reflection_selected_impl_where_support() {
    let extra = "type Gate<T: Mark> = bool
struct Local {}
impl Outer for Local where Gate<DepYes>: Outer {}";
    check_witness(extra, "", "Local");
    check_witness_dependency(extra, "", "bool", false);
    check_witness(
        "type Gate<T: Mark> = bool\nconst fn extent() -> usize where Gate<DepYes>: Outer { 1 }\nimpl Outer for [u8; 1] {}",
        "",
        "[u8; extent()]",
    );
}

#[test]
fn reflection_supplied_const_declaration_support() {
    let extra = "type Size<T: Mark> = usize
const fn f<const N: Size<DepYes>>() -> usize { N }
struct Wrap<const N: Size<DepYes>> {}
impl Outer for [u8; 1] {}
impl Outer for Wrap<1> {}";
    check_witness(extra, "", "[u8; f<1>()]");
    check_witness(extra, "", "Wrap<1>");
    check_witness(extra, "let w: Wrap<1> = Wrap {}", "bool");
    check_witness_dependency(
        extra,
        "if false { let w: Wrap<1> = Wrap {} }",
        "bool",
        false,
    );
    check_witness_dependency(extra, "if false { let n = f<1>() }", "bool", false);
}

#[test]
fn reflection_const_default_support() {
    let extra = format!(
        "{EXTENT_IMPL}
const fn f<const N: usize = {{ Holder<DepYes>::N }}>() -> usize {{ N }}
pub struct Sized<const N: usize = {{ Holder<DepYes>::N }}> {{}}
impl Outer for Sized<1> {{}}
impl Outer for [u8; 1] {{}}"
    );
    check_witness(&extra, "", "[u8; f()]");
    check_witness_dependency(&extra, "", "[u8; f<1>()]", false);
    check_witness(&extra, "", "Sized");
    check_witness_dependency(&extra, "", "Sized<1>", false);
}

#[test]
fn reflection_associated_extent_declaration_support() {
    let ty = "if Holder<DepYes>::N == 1 { usize } else { u256 }";
    for declaration in [
        format!("trait Size {{ const N: {ty} }}\nimpl Size for Foo {{ const N: {ty} = 1 }}"),
        format!("impl Foo {{ const N: {ty} = 1 }}"),
    ] {
        check_witness(
            &format!("{EXTENT_IMPL}\nstruct Foo {{}}\n{declaration}\nimpl Outer for [u8; 1] {{}}"),
            "",
            "[u8; Foo::N]",
        );
    }
}

#[test]
fn reflection_associated_extent_receiver_support() {
    for (bound, expect_dep) in [(": Mark", true), ("", false)] {
        check_witness_dependency(
            &format!(
                "type Identity<T{bound}> = T
trait Size {{ const N: usize }}
impl Size for DepYes {{ const N: usize = 1 }}
impl Outer for [u8; 1] {{}}"
            ),
            "",
            "[u8; Identity<DepYes>::N]",
            expect_dep,
        );
    }
}

#[test]
fn reflection_irrefutable_or_pattern_support() {
    for (declaration, flag) in [
        ("", "Holder<Identity<DepYes>>::FLAG"),
        ("const FLAG: bool = Holder<Identity<DepYes>>::FLAG", "FLAG"),
    ] {
        for reached in [true, false] {
            let extra = format!(
                "type Identity<T: Mark> = T
impl<T> Holder<T> {{ pub const FLAG: bool = true }}
{declaration}
const fn length() -> usize {{
    if {reached} {{
        let (false | {flag}, _) = (true, true)
        1
    }} else {{ 1 }}
}}
impl Outer for [u8; length()] {{}}"
            );
            check_witness_dependency(&extra, "", "[u8; 1]", reached);
        }
    }
}

#[test]
fn reflection_trait_effect_provider_support() {
    check_witness(
        "const fn helper() -> usize uses (p: Mark) { 1 }
const fn length() -> usize {
    let provider = DepYes {}
    with (Mark = provider) { helper() }
}
impl Outer for [u8; length()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_effect_key_support() {
    for key in ["Holder", "With"] {
        for (declared, supplied, reached) in [
            ("Identity<DepYes>", "DepYes", true),
            ("DepYes", "Identity<DepYes>", true),
            ("DepYes", "Identity<DepYes>", false),
            ("DepYes", "DepYes", true),
        ] {
            let extra = format!(
                "type Identity<T: Mark> = T
trait With<T> {{}}
impl With<DepYes> for Holder<DepYes> {{}}
const fn helper() -> usize uses (p: {key}<{declared}>) {{ 1 }}
const fn length() -> usize {{
    let provider = Holder<DepYes> {{ value: DepYes {{}} }}
    if {reached} {{
        with ({key}<{supplied}> = provider) {{ helper() }}
    }} else {{ 1 }}
}}
impl Outer for [u8; length()] {{}}"
            );
            check_witness_dependency(&extra, "", "[u8; 1]", reached && declared != supplied);
        }
    }
}

#[test]
fn reflection_pattern_alias_support() {
    for reached in [true, false] {
        let extra = format!(
            "type Identity<T: Mark> = T
impl<T> Holder<T> {{ pub const N: usize = 1 }}
const fn length() -> usize {{
    let x: usize = 1
    if {reached} {{ match x {{ Holder<Identity<DepYes>>::N => 1, _ => 2 }} }} else {{ 1 }}
}}
impl Outer for [u8; length()] {{}}"
        );
        check_witness_dependency(&extra, "", "[u8; 1]", reached);
    }
}

#[test]
fn reflection_access_call_alias_support() {
    check_witness(
        "type Identity<T: Mark> = T
const fn project<T>(_ x: ref usize) -> ref usize { x }
const fn length() -> usize {
    let x: usize = 1
    let r = project<Identity<DepYes>>(ref x)
    r
}
impl Outer for [u8; length()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_variant_pattern_alias_support() {
    check_witness(
        "type Identity<T: Mark> = T
enum Choice<T> { Empty, Full(T) }
const fn length() -> usize {
    let x = Choice<DepYes>::Empty
    match x { Choice<Identity<DepYes>>::Empty => 1, _ => 2 }
}
impl Outer for [u8; length()] {}",
        "",
        "[u8; 1]",
    );
}

#[test]
fn reflection_provider_argument_support() {
    let common = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
use core::derive::Derive
use dep_impl::{DepYes, Mark}
type Identity<T: Mark> = T
pub struct Gen<T> {}
pub trait Outer {}
impl Outer for bool {}
pub trait Tag {}
pub struct Target {}
"#;
    for request in [
        r#"
impl<T> Generate for Gen<T> {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Outer>(bool)
        core::meta::empty<Item>()
    }
}
pub mod generated with (Gen<Identity<DepYes>>)
"#,
        r#"
impl<T> Derive<trait Tag> for Gen<T> {
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = implements<trait Outer>(bool)
        core::meta::empty<Item>()
    }
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        core::meta::empty<Item>()
    }
}
impl Tag for Target with (Gen<Identity<DepYes>>)
"#,
    ] {
        let source = format!("{common}{request}");
        check_request_dependency(&source, true);
        check_request_dependency(&source.replace("Identity<DepYes>", "DepYes"), false);
    }
}

#[test]
fn reflection_computed_field_construction_support() {
    let computed = "if Holder<DepYes>::N == 1 { u8 } else { u16 }";
    let extra = format!(
        "{EXTENT_IMPL}
impl Outer for u8 {{}}
const fn type_of<T>(_: T) -> Type {{ T }}
pub struct Container {{ pub computed: {computed} }}
pub enum Choice {{ Plain, Data {{ computed: {computed} }} }}"
    );
    for ctor in ["Container", "Choice::Data"] {
        let setup = format!("let n = 0; let _ = {ctor} {{ computed: n }}");
        check_witness(&extra, &setup, "type_of(n)");
        check_witness_dependency(&extra, &format!("if false {{ {setup} }}"), "u8", false);
    }
}

#[test]
fn reflection_omitted_alias_default_support() {
    let extra = "type Identity<T: Mark> = T
impl Outer for DepYes {}
impl Outer for u8 {}
const fn f<T = Identity<DepYes>>() -> Type { T }";
    check_witness(extra, "", "f()");
    check_witness_dependency(extra, "", "f<u8>()", false);
}

#[test]
fn reflection_nested_alias_rhs_support() {
    let extra = "type Identity<T: Mark> = T
type Chosen = Identity<DepYes>";
    let binding = "let n: Chosen = DepYes {}";
    check_witness(extra, binding, "bool");
    check_witness_dependency(extra, &format!("if false {{ {binding} }}"), "bool", false);
}

#[test]
fn reflection_projected_declaration_bound_support() {
    let extra = "trait Through { type Out }
impl Through for DepYes { type Out = Holder<DepYes>::Out }
struct Projected<T: Through> where T::Out: Outer { x: T }
const fn give<T: Through>() -> Type where T::Out: Outer { bool }";
    check_witness(extra, "", "give<DepYes>()");
    check_witness(extra, "let _ = Projected { x: DepYes {} }", "bool");
}

#[test]
fn reflection_nominal_argument_support() {
    let extra = "struct Wrap<T: Mark> { x: T }
const fn give<T>() -> Type { bool }
const fn omitted<T = Wrap<DepYes>>() -> Type { bool }";
    check_witness(extra, "", "give<Wrap<DepYes>>()");
    check_witness(extra, "", "give<Holder<Wrap<DepYes>>>()");
    check_witness(extra, "", "omitted()");
    check_witness_dependency(extra, "", "omitted<u8>()", false);
    check_witness(extra, "let _: Wrap<DepYes> = Wrap { x: DepYes {} }", "bool");
    let extra = format!(
        "{extra}
struct Pair<T: Mark>(T)
enum Choice<T: Mark> {{ One(T) }}
const fn make<T: Mark>(_ x: own T) -> Wrap<T> {{ Wrap {{ x }} }}"
    );
    for value in [
        "Wrap { x: DepYes {} }",
        "Pair(DepYes {})",
        "Choice::One(DepYes {})",
        "make(DepYes {})",
    ] {
        check_witness(&extra, &format!("let _ = {value}"), "bool");
        check_witness_dependency(
            &extra,
            &format!("if false {{ let _ = {value} }}"),
            "bool",
            false,
        );
    }
}

#[test]
fn reflection_omitted_trait_default_support() {
    let extra = "type Identity<T: Mark> = T
trait With<A = Identity<DepYes>> {}
impl With<DepYes> for bool {}
impl With<bool> for bool {}";
    check_predicate_dependency(extra, "", "With", "bool", true);
    check_predicate_dependency(extra, "", "With<bool>", "bool", false);
}

#[test]
fn reflection_selected_associated_type_support() {
    let extra = "type Identity<T: Mark> = T
struct Local {}
impl Outer for DepYes {}
impl Pick for Local { type Out = Identity<DepYes> }
trait PickDefault { type Inherited = Identity<DepYes> }
impl PickDefault for Local {}
struct Other {}
impl Pick for Other { type Out = bool }
impl PickDefault for Other { type Inherited = bool }";
    for name in ["Out", "Inherited"] {
        check_witness(extra, "", &format!("Local::{name}"));
        check_witness_dependency(extra, "", &format!("Other::{name}"), false);
    }
}

#[test]
fn reflection_constructed_alias_support() {
    let extra = "type Identity<T: Mark> = T
type Apply<T, U = Identity<DepYes>> = T
type Nested<T> = Identity<DepYes>
impl Outer for DepYes {}";
    check_witness(extra, "let t: Type = bool", "Apply<t>");
    check_witness_dependency(extra, "let t: Type = bool", "Apply<t, bool>", false);
    check_witness(extra, "let t: Type = bool", "Nested<t>");
}

#[test]
fn reflection_nested_selected_binding_support() {
    let extra = "type Identity<T: Mark> = T
struct Source {}
struct Step<T> { value: T }
impl Pick for Source { type Out = Step<DepYes> }
trait Next { type End }
impl Next for Step<DepYes> { type End = Identity<DepYes> }
impl Next for Step<bool> { type End = bool }
impl Outer for DepYes {}";
    check_witness(extra, "", "<Source::Out as Next>::End");
    check_witness_dependency(extra, "", "Step<bool>::End", false);
}

#[test]
fn reflection_pending_supertrait_reexport() {
    pending_extent(
        "mod old { pub trait Base { const N: usize } }
mod new { pub trait Base { const N: usize } }
impl old::Base for Target { const N: usize = 1 }
impl new::Base for Target { const N: usize = 2 }
mod bridge {
    pub use ingot::old::*
    pub use ingot::generated::Base
}
trait Via: bridge::Base {}
impl Mark for [u8; Target::N] {}
static_assert(Target::N == 2)",
        "pub use ingot::new::Base",
    );
}

#[test]
fn reflection_product_parameter_support() {
    for reached in [true, false] {
        let extra = format!(
            "type Identity<T: Mark> = T
const fn helper(_ (ref x, n): (ref Identity<DepYes>, own usize)) -> usize {{ n }}
const fn length() -> usize {{
    let v = DepYes {{}}
    if {reached} {{ helper((ref v, 1)) }} else {{ 1 }}
}}
impl Outer for [u8; length()] {{}}"
        );
        check_witness_dependency(&extra, "", "[u8; 1]", reached);
    }
}

#[test]
fn reflection_supertrait_ignores_unrelated_pending_name() {
    settled_extent(
        "mod old { pub trait Base { const N: usize } }
mod new { pub trait Base { const N: usize } }
impl old::Base for Target { const N: usize = 1 }
impl new::Base for Target { const N: usize = 2 }
mod bridge {
    pub use ingot::old::*
    pub use ingot::generated::Other
}
trait Via: bridge::Base {}
impl Mark for [u8; Target::N] {}
static_assert(Target::N == 1)",
        "pub use ingot::new::Base as Other",
    );
}

#[test]
fn reflection_dynamic_application_support() {
    let aliases = "type Identity<T: Mark> = T
type Apply<T, U> = T
trait Accept<T> {}
impl<T> Accept<DepYes> for T {}
struct Wrap<T: Accept<Identity<DepYes>>> { value: T }
type Checked<T: Accept<Identity<DepYes>>> = T";
    let predicates = format!(
        "{EXTENT_IMPL}
struct Bounded<const N: usize> where N == Holder<DepYes>::N {{ value: u256 }}
type Sized<T, const N: usize> = T"
    );
    for (extra, setup, subject) in [
        (aliases, "let t: Type = bool", "Apply<t, Identity<DepYes>>"),
        (aliases, "let t: Type = bool", "Wrap<t>"),
        (aliases, "let t: Type = bool", "Checked<t>"),
        (&predicates, "let n: usize = 1", "Bounded<n>"),
        (
            &predicates,
            "let t: Type = bool",
            "Sized<t, { Holder<DepYes>::N }>",
        ),
    ] {
        for taken in [true, false] {
            check_witness_dependency(
                extra,
                &format!("{setup}\n if {taken} {{ let _ = {subject} }}"),
                "bool",
                taken,
            );
        }
    }
}
