use std::collections::BTreeSet;

use common::{InputDb, diagnostics::CompleteDiagnostic, file::File, stdlib::is_embedded_builtin};
use fe_driver::DriverDataBase;
use hir::{
    analysis::{analysis_pass::GenerationDiag, diagnostics::DiagnosticVoucher},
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
        quote {}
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
        quote {}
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
        quote {}
    }
}

impl<T> Mark for Wrap<T> with (DeriveWithRequires)

pub struct ProbeDirectGen {}
impl Generate for ProbeDirectGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>(Wrap<NoOther>)
        quote {}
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
    let pending_subgoal_src = r#"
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
        quote {}
    }
}

impl<T> Mark for Wrap<T> with (DeriveWithRequires)
impl<T> Outer for Holder<T> where T: Mark {}

pub struct ProbeSubgoalGen {}
impl Generate for ProbeSubgoalGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Outer>(Holder<Wrap<NoOther>>)
        quote {}
    }
}

pub mod probe_subgoal with (ProbeSubgoalGen)
"#;
    let url4 = Url::parse("file:///implements_pending_derive_subgoal.fe").unwrap();
    let file4 = db
        .workspace()
        .touch(&mut db, url4, Some(pending_subgoal_src.to_string()));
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

    // 5. Pending generated module blocking negative `implements<P>`.
    let pending_mod_src = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}

pub trait Mark {}
pub struct No {}

pub struct EmptyGen {}
impl Generate for EmptyGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {}
    }
}

pub struct ProbeNegGen {}
impl Generate for ProbeNegGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let _ = implements<trait Mark>(No)
        quote {}
    }
}

pub mod other_mod with (EmptyGen)
pub mod probe_neg with (ProbeNegGen)
"#;
    let url5 = Url::parse("file:///implements_pending_mod.fe").unwrap();
    let file5 = db
        .workspace()
        .touch(&mut db, url5, Some(pending_mod_src.to_string()));
    let gen_diags5 = file_gen_diags(&db, file5);
    assert!(
        !gen_diags5.is_empty(),
        "expected error when negative `implements` runs while generated modules are pending"
    );
    let formatted5 = db.format_complete_diagnostics(&gen_diags5);
    assert!(
        formatted5.contains("generated modules are pending"),
        "expected pending-modules guard error, got:\n{formatted5}"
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
use core::reflect::{Reflect, field, field_type, implements}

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
        let _ = implements<trait Mark>(field_type(f))
        quote {}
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
        !gen_diags7.is_empty(),
        "expected error when `implements` receives unnormalized associated type `T::Out`"
    );

    // 8. Cross-ingot impl + `impl_ingots` persistence on frozen module plan.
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
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, implements}
use dep_impl::{DepYes, Mark}

pub struct CrossProbeGen {}
impl Generate for CrossProbeGen {
    fn generate() -> Code<Item> uses (Reflect) {
        if implements<trait Mark>(DepYes) {
            quote { pub const FOUND: bool = true }
        } else {
            quote { pub const FOUND: bool = false }
        }
    }
}

pub mod cross_probe with (CrossProbeGen)
static_assert(cross_probe::FOUND)
"#,
    )
    .unwrap();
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
    let recorded_dep = slots.iter().any(|&slot| {
        matches!(
            eval_module_request(&cross_db, app_ingot, slot),
            RequestEvalOutcome::Ok(plan) if plan.impl_ingots.contains(&dep_url)
        )
    });
    assert!(
        recorded_dep,
        "expected `FrozenModulePlan.impl_ingots` to record `{dep_url}`"
    );
}

#[test]
fn sol_compat_derive_validates_indexed_and_payable_field_attrs() {
    let abi_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .join("ingots/abi");
    let cases = [
        (
            "dup_indexed",
            "pub struct S {\n    #[indexed]\n    #[indexed]\n    pub a: u256,\n}",
            "duplicate #[indexed] attribute",
        ),
        (
            "indexed_list_arg",
            "pub struct S {\n    #[indexed(1)]\n    pub a: u256,\n}",
            "#[indexed] takes no arguments",
        ),
        (
            "indexed_value_arg",
            "pub struct S {\n    #[indexed = 1]\n    pub a: u256,\n}",
            "#[indexed] takes no arguments",
        ),
        (
            "too_many_indexed",
            "pub struct S {\n    #[indexed]\n    pub a: u256,\n    #[indexed]\n    pub b: u256,\n    #[indexed]\n    pub c: u256,\n    #[indexed]\n    pub d: u256,\n}",
            "at most 3 #[indexed] fields",
        ),
        (
            "payable_field",
            "pub struct S {\n    #[payable]\n    pub a: u256,\n}",
            "#[payable] is not valid on fields",
        ),
    ];

    let temp = tempfile::TempDir::new().unwrap();
    let temp_abi = temp.path().join("abi");
    std::fs::create_dir_all(temp_abi.join("src")).unwrap();
    std::fs::copy(abi_dir.join("fe.toml"), temp_abi.join("fe.toml")).unwrap();
    for entry in std::fs::read_dir(abi_dir.join("src")).unwrap() {
        let entry = entry.unwrap();
        let path = entry.path();
        if path.is_file() {
            std::fs::copy(&path, temp_abi.join("src").join(entry.file_name())).unwrap();
        }
    }
    for (name, struct_def, expected_msg) in cases {
        let app_dir = temp.path().join(name);
        std::fs::create_dir_all(app_dir.join("src")).unwrap();
        std::fs::write(
            app_dir.join("fe.toml"),
            format!(
                "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\nabi = {{ path = \"../abi\" }}\n",
            ),
        )
        .unwrap();
        std::fs::write(
            app_dir.join("src/lib.fe"),
            format!(
                "use abi::{{SolCompat, SolCompatDerive}}\n{struct_def}\nimpl SolCompat for S with (SolCompatDerive)\n"
            ),
        )
        .unwrap();
        let app_url = Url::from_directory_path(&app_dir).unwrap();
        let mut db = DriverDataBase::default();
        assert!(!fe_driver::init_ingot(&mut db, &app_url));
        let gen_diags = ingot_gen_diags(&db, &app_url);
        let formatted = db.format_complete_diagnostics(&gen_diags);
        assert!(
            formatted.contains(expected_msg),
            "{name}: expected `{expected_msg}` in diagnostics, got:\n{formatted}"
        );
    }
}
