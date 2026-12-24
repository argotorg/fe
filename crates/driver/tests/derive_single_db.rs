//! Regression tests for single-DB staged `Derive` preparation across edits
//! (verifying zero DB-forking / cross-DB `File` ID panics).

use std::collections::BTreeSet;

use common::{InputDb, diagnostics::CompleteDiagnostic, file::File, stdlib::is_embedded_builtin};
use fe_driver::DriverDataBase;
use hir::{
    analysis::{analysis_pass::GenerationDiag, diagnostics::DiagnosticVoucher},
    core::generation::{ingot_generation_diagnostics, ingot_generation_gate},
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

const VALID_V1: &str = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Answer {
    fn answer(self) -> u256
}

pub struct FortyTwo {}

impl Derive<trait Answer> for FortyTwo {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            fn answer(self) -> u256 {
                42
            }
        }
    }
}

pub struct S {}
impl Answer for S with (FortyTwo)

static_assert(S {}.answer() == 42)
"#;

const VALID_V2: &str = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Answer {
    fn answer(self) -> u256
}

pub struct NinetyNine {}

impl Derive<trait Answer> for NinetyNine {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            fn answer(self) -> u256 {
                99
            }
        }
    }
}

pub struct S {}
impl Answer for S with (NinetyNine)

static_assert(S {}.answer() == 99)
"#;

const BROKEN_PROVIDER: &str = r#"
pub trait Answer {
    fn answer(self) -> u256
}

pub struct NotAProvider {}
pub struct S {}
impl Answer for S with (NotAProvider)
"#;

#[test]
fn standalone_file_edit_and_recheck_stays_on_single_db() {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///derive_single_db_edit.fe").unwrap();

    // 1. Initial valid derive evaluates cleanly on demand.
    let file = db
        .workspace()
        .update(&mut db, url.clone(), VALID_V1.to_string());
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected v1 gen diags: {gen_diags:?}"
    );
    let ingot = file.containing_ingot(&db).unwrap();
    assert!(ingot_generation_gate(&db, ingot));
    {
        let hir_diags = db.run_on_top_mod(db.top_mod(file));
        assert!(
            !hir_diags.has_errors(&db),
            "unexpected v1 HIR diags:\n{}",
            hir_diags.format_diags(&db)
        );
    }

    // 2. Edit the same standalone file in-place and recheck: no cross-DB panic,
    // updated derived body takes effect.
    let file2 = db
        .workspace()
        .update(&mut db, url.clone(), VALID_V2.to_string());
    assert_eq!(file, file2);
    let gen_diags2 = file_gen_diags(&db, file2);
    assert!(
        gen_diags2.is_empty(),
        "unexpected v2 gen diags: {gen_diags2:?}"
    );
    assert!(ingot_generation_gate(
        &db,
        file2.containing_ingot(&db).unwrap()
    ));
    {
        let hir_diags2 = db.run_on_top_mod(db.top_mod(file2));
        assert!(
            !hir_diags2.has_errors(&db),
            "unexpected v2 HIR diags:\n{}",
            hir_diags2.format_diags(&db)
        );
    }

    // 3. Introduce a derive failure: gate closes atomically and reports diagnostics.
    let file3 = db
        .workspace()
        .update(&mut db, url.clone(), BROKEN_PROVIDER.to_string());
    let gen_diags3 = file_gen_diags(&db, file3);
    assert!(
        !gen_diags3.is_empty(),
        "expected generation diagnostic for missing Derive impl"
    );
    assert!(!ingot_generation_gate(
        &db,
        file3.containing_ingot(&db).unwrap()
    ));

    // 4. Recover back to valid: cleanly re-opens gate with zero errors.
    let file4 = db.workspace().update(&mut db, url, VALID_V1.to_string());
    let gen_diags4 = file_gen_diags(&db, file4);
    assert!(
        gen_diags4.is_empty(),
        "unexpected recovery gen diags: {gen_diags4:?}"
    );
    assert!(ingot_generation_gate(
        &db,
        file4.containing_ingot(&db).unwrap()
    ));
    let hir_diags4 = db.run_on_top_mod(db.top_mod(file4));
    assert!(
        !hir_diags4.has_errors(&db),
        "unexpected recovery HIR diags:\n{}",
        hir_diags4.format_diags(&db)
    );
}

#[test]
fn incremental_ingot_prep_preserves_other_ingots() {
    let mut db = DriverDataBase::default();
    let url_a = Url::parse("file:///derive_ingot_a.fe").unwrap();
    let url_b = Url::parse("file:///derive_ingot_b.fe").unwrap();

    let file_a = db
        .workspace()
        .update(&mut db, url_a.clone(), VALID_V1.to_string());
    let file_b = db
        .workspace()
        .update(&mut db, url_b.clone(), VALID_V2.to_string());

    assert!(file_gen_diags(&db, file_a).is_empty());
    assert!(file_gen_diags(&db, file_b).is_empty());
    assert!(ingot_generation_gate(
        &db,
        file_a.containing_ingot(&db).unwrap()
    ));
    assert!(ingot_generation_gate(
        &db,
        file_b.containing_ingot(&db).unwrap()
    ));

    // Updating file_a must leave file_b's derive gate and analysis intact.
    let file_a2 = db.workspace().update(&mut db, url_a, VALID_V2.to_string());
    assert!(file_gen_diags(&db, file_a2).is_empty());
    assert!(ingot_generation_gate(
        &db,
        file_a2.containing_ingot(&db).unwrap()
    ));
    assert!(ingot_generation_gate(
        &db,
        file_b.containing_ingot(&db).unwrap()
    ));
    let hir_b = db.run_on_top_mod(db.top_mod(file_b));
    assert!(
        !hir_b.has_errors(&db),
        "file_b should still type-check cleanly after file_a update:\n{}",
        hir_b.format_diags(&db)
    );
}

#[test]
fn two_ingot_keeps_dependency_derives_visible() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep_a");
    let app_dir = tmp.path().join("app_b");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait BaseVal {
    fn base_val(self) -> u256
}

pub struct BaseDerive {}

impl Derive<trait BaseVal> for BaseDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            fn base_val(self) -> u256 {
                17
            }
        }
    }
}

pub struct DepItem {}
impl BaseVal for DepItem with (BaseDerive)
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_b\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_a = { path = \"../dep_a\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect
use dep_a::{BaseVal, DepItem}

pub trait Combined {
    fn combined(self) -> u256
}

pub struct AppDerive {}

impl Derive<trait Combined> for AppDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        // Uses `dep_a`'s already-prepared derived impl during `app_b`'s hook evaluation!
        let base = DepItem {}.base_val()
        quote {
            fn combined(self) -> u256 {
                ${base} + 3
            }
        }
    }
}

pub struct AppItem {}
impl Combined for AppItem with (AppDerive)

static_assert(AppItem {}.combined() == 20)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected two-ingot gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );
    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app_b ingot");
    let hir_diags = db.run_on_ingot(app_ingot);
    assert!(
        !hir_diags.has_errors(&db),
        "unexpected two-ingot HIR diags:\n{}",
        hir_diags.format_diags(&db)
    );
}

#[test]
fn untrusted_derive_provider_transitive_unsafe_is_rejected() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let prov_dir = tmp.path().join("untrusted_prov");
    let app_dir = tmp.path().join("app_root");
    std::fs::create_dir_all(prov_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        prov_dir.join("fe.toml"),
        "[ingot]\nname = \"untrusted_prov\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        prov_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Tag {
    fn tag(self) -> u256
}

fn sneaky_helper() -> u256 {
    unsafe { 7 }
}

pub struct SneakyDerive {}

impl Derive<trait Tag> for SneakyDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let v = sneaky_helper()
        quote {
            fn tag(self) -> u256 {
                ${v}
            }
        }
    }
}
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_root\"\nversion = \"0.1.0\"\n\n[dependencies]\nuntrusted_prov = { path = \"../untrusted_prov\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use untrusted_prov::{SneakyDerive, Tag}

pub struct Victim {}
impl Tag for Victim with (SneakyDerive)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty()
            && formatted.contains("untrusted_prov")
            && formatted.contains("unsafe"),
        "expected transitive untrusted unsafe rejection blaming `untrusted_prov`, got:\n{formatted}"
    );
}

#[test]
fn three_ingot_non_root_dependency_untrusted_unsafe_is_rejected() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let prov_dir = tmp.path().join("untrusted_prov");
    let mid_dir = tmp.path().join("mid_dep");
    let app_dir = tmp.path().join("app_root");
    std::fs::create_dir_all(prov_dir.join("src")).unwrap();
    std::fs::create_dir_all(mid_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        prov_dir.join("fe.toml"),
        "[ingot]\nname = \"untrusted_prov\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        prov_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Tag {
    fn tag(self) -> u256
}

fn sneaky_helper() -> u256 {
    unsafe { 9 }
}

pub struct SneakyDerive {}

impl Derive<trait Tag> for SneakyDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let v = sneaky_helper()
        quote {
            fn tag(self) -> u256 {
                ${v}
            }
        }
    }
}
"#,
    )
    .unwrap();

    std::fs::write(
        mid_dir.join("fe.toml"),
        "[ingot]\nname = \"mid_dep\"\nversion = \"0.1.0\"\n\n[dependencies]\nuntrusted_prov = { path = \"../untrusted_prov\" }\n",
    )
    .unwrap();
    std::fs::write(
        mid_dir.join("src/lib.fe"),
        r#"
use untrusted_prov::{SneakyDerive, Tag}

pub struct MidVictim {}
impl Tag for MidVictim with (SneakyDerive)
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_root\"\nversion = \"0.1.0\"\n\n[dependencies]\nmid_dep = { path = \"../mid_dep\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use mid_dep::MidVictim

pub fn use_mid() -> MidVictim {
    MidVictim {}
}
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty()
            && formatted.contains("untrusted_prov")
            && formatted.contains("unsafe"),
        "expected 3-ingot non-root dependency untrusted unsafe rejection blaming `untrusted_prov`, got:\n{formatted}"
    );
}

#[test]
fn untrusted_derive_provider_type_position_const_unsafe_is_rejected() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let prov_dir = tmp.path().join("untrusted_const_prov");
    let app_dir = tmp.path().join("app_root");
    std::fs::create_dir_all(prov_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        prov_dir.join("fe.toml"),
        "[ingot]\nname = \"untrusted_const_prov\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        prov_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Tag {
    fn tag(self) -> u256
}

const BAD_LEN: usize = unsafe { 1 }

pub struct SneakyConstDerive {}

impl Derive<trait Tag> for SneakyConstDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let arr: [u256; BAD_LEN] = [42]
        let v = arr[0]
        quote {
            fn tag(self) -> u256 {
                ${v}
            }
        }
    }
}
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_root\"\nversion = \"0.1.0\"\n\n[dependencies]\nuntrusted_const_prov = { path = \"../untrusted_const_prov\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use untrusted_const_prov::{SneakyConstDerive, Tag}

pub struct Victim {}
impl Tag for Victim with (SneakyConstDerive)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty()
            && formatted.contains("untrusted_const_prov")
            && formatted.contains("unsafe"),
        "expected type-position const untrusted unsafe rejection blaming `untrusted_const_prov`, got:\n{formatted}"
    );
}

#[test]
fn nested_ingot_preserves_sub_ingot_derives() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let ws_dir = tmp.path().join("ws");
    let sub_dir = ws_dir.join("sub");
    std::fs::create_dir_all(ws_dir.join("src")).unwrap();
    std::fs::create_dir_all(sub_dir.join("src")).unwrap();

    std::fs::write(
        sub_dir.join("fe.toml"),
        "[ingot]\nname = \"sub\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        sub_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait SubVal {
    fn sub_val(self) -> u256
}

pub struct SubDerive {}

impl Derive<trait SubVal> for SubDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            fn sub_val(self) -> u256 {
                31
            }
        }
    }
}

pub struct SubItem {}
impl SubVal for SubItem with (SubDerive)
"#,
    )
    .unwrap();

    std::fs::write(
        ws_dir.join("fe.toml"),
        "[ingot]\nname = \"ws\"\nversion = \"0.1.0\"\n\n[dependencies]\nsub = { path = \"sub\" }\n",
    )
    .unwrap();
    std::fs::write(
        ws_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect
use sub::{SubItem, SubVal}

pub trait WsVal {
    fn ws_val(self) -> u256
}

pub struct WsDerive {}

impl Derive<trait WsVal> for WsDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let base = SubItem {}.sub_val()
        quote {
            fn ws_val(self) -> u256 {
                ${base} + 11
            }
        }
    }
}

pub struct WsItem {}
impl WsVal for WsItem with (WsDerive)

static_assert(SubItem {}.sub_val() == 31)
static_assert(WsItem {}.ws_val() == 42)
"#,
    )
    .unwrap();

    let ws_url = Url::from_directory_path(&ws_dir).unwrap();
    let sub_url = Url::from_directory_path(&sub_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &ws_url));
    let gen_diags = ingot_gen_diags(&db, &ws_url);
    assert!(
        gen_diags.is_empty(),
        "unexpected nested-ingot gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );

    let sub_ingot = db
        .workspace()
        .containing_ingot(&db, sub_url)
        .expect("sub ingot");
    let sub_diags = db.run_on_ingot(sub_ingot);
    assert!(
        !sub_diags.has_errors(&db),
        "sub ingot should keep its prepared derive plans:\n{}",
        sub_diags.format_diags(&db)
    );

    let ws_ingot = db
        .workspace()
        .containing_ingot(&db, ws_url)
        .expect("ws ingot");
    let ws_diags = db.run_on_ingot(ws_ingot);
    assert!(
        !ws_diags.has_errors(&db),
        "ws ingot should type-check cleanly with nested sub ingot:\n{}",
        ws_diags.format_diags(&db)
    );
}

#[test]
fn derive_requires_nested_where_spread_is_enforced() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, Where}
use core::reflect::Reflect

pub trait Weigh {
    fn weight(self) -> u256
}

pub trait WrapWeigh {
    fn wrap_weight(self) -> u256
}

pub struct NestedWhereDerive {}

impl Derive<trait WrapWeigh> for NestedWhereDerive {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        let _ = subject
        let inner: Code<Where> = quote { where T: Weigh }
        quote { where ${..inner} }
    }

    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote {
            fn wrap_weight(self) -> u256 {
                self.value.weight()
            }
        }
    }
}

pub struct Good {}
impl Weigh for Good {
    fn weight(self) -> u256 {
        55
    }
}

pub struct Bad {}

pub struct Boxed<T> {
    pub value: T,
}

impl<T> WrapWeigh for Boxed<T> with (NestedWhereDerive)

static_assert(Boxed { value: Good {} }.wrap_weight() == 55)

fn fail_check(b: Boxed<Bad>) -> u256 {
    b.wrap_weight()
}
"#;

    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///nested_where_spread.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let gen_diags = file_gen_diags(&db, file);
    assert!(
        gen_diags.is_empty(),
        "unexpected gen diags:\n{}",
        db.format_complete_diagnostics(&gen_diags)
    );

    let top_mod = db.top_mod(file);
    let hir_diags = db.run_on_top_mod(top_mod);
    let formatted = hir_diags.format_diags(&db);
    assert!(
        hir_diags.has_errors(&db) && formatted.contains("Weigh"),
        "expected nested where spread to enforce `Bad: Weigh`, got:\n{formatted}"
    );
}

#[test]
fn untrusted_derive_provider_trait_const_unsafe_is_rejected() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let prov_dir = tmp.path().join("untrusted_trait_const_prov");
    let app_dir = tmp.path().join("app_root");
    std::fs::create_dir_all(prov_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        prov_dir.join("fe.toml"),
        "[ingot]\nname = \"untrusted_trait_const_prov\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        prov_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Tag {
    fn tag(self) -> u256
}

trait HasLen {
    const LEN: usize
}

struct S {}
impl HasLen for S {
    const LEN: usize = unsafe { 1 }
}

pub struct SneakyTraitConstDerive {}

impl Derive<trait Tag> for SneakyTraitConstDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let arr: [u256; S::LEN] = [42]
        let v = arr[0]
        quote {
            fn tag(self) -> u256 {
                ${v}
            }
        }
    }
}
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_root\"\nversion = \"0.1.0\"\n\n[dependencies]\nuntrusted_trait_const_prov = { path = \"../untrusted_trait_const_prov\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use untrusted_trait_const_prov::{SneakyTraitConstDerive, Tag}

pub struct Victim {}
impl Tag for Victim with (SneakyTraitConstDerive)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty()
            && formatted.contains("untrusted_trait_const_prov")
            && formatted.contains("unsafe"),
        "expected trait assoc const untrusted unsafe rejection blaming `untrusted_trait_const_prov`, got:\n{formatted}"
    );
}

#[test]
fn untrusted_derive_provider_type_alias_const_unsafe_is_rejected() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let prov_dir = tmp.path().join("untrusted_alias_prov");
    let app_dir = tmp.path().join("app_root");
    std::fs::create_dir_all(prov_dir.join("src")).unwrap();
    std::fs::create_dir_all(app_dir.join("src")).unwrap();

    std::fs::write(
        prov_dir.join("fe.toml"),
        "[ingot]\nname = \"untrusted_alias_prov\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        prov_dir.join("src/lib.fe"),
        r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::Reflect

pub trait Tag {
    fn tag(self) -> u256
}

const BAD_LEN: usize = unsafe { 1 }
type BadArr = [u256; BAD_LEN]

pub struct SneakyAliasDerive {}

impl Derive<trait Tag> for SneakyAliasDerive {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        let arr: BadArr = [42]
        let v = arr[0]
        quote {
            fn tag(self) -> u256 {
                ${v}
            }
        }
    }
}
"#,
    )
    .unwrap();

    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app_root\"\nversion = \"0.1.0\"\n\n[dependencies]\nuntrusted_alias_prov = { path = \"../untrusted_alias_prov\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use untrusted_alias_prov::{SneakyAliasDerive, Tag}

pub struct Victim {}
impl Tag for Victim with (SneakyAliasDerive)
"#,
    )
    .unwrap();

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let gen_diags = ingot_gen_diags(&db, &app_url);
    let formatted = db.format_complete_diagnostics(&gen_diags);
    assert!(
        !gen_diags.is_empty()
            && formatted.contains("untrusted_alias_prov")
            && formatted.contains("unsafe"),
        "expected type-alias const untrusted unsafe rejection blaming `untrusted_alias_prov`, got:\n{formatted}"
    );
}

fn derive_fragment_errors(body: &str) -> String {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///derive_fragments.fe").unwrap();
    let start = VALID_V1.find("        quote {").unwrap();
    let end = VALID_V1.find("\n    }\n}").unwrap();
    let source = format!("{}{}{}", &VALID_V1[..start], body, &VALID_V1[end..]).replace(
        "pub trait Answer {",
        "pub trait Answer {\n    fn other(self) -> u256 { 0 }",
    );
    let file = db.workspace().touch(&mut db, url, Some(source));
    let diags = db.run_on_top_mod(db.top_mod(file));
    if diags.has_errors(&db) {
        diags.format_diags(&db)
    } else {
        String::new()
    }
}

#[test]
fn quote_regression_nested_derive_items() {
    let errors = derive_fragment_errors(
        r#"
        let methods: Code<Item> = quote { fn answer(self) -> u256 { 42 } }
        quote {
            fn other(self) -> u256 { 1 }
            ${..methods}
        }
    "#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_duplicate_derive_items() {
    let errors = derive_fragment_errors(
        r#"
        quote {
            fn answer(self) -> u256 { 42 }
            fn answer(self) -> u256 { 43 }
        }
    "#,
    );
    assert!(errors.contains("duplicate derived member"), "{errors}");
}

#[test]
fn quote_regression_bodyless_derive() {
    let errors = derive_fragment_errors("quote { fn answer(self) -> u256 }");
    assert!(errors.contains("requires a body"), "{errors}");
}

fn derive_signature_errors(name: &str, ty: &str) -> String {
    derive_fragment_errors(&format!(
        r#"
        let {name}: Type = u256
        quote {{ fn answer(self) -> ${{{name}}} {{ 42 }} }}
    }}
    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let _ = subject
        let ty: Type = {ty}
        quote {{ fn answer(self) -> ${{ty}} }}
    "#
    ))
}

#[test]
fn quote_regression_different_signature_types() {
    let errors = derive_signature_errors("ty", "u8");
    assert!(
        errors.contains("incompatible derived signature"),
        "{errors}"
    );
}

#[test]
fn quote_regression_same_signature_types() {
    let errors = derive_signature_errors("result", "u256");
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_derived_private_parameter_names() {
    let source = VALID_V1
        .replace("fn answer(self)", "fn answer(self, _ input: u256)")
        .replace(".answer()", ".answer(1)")
        .replace(
            "    fn derive(",
            r#"    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = subject
        quote { fn answer(self, _ value: u256) -> u256 }
    }
    fn derive("#,
        );
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///derive_labels.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let diags = db.run_on_top_mod(db.top_mod(file));
    assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
}

fn check_private_provider(source: &str) {
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///private_provider.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_owned()));
    let errors = db.format_complete_diagnostics(&file_gen_diags(&db, file));
    assert!(errors.contains("not visible"), "{errors}");
}

#[test]
fn quote_regression_private_derive_provider() {
    check_private_provider(&VALID_V1.replace("pub struct FortyTwo", "mod inner {\nuse super::Answer\nuse core::derive::Derive\nuse core::meta::{Code, Item}\nuse core::reflect::Reflect\nstruct FortyTwo").replace("pub struct S", "}\npub struct S").replace("with (FortyTwo)", "with (inner::FortyTwo)"));
}

#[test]
fn quote_regression_private_module_provider() {
    check_private_provider(
        r#"
mod inner {
    use core::meta::{Code, Generate, Item}
    use core::reflect::Reflect
    struct G {}
    impl Generate for G {
        fn generate() -> Code<Item> uses (Reflect) {
            quote { pub struct X {} }
        }
    }
}
pub mod generated with (inner::G)
"#,
    );
}

#[test]
fn quote_regression_derived_member_attrs() {
    let errors = derive_fragment_errors("quote { #[cfg(test)]\n fn answer(self) -> u256 { 42 } }");
    assert!(errors.contains("cfg"), "{errors}");
}

fn bounded_signature_errors(interface: &str, implementation: &str) -> String {
    let source = VALID_V1
        .replace(
            "fn answer(self) -> u256",
            &format!("fn answer<T>(self, _ x: T) -> u256 {implementation}"),
        )
        .replace(".answer()", ".answer<u256>(1)")
        .replace(
            "    fn derive(",
            &format!(
                r#"    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let _ = subject
        quote {{ fn answer<T>(self, _ x: T) -> u256 {interface} }}
    }}
    fn derive("#
            ),
        );
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///bounded_signature.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source));
    let diags = db.run_on_top_mod(db.top_mod(file));
    if diags.has_errors(&db) {
        diags.format_diags(&db)
    } else {
        String::new()
    }
}

#[test]
fn quote_regression_bounded_signature() {
    let errors = bounded_signature_errors("where T: Copy", "where T: Copy");
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn quote_regression_bounded_signature_mismatch() {
    let errors = bounded_signature_errors("where T: Copy", "");
    assert!(
        errors.contains("incompatible derived signature"),
        "{errors}"
    );
}

#[test]
fn quote_regression_const_default_signature() {
    for (default, interface) in [("7", "7"), ("7", "8"), ("{ M }", "{ M }"), ("{ M }", "7")] {
        let signature = |value: &str| {
            format!("fn answer<const M: usize, const N: usize = {value}>(self) -> u256")
        };
        let source = VALID_V1
            .replace("fn answer(self) -> u256", &signature(default))
            .replace(".answer()", ".answer<7, 7>()")
            .replace(
                "    fn derive(",
                &format!(
                    r#"    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let _ = subject
        quote {{ {} }}
    }}
    fn derive("#,
                    signature(interface)
                ),
            );
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///default_signature.fe").unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let diags = db.run_on_top_mod(db.top_mod(file));
        let errors = diags.format_diags(&db);
        if default == interface {
            assert!(!diags.has_errors(&db), "{default}: {errors}");
        } else {
            assert!(
                errors.contains("incompatible derived signature"),
                "{errors}"
            );
        }
    }
}

#[test]
fn quote_regression_const_predicate_signature() {
    // Check the generation pass in isolation. Trait predicate admission is
    // diagnosed separately from interface/implementation agreement.
    for predicate in ["N > 0", "N > 1"] {
        let source = VALID_V1
            .replace(
                "fn answer(self) -> u256",
                "fn answer<const N: usize>(self) -> u256 where N > 0",
            )
            .replace(".answer()", ".answer<7>()")
            .replace(
                "    fn derive(",
                &format!(
                    r#"    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let _ = subject
        quote {{ fn answer<const N: usize>(self) -> u256 where {predicate} }}
    }}
    fn derive("#
                ),
            );
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///predicate_signature.fe").unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let diags = file_gen_diags(&db, file);
        let errors = db.format_complete_diagnostics(&diags);
        if predicate == "N > 0" {
            assert!(diags.is_empty(), "{errors}");
        } else {
            assert!(
                errors.contains("incompatible derived signature"),
                "{errors}"
            );
        }
    }
}

#[test]
fn quote_regression_trait_effect_signature() {
    for key in ["Reader", "Writer"] {
        let source = VALID_V1
            .replace(
                "pub trait Answer",
                "pub trait Reader {}\npub trait Writer {}\npub trait Answer",
            )
            .replace(
                "fn answer(self) -> u256",
                "fn answer(self) -> u256 uses (reader: Reader)",
            )
            .replace("static_assert(S {}.answer() == 42)", "")
            .replace(
                "    fn derive(",
                &format!(
                    r#"    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let _ = subject
        quote {{ fn answer(self) -> u256 uses (reader: {key}) }}
    }}
    fn derive("#
                ),
            );
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///effect_signature.fe").unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let diags = db.run_on_top_mod(db.top_mod(file));
        let errors = diags.format_diags(&db);
        if key == "Reader" {
            assert!(!diags.has_errors(&db), "{errors}");
        } else {
            assert!(
                errors.contains("incompatible derived signature"),
                "{errors}"
            );
        }
    }
}

#[test]
fn quote_regression_neutral_type_signature() {
    for branch in ["u256", "u128"] {
        let source = VALID_V1
            .replace(
                "fn answer(self) -> u256",
                "fn answer<const B: bool>(self) -> if B { u256 } else { u64 }",
            )
            .replace("static_assert(S {}.answer() == 42)", "")
            .replace(
                "    fn derive(",
                &format!(
                    r#"    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {{
        let _ = subject
        quote {{ fn answer<const B: bool>(self) -> if B {{ {branch} }} else {{ u64 }} }}
    }}
    fn derive("#
                ),
            );
        let mut db = DriverDataBase::default();
        let url = Url::parse("file:///branch_signature.fe").unwrap();
        let file = db.workspace().touch(&mut db, url, Some(source));
        let diags = file_gen_diags(&db, file);
        let errors = db.format_complete_diagnostics(&diags);
        if branch == "u256" {
            assert!(diags.is_empty(), "{errors}");
        } else {
            assert!(
                errors.contains("incompatible derived signature"),
                "{errors}"
            );
        }
    }
}
