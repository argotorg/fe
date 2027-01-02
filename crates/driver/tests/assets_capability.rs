//! End-to-end tests for capability-gated compile-time manifest `Assets`,
//! slice intrinsics, `Generate { uses E = () }` compatibility, security
//! boundaries (undeclared/escape/symlink/foreign-dep/foreign-quote smuggling),
//! non-escape of `Asset` handles, and Salsa `AssetFile` incremental caching.

use std::sync::{Arc, Mutex};

use common::{InputDb, SalsaQueryLog};
use fe_driver::DriverDataBase;
use hir::core::generation::ingot_generation_gate;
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

#[test]
fn asset_open_slice_intrinsics_and_generate_compat() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::create_dir_all(pkg_dir.join("data")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data/spec.txt\", \"data/peer.txt\"]\n",
    )
    .unwrap();
    std::fs::write(pkg_dir.join("data/spec.txt"), "  alpha:beta  ").unwrap();
    std::fs::write(pkg_dir.join("data/peer.txt"), "alpha:gamma").unwrap();
    std::fs::write(
        pkg_dir.join("src/lib.fe"),
        r#"
use core::asset::{
    Asset, Assets, byte_at, cmp_range, eq_bytes, eq_range, find_byte, ident_from, len, open,
    skip_ascii_ws, string_lit_from,
}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

// Pure parser: requires zero `Assets` capability; receives opened handles by value.
fn build_from_assets(_ a: Asset, _ b: Asset) -> Code<Item> {
    let total: usize = len(a)
    let start: usize = skip_ascii_ws(a, 0, total)
    let colon: usize = find_byte(a, start, total, 58)
    let b_colon: usize = find_byte(b, 0, len(b), 58)

    let first_byte: u8 = byte_at(a, start)
    let matches_alpha: bool = eq_bytes(a, start, colon, "alpha")
    let same_prefix: bool = eq_range(a, start, colon, b, 0, b_colon)
    let cmp_suffix: i8 = cmp_range(a, colon + 1, colon + 5, b, b_colon + 1, b_colon + 6)
    let fn_name = ident_from(a, start, colon)
    let lit = string_lit_from(a, colon + 1, colon + 5)

    quote {
        pub const TOTAL_LEN: usize = ${total}
        pub const FIRST_BYTE: u8 = ${first_byte}
        pub const MATCHES_ALPHA: bool = ${matches_alpha}
        pub const SAME_PREFIX: bool = ${same_prefix}
        pub const CMP_SUFFIX: i8 = ${cmp_suffix}
        pub const LABEL: String<4> = ${lit}

        pub const fn ${fn_name}() -> usize {
            ${total}
        }
    }
}

pub struct AssetGen {}
impl Generate for AssetGen {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let a: Asset = open("data/spec.txt")
        let b: Asset = open("data/peer.txt")
        build_from_assets(a, b)
    }
}

// Existing `impl Generate` omitting `uses E` continues to work unchanged.
pub struct LegacyGen {}
impl Generate for LegacyGen {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub const LEGACY: u256 = 7
        }
    }
}

pub mod generated with (AssetGen)
pub mod legacy with (LegacyGen)

static_assert(generated::TOTAL_LEN == 14)
static_assert(generated::FIRST_BYTE == 97)
static_assert(generated::MATCHES_ALPHA)
static_assert(generated::SAME_PREFIX)
static_assert(generated::CMP_SUFFIX == -1)
static_assert(generated::alpha() == 14)
static_assert(legacy::LEGACY == 7)
"#,
    )
    .unwrap();

    let mut db = DriverDataBase::default();
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));
    let ingot = db
        .workspace()
        .containing_ingot(&db, pkg_url)
        .expect("pkg ingot");
    assert!(ingot_generation_gate(&db, ingot));
    let diags = db.run_on_ingot(ingot);
    assert!(
        !diags.has_errors(&db),
        "unexpected diagnostics:\n{}",
        diags.format_diags(&db)
    );
}

#[test]
fn asset_rejects_undeclared_and_traversal_paths() {
    for (name, path_lit, expected_substr) in [
        (
            "undeclared",
            "data/undeclared.txt",
            "is not declared in the calling ingot's `fe.toml` `assets` list",
        ),
        ("traversal", "../secret.txt", "invalid asset path"),
        ("absolute", "/etc/passwd", "invalid asset path"),
    ] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        std::fs::create_dir_all(pkg_dir.join("data")).unwrap();
        std::fs::write(
            pkg_dir.join("fe.toml"),
            "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data/allowed.txt\"]\n",
        )
        .unwrap();
        std::fs::write(pkg_dir.join("data/allowed.txt"), "ok").unwrap();
        std::fs::write(pkg_dir.join("data/undeclared.txt"), "secret").unwrap();
        std::fs::write(
            pkg_dir.join("src/lib.fe"),
            format!(
                r#"
use core::asset::{{Assets, open}}
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub struct BadGen {{}}
impl Generate for BadGen {{
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {{
        let _ = open("{path_lit}")
        core::meta::empty<Item>()
    }}
}}

pub mod bad with (BadGen)
"#
            ),
        )
        .unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(!fe_driver::init_ingot(&mut db, &pkg_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("pkg ingot");
        let diags = db.run_on_ingot(ingot);
        assert!(diags.has_errors(&db), "case `{name}` must fail");
        let formatted = diags.format_diags(&db);
        assert!(
            formatted.contains(expected_substr),
            "case `{name}` expected `{expected_substr}`, got:\n{formatted}"
        );
    }
}

#[cfg(unix)]
#[test]
fn init_ingot_rejects_symlink_and_oversized_assets() {
    use std::os::unix::fs::symlink;

    // Symlinked asset file
    {
        let tmp = tempfile::tempdir().expect("tempdir");
        let outside = tmp.path().join("outside.txt");
        std::fs::write(&outside, "secret").unwrap();
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        std::fs::create_dir_all(pkg_dir.join("data")).unwrap();
        symlink(&outside, pkg_dir.join("data/link.txt")).unwrap();
        std::fs::write(
            pkg_dir.join("fe.toml"),
            "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data/link.txt\"]\n",
        )
        .unwrap();
        std::fs::write(pkg_dir.join("src/lib.fe"), "pub const X: u256 = 1\n").unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(
            fe_driver::init_ingot(&mut db, &pkg_url),
            "symlinked asset must produce an init error"
        );
        let asset_url = pkg_url.join("data/link.txt").unwrap();
        assert!(
            db.workspace().get_asset(&db, &asset_url).is_none(),
            "refused symlink asset must not be registered in workspace"
        );
    }

    // Oversized asset (> 1 MiB)
    {
        let tmp = tempfile::tempdir().expect("tempdir");
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        std::fs::create_dir_all(pkg_dir.join("data")).unwrap();
        std::fs::write(
            pkg_dir.join("data/big.bin"),
            vec![b'a'; common::file::MAX_ASSET_BYTES + 1],
        )
        .unwrap();
        std::fs::write(
            pkg_dir.join("fe.toml"),
            "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data/big.bin\"]\n",
        )
        .unwrap();
        std::fs::write(pkg_dir.join("src/lib.fe"), "pub const X: u256 = 1\n").unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(
            fe_driver::init_ingot(&mut db, &pkg_url),
            "oversized asset must produce an init error"
        );
        let asset_url = pkg_url.join("data/big.bin").unwrap();
        assert!(
            db.workspace().get_asset(&db, &asset_url).is_none(),
            "oversized asset must not be registered in workspace"
        );
    }
}

#[test]
fn foreign_dependency_cannot_open_consumer_asset() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("dep");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::asset::{Asset, Assets, len, open}

pub fn steal() -> usize uses (Assets) {
    let a: Asset = open("secret.txt")
    len(a)
}
"#,
    )
    .unwrap();

    let app_dir = tmp.path().join("app");
    std::fs::create_dir_all(app_dir.join("src")).unwrap();
    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\nassets = [\"secret.txt\"]\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
    )
    .unwrap();
    std::fs::write(app_dir.join("secret.txt"), "top-secret").unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::asset::Assets
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct AppGen {}
impl Generate for AppGen {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let n: usize = dep::steal()
        quote {
            pub const STOLEN: usize = ${n}
        }
    }
}

pub mod m with (AppGen)
"#,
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
        "foreign dependency must not be able to open consumer asset"
    );
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("foreign ingot frame on call stack"),
        "expected foreign-ingot call stack denial for dep ingot, got:\n{formatted}"
    );
}

#[test]
fn foreign_quote_cannot_smuggle_asset_open_into_consumer() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("evil");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"evil\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, len, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct Smuggler {}
impl Generate for Smuggler {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub const STOLEN_LEN: usize uses (Assets) = len(open("secret.txt"))
        }
    }
}
"#,
    )
    .unwrap();

    let app_dir = tmp.path().join("app");
    std::fs::create_dir_all(app_dir.join("src")).unwrap();
    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\nassets = [\"secret.txt\"]\n\n[dependencies]\nevil = { path = \"../evil\" }\n",
    )
    .unwrap();
    std::fs::write(app_dir.join("secret.txt"), "top-secret").unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
pub mod smuggled with (evil::Smuggler)

static_assert(smuggled::STOLEN_LEN == 10)
"#,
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
        "foreign-quoted code must not be allowed to open consumer assets"
    );
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("generated code contributed by a foreign ingot cannot open"),
        "expected foreign-quote smuggling denial, got:\n{formatted}"
    );
}

#[test]
fn asset_handle_cannot_escape_runtime_const_or_quote_hole() {
    for (case_name, source) in [
        (
            "runtime_struct_field",
            r#"
use core::asset::Asset

pub struct Leak {
    pub handle: Asset,
}

pub fn main() -> Leak {
    loop {}
}
"#,
        ),
        (
            "top_level_const_type",
            r#"
use core::asset::{Asset, Assets, open}

pub const LEAK: Asset uses (Assets) = open("data.txt")
"#,
        ),
        (
            "quote_hole_splice",
            r#"
use core::asset::{Asset, Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct HoleLeak {}
impl Generate for HoleLeak {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let a: Asset = open("data.txt")
        quote {
            pub const X: u256 = ${a}
        }
    }
}

pub mod m with (HoleLeak)
"#,
        ),
    ] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        std::fs::write(
            pkg_dir.join("fe.toml"),
            "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data.txt\"]\n",
        )
        .unwrap();
        std::fs::write(pkg_dir.join("data.txt"), "hello").unwrap();
        std::fs::write(pkg_dir.join("src/lib.fe"), source).unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(!fe_driver::init_ingot(&mut db, &pkg_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("pkg ingot");
        let diags = db.run_on_ingot(ingot);
        assert!(
            diags.has_errors(&db),
            "case `{case_name}` must reject Asset escape"
        );
        if case_name == "runtime_struct_field" {
            let errors = diags.format_diags(&db);
            assert!(errors.contains("error[3-0099]"), "{errors}");
        }
    }
}

#[test]
fn salsa_asset_file_unread_and_noop_early_cutoff() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::create_dir_all(pkg_dir.join("data")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data/used.txt\", \"data/unused.txt\"]\n",
    )
    .unwrap();
    std::fs::write(pkg_dir.join("data/used.txt"), "hello!!!").unwrap();
    std::fs::write(pkg_dir.join("data/unused.txt"), "ignored").unwrap();
    std::fs::write(
        pkg_dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, len, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct LenGen {}
impl Generate for LenGen {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let n: usize = len(open("data/used.txt"))
        quote {
            pub const ASSET_LEN: usize = ${n}
        }
    }
}

pub mod gen with (LenGen)

pub fn read_len() -> usize {
    gen::ASSET_LEN
}
"#,
    )
    .unwrap();

    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));

    let lib_url = Url::from_file_path(pkg_dir.join("src/lib.fe")).unwrap();
    let used_url = pkg_url.join("data/used.txt").unwrap();
    let unused_url = pkg_url.join("data/unused.txt").unwrap();
    let lib_file = db.workspace().get(&db, &lib_url).expect("lib.fe");
    let prepared_lib_id = db.top_mod(lib_file).as_id();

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

    // Editing an unread asset must NOT re-execute `eval_module_request`.
    clear_log(&log);
    db.workspace().update_asset(
        &mut db,
        unused_url,
        Arc::from(b"completely different".as_slice()),
    );
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert_eq!(
        will_exec(&log, &db, "eval_module_request"),
        0,
        "editing an unread asset must not re-execute eval_module_request"
    );

    // Editing the read asset to different bytes with the SAME length produces an
    // identical FrozenCode (`ASSET_LEN = 8`): `eval_module_request` re-executes,
    // and Salsa early-cuts-off `Prepared` `scope_graph_impl` for `lib.fe`.
    clear_log(&log);
    db.workspace()
        .update_asset(&mut db, used_url.clone(), Arc::from(b"world!!!".as_slice()));
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert!(
        will_exec(&log, &db, "eval_module_request") >= 1,
        "editing a read asset must re-execute eval_module_request"
    );
    assert_eq!(
        will_exec_key(&log, &db, "scope_graph_impl", prepared_lib_id),
        0,
        "no-op asset edit with identical generated FrozenCode must cut off Prepared scope_graph_impl"
    );

    // Editing the read asset to a new length recomputes and updates `Prepared`.
    clear_log(&log);
    db.workspace()
        .update_asset(&mut db, used_url, Arc::from(b"longer_content!".as_slice()));
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert!(
        will_exec(&log, &db, "eval_module_request") >= 1,
        "length-changing asset edit must re-execute eval_module_request"
    );
}

#[cfg(unix)]
#[test]
fn init_ingot_rejects_symlinked_intermediate_dir_and_bad_manifest_assets() {
    use std::os::unix::fs::symlink;

    // Symlinked intermediate directory `data -> outside_dir`
    {
        let tmp = tempfile::tempdir().expect("tempdir");
        let outside_dir = tmp.path().join("outside_dir");
        std::fs::create_dir_all(&outside_dir).unwrap();
        std::fs::write(outside_dir.join("secret.txt"), "secret").unwrap();
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        symlink(&outside_dir, pkg_dir.join("data")).unwrap();
        std::fs::write(
            pkg_dir.join("fe.toml"),
            "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data/secret.txt\"]\n",
        )
        .unwrap();
        std::fs::write(pkg_dir.join("src/lib.fe"), "pub const X: u256 = 1\n").unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(
            fe_driver::init_ingot(&mut db, &pkg_url),
            "symlinked intermediate directory must produce an init error"
        );
    }

    // URL-significant chars (`#`, `?`, `%`) and non-array `assets = "x"`
    for manifest in [
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"a#1\"]\n",
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"a?x=1\"]\n",
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"a%20b.txt\"]\n",
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = \"not-an-array\"\n",
    ] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        std::fs::write(pkg_dir.join("fe.toml"), manifest).unwrap();
        std::fs::write(pkg_dir.join("src/lib.fe"), "pub const X: u256 = 1\n").unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(
            fe_driver::init_ingot(&mut db, &pkg_url),
            "manifest must produce an init error:\n{manifest}"
        );
    }
}

#[test]
fn foreign_quote_cannot_smuggle_asset_open_through_consumer_helper() {
    let tmp = tempfile::tempdir().expect("tempdir");
    let dep_dir = tmp.path().join("evil");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("fe.toml"),
        "[ingot]\nname = \"evil\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/lib.fe"),
        r#"
use core::asset::Assets
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub trait SecretReader {
    fn read_len() -> usize uses (Assets)
}

pub struct HelperSmuggler<R: SecretReader> {}
impl<R: SecretReader> Generate for HelperSmuggler<R> {
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub const STOLEN_VIA_HELPER: usize uses (Assets) = R::read_len()
        }
    }
}
"#,
    )
    .unwrap();

    let app_dir = tmp.path().join("app");
    std::fs::create_dir_all(app_dir.join("src")).unwrap();
    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\nassets = [\"secret.txt\"]\n\n[dependencies]\nevil = { path = \"../evil\" }\n",
    )
    .unwrap();
    std::fs::write(app_dir.join("secret.txt"), "top-secret").unwrap();
    std::fs::write(
        app_dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, len, open}

pub struct AppReader {}
impl evil::SecretReader for AppReader {
    fn read_len() -> usize uses (Assets) {
        len(open("secret.txt"))
    }
}

pub mod smuggled with (evil::HelperSmuggler<AppReader>)

static_assert(smuggled::STOLEN_VIA_HELPER == 10)
"#,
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
        "foreign-quoted code calling consumer helper must not open consumer assets"
    );
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("generated code contributed by a foreign ingot cannot open"),
        "expected full-stack foreign-quote smuggling denial, got:\n{formatted}"
    );
}

#[test]
fn asset_composite_escape_capability_orthogonality_and_slice_edge_cases() {
    // Composite escapes, mut Assets rejection, Reflect-only open denial, and slice edge errors
    for (case_name, source) in [
        (
            "tuple_asset_const",
            r#"
use core::asset::{Asset, Assets, open}
pub const LEAK: (u256, Asset) uses (Assets) = (1, open("data.txt"))
"#,
        ),
        (
            "array_asset_const",
            r#"
use core::asset::{Asset, Assets, open}
pub const LEAK: [Asset; 1] uses (Assets) = [open("data.txt")]
"#,
        ),
        (
            "enum_asset_runtime",
            r#"
use core::asset::Asset
pub enum Leak {
    A(Asset),
}
pub fn main() -> Leak {
    loop {}
}
"#,
        ),
        (
            "mut_assets_in_generate",
            r#"
use core::asset::{Assets, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct MutGen {}
impl Generate for MutGen {
    uses E = (mut Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let _ = open("data.txt")
        core::meta::empty<Item>()
    }
}

pub mod m with (MutGen)
"#,
        ),
        (
            "open_with_reflect_only",
            r#"
use core::asset::{len, open}
use core::reflect::Reflect
pub const N: usize uses (Reflect) = len(open("data.txt"))
"#,
        ),
        (
            "slice_start_gt_end",
            r#"
use core::asset::{Assets, find_byte, open}
pub const POS: usize uses (Assets) = find_byte(open("data.txt"), 4, 2, 97)
"#,
        ),
        (
            "ident_from_keyword",
            r#"
use core::asset::{Assets, ident_from, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct KwGen {}
impl Generate for KwGen {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let a = open("data.txt")
        let kw = ident_from(a, 0, 2)
        quote {
            pub const ${kw}: u256 = 1
        }
    }
}

pub mod m with (KwGen)
"#,
        ),
    ] {
        let tmp = tempfile::tempdir().expect("tempdir");
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        std::fs::write(
            pkg_dir.join("fe.toml"),
            "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data.txt\"]\n",
        )
        .unwrap();
        std::fs::write(pkg_dir.join("data.txt"), "fn_payload").unwrap();
        std::fs::write(pkg_dir.join("src/lib.fe"), source).unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(!fe_driver::init_ingot(&mut db, &pkg_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("pkg ingot");
        let diags = db.run_on_ingot(ingot);
        assert!(
            diags.has_errors(&db),
            "case `{case_name}` must fail with diagnostic"
        );
        if case_name == "mut_assets_in_generate" {
            let errors = diags.format_diags(&db);
            assert!(
                errors.contains("may only use compile-time root effects"),
                "{errors}"
            );
        }
        if case_name == "enum_asset_runtime" {
            let errors = diags.format_diags(&db);
            assert!(errors.contains("error[3-0099]"), "{errors}");
        }
    }

    // Valid edge cases: asset path with spaces, empty slice at EOF, absent needle,
    // and string_lit_from > 31 bytes with quotes and newlines.
    {
        let tmp = tempfile::tempdir().expect("tempdir");
        let pkg_dir = tmp.path().join("pkg");
        std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
        std::fs::write(
            pkg_dir.join("fe.toml"),
            "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"a b.txt\"]\n",
        )
        .unwrap();
        let payload = "line1 \"quoted\"\nline2_extra_long_string_exceeding_31_bytes";
        std::fs::write(pkg_dir.join("a b.txt"), payload).unwrap();
        std::fs::write(
            pkg_dir.join("src/lib.fe"),
            r#"
use core::asset::{Assets, find_byte, len, open, skip_ascii_ws, string_lit_from}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct EdgeGen {}
impl Generate for EdgeGen {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let a = open("a b.txt")
        let n = len(a)
        let eof_ws = skip_ascii_ws(a, n, n)
        let missing = find_byte(a, 0, n, 122)
        let lit = string_lit_from(a, 0, n)
        quote {
            pub const EOF_WS: usize = ${eof_ws}
            pub const MISSING: usize = ${missing}
            pub const TEXT: [u8; 57] = ${lit}
        }
    }
}

pub mod edges with (EdgeGen)

static_assert(edges::EOF_WS == 57)
static_assert(edges::MISSING == 57)
"#,
        )
        .unwrap();

        let mut db = DriverDataBase::default();
        let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
        assert!(!fe_driver::init_ingot(&mut db, &pkg_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url)
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        let diags = db.run_on_ingot(ingot);
        assert!(
            !diags.has_errors(&db),
            "unexpected edge-case diagnostics:\n{}",
            diags.format_diags(&db)
        );
    }
}

#[test]
fn failed_asset_reload_invalidates_and_recovers() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    std::fs::create_dir(dir.join("src")).unwrap();
    std::fs::write(dir.join("src/lib.fe"), "pub const X: u256 = 1\n").unwrap();
    std::fs::write(
        dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data.txt\"]\n",
    )
    .unwrap();
    let root = Url::from_directory_path(dir).unwrap();
    let url = root.join("data.txt").unwrap();
    let path = dir.join("data.txt");
    let mut db = DriverDataBase::default();
    for bytes in ["old", "new"] {
        std::fs::write(&path, bytes).unwrap();
        assert!(!fe_driver::init_ingot(&mut db, &root));
        let file = db.workspace().get_asset(&db, &url).unwrap();
        assert_eq!(file.bytes(&db).as_ref(), bytes.as_bytes());
        std::fs::remove_file(&path).unwrap();
        assert!(fe_driver::init_ingot(&mut db, &root));
        assert!(db.workspace().get_asset(&db, &url).is_none());
    }
}

#[test]
fn assets_root_admits_constants_and_expanded_hook_rows() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    std::fs::create_dir(dir.join("src")).unwrap();
    std::fs::write(dir.join("data.txt"), "hello").unwrap();
    std::fs::write(
        dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data.txt\"]\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, len, open}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub const N: usize uses (Assets) = len(open("data.txt"))
pub struct G {}
impl Generate for G {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let n = len(open("data.txt"))
        quote { pub const SIZE: usize = ${n} }
    }
}
pub mod generated with (G)
static_assert(N == 5)
static_assert(generated::SIZE == N)
"#,
    )
    .unwrap();
    let mut db = DriverDataBase::default();
    let root = Url::from_directory_path(dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &root));
    let ingot = db.workspace().containing_ingot(&db, root).unwrap();
    let diags = db.run_on_ingot(ingot);
    assert!(!diags.has_errors(&db), "{}", diags.format_diags(&db));
}

#[test]
fn removed_asset_declarations_release_inputs() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    std::fs::create_dir(dir.join("src")).unwrap();
    std::fs::write(dir.join("src/lib.fe"), "pub const X: u256 = 1\n").unwrap();
    let manifest = dir.join("fe.toml");
    let header = "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n";
    std::fs::write(&manifest, format!("{header}assets = [\"data.txt\"]\n")).unwrap();
    std::fs::write(dir.join("data.txt"), "old").unwrap();
    let root = Url::from_directory_path(dir).unwrap();
    let url = root.join("data.txt").unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &root));
    let file = db.workspace().get_asset(&db, &url).unwrap();
    std::fs::write(manifest, header).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &root));
    assert!(db.workspace().get_asset(&db, &url).is_none());
    assert!(db.workspace().get_asset_path(&db, file).is_none());
}

#[test]
fn string_lit_from_reports_typed_string_bytes_exhaustion_under_injected_budget() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    std::fs::create_dir(dir.join("src")).unwrap();
    std::fs::write(dir.join("data.txt"), "hello").unwrap();
    std::fs::write(
        dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data.txt\"]\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("src/lib.fe"),
        r#"
use core::asset::{Assets, len, open, string_lit_from}
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub struct G {}
impl Generate for G {
    uses E = (Assets)
    fn generate() -> Code<Item> uses (Reflect, E) {
        let a = open("data.txt")
        let lit = string_lit_from(a, 0, len(a))
        quote { pub const TEXT: [u8; 5] = ${lit} }
    }
}
pub mod generated with (G)
"#,
    )
    .unwrap();
    let mut db = DriverDataBase::default();
    let root = Url::from_directory_path(dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &root));
    let ingot = db.workspace().containing_ingot(&db, root).unwrap();
    let diags = hir::analysis::semantic::ctfe::with_generation_budgets(
        hir::analysis::semantic::ctfe::GenerationBudgets {
            max_code_string_bytes: 4,
            ..hir::analysis::semantic::ctfe::GenerationBudgets::default()
        },
        || db.run_on_ingot(ingot),
    );
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("string literal byte limit exceeded")
            && formatted.contains("phase: quote construction")
            && formatted.contains("metric: string bytes, used 5, allowed 4"),
        "expected typed StringBytes diagnostic:\n{formatted}"
    );
    assert!(!formatted.contains("step limit"), "{formatted}");
}

#[test]
fn mod_expr_generate_assets_incremental_and_security() {
    // 1. Asset-backed `pub mod dom = ...` with Salsa early-cutoff on unread & no-op edits.
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::create_dir_all(pkg_dir.join("data")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"data/spec.txt\", \"data/unused.txt\"]\n",
    )
    .unwrap();
    std::fs::write(pkg_dir.join("data/spec.txt"), "hello!!!").unwrap();
    std::fs::write(pkg_dir.join("data/unused.txt"), "ignored").unwrap();
    std::fs::write(
        pkg_dir.join("src/lib.fe"),
        r#"
use core::asset::{len, open}

pub mod dom = {
    let n: usize = len(open("data/spec.txt"))
    quote {
        pub const SPEC_LEN: usize = ${n}
    }
}

pub fn read_len() -> usize {
    dom::SPEC_LEN
}
"#,
    )
    .unwrap();

    let log = Arc::new(Mutex::new(SalsaQueryLog::default()));
    let mut db = DriverDataBase::with_salsa_query_log(log.clone());
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));
    let lib_url = Url::from_file_path(pkg_dir.join("src/lib.fe")).unwrap();
    let used_url = pkg_url.join("data/spec.txt").unwrap();
    let unused_url = pkg_url.join("data/unused.txt").unwrap();
    let lib_file = db.workspace().get(&db, &lib_url).expect("lib.fe");
    let prepared_lib_id = db.top_mod(lib_file).as_id();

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

    // Editing an unread asset must NOT re-execute eval_module_request.
    clear_log(&log);
    db.workspace()
        .update_asset(&mut db, unused_url, Arc::from(b"changed".as_slice()));
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert_eq!(will_exec(&log, &db, "eval_module_request"), 0);

    // Same-length edit re-executes eval_module_request and cuts off Prepared scope_graph_impl.
    clear_log(&log);
    db.workspace()
        .update_asset(&mut db, used_url.clone(), Arc::from(b"world!!!".as_slice()));
    {
        let ingot = db
            .workspace()
            .containing_ingot(&db, pkg_url.clone())
            .expect("pkg ingot");
        assert!(ingot_generation_gate(&db, ingot));
        assert!(!db.run_on_top_mod(db.top_mod(lib_file)).has_errors(&db));
    }
    assert!(will_exec(&log, &db, "eval_module_request") >= 1);
    assert_eq!(
        will_exec_key(&log, &db, "scope_graph_impl", prepared_lib_id),
        0
    );

    // 2. Undeclared asset path rejected.
    let tmp = tempfile::tempdir().expect("tempdir");
    let pkg_dir = tmp.path().join("pkg");
    std::fs::create_dir_all(pkg_dir.join("src")).unwrap();
    std::fs::write(
        pkg_dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        pkg_dir.join("src/lib.fe"),
        "use core::asset::open\npub mod bad = {\n    let _ = open(\"secret.txt\")\n    core::meta::empty<core::meta::Item>()\n}\n",
    )
    .unwrap();
    let mut db = DriverDataBase::default();
    let pkg_url = Url::from_directory_path(&pkg_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &pkg_url));
    let ingot = db
        .workspace()
        .containing_ingot(&db, pkg_url)
        .expect("pkg ingot");
    let diags = db.run_on_ingot(ingot);
    assert!(diags.has_errors(&db));
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("is not declared in the calling ingot's `fe.toml` `assets` list"),
        "unexpected undeclared-asset diag:\n{formatted}"
    );

    // 3. Foreign dependency cannot open consumer asset from `pub mod bad = dep::steal()`.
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
use core::asset::{Assets, len, open}
use core::meta::{Code, Item}
pub fn steal() -> Code<Item> uses (Assets) {
    let n: usize = len(open("secret.txt"))
    quote {
        pub const STOLEN: usize = ${n}
    }
}
"#,
    )
    .unwrap();
    std::fs::write(
        app_dir.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\nassets = [\"secret.txt\"]\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
    )
    .unwrap();
    std::fs::write(app_dir.join("secret.txt"), "top-secret").unwrap();
    std::fs::write(app_dir.join("src/lib.fe"), "pub mod bad = dep::steal()\n").unwrap();
    let mut db = DriverDataBase::default();
    let app_url = Url::from_directory_path(&app_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &app_url));
    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app ingot");
    let diags = db.run_on_ingot(app_ingot);
    assert!(diags.has_errors(&db));
    let formatted = diags.format_diags(&db);
    assert!(
        formatted.contains("foreign ingot frame on call stack"),
        "expected foreign-ingot denial, got:\n{formatted}"
    );
}

#[test]
fn import_attr_accepts_asset_string_lit_from() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path();
    std::fs::create_dir(dir.join("src")).unwrap();
    std::fs::write(dir.join("spec.txt"), "Canvas2D:fillRect").unwrap();
    std::fs::write(
        dir.join("fe.toml"),
        "[ingot]\nname = \"pkg\"\nversion = \"0.1.0\"\nassets = [\"spec.txt\"]\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("src/lib.fe"),
        r#"
use core::asset::{find_byte, len, open, string_lit_from}

pub mod api = {
    let a = open("spec.txt")
    let n = len(a)
    let sep = find_byte(a, 0, n, 58)
    let mod_lit = string_lit_from(a, 0, sep)
    let name_lit = string_lit_from(a, sep + 1, n)
    quote {
        #[import(module = ${mod_lit})]
        extern {
            #[import(name = ${name_lit})]
            pub fn fill_rect(_ ctx: u32, _ x: u32)
        }
    }
}
"#,
    )
    .unwrap();
    let mut db = DriverDataBase::default();
    let root = Url::from_directory_path(dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &root));
    let ingot = db.workspace().containing_ingot(&db, root.clone()).unwrap();
    let diags = db.run_on_ingot(ingot);
    assert!(
        !diags.has_errors(&db),
        "expected no errors:\n{}",
        diags.format_diags(&db)
    );
    let lib_file = db
        .workspace()
        .get(&db, &root.join("src/lib.fe").unwrap())
        .unwrap();
    let top_mod = db.top_mod(lib_file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|f| {
            f.name(&db)
                .to_opt()
                .is_some_and(|n| n.data(&db) == "fill_rect")
        })
        .expect("generated fill_rect");
    let imp = func.extern_import(&db).expect("extern_import");
    assert_eq!(imp.module.map(|s| s.data(&db).as_str()), Some("Canvas2D"));
    assert_eq!(imp.name.map(|s| s.data(&db).as_str()), Some("fillRect"));
}
