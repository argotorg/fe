//! Package-origin and workspace-graph trust tests for root scoping,
//! implicit workspace builtin edges, alias-based diagnostics, and
//! warm-vs-cold database initialization-order independence.

use std::{fs, path::Path};

use common::{
    InputDb,
    stdlib::{BuiltinLibrary, HasBuiltinCore, HasBuiltinStd, is_authorized_builtin_library},
};
use fe_driver::{DriverDataBase, init_ingot, init_workspace};
use tempfile::TempDir;
use url::Url;

fn write(path: &Path, content: &str) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, content).unwrap();
}

fn new_db() -> DriverDataBase {
    let mut db = DriverDataBase::default();
    db.initialize_builtin_core();
    db.initialize_builtin_std();
    db
}

fn trust_diagnostics(db: &DriverDataBase, ingot: common::ingot::Ingot<'_>) -> String {
    let hir_diags = db.run_on_ingot(ingot);
    assert!(
        hir_diags.is_empty(),
        "unexpected HIR diagnostics:\n{}",
        hir_diags.format_diags(db)
    );
    let mir_diags = db.mir_diagnostics_for_ingot(ingot);
    db.format_complete_diagnostics(&mir_diags)
}

#[test]
fn inferred_roots_exclude_workspace_container_after_init_workspace() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();
    write(
        &root.join("l/fe.toml"),
        "[ingot]\nname = \"l\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("l/src/lib.fe"),
        "pub unsafe fn raw() -> u256 { 7 }\n\
         pub fn through() -> u256 { unsafe { raw() } }\n",
    );

    // Workspace where the sole member grants `allow_unsafe = true` must not
    // treat the workspace container manifest as a trust root.
    let ws_granted = root.join("ws_granted");
    write(
        &ws_granted.join("fe.toml"),
        "[workspace]\nname = \"ws_granted\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\"]\n",
    );
    write(
        &ws_granted.join("ingots/app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = { path = \"../../../l\", allow_unsafe = true }\n",
    );
    write(
        &ws_granted.join("ingots/app/src/lib.fe"),
        "pub fn f() -> u256 { l::through() }\n",
    );

    let ws_granted_url = Url::from_directory_path(&ws_granted).unwrap();
    let app_url = Url::from_directory_path(ws_granted.join("ingots/app")).unwrap();
    let mut granted_db = new_db();
    assert!(!init_workspace(&mut granted_db, &ws_granted_url));
    assert!(
        granted_db
            .dependency_graph()
            .is_workspace_root(&granted_db, &ws_granted_url)
    );
    assert!(
        !granted_db
            .dependency_graph()
            .is_trust_root(&granted_db, &ws_granted_url)
    );
    assert!(
        granted_db
            .dependency_graph()
            .is_trust_root(&granted_db, &app_url)
    );
    let app = granted_db
        .workspace()
        .containing_ingot(&granted_db, app_url)
        .expect("app ingot");
    let formatted = trust_diagnostics(&granted_db, app);
    assert!(
        formatted.is_empty(),
        "expected no diagnostics for granted workspace member:\n{formatted}"
    );

    // Mixed workspace where one member grants and one denies must report only
    // on the denying member, never the granting member.
    let ws_mixed = root.join("ws_mixed");
    write(
        &ws_mixed.join("fe.toml"),
        "[workspace]\nname = \"ws_mixed\"\nversion = \"0.1.0\"\nmembers = [\"ingots/granted\", \"ingots/denied\"]\n",
    );
    write(
        &ws_mixed.join("ingots/granted/fe.toml"),
        "[ingot]\nname = \"granted\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = { path = \"../../../l\", allow_unsafe = true }\n",
    );
    write(
        &ws_mixed.join("ingots/granted/src/lib.fe"),
        "pub fn g() -> u256 { l::through() }\n",
    );
    write(
        &ws_mixed.join("ingots/denied/fe.toml"),
        "[ingot]\nname = \"denied\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = { path = \"../../../l\" }\n",
    );
    write(
        &ws_mixed.join("ingots/denied/src/lib.fe"),
        "pub fn d() -> u256 { l::through() }\n",
    );

    let ws_mixed_url = Url::from_directory_path(&ws_mixed).unwrap();
    let granted_url = Url::from_directory_path(ws_mixed.join("ingots/granted")).unwrap();
    let denied_url = Url::from_directory_path(ws_mixed.join("ingots/denied")).unwrap();
    let mut mixed_db = new_db();
    assert!(!init_workspace(&mut mixed_db, &ws_mixed_url));

    let granted = mixed_db
        .workspace()
        .containing_ingot(&mixed_db, granted_url)
        .expect("granted ingot");
    assert!(
        trust_diagnostics(&mixed_db, granted).is_empty(),
        "granted member should pass"
    );

    let denied = mixed_db
        .workspace()
        .containing_ingot(&mixed_db, denied_url)
        .expect("denied ingot");
    let formatted = trust_diagnostics(&mixed_db, denied);
    assert!(
        formatted.contains("call reaches unsafe code in `l`, which is not allowed to use it"),
        "expected trust error on denied member, got:\n{formatted}"
    );
}

#[test]
fn inferred_roots_follow_implicit_workspace_builtin_edges() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();
    write(
        &root.join("l/fe.toml"),
        "[ingot]\nname = \"l\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("l/src/lib.fe"),
        "pub unsafe fn raw() -> u256 { 7 }\n\
         pub fn through() -> u256 { unsafe { raw() } }\n",
    );
    write(
        &root.join("custom_std/fe.toml"),
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n",
    );
    write(&root.join("custom_std/src/lib.fe"), "pub fn custom() {}\n");

    let ws = root.join("ws");
    write(
        &ws.join("fe.toml"),
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/std\", \"ingots/app_implicit\", \"ingots/app_override\"]\n",
    );
    write(
        &ws.join("ingots/std/fe.toml"),
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = { path = \"../../../l\" }\n",
    );
    write(
        &ws.join("ingots/std/src/lib.fe"),
        "pub fn s() -> u256 { l::through() }\n",
    );
    write(
        &ws.join("ingots/app_implicit/fe.toml"),
        "[ingot]\nname = \"app_implicit\"\nversion = \"0.1.0\"\n",
    );
    write(
        &ws.join("ingots/app_implicit/src/lib.fe"),
        "pub fn implicit() -> u256 { std::s() }\n",
    );
    write(
        &ws.join("ingots/app_override/fe.toml"),
        "[ingot]\nname = \"app_override\"\nversion = \"0.1.0\"\n\n[dependencies]\nstd = { path = \"../../../custom_std\" }\n",
    );
    write(
        &ws.join("ingots/app_override/src/lib.fe"),
        "pub fn overridden() { std::custom() }\n",
    );

    let ws_url = Url::from_directory_path(&ws).unwrap();
    let std_url = Url::from_directory_path(ws.join("ingots/std")).unwrap();
    let app_implicit_url = Url::from_directory_path(ws.join("ingots/app_implicit")).unwrap();
    let app_override_url = Url::from_directory_path(ws.join("ingots/app_override")).unwrap();
    let leaf_url = Url::from_directory_path(root.join("l")).unwrap();

    let mut db = new_db();
    assert!(!init_workspace(&mut db, &ws_url));

    let graph = db.dependency_graph();
    assert_eq!(
        graph.implicit_builtin_dependents(&db, &std_url),
        vec![app_implicit_url.clone()]
    );
    assert!(
        graph
            .reachable_ingots_for(&db, &app_implicit_url)
            .contains(&leaf_url)
    );
    assert!(
        !graph
            .reachable_ingots_for(&db, &app_override_url)
            .contains(&leaf_url)
    );

    let app_implicit = db
        .workspace()
        .containing_ingot(&db, app_implicit_url)
        .expect("app_implicit");
    let formatted = trust_diagnostics(&db, app_implicit);
    assert!(
        formatted.contains("call reaches unsafe code in `l`, which is not allowed to use it"),
        "expected trust error through implicit workspace std, got:\n{formatted}"
    );

    let app_override = db
        .workspace()
        .containing_ingot(&db, app_override_url)
        .expect("app_override");
    assert!(
        trust_diagnostics(&db, app_override).is_empty(),
        "overriding app should not reach workspace std's untrusted dependency"
    );
}

#[test]
fn diagnostic_names_alias_and_voucher_through_implicit_workspace_std() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();
    write(
        &root.join("u/fe.toml"),
        "[ingot]\nname = \"manifest_u\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("u/src/lib.fe"),
        "pub unsafe fn raw() -> u256 { 7 }\n\
         pub fn through() -> u256 { unsafe { raw() } }\n",
    );
    write(
        &root.join("mid/fe.toml"),
        "[ingot]\nname = \"manifest_mid\"\nversion = \"0.1.0\"\n\n[dependencies]\naliased_u = { path = \"../u\", allow_unsafe = true }\n",
    );
    write(
        &root.join("mid/src/lib.fe"),
        "pub fn m() -> u256 { aliased_u::through() }\n",
    );

    let ws = root.join("ws");
    write(
        &ws.join("fe.toml"),
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/std\", \"ingots/app\"]\n",
    );
    write(
        &ws.join("ingots/std/fe.toml"),
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\naliased_mid = { path = \"../../../mid\" }\n",
    );
    write(
        &ws.join("ingots/std/src/lib.fe"),
        "pub fn s() -> u256 { aliased_mid::m() }\n",
    );
    write(
        &ws.join("ingots/app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    write(
        &ws.join("ingots/app/src/lib.fe"),
        "pub fn entry() -> u256 { std::s() }\n",
    );

    let ws_url = Url::from_directory_path(&ws).unwrap();
    let app_url = Url::from_directory_path(ws.join("ingots/app")).unwrap();
    let mut db = new_db();
    assert!(!init_workspace(&mut db, &ws_url));

    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app ingot");
    let formatted = trust_diagnostics(&db, app_ingot);
    assert!(
        formatted
            .contains("call reaches unsafe code in `aliased_u`, which is not allowed to use it")
            && !formatted.contains("manifest_u"),
        "expected dependency alias in diagnostic message, got:\n{formatted}"
    );
    assert!(
        formatted.contains("`aliased_mid` allows `aliased_u`")
            && !formatted.contains("manifest_mid"),
        "expected granting voucher alias in diagnostic notes, got:\n{formatted}"
    );
}

#[test]
fn dependency_workspace_implicit_std_matches_between_cold_and_warm_db() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();

    write(
        &root.join("ext_u/fe.toml"),
        "[ingot]\nname = \"ext_u\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("ext_u/src/lib.fe"),
        "pub unsafe fn raw() -> u256 { 9 }\n\
         pub fn one() -> u256 { unsafe { raw() } }\n",
    );

    let dep_ws = root.join("dep_ws");
    write(
        &dep_ws.join("fe.toml"),
        "[workspace]\nname = \"dep_ws\"\nversion = \"0.1.0\"\nmembers = [\"std\", \"dep_lib\"]\n",
    );
    write(
        &dep_ws.join("std/fe.toml"),
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\next_u = { path = \"../../ext_u\", allow_unsafe = true }\n",
    );
    write(
        &dep_ws.join("std/src/lib.fe"),
        "pub fn from_dep_std() -> u256 { ext_u::one() }\n",
    );
    write(
        &dep_ws.join("dep_lib/fe.toml"),
        "[ingot]\nname = \"dep_lib\"\nversion = \"0.1.0\"\n",
    );
    write(
        &dep_ws.join("dep_lib/src/lib.fe"),
        "pub fn call_dep_std() -> u256 { std::from_dep_std() }\n",
    );

    let app_ws = root.join("app_ws");
    write(
        &app_ws.join("fe.toml"),
        "[workspace]\nname = \"app_ws\"\nversion = \"0.1.0\"\nmembers = [\"app\"]\n",
    );
    write(
        &app_ws.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_lib = { path = \"../../dep_ws/dep_lib\", allow_unsafe = true }\n",
    );
    write(
        &app_ws.join("app/src/lib.fe"),
        "pub fn run() -> u256 { dep_lib::call_dep_std() }\n",
    );

    let dep_ws_url = Url::from_directory_path(&dep_ws).unwrap();
    let dep_lib_url = Url::from_directory_path(dep_ws.join("dep_lib")).unwrap();
    let dep_std_url = Url::from_directory_path(dep_ws.join("std")).unwrap();
    let ext_u_url = Url::from_directory_path(root.join("ext_u")).unwrap();
    let app_url = Url::from_directory_path(app_ws.join("app")).unwrap();

    // Cold DB: only `app` is initialized.
    let mut cold_db = new_db();
    assert!(!init_ingot(&mut cold_db, &app_url));

    // Warm DB: `dep_ws` is initialized first, then `app`.
    let mut warm_db = new_db();
    assert!(!init_workspace(&mut warm_db, &dep_ws_url));
    assert!(!init_ingot(&mut warm_db, &app_url));

    for (label, db) in [("cold", &cold_db), ("warm", &warm_db)] {
        let dep_lib = db
            .workspace()
            .containing_ingot(db, dep_lib_url.clone())
            .expect("dep_lib");
        let resolved_std = dep_lib
            .dependencies(db)
            .iter()
            .find(|(alias, _)| alias == "std")
            .map(|(_, url)| url.clone());
        assert_eq!(
            resolved_std,
            Some(dep_std_url.clone()),
            "{label}: dep_lib should resolve its own workspace std independently of init order"
        );

        let graph = db.dependency_graph();
        let reachable = graph.reachable_ingots_for(db, &app_url);
        assert!(
            reachable.contains(&dep_lib_url)
                && reachable.contains(&dep_std_url)
                && reachable.contains(&ext_u_url),
            "{label}: reachable_ingots_for should follow dependency workspace implicit std"
        );

        let trusted = graph.trusted_ingots_for(db, &app_url);
        assert!(trusted.contains(&dep_lib_url));
        assert!(
            !trusted.contains(&dep_std_url) && !trusted.contains(&ext_u_url),
            "{label}: app must not trust foreign workspace implicit std or its grants"
        );

        let app = db
            .workspace()
            .containing_ingot(db, app_url.clone())
            .expect("app");
        let formatted = trust_diagnostics(db, app);
        assert!(
            formatted
                .contains("call reaches unsafe code in `ext_u`, which is not allowed to use it"),
            "{label}: expected trust denial for foreign workspace std's dependency:\n{formatted}"
        );
    }

    // Builtin authority (e.g. non-const extern exemption) and trust-root
    // status remain gated on checked roots: unauthorized and not a trust root
    // on cold DB, authorized and a trust root when `dep_ws` itself is checked
    // on warm DB.
    assert!(
        !cold_db
            .dependency_graph()
            .is_trust_root(&cold_db, &dep_std_url)
    );
    assert!(
        !cold_db
            .dependency_graph()
            .is_trust_root(&cold_db, &dep_lib_url)
    );
    assert!(
        warm_db
            .dependency_graph()
            .is_trust_root(&warm_db, &dep_std_url)
    );

    let cold_dep_std = cold_db
        .workspace()
        .containing_ingot(&cold_db, dep_std_url.clone())
        .expect("cold dep_std");
    assert!(!is_authorized_builtin_library(
        &cold_db,
        cold_dep_std,
        BuiltinLibrary::Std
    ));

    let warm_dep_std = warm_db
        .workspace()
        .containing_ingot(&warm_db, dep_std_url)
        .expect("warm dep_std");
    assert!(is_authorized_builtin_library(
        &warm_db,
        warm_dep_std,
        BuiltinLibrary::Std
    ));
}

fn init_git_repo(dir: &Path) -> String {
    let run = |args: &[&str]| {
        let output = std::process::Command::new("git")
            .args(args)
            .current_dir(dir)
            .env("GIT_AUTHOR_NAME", "Test")
            .env("GIT_AUTHOR_EMAIL", "test@example.com")
            .env("GIT_COMMITTER_NAME", "Test")
            .env("GIT_COMMITTER_EMAIL", "test@example.com")
            .output()
            .expect("run git");
        assert!(
            output.status.success(),
            "git {:?} failed: {}",
            args,
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8_lossy(&output.stdout).trim().to_string()
    };
    run(&["init"]);
    run(&["add", "."]);
    run(&["commit", "-m", "initial"]);
    run(&["rev-parse", "HEAD"])
}

#[test]
fn remote_workspace_implicit_builtin_rejects_escaping_relative_dep() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();

    let repo_dir = root.join("remote_repo");
    write(
        &repo_dir.join("fe.toml"),
        "[workspace]\nname = \"remote_ws\"\nversion = \"0.1.0\"\nmembers = [\"std\", \"dep_lib\"]\n",
    );
    write(
        &repo_dir.join("std/fe.toml"),
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\nescape = { path = \"../..\" }\n",
    );
    write(&repo_dir.join("std/src/lib.fe"), "pub fn helper() {}\n");
    write(
        &repo_dir.join("dep_lib/fe.toml"),
        "[ingot]\nname = \"dep_lib\"\nversion = \"0.1.0\"\n",
    );
    write(&repo_dir.join("dep_lib/src/lib.fe"), "pub fn f() {}\n");
    let rev = init_git_repo(&repo_dir);
    let repo_url = Url::from_directory_path(&repo_dir).unwrap();

    let app_dir = root.join("app");
    write(
        &app_dir.join("fe.toml"),
        &format!(
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_lib = {{ source = \"{repo_url}\", rev = \"{rev}\", name = \"dep_lib\" }}\n"
        ),
    );
    write(&app_dir.join("src/lib.fe"), "pub fn run() {}\n");

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = new_db();
    let had_diagnostics = init_ingot(&mut db, &app_url);
    assert!(
        had_diagnostics,
        "remote implicit builtin with a relative path escaping the checkout must fail"
    );
}

#[test]
fn remote_workspace_sparse_checkout_expansion_refreshes_membership_caches() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();

    let repo_dir = root.join("remote_ws_repo");
    write(
        &repo_dir.join("fe.toml"),
        "[workspace]\nname = \"remote_ws\"\nversion = \"0.1.0\"\nmembers = [\"member_a\", \"member_b\", \"shared\"]\n",
    );
    write(
        &repo_dir.join("member_a/fe.toml"),
        "[ingot]\nname = \"member_a\"\nversion = \"0.1.0\"\n",
    );
    write(&repo_dir.join("member_a/src/lib.fe"), "pub fn a() {}\n");
    write(
        &repo_dir.join("shared/fe.toml"),
        "[ingot]\nname = \"shared\"\nversion = \"0.1.0\"\n",
    );
    write(
        &repo_dir.join("shared/src/lib.fe"),
        "pub fn val() -> u256 { 1 }\n",
    );
    write(
        &repo_dir.join("member_b/fe.toml"),
        "[ingot]\nname = \"member_b\"\nversion = \"0.1.0\"\n\n[dependencies]\nshared = { workspace = true }\n",
    );
    write(
        &repo_dir.join("member_b/src/lib.fe"),
        "pub fn b() -> u256 { shared::val() }\n",
    );
    let rev = init_git_repo(&repo_dir);
    let repo_url = Url::from_directory_path(&repo_dir).unwrap();

    let app_dir = root.join("app");
    write(
        &app_dir.join("fe.toml"),
        &format!(
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nmember_a = {{ source = \"{repo_url}\", rev = \"{rev}\", path = \"member_a\" }}\nmember_b = {{ source = \"{repo_url}\", rev = \"{rev}\", path = \"member_b\" }}\n"
        ),
    );
    write(
        &app_dir.join("src/lib.fe"),
        "pub fn run() -> u256 { member_b::b() }\n",
    );

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = new_db();
    let had_diagnostics = init_ingot(&mut db, &app_url);
    assert!(
        !had_diagnostics,
        "expanding a sparse checkout for a sibling member must refresh workspace membership caches"
    );
}

#[test]
fn cold_sparse_git_dep_selects_remote_workspace_sibling_std() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();

    let repo_dir = root.join("sparse_builtin_repo");
    write(
        &repo_dir.join("fe.toml"),
        "[workspace]\nname = \"remote_ws\"\nversion = \"0.1.0\"\nmembers = [\"std\", \"dep_lib\"]\n",
    );
    write(
        &repo_dir.join("std/fe.toml"),
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n",
    );
    write(
        &repo_dir.join("std/src/lib.fe"),
        "pub fn from_remote_ws_std() -> u256 { 42 }\n",
    );
    write(
        &repo_dir.join("dep_lib/fe.toml"),
        "[ingot]\nname = \"dep_lib\"\nversion = \"0.1.0\"\n",
    );
    write(
        &repo_dir.join("dep_lib/src/lib.fe"),
        "pub fn call_std() -> u256 { std::from_remote_ws_std() }\n",
    );
    let rev = init_git_repo(&repo_dir);
    let repo_url = Url::from_directory_path(&repo_dir).unwrap();

    let app_dir = root.join("app");
    write(
        &app_dir.join("fe.toml"),
        &format!(
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep_lib = {{ source = \"{repo_url}\", rev = \"{rev}\", path = \"dep_lib\" }}\n"
        ),
    );
    write(
        &app_dir.join("src/lib.fe"),
        "pub fn run() -> u256 { dep_lib::call_std() }\n",
    );

    let app_url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = new_db();
    let had_diagnostics = init_ingot(&mut db, &app_url);
    assert!(
        !had_diagnostics,
        "cold sparse git dependency should materialize and select its workspace sibling std"
    );

    let app = db
        .workspace()
        .containing_ingot(&db, app_url.clone())
        .expect("app");
    let dep_lib_url = app
        .dependencies(&db)
        .iter()
        .find(|(alias, _)| alias == "dep_lib")
        .map(|(_, url)| url.clone())
        .expect("dep_lib dependency");
    let dep_lib = db
        .workspace()
        .containing_ingot(&db, dep_lib_url.clone())
        .expect("dep_lib");
    let resolved_std_url = dep_lib
        .dependencies(&db)
        .iter()
        .find(|(alias, _)| alias == "std")
        .map(|(_, url)| url.clone())
        .expect("dep_lib std dependency");
    assert_ne!(
        resolved_std_url.scheme(),
        "builtin-std",
        "dep_lib must select its remote workspace std rather than falling back to embedded std"
    );
    assert!(
        resolved_std_url.as_str().ends_with("/std/"),
        "expected remote workspace std URL, got {resolved_std_url}"
    );
    assert!(
        db.dependency_graph()
            .remote_git_for_local(&db, &resolved_std_url)
            .is_some(),
        "materialized remote workspace std must preserve remote Git provenance"
    );
}

#[test]
fn candidate_bound_unsafe_consts_do_not_panic() {
    const UNSAFE_PEEK_U: &str = r#"
unsafe const fn raw() -> usize { 1 }
pub const fn peek() -> usize { unsafe { raw() } }
"#;
    let cases = [
        (
            "wrapping_add",
            r#"
use core::ops::{Add, WrappingAdd}
pub trait Never {}
pub struct S<const N: usize> {}
impl<const N: usize> WrappingAdd for S<N> where [u8; u::peek()]: Never {
    fn wrapping_add(own self, _ rhs: own Self) -> Self { self }
}
impl<const N: usize> Add for S<N> {
    fn add(own self, _ rhs: own Self) -> Self { self }
}
"#,
            "#[arithmetic(unchecked)]\npub fn f(a: own d::S<1>, b: own d::S<1>) -> d::S<1> { a + b }\n",
        ),
        (
            "string_literal",
            r#"
pub trait Probe { fn tag(self) -> usize }
pub trait Never {}
impl Probe for String<2> { fn tag(self) -> usize { 1 } }
impl Probe for core::abi::DynString where [u8; u::peek()]: Never {
    fn tag(self) -> usize { 2 }
}
"#,
            "use d::Probe\npub fn f() -> usize { \"hi\".tag() }\n",
        ),
        (
            "for_loop_driver",
            r#"
use core::iter::{Collection, Driver}
pub trait Never {}
pub struct Items { pub v: u8 }
impl Items {
    pub fn pass(self) -> Items { Items { v: self.v } }
}
impl Collection for Items {
    uses E = ()
    type Cursor = bool
    type Item = u8
    fn start(self) -> bool { false }
    fn has(self, _ c: bool) -> bool { false }
    fn next(self, _ c: bool) -> bool { false }
    fn at(mut? self, _ c: bool) -> mut? u8 { mut? self.v }
}
impl Driver for Items where [u8; u::peek()]: Never {
    uses E = ()
    type Base = Items
    type State = bool
    shape Step = mut? u8
    fn start(self, _ base: Items) -> bool uses (Self::Base::E, E) { false }
    fn has(self, _ base: Items, _ state: bool) -> bool uses (Self::Base::E, E) { false }
    fn next(self, _ base: Items, _ state: bool) -> bool uses (Self::Base::E, E) { false }
    fn at(self, _ base: mut? Items, _ state: bool) -> mut? u8 uses (Self::Base::E, E) { mut? base.v }
}
"#,
            "pub fn f() -> u8 {\n    var sum: u8 = 0\n    let items = d::Items { v: 1 }\n    for x in items.pass() { sum += x }\n    sum\n}\n",
        ),
    ];

    // Runtime losing-candidate `16-0015` denials are tracked separately under E3;
    // this regression ensures neither granted nor denied roots hit a Salsa cycle panic.
    for (name, d_src, root_src) in cases {
        for grant_d in [false, true] {
            let temp = TempDir::new().unwrap();
            let root = temp.path();
            write(
                &root.join("u/fe.toml"),
                "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
            );
            write(&root.join("u/src/lib.fe"), UNSAFE_PEEK_U);
            write(
                &root.join("d/fe.toml"),
                "[ingot]\nname = \"d\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\", allow_unsafe = true }\n",
            );
            write(&root.join("d/src/lib.fe"), d_src);
            let grant = if grant_d { ", allow_unsafe = true" } else { "" };
            write(
                &root.join("app/fe.toml"),
                &format!(
                    "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nd = {{ path = \"../d\"{grant} }}\n"
                ),
            );
            write(&root.join("app/src/lib.fe"), root_src);

            let mut db = new_db();
            let app_url = Url::from_directory_path(root.join("app")).unwrap();
            let d_url = Url::from_directory_path(root.join("d")).unwrap();
            assert!(!init_ingot(&mut db, &app_url), "{name} grant_d={grant_d}");
            let d_ingot = db.workspace().containing_ingot(&db, d_url).unwrap();
            let d_diags = db.run_on_ingot(d_ingot);
            assert!(
                d_diags.is_empty(),
                "unexpected HIR diagnostics in dependency `d` for {name} grant_d={grant_d}:\n{}",
                d_diags.format_diags(&db)
            );
            let app_ingot = db.workspace().containing_ingot(&db, app_url).unwrap();
            let _ = trust_diagnostics(&db, app_ingot);
        }
    }
}

#[test]
fn shared_dependency_grant_edits_match_fresh_workspace_roots() {
    const MID_SRC: &str = r#"
use core::derive::Derive
use core::meta::{Code, Item}
use core::reflect::{self, Reflect}
use core::ops::{Add, WrappingAdd}
use u::choose

pub trait Never {}
pub struct S<const N: usize> {}
impl<const N: usize> WrappingAdd for S<N> where [u8; u::LEN]: Never {
    fn wrapping_add(own self, _ rhs: own Self) -> Self { self }
}
impl<const N: usize> Add for S<N> {
    fn add(own self, _ rhs: own Self) -> Self { self }
}

pub struct Duo<A> { pub a: A, pub b: A }
pub trait Width where Self: * -> * { fn width<A>() -> usize }
pub struct W {}
impl Derive<trait Width> for W {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let _ = reflect::arity(subject)
        quote { fn width<A>() -> usize { choose<A>() } }
    }
}
impl Width for Duo with (W)
pub fn through<A>() -> usize { Duo::width<A>() }
"#;
    const ROOT_SRC: &str = r#"
pub struct Label {}

// This call does not select the unused marker impl in `u`.
pub fn unselected_impl() -> usize { u::safe_value() }

// This call selects `u`'s marker impl, whose body contains no unsafe code.
pub fn selected_marker_impl() -> usize { u::check(u::MarkerImpl {}) }

// The WrappingAdd candidate uses a named constant in the rejected bound.
#[arithmetic(unchecked)]
pub fn losing_candidate(a: own mid::S<1>, b: own mid::S<1>) -> mid::S<1> { a + b }

// The generated body is contributed by `mid` and calls into `u`.
pub fn quoted_body() -> usize { mid::through<Label>() }
"#;

    let temp = TempDir::new().unwrap();
    let root = temp.path();
    write(
        &root.join("u/fe.toml"),
        "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("u/src/lib.fe"),
        "pub unsafe trait Marker {}\n\
         pub struct MarkerImpl {}\n\
         unsafe impl Marker for MarkerImpl {}\n\
         pub fn check<T: Marker>(_ value: T) -> usize { 1 }\n\
         pub fn safe_value() -> usize { 1 }\n\
         pub fn choose<A>() -> usize { unsafe { 2 } }\n\
         unsafe const fn raw() -> usize { 1 }\n\
         pub const fn peek() -> usize { unsafe { raw() } }\n\
         pub const LEN: usize = peek()\n",
    );
    write(
        &root.join("mid/fe.toml"),
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\" }\n",
    );
    write(&root.join("mid/src/lib.fe"), MID_SRC);

    let workspace = root.join("ws");
    write(
        &workspace.join("fe.toml"),
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/a\", \"ingots/b\"]\n",
    );
    let members = ["a", "b"].map(|name| workspace.join("ingots").join(name));
    for member in &members {
        write(&member.join("src/lib.fe"), ROOT_SRC);
    }
    let urls = members
        .each_ref()
        .map(|path| Url::from_directory_path(path).unwrap());
    let u = Url::from_directory_path(root.join("u")).unwrap();
    let mid = Url::from_directory_path(root.join("mid")).unwrap();
    let observe = |db: &DriverDataBase, i: usize, granted: bool| {
        let url = &urls[i];
        let trusted = db.dependency_graph().trusted_ingots_for(db, url);
        assert!(trusted.contains(url) && trusted.contains(&mid));
        assert_eq!(trusted.contains(&u), granted, "wrong grant for {url}");
        let ingot = db.workspace().containing_ingot(db, url.clone()).unwrap();
        let result = trust_diagnostics(db, ingot);
        (trusted, result)
    };

    for order in [[0, 1], [1, 0]] {
        let mut warm = new_db();
        for granted_member in [0, 1, 0] {
            for (i, dir) in members.iter().enumerate() {
                let name = ["a", "b"][i];
                let grant = if i == granted_member {
                    ", allow_unsafe = true"
                } else {
                    ""
                };
                write(
                    &dir.join("fe.toml"),
                    &format!(
                        "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\nmid = {{ path = \"../../../mid\", allow_unsafe = true }}\nu = {{ path = \"../../../u\"{grant} }}\n"
                    ),
                );
            }
            for i in order {
                assert!(!init_ingot(&mut warm, &urls[i]));
            }
            for i in order {
                let granted = i == granted_member;
                let mut fresh = new_db();
                for j in [i, 1 - i] {
                    assert!(!init_ingot(&mut fresh, &urls[j]));
                }
                let expected = observe(&fresh, i, granted);
                let actual = observe(&warm, i, granted);
                assert_eq!(
                    actual, expected,
                    "member {i}, grant {granted_member}, order {order:?}"
                );
                let (_, result) = actual;
                if granted {
                    assert!(result.is_empty(), "unexpected denial:\n{result}");
                } else {
                    assert!(
                        result.contains("16-0015") && result.contains("quoted_body"),
                        "missing denial through the quoted body:\n{result}"
                    );
                    assert!(
                        !result.contains("unselected_impl"),
                        "unused proof charged:\n{result}"
                    );
                }
            }
        }
    }
}

#[test]
fn ctfe_inference_trust_warm_db_matches_fresh_roots() {
    const U_SRC: &str = r#"
unsafe const fn raw() -> usize { 1 }
pub const fn peek() -> usize { unsafe { raw() } }
"#;
    const MID_DIRECT_SRC: &str = r#"
pub const fn direct_probe() -> usize {
    let _buf: [u8; u::peek()] = [0; 1]
    1
}
"#;
    const MID_CANDIDATE_SRC: &str = r#"
use core::ops::{Add, WrappingAdd}
pub trait Never {}
pub struct S<const N: usize> {}
impl<const N: usize> WrappingAdd for S<N> where [u8; u::peek()]: Never {
    fn wrapping_add(own self, _ rhs: own Self) -> Self { self }
}
impl<const N: usize> Add for S<N> {
    fn add(own self, _ rhs: own Self) -> Self { self }
}
#[arithmetic(unchecked)]
pub const fn candidate_probe() -> usize {
    let a: S<1> = S {}
    let b: S<1> = S {}
    let _c: S<1> = a + b
    1
}
"#;
    const MID_EXPLICIT_ADT_CONST_SRC: &str = r#"
pub struct Boxed<const N: usize> {}
pub const fn adt_const_probe() -> usize {
    let _b: Boxed<{ u::peek() }> = Boxed {}
    1
}
"#;
    const MID_DYNAMIC_APP_SRC: &str = r#"
pub struct Pair<T, const N: usize> {}
pub const fn dynamic_app_probe(_ t: Type) -> usize {
    let _p = Pair<t, { u::peek() }>
    1
}
"#;
    const MID_STRING_PROBE_SRC: &str = r#"
pub trait Probe { fn tag(self) -> usize }
pub trait Never {}
impl Probe for String<2> { fn tag(self) -> usize { 1 } }
impl Probe for core::abi::DynString where [u8; u::peek()]: Never {
    fn tag(self) -> usize { 2 }
}
pub const fn string_probe() -> usize {
    "hi".tag()
}
"#;
    const MID_STRING_LEN_UNIFY_SRC: &str = r#"
pub const fn string_len_unify_probe() -> usize {
    let _s: String<{ u::peek() }> = "a"
    1
}
"#;
    const MID_INHERENT_PROBE_SRC: &str = r#"
pub struct Wrap<const N: usize> {}
impl Wrap<{ u::peek() }> { pub const fn tag(self) -> usize { 2 } }
impl Wrap<2> { pub const fn tag(self) -> usize { 1 } }
pub const fn inherent_probe() -> usize {
    let w: Wrap<2> = Wrap {}
    w.tag()
}
"#;
    const MID_CONSTRUCTED_REQ_SRC: &str = r#"
pub struct Guarded<T, const N: usize> where u::peek() == N {}
pub const fn constructed_req_probe(_ t: Type) -> usize {
    let _g = Guarded<t, 1>
    1
}
"#;
    const MID_CONSTRUCTED_DECL_BOUND_SRC: &str = r#"
pub trait Tag<const N: usize> {}
impl Tag<1> for u256 {}
pub struct BoundGuarded<T: Tag<{ u::peek() }>> {}
pub const fn bound_guarded_probe(_ t: Type) -> usize {
    let _g = BoundGuarded<t>
    1
}
"#;
    const MID_NESTED_PRED_FORMATION_SRC: &str = r#"
pub const fn gated<const N: usize>() -> bool where u::peek() == N { true }
pub struct Outer<T, const N: usize> where gated<1>() && N == 1 {}
pub const fn outer_probe(_ t: Type) -> usize {
    let _o = Outer<t, 1>
    1
}
"#;
    const MID_PARAM_TY_CONST_SRC: &str = r#"
pub const fn helper(_ x: [u8; u::peek()]) -> usize { 1 }
pub const fn param_ty_probe() -> usize {
    helper([0; 1])
}
"#;
    const MID_SELECTED_IMPL_ASSOC_CONST_SRC: &str = r#"
pub trait Marker<const N: usize> { type Out }
pub struct Tag {}
impl Marker<{ u::peek() }> for Tag {
    type Out = [u8; u::peek()]
}
pub const fn touch<T: Marker<1>>(_ x: T) -> usize { 1 }
pub const fn selected_impl_probe() -> usize {
    let t: Tag = Tag {}
    touch(t)
}
"#;
    const MID_SIBLING_ASSOC_TYPE_CONST_SRC: &str = r#"
pub trait Marker {
    type A
    type B
}
pub struct Tag {}
impl Marker for Tag {
    type A = [u8; u::peek()]
    type B = Self::A
}
pub const fn sibling_assoc_probe() -> usize {
    let _buf: Tag::B = [0; 1]
    1
}
"#;
    const MID_ASSOC_TYPE_SELECTION_ONLY_CONST_SRC: &str = r#"
pub trait Never {}
pub trait Other { type Out }
pub trait Pick { type Out }
pub struct S {}
impl Other for S where [u8; u::peek()]: Never {
    type Out = u16
}
impl Pick for S {
    type Out = u8
}
pub const fn selection_only_probe() -> usize {
    let _x: S::Out = 0
    1
}
"#;
    const MID_NESTED_ASSOC_BOUND_CONST_SRC: &str = r#"
pub trait Inner { type Leaf }
pub trait Outer {
    type Mid: Inner<Leaf = [u8; u::peek()]>
}
pub struct Dummy {}
impl Inner for Dummy { type Leaf = [u8; 1] }
impl Outer for Dummy { type Mid = Dummy }
pub const fn nested_bound_probe<T: Outer>(_ x: T::Mid::Leaf) -> usize { 1 }
pub const fn run_nested_bound() -> usize {
    nested_bound_probe<Dummy>([0; 1])
}
"#;
    const MID_IMPLIED_SUPERTRAIT_CONST_SRC: &str = r#"
pub trait Gate<const N: usize> {}
pub struct Policy {}
impl Policy { pub const N: usize = u::peek() }
pub trait Sub: Gate<{ Policy::N }> {}
pub struct Ok {}
impl Gate<1> for Ok {}
impl Sub for Ok {}
pub const fn check_sub<T: Sub>() -> usize { 1 }
pub const fn supertrait_probe() -> usize {
    check_sub<Ok>()
}
"#;
    const MID_IMPLIED_ASSOC_BOUND_CONST_SRC: &str = r#"
pub trait Gate<const N: usize> {}
pub struct Policy {}
impl Policy { pub const N: usize = u::peek() }
pub trait Sub {
    type Out: Gate<{ Policy::N }>
}
pub struct Ok {}
impl Gate<1> for Ok {}
impl Sub for Ok { type Out = Ok }
pub const fn check_sub<T: Sub>() -> usize { 1 }
pub const fn assoc_bound_probe() -> usize {
    check_sub<Ok>()
}
"#;
    const MID_UNTAKEN_CONST_TYPE_SRC: &str = r#"
pub const ARR: [u8; u::peek()] = [0; 1]
pub const fn untaken_const_probe() -> usize {
    if false { let _ = ARR }
    1
}
"#;
    const MID_UNTAKEN_STRUCT_FIELD_SRC: &str = r#"
pub struct Boxed { pub bytes: [u8; u::peek()] }
pub const fn untaken_field_probe() -> usize {
    if false {
        let b: Boxed = core::panic()
        let _ = b.bytes
    }
    1
}
"#;
    const MID_ANON_CONST_SUPERTRAIT_SRC: &str = r#"
pub trait Gate<const N: usize> {}
pub struct Policy {}
impl Policy { pub const N: usize = u::peek() }
pub trait Base: Gate<{ Policy::N }> {}
pub struct Ok {}
impl Gate<1> for Ok {}
impl Base for Ok {}
pub const fn anon_const_supertrait_probe<T: Base>() -> usize {
    let _arr: [u8; { 1 }] = [0; 1]
    1
}
pub const fn run_anon_const_supertrait() -> usize {
    anon_const_supertrait_probe<Ok>()
}
"#;
    const MID_ASSOC_TY_SUPERTRAIT_CONST_SRC: &str = r#"
pub trait Gate<const N: usize> {}
pub struct Policy {}
impl Policy { pub const N: usize = u::peek() }
pub trait Leaf: Gate<{ Policy::N }> {
    const K: usize
}
pub trait HasOut {
    type Out: Leaf
}
pub struct Holder {}
impl Gate<1> for Holder {}
impl Leaf for Holder { const K: usize = 1 }
impl HasOut for Holder { type Out = Holder }
pub const fn read_assoc_const<T: HasOut>() -> usize {
    T::Out::K
}
pub const fn run_assoc_ty_supertrait_const() -> usize {
    read_assoc_const<Holder>()
}
"#;

    for (label, mid_src, root_src) in [
        (
            "direct_array_len",
            MID_DIRECT_SRC,
            "static_assert(mid::direct_probe() == 1)\n",
        ),
        (
            "losing_candidate",
            MID_CANDIDATE_SRC,
            "static_assert(mid::candidate_probe() == 1)\n",
        ),
        (
            "explicit_adt_const",
            MID_EXPLICIT_ADT_CONST_SRC,
            "static_assert(mid::adt_const_probe() == 1)\n",
        ),
        (
            "dynamic_type_app",
            MID_DYNAMIC_APP_SRC,
            "static_assert(mid::dynamic_app_probe(u256) == 1)\n",
        ),
        (
            "string_probe_candidate",
            MID_STRING_PROBE_SRC,
            "static_assert(mid::string_probe() == 1)\n",
        ),
        (
            "string_len_unify",
            MID_STRING_LEN_UNIFY_SRC,
            "static_assert(mid::string_len_unify_probe() == 1)\n",
        ),
        (
            "inherent_method_probe",
            MID_INHERENT_PROBE_SRC,
            "static_assert(mid::inherent_probe() == 1)\n",
        ),
        (
            "constructed_type_requirement",
            MID_CONSTRUCTED_REQ_SRC,
            "static_assert(mid::constructed_req_probe(u256) == 1)\n",
        ),
        (
            "constructed_type_decl_bound",
            MID_CONSTRUCTED_DECL_BOUND_SRC,
            "static_assert(mid::bound_guarded_probe(u256) == 1)\n",
        ),
        (
            "nested_predicate_formation",
            MID_NESTED_PRED_FORMATION_SRC,
            "static_assert(mid::outer_probe(u256) == 1)\n",
        ),
        (
            "param_type_const",
            MID_PARAM_TY_CONST_SRC,
            "static_assert(mid::param_ty_probe() == 1)\n",
        ),
        (
            "selected_impl_assoc_const",
            MID_SELECTED_IMPL_ASSOC_CONST_SRC,
            "static_assert(mid::selected_impl_probe() == 1)\n",
        ),
        (
            "sibling_assoc_type_const",
            MID_SIBLING_ASSOC_TYPE_CONST_SRC,
            "static_assert(mid::sibling_assoc_probe() == 1)\n",
        ),
        (
            "assoc_type_selection_only_const",
            MID_ASSOC_TYPE_SELECTION_ONLY_CONST_SRC,
            "static_assert(mid::selection_only_probe() == 1)\n",
        ),
        (
            "nested_assoc_bound_const",
            MID_NESTED_ASSOC_BOUND_CONST_SRC,
            "static_assert(mid::run_nested_bound() == 1)\n",
        ),
        (
            "implied_supertrait_const",
            MID_IMPLIED_SUPERTRAIT_CONST_SRC,
            "static_assert(mid::supertrait_probe() == 1)\n",
        ),
        (
            "implied_assoc_bound_const",
            MID_IMPLIED_ASSOC_BOUND_CONST_SRC,
            "static_assert(mid::assoc_bound_probe() == 1)\n",
        ),
        (
            "untaken_const_type_const",
            MID_UNTAKEN_CONST_TYPE_SRC,
            "static_assert(mid::untaken_const_probe() == 1)\n",
        ),
        (
            "untaken_struct_field_const",
            MID_UNTAKEN_STRUCT_FIELD_SRC,
            "static_assert(mid::untaken_field_probe() == 1)\n",
        ),
        (
            "anon_const_body_supertrait",
            MID_ANON_CONST_SUPERTRAIT_SRC,
            "static_assert(mid::run_anon_const_supertrait() == 1)\n",
        ),
        (
            "assoc_ty_supertrait_const",
            MID_ASSOC_TY_SUPERTRAIT_CONST_SRC,
            "static_assert(mid::run_assoc_ty_supertrait_const() == 1)\n",
        ),
    ] {
        let temp = TempDir::new().unwrap();
        let root = temp.path();
        write(
            &root.join("u/fe.toml"),
            "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n",
        );
        write(&root.join("u/src/lib.fe"), U_SRC);
        write(
            &root.join("mid/fe.toml"),
            "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n\n[dependencies]\nu = { path = \"../u\", allow_unsafe = true }\n",
        );
        write(&root.join("mid/src/lib.fe"), mid_src);

        let workspace = root.join("ws");
        write(
            &workspace.join("fe.toml"),
            "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/a\", \"ingots/b\"]\n",
        );
        let members = ["a", "b"].map(|name| workspace.join("ingots").join(name));
        for member in &members {
            write(&member.join("src/lib.fe"), root_src);
        }
        let urls = members
            .each_ref()
            .map(|path| Url::from_directory_path(path).unwrap());

        let observe = |db: &DriverDataBase, i: usize| {
            let ingot = db
                .workspace()
                .containing_ingot(db, urls[i].clone())
                .unwrap();
            db.run_on_ingot(ingot).format_diags(db)
        };

        for order in [[0, 1], [1, 0]] {
            let mut warm = new_db();
            for granted_member in [0, 1, 0] {
                for (i, dir) in members.iter().enumerate() {
                    let name = ["a", "b"][i];
                    let grant = if i == granted_member {
                        ", allow_unsafe = true"
                    } else {
                        ""
                    };
                    write(
                        &dir.join("fe.toml"),
                        &format!(
                            "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\nmid = {{ path = \"../../../mid\"{grant} }}\n"
                        ),
                    );
                }
                for i in order {
                    assert!(!init_ingot(&mut warm, &urls[i]), "{label}");
                }
                for i in order {
                    let granted = i == granted_member;
                    let mut fresh = new_db();
                    for j in [i, 1 - i] {
                        assert!(!init_ingot(&mut fresh, &urls[j]), "{label}");
                    }
                    let expected = observe(&fresh, i);
                    let actual = observe(&warm, i);
                    assert_eq!(
                        actual, expected,
                        "{label} member {i}, grant {granted_member}, order {order:?}"
                    );
                    if granted {
                        assert!(actual.is_empty(), "{label} unexpected denial:\n{actual}");
                    } else {
                        assert!(
                            actual.contains("uses unsafe code during compile-time evaluation")
                                && actual.contains("`u`"),
                            "{label} missing CTFE inference trust denial:\n{actual}"
                        );
                    }
                }
            }
        }
    }
}
