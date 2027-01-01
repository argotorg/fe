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

/// A module named core may be used in written paths. It cannot change
/// which compiler-generated call runs when a value goes out of scope.
#[test]
fn implicit_drop_uses_the_library_declaration_in_both_packages() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();
    let dep = root.join("dep");
    let app = root.join("app");
    write(
        &dep.join("fe.toml"),
        "[ingot]\nname = \"provider\"\nversion = \"0.1.0\"\n",
    );
    write(
        &app.join("fe.toml"),
        "[ingot]\nname = \"client\"\nversion = \"0.1.0\"\n[dependencies]\nprovider = { path = \"../dep\" }\n",
    );
    let app_url = Url::from_directory_path(&app).unwrap();
    let dep_url = Url::from_directory_path(&dep).unwrap();
    let local = "mod core { pub mod ops { pub trait Drop { fn drop(own self) } } }";
    let real = r#"
use core::ops::Drop as Real
pub mod inner {
    use ingot::Real
    SHADOW
    pub struct Value {}
    impl Real for Value { fn drop(own self) { unsafe {} } }
}
pub use inner::Value
"#;
    let ordinary = format!(
        r#"
{local}
pub struct Value {{}}
impl core::ops::Drop for Value {{ fn drop(own self) {{ unsafe {{}} }} }}
pub fn ordinary(_ x: own Value) {{ <Value as core::ops::Drop>::drop(x) }}
"#
    );
    for (provider, client, needs_permission) in [
        (real.replace("SHADOW", local), "", true),
        (real.replace("SHADOW", ""), local, true),
        (real.replace("SHADOW", ""), "mod core {}", true),
        (ordinary, "", false),
    ] {
        write(&dep.join("src/lib.fe"), &provider);
        write(
            &app.join("src/lib.fe"),
            &format!("{client}\nfn release(_ x: own provider::Value) {{}}\n"),
        );
        let mut db = new_db();
        assert!(!init_ingot(&mut db, &app_url));
        let ingot = |url: &Url| db.workspace().containing_ingot(&db, url.clone()).unwrap();
        let dep_diags = db.run_on_ingot(ingot(&dep_url)).format_diags(&db);
        assert!(dep_diags.is_empty(), "{provider}: {dep_diags}");
        let diags = trust_diagnostics(&db, ingot(&app_url));
        assert_eq!(
            diags.matches("error[").count(),
            usize::from(needs_permission),
            "{provider}\n{client}\n{diags}"
        );
        assert_eq!(
            diags.contains("error[16-0015]: call reaches unsafe code in `provider`"),
            needs_permission,
            "{provider}\n{client}\n{diags}"
        );
    }
}

fn write_drop_workspace(workspace: &Path) {
    write(
        &workspace.join("fe.toml"),
        "[workspace]\nname = \"library\"\nversion = \"0.1.0\"\nmembers = [\"core\", \"dep\"]\n",
    );
    for name in ["core", "dep"] {
        write(
            &workspace.join(name).join("fe.toml"),
            &format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
        );
    }
    write(
        &workspace.join("core/src/lib.fe"),
        "pub mod prelude {}\npub mod ops { pub trait Drop { fn drop(own self) } }\n",
    );
    write(
        &workspace.join("core/src/marker.fe"),
        "pub trait Droppable {}\n",
    );
}

// Checking the library makes its disposal marker available. It must not
// change which destructor runs or which package needs permission.
fn assert_dependency_drop(diags: &str, missing_marker: bool) {
    assert_eq!(
        diags
            .matches("error[16-0015]: call reaches unsafe code in `dep`")
            .count(),
        1,
        "{diags}"
    );
    assert_eq!(
        diags.matches("error[").count(),
        1 + usize::from(missing_marker),
        "{diags}"
    );
    if missing_marker {
        assert!(
            diags.contains(
                "error[16-0020]: value requiring explicit consumption discarded in `fn drop`"
            ),
            "{diags}"
        );
        assert!(
            diags.contains("the builtin disposal marker is unavailable"),
            "{diags}"
        );
    }
}

#[test]
fn a_dependency_uses_its_own_drop_trait_before_its_workspace_is_checked() {
    let temp = TempDir::new().unwrap();
    let workspace = temp.path().join("library");
    let app = temp.path().join("app");
    write_drop_workspace(&workspace);
    write(
        &workspace.join("dep/src/lib.fe"),
        r#"
pub struct Token {}
impl core::ops::Drop for Token { fn drop(own self) { unsafe {} } }
pub fn release(_ token: own Token) {}
"#,
    );
    write(
        &app.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = { path = \"../library/dep\" }\n",
    );
    write(
        &app.join("src/lib.fe"),
        "pub fn run() { dep::release(dep::Token {}) }\n",
    );

    let app = Url::from_directory_path(&app).unwrap();
    let core = Url::from_directory_path(workspace.join("core")).unwrap();
    let workspace = Url::from_directory_path(&workspace).unwrap();
    for check_workspace in [false, true] {
        let mut db = new_db();
        if check_workspace {
            assert!(!init_workspace(&mut db, &workspace));
        }
        assert!(!init_ingot(&mut db, &app));
        let ingot = |url: &Url| db.workspace().containing_ingot(&db, url.clone()).unwrap();
        assert_eq!(
            is_authorized_builtin_library(&db, ingot(&core), BuiltinLibrary::Core),
            check_workspace
        );
        // Checking the dependency workspace changes its permission to
        // provide builtins, but cannot change which destructor runs.
        let diags = trust_diagnostics(&db, ingot(&app));
        assert_dependency_drop(&diags, !check_workspace);
    }
}

#[test]
fn lib_helpers_ignore_local_core_and_std_shadowing() {
    use common::ingot::IngotKind;
    use hir::analysis::{
        core_requirements::check_core_requirements,
        ty::corelib::{
            resolve_core_trait, resolve_lib_func_path, resolve_lib_trait_path,
            resolve_lib_type_path,
        },
    };

    let temp = TempDir::new().unwrap();
    let shadowed_path = temp.path().join("shadowed.fe");
    let aliased_path = temp.path().join("aliased.fe");
    let clean_path = temp.path().join("clean.fe");
    let shadowed_url = Url::from_file_path(&shadowed_path).unwrap();
    let aliased_url = Url::from_file_path(&aliased_path).unwrap();
    let clean_url = Url::from_file_path(&clean_path).unwrap();

    let mut db = new_db();
    let shadowed_file = db.workspace().touch(
        &mut db,
        shadowed_url,
        Some(
            r#"
mod core {
    pub mod ops {
        pub trait Drop {}
    }
    pub mod option {
        pub enum Option<T> { Fake }
    }
    pub fn assert(_ x: bool) {}
}
mod std {
    pub mod evm {
        pub trait Contract {}
        pub mod effects {
            pub struct Evm {}
        }
        pub mod ops {
            pub fn msize() -> u256 { 0 }
        }
    }
}
"#
            .to_string(),
        ),
    );
    let aliased_file = db.workspace().touch(
        &mut db,
        aliased_url,
        Some(
            r#"
mod fake_core {
    pub mod ops {
        pub trait Drop {}
    }
    pub mod option {
        pub enum Option<T> { Fake }
    }
    pub fn assert(_ x: bool) {}
}
mod fake_std {
    pub mod evm {
        pub trait Contract {}
        pub mod effects {
            pub struct Evm {}
        }
        pub mod ops {
            pub fn msize() -> u256 { 0 }
        }
    }
}
use fake_core as core
use fake_std as std
"#
            .to_string(),
        ),
    );
    let clean_file = db
        .workspace()
        .touch(&mut db, clean_url, Some("pub fn ok() {}\n".to_string()));

    let shadowed_mod = db.top_mod(shadowed_file);
    let aliased_mod = db.top_mod(aliased_file);
    let clean_mod = db.top_mod(clean_file);
    assert_eq!(shadowed_mod.ingot(&db).kind(&db), IngotKind::StandAlone);
    assert_eq!(aliased_mod.ingot(&db).kind(&db), IngotKind::StandAlone);
    assert_eq!(clean_mod.ingot(&db).kind(&db), IngotKind::StandAlone);

    let c = clean_mod.scope();
    for (label, s) in [
        ("module", shadowed_mod.scope()),
        ("alias", aliased_mod.scope()),
    ] {
        let drop_s = resolve_core_trait(&db, s, &["ops", "Drop"]);
        let drop_c = resolve_core_trait(&db, c, &["ops", "Drop"]);
        assert!(drop_s.is_some(), "{label}: missing Drop");
        assert_eq!(drop_s, drop_c, "{label}: Drop mismatch");

        for ty_path in ["core::option::Option", "std::evm::effects::Evm"] {
            let got_s = resolve_lib_type_path(&db, s, ty_path);
            let got_c = resolve_lib_type_path(&db, c, ty_path);
            assert!(got_s.is_some(), "{label}: missing {ty_path}");
            assert_eq!(got_s, got_c, "{label}: shadowed mismatch for {ty_path}");
        }

        for fn_path in ["core::assert", "std::evm::ops::msize"] {
            let got_s = resolve_lib_func_path(&db, s, fn_path);
            let got_c = resolve_lib_func_path(&db, c, fn_path);
            assert!(got_s.is_some(), "{label}: missing {fn_path}");
            assert_eq!(got_s, got_c, "{label}: shadowed mismatch for {fn_path}");
        }

        for trait_path in ["core::ops::Drop", "std::evm::Contract"] {
            let got_s = resolve_lib_trait_path(&db, s, trait_path);
            let got_c = resolve_lib_trait_path(&db, c, trait_path);
            assert!(got_s.is_some(), "{label}: missing {trait_path}");
            assert_eq!(got_s, got_c, "{label}: shadowed mismatch for {trait_path}");
        }

        assert!(
            check_core_requirements(&db, s).is_empty(),
            "{label}: {:?}",
            check_core_requirements(&db, s)
        );
    }
}

#[test]
fn contract_virtual_impl_and_recv_ignore_local_std_shadowing() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();
    let app = root.join("app");
    write(
        &app.join("fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    let app_url = Url::from_directory_path(&app).unwrap();
    let fake_std = r#"
mod std {
    pub mod evm {
        pub trait Contract {}
    }
    pub mod abi {
        pub struct Sol {}
    }
}
"#;
    for (label, shadow) in [("empty", "mod std {}\n"), ("imitation", fake_std)] {
        write(
            &app.join("src/defs.fe"),
            r#"
pub use std::evm::Contract as RealContract
pub msg Requests {
    #[selector = 1]
    Ping { amount: u256 },
}
"#,
        );
        let valid_src = format!(
            r#"
use defs::{{RealContract, Requests}}
{shadow}
pub contract Vault {{
    init(initial: u256) {{ let _ = initial }}
    recv Requests {{
        Ping {{ amount }} {{ let _ = amount }}
    }}
}}
fn require_contract<C: RealContract>() {{}}
pub fn check() {{
    require_contract<Vault>()
}}
"#
        );
        write(&app.join("src/lib.fe"), &valid_src);
        let mut db = new_db();
        assert!(!init_ingot(&mut db, &app_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, app_url.clone())
            .unwrap();
        let mir_diags = trust_diagnostics(&db, ingot);
        assert!(
            mir_diags.is_empty(),
            "{label} valid contract MIR diagnostics:\n{mir_diags}"
        );

        write(
            &app.join("src/defs.fe"),
            r#"
pub struct Opaque {}
pub msg BadRequests {
    #[selector = 1]
    Send { payload: Opaque },
}
"#,
        );
        let msg_only_src = format!(
            r#"
use defs::BadRequests
{shadow}
pub fn touch() {{}}
"#
        );
        write(&app.join("src/lib.fe"), &msg_only_src);
        let mut msg_only_db = new_db();
        assert!(!init_ingot(&mut msg_only_db, &app_url));
        let msg_only_ingot = msg_only_db
            .workspace()
            .containing_ingot(&msg_only_db, app_url.clone())
            .unwrap();
        let msg_only_diags = msg_only_db
            .run_on_ingot(msg_only_ingot)
            .format_diags(&msg_only_db);

        let invalid_src = format!(
            r#"
use defs::BadRequests
{shadow}
pub contract Vault {{
    recv BadRequests {{
        Send {{ payload }} {{ let _ = payload }}
    }}
}}
"#
        );
        write(&app.join("src/lib.fe"), &invalid_src);
        let mut db = new_db();
        assert!(!init_ingot(&mut db, &app_url));
        let ingot = db
            .workspace()
            .containing_ingot(&db, app_url.clone())
            .unwrap();
        let diags = db.run_on_ingot(ingot).format_diags(&db);
        assert!(
            diags.matches("error[").count() > msg_only_diags.matches("error[").count(),
            "{label} expected an additional receiver error beyond msg validation:\nmsg_only:\n{msg_only_diags}\nwith_recv:\n{diags}"
        );
        assert!(
            diags.contains("src/lib.fe:") && diags.contains("Decode") && diags.contains("Send"),
            "{label} expected receiver Decode diagnostic anchored at Send in src/lib.fe:\n{diags}"
        );
    }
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
