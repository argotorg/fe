//! Package-origin and workspace-graph trust tests for root scoping,
//! implicit workspace builtin edges, alias-based diagnostics, and
//! warm-vs-cold database initialization-order independence.

use std::{fs, path::Path};

use common::{
    InputDb,
    diagnostics::{DiagnosticPass, GlobalErrorCode},
    stdlib::{BuiltinLibrary, HasBuiltinCore, HasBuiltinStd, is_authorized_builtin_library},
};
use fe_driver::{DriverDataBase, init_ingot, init_workspace};
use hir::{
    analysis::semantic::{
        EvaluationTrust, GenericSubst, IncompleteCharge, SemanticDiagnosticSpan,
        eval_body_owner_const,
    },
    analysis::ty::ty_check::BodyOwner,
    hir_def::{HirIngot, ItemKind},
};
use rustc_hash::FxHashSet;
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

/// Package name of a trust root ingot.
fn ingot_name(db: &DriverDataBase, ingot: common::ingot::Ingot<'_>) -> String {
    ingot
        .base(db)
        .path_segments()
        .and_then(|mut segments| segments.rfind(|segment| !segment.is_empty()))
        .unwrap()
        .to_string()
}

#[test]
fn denials_are_per_root_and_do_not_depend_on_the_order_of_the_roots() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();
    write(
        &root.join("l/fe.toml"),
        "[ingot]\nname = \"l\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("l/src/lib.fe"),
        "pub unsafe const fn raw() -> usize { 7 }\n\
         pub const fn through() -> usize { unsafe { raw() } }\n\
         pub const NAMED: usize = through()\n",
    );
    // `a` has the permission for `l`; `b` and `c` do not.
    for (name, allow) in [("a", true), ("b", false), ("c", false)] {
        let allow = if allow { ", allow_unsafe = true" } else { "" };
        write(
            &root.join(name).join("fe.toml"),
            &format!(
                "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = {{ path = \"../l\"{allow} }}\n"
            ),
        );
        write(&root.join(name).join("src/lib.fe"), "pub fn f() {}\n");
    }

    let mut db = new_db();
    let url = |name: &str| Url::from_directory_path(root.join(name)).unwrap();
    for name in ["a", "b", "c"] {
        assert!(!init_ingot(&mut db, &url(name)), "{name}: diagnostics");
    }
    let ingot = |name: &str| {
        db.workspace()
            .containing_ingot(&db, url(name))
            .unwrap_or_else(|| panic!("no ingot {name}"))
    };

    // The unsafe code that evaluating `l::NAMED` uses.
    let leaf = ingot("l");
    let named = leaf
        .all_modules(&db)
        .iter()
        .flat_map(|top_mod| top_mod.all_items(&db).iter().copied())
        .find_map(|item| match item {
            ItemKind::Const(const_) => Some(const_),
            _ => None,
        })
        .expect("the leaf declares a constant");
    let evaluated = eval_body_owner_const(&db, BodyOwner::Const(named), GenericSubst::none(&db));
    assert!(
        !evaluated.evidence.is_empty(),
        "evaluation used unsafe code"
    );
    let requesting = SemanticDiagnosticSpan::Item(ItemKind::Const(named));
    let top_mod = leaf.all_modules(&db)[0];

    for order in [["a", "b", "c"], ["c", "b", "a"], ["b", "a", "c"]] {
        let roots: Vec<_> = order.iter().map(|name| ingot(name)).collect();
        let trust = EvaluationTrust::for_roots(&db, top_mod, &roots);
        let mut seen = FxHashSet::default();
        let mut incomplete = FxHashSet::default();
        let judgment = trust.judge_evidence(
            &db,
            evaluated.evidence,
            requesting.clone(),
            &mut seen,
            &mut incomplete,
        );
        assert!(judgment.incomplete.is_empty());
        let names: Vec<_> = judgment
            .denied
            .iter()
            .map(|used| ingot_name(&db, used.root))
            .collect();
        let expected: Vec<_> = order.iter().filter(|name| **name != "a").collect();
        assert_eq!(
            names,
            expected
                .iter()
                .map(|name| name.to_string())
                .collect::<Vec<_>>(),
            "denials for the roots {order:?}"
        );
        // The same request, judged again, is reported by nobody.
        assert!(
            trust
                .judge_evidence(
                    &db,
                    evaluated.evidence,
                    requesting.clone(),
                    &mut seen,
                    &mut incomplete,
                )
                .is_empty(),
            "a request already reported is not reported again"
        );
    }
}

fn eval_incomplete<'db>(
    db: &'db DriverDataBase,
    root: &Path,
) -> (
    common::ingot::Ingot<'db>,
    hir::hir_def::Const<'db>,
    hir::analysis::semantic::Evaluated<'db, hir::analysis::semantic::SemConstId<'db>>,
) {
    let leaf = db
        .workspace()
        .containing_ingot(db, Url::from_directory_path(root.join("l")).unwrap())
        .unwrap();
    let named = leaf
        .all_modules(db)
        .iter()
        .flat_map(|top_mod| top_mod.all_items(db).iter().copied())
        .find_map(|item| match item {
            ItemKind::Const(const_) => Some(const_),
            _ => None,
        })
        .expect("the leaf declares INCOMPLETE");
    let evaluated = eval_body_owner_const(db, BodyOwner::Const(named), GenericSubst::none(db));
    assert!(
        matches!(
            evaluated.outcome,
            hir::analysis::semantic::EvalOutcome::Ready(_)
        ),
        "INCOMPLETE should finish evaluating: {:?}",
        evaluated.outcome
    );
    assert!(
        evaluated.evidence.incomplete_charge(db),
        "computed recursive PtrNode should mark incomplete_charge"
    );
    assert!(
        evaluated.evidence.entries(db).is_empty(),
        "incomplete test expects no concrete unsafe entries"
    );
    (leaf, named, evaluated)
}

#[test]
fn incomplete_charge_is_reported_per_untrusted_root() {
    let setup = |roots: &[(&str, bool)]| {
        let temp = TempDir::new().unwrap();
        let root = temp.path();
        write(
            &root.join("l/fe.toml"),
            "[ingot]\nname = \"l\"\nversion = \"0.1.0\"\n",
        );
        write(
            &root.join("l/src/lib.fe"),
            "pub unsafe const fn raw() -> usize { 7 }\n\
             pub struct PtrNode<const N: usize> { pub next: *PtrNode<{ N + 1 }> }\n\
             pub const fn touch<T>() -> usize { 1 }\n\
             pub const INCOMPLETE: usize = touch<PtrNode<0>>()\n",
        );
        for &(name, allow) in roots {
            let allow = if allow { ", allow_unsafe = true" } else { "" };
            write(
                &root.join(name).join("fe.toml"),
                &format!(
                    "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = {{ path = \"../l\"{allow} }}\n"
                ),
            );
            write(&root.join(name).join("src/lib.fe"), "pub fn f() {}\n");
        }
        let mut db = new_db();
        let url = |name: &str| Url::from_directory_path(root.join(name)).unwrap();
        for &(name, _) in roots {
            assert!(!init_ingot(&mut db, &url(name)), "{name}: diagnostics");
        }
        (temp, db)
    };

    // A root whose reachable dependencies are all allowed suppresses the work
    // limit even when untrusted siblings exist in the same database, while
    // untrusted roots report 16-0019 in root order with the limit reason.
    let (temp, db) = setup(&[("a", true), ("b", false), ("c", false)]);
    let (leaf, named, evaluated) = eval_incomplete(&db, temp.path());
    let ingot = |name: &str| {
        db.workspace()
            .containing_ingot(
                &db,
                Url::from_directory_path(temp.path().join(name)).unwrap(),
            )
            .unwrap()
    };
    let requesting = SemanticDiagnosticSpan::Item(ItemKind::Const(named));
    let top_mod = leaf.all_modules(&db)[0];
    for order in [["a", "b", "c"], ["c", "b", "a"], ["b", "a", "c"]] {
        let roots: Vec<_> = order.iter().map(|name| ingot(name)).collect();
        let trust = EvaluationTrust::for_roots(&db, top_mod, &roots);
        let mut seen = FxHashSet::default();
        let mut incomplete = FxHashSet::default();
        let judgment = trust.judge_evidence(
            &db,
            evaluated.evidence,
            requesting.clone(),
            &mut seen,
            &mut incomplete,
        );
        assert!(judgment.denied.is_empty());
        assert!(!judgment.is_empty());
        let expected: Vec<_> = order
            .iter()
            .filter(|name| **name != "a")
            .map(|name| name.to_string())
            .collect();
        let names: Vec<_> = judgment
            .incomplete
            .iter()
            .map(|limit| {
                assert_eq!(limit.reason, IncompleteCharge::RECURSIVE_TYPE_LIMIT);
                ingot_name(&db, limit.root)
            })
            .collect();
        assert_eq!(names, expected, "incomplete limits for the roots {order:?}");
        let diagnostics = judgment.into_diagnostics();
        assert_eq!(diagnostics.len(), 2);
        for diag in diagnostics {
            let complete = diag.to_complete(&db);
            assert_eq!(
                complete.error_code,
                GlobalErrorCode::new(DiagnosticPass::SemanticAccess, 19)
            );
            assert_eq!(
                complete.message,
                "recursive type permission check exceeded its work limit"
            );
        }
        assert!(
            trust
                .judge_evidence(
                    &db,
                    evaluated.evidence,
                    requesting.clone(),
                    &mut seen,
                    &mut incomplete,
                )
                .is_empty(),
            "a repeated incomplete request is not reported again"
        );
    }
}

#[test]
fn reliance_recursive_adt_cutoff_emits_incomplete_trust_check() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();
    write(
        &root.join("dep/fe.toml"),
        "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("dep/src/lib.fe"),
        "pub unsafe trait Marker {}\n\
         pub struct Tag {}\n\
         unsafe impl Marker for Tag {}\n\
         pub struct PtrNode<const N: usize> { pub next: *PtrNode<{ N + 1 }> }\n",
    );
    write(
        &root.join("denied/fe.toml"),
        "[ingot]\nname = \"denied\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
    );
    write(
        &root.join("denied/src/lib.fe"),
        "fn touch<T>() {}\n\
         pub fn use_recursive() { touch<dep::PtrNode<0>>() }\n",
    );
    write(
        &root.join("allowed/fe.toml"),
        "[ingot]\nname = \"allowed\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\", allow_unsafe = true }\n",
    );
    write(
        &root.join("allowed/src/lib.fe"),
        "fn touch<T>() {}\n\
         pub fn use_recursive() { touch<dep::PtrNode<0>>() }\n",
    );

    let mut db = new_db();
    let denied_url = Url::from_directory_path(root.join("denied")).unwrap();
    let allowed_url = Url::from_directory_path(root.join("allowed")).unwrap();
    assert!(!init_ingot(&mut db, &denied_url));
    assert!(!init_ingot(&mut db, &allowed_url));

    let denied_ingot = db
        .workspace()
        .containing_ingot(&db, denied_url)
        .expect("denied ingot");
    let denied_diags = db.mir_diagnostics_for_ingot(denied_ingot);
    assert!(
        denied_diags.iter().any(|diag| {
            diag.error_code == GlobalErrorCode::new(DiagnosticPass::SemanticAccess, 19)
                && diag.message == "recursive type permission check exceeded its work limit"
        }),
        "expected IncompleteTrustCheck (16-0019) when collect_concrete_adts truncates in instance_impl_reliance, got: {denied_diags:?}"
    );

    let allowed_ingot = db
        .workspace()
        .containing_ingot(&db, allowed_url)
        .expect("allowed ingot");
    let allowed_diags = db.mir_diagnostics_for_ingot(allowed_ingot);
    assert!(
        allowed_diags.is_empty(),
        "root covering all reachable unsafe packages should not report 16-0019, got: {allowed_diags:?}"
    );
}
