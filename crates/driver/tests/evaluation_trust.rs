//! The unsafe trust of the roots that reach a package, judged for one request.
//!
//! A denial belongs to a root: when two applications lack the permission for
//! the package whose unsafe code a request used, both are named, whatever the
//! order of the roots, and an application that has the permission is not.

use std::{fs, path::Path};

use common::{
    InputDb,
    diagnostics::{DiagnosticPass, GlobalErrorCode},
    stdlib::{HasBuiltinCore, HasBuiltinStd},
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

    let mut db = DriverDataBase::default();
    db.initialize_builtin_core();
    db.initialize_builtin_std();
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
        let mut db = DriverDataBase::default();
        db.initialize_builtin_core();
        db.initialize_builtin_std();
        let url = |name: &str| Url::from_directory_path(root.join(name)).unwrap();
        for &(name, _) in roots {
            assert!(!init_ingot(&mut db, &url(name)), "{name}: diagnostics");
        }
        (temp, db)
    };

    // Case A & B: a root whose reachable dependencies are all allowed suppresses
    // the work limit even when untrusted siblings exist in the same database,
    // while untrusted roots report 16-0019 in root order with the limit reason.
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
fn inferred_roots_exclude_workspace_container_after_init_workspace() {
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
    let leaf_url = Url::from_directory_path(root.join("l")).unwrap();

    // Workspace where the sole member grants `allow_unsafe = true` must not
    // synthesize a denial from the workspace manifest node itself.
    let ws_granted = root.join("ws_granted");
    write(
        &ws_granted.join("fe.toml"),
        "[workspace]\nname = \"ws_granted\"\nversion = \"0.1.0\"\nmembers = [\"ingots/app\"]\n",
    );
    write(
        &ws_granted.join("ingots/app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = { path = \"../../../l\", allow_unsafe = true }\n",
    );
    write(&ws_granted.join("ingots/app/src/lib.fe"), "pub fn f() {}\n");

    let ws_granted_url = Url::from_directory_path(&ws_granted).unwrap();
    let mut granted_db = DriverDataBase::default();
    granted_db.initialize_builtin_core();
    granted_db.initialize_builtin_std();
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

    let leaf = granted_db
        .workspace()
        .containing_ingot(&granted_db, leaf_url.clone())
        .expect("leaf ingot");
    let named = leaf
        .all_modules(&granted_db)
        .iter()
        .flat_map(|top_mod| top_mod.all_items(&granted_db).iter().copied())
        .find_map(|item| match item {
            ItemKind::Const(const_) => Some(const_),
            _ => None,
        })
        .expect("the leaf declares a constant");
    let evaluated = eval_body_owner_const(
        &granted_db,
        BodyOwner::Const(named),
        GenericSubst::none(&granted_db),
    );
    assert!(!evaluated.evidence.is_empty());
    let trust = EvaluationTrust::new(&granted_db, leaf.all_modules(&granted_db)[0]);
    let mut seen = FxHashSet::default();
    let mut incomplete = FxHashSet::default();
    let judgment = trust.judge_evidence(
        &granted_db,
        evaluated.evidence,
        SemanticDiagnosticSpan::Item(ItemKind::Const(named)),
        &mut seen,
        &mut incomplete,
    );
    assert!(judgment.denied.is_empty());
    assert!(judgment.incomplete.is_empty());

    // Mixed workspace where one member grants and one denies must report only
    // the denying member, never the workspace container or granting member.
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
        "pub fn g() {}\n",
    );
    write(
        &ws_mixed.join("ingots/denied/fe.toml"),
        "[ingot]\nname = \"denied\"\nversion = \"0.1.0\"\n\n[dependencies]\nl = { path = \"../../../l\" }\n",
    );
    write(
        &ws_mixed.join("ingots/denied/src/lib.fe"),
        "pub fn d() {}\n",
    );

    let ws_mixed_url = Url::from_directory_path(&ws_mixed).unwrap();
    let mut mixed_db = DriverDataBase::default();
    mixed_db.initialize_builtin_core();
    mixed_db.initialize_builtin_std();
    assert!(!init_workspace(&mut mixed_db, &ws_mixed_url));

    let leaf = mixed_db
        .workspace()
        .containing_ingot(&mixed_db, leaf_url)
        .expect("leaf ingot");
    let named = leaf
        .all_modules(&mixed_db)
        .iter()
        .flat_map(|top_mod| top_mod.all_items(&mixed_db).iter().copied())
        .find_map(|item| match item {
            ItemKind::Const(const_) => Some(const_),
            _ => None,
        })
        .expect("the leaf declares a constant");
    let evaluated = eval_body_owner_const(
        &mixed_db,
        BodyOwner::Const(named),
        GenericSubst::none(&mixed_db),
    );
    assert!(!evaluated.evidence.is_empty());
    let trust = EvaluationTrust::new(&mixed_db, leaf.all_modules(&mixed_db)[0]);
    let mut seen = FxHashSet::default();
    let mut incomplete = FxHashSet::default();
    let judgment = trust.judge_evidence(
        &mixed_db,
        evaluated.evidence,
        SemanticDiagnosticSpan::Item(ItemKind::Const(named)),
        &mut seen,
        &mut incomplete,
    );
    assert!(judgment.incomplete.is_empty());
    let denied_names: Vec<_> = judgment
        .denied
        .iter()
        .map(|used| ingot_name(&mixed_db, used.root))
        .collect();
    assert_eq!(denied_names, vec!["denied"]);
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
        "pub unsafe const fn raw() -> usize { 7 }\n\
         pub const fn through() -> usize { unsafe { raw() } }\n\
         pub const NAMED: usize = through()\n",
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
    write(&ws.join("ingots/std/src/lib.fe"), "pub fn s() {}\n");
    write(
        &ws.join("ingots/app_implicit/fe.toml"),
        "[ingot]\nname = \"app_implicit\"\nversion = \"0.1.0\"\n",
    );
    write(
        &ws.join("ingots/app_implicit/src/lib.fe"),
        "pub fn implicit() {}\n",
    );
    write(
        &ws.join("ingots/app_override/fe.toml"),
        "[ingot]\nname = \"app_override\"\nversion = \"0.1.0\"\n\n[dependencies]\nstd = { path = \"../../../custom_std\" }\n",
    );
    write(
        &ws.join("ingots/app_override/src/lib.fe"),
        "pub fn overridden() {}\n",
    );

    let ws_url = Url::from_directory_path(&ws).unwrap();
    let leaf_url = Url::from_directory_path(root.join("l")).unwrap();
    let mut db = DriverDataBase::default();
    db.initialize_builtin_core();
    db.initialize_builtin_std();
    assert!(!init_workspace(&mut db, &ws_url));

    let leaf = db
        .workspace()
        .containing_ingot(&db, leaf_url)
        .expect("leaf ingot");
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
    assert!(!evaluated.evidence.is_empty());

    let trust = EvaluationTrust::new(&db, leaf.all_modules(&db)[0]);
    let mut seen = FxHashSet::default();
    let mut incomplete = FxHashSet::default();
    let judgment = trust.judge_evidence(
        &db,
        evaluated.evidence,
        SemanticDiagnosticSpan::Item(ItemKind::Const(named)),
        &mut seen,
        &mut incomplete,
    );
    assert!(judgment.incomplete.is_empty());
    let denied_names: Vec<_> = judgment
        .denied
        .iter()
        .map(|used| ingot_name(&db, used.root))
        .collect();
    assert_eq!(denied_names, vec!["app_implicit", "std"]);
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
        "pub unsafe const fn raw() -> usize { 7 }\n\
         pub const fn through() -> usize { unsafe { raw() } }\n\
         pub const NAMED: usize = through()\n",
    );
    write(
        &root.join("mid/fe.toml"),
        "[ingot]\nname = \"manifest_mid\"\nversion = \"0.1.0\"\n\n[dependencies]\naliased_u = { path = \"../u\", allow_unsafe = true }\n",
    );
    write(&root.join("mid/src/lib.fe"), "pub fn m() {}\n");

    let ws = root.join("ws");
    write(
        &ws.join("fe.toml"),
        "[workspace]\nname = \"ws\"\nversion = \"0.1.0\"\nmembers = [\"ingots/std\", \"ingots/app\"]\n",
    );
    write(
        &ws.join("ingots/std/fe.toml"),
        "[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n\n[dependencies]\naliased_mid = { path = \"../../../mid\" }\n",
    );
    write(&ws.join("ingots/std/src/lib.fe"), "pub fn s() {}\n");
    write(
        &ws.join("ingots/app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    write(&ws.join("ingots/app/src/lib.fe"), "pub fn entry() {}\n");

    let ws_url = Url::from_directory_path(&ws).unwrap();
    let app_url = Url::from_directory_path(ws.join("ingots/app")).unwrap();
    let leaf_url = Url::from_directory_path(root.join("u")).unwrap();
    let mut db = DriverDataBase::default();
    db.initialize_builtin_core();
    db.initialize_builtin_std();
    assert!(!init_workspace(&mut db, &ws_url));

    let app_ingot = db
        .workspace()
        .containing_ingot(&db, app_url)
        .expect("app ingot");
    let leaf = db
        .workspace()
        .containing_ingot(&db, leaf_url)
        .expect("leaf ingot");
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
    assert!(!evaluated.evidence.is_empty());

    let trust = EvaluationTrust::for_roots(&db, leaf.all_modules(&db)[0], &[app_ingot]);
    let mut seen = FxHashSet::default();
    let mut incomplete = FxHashSet::default();
    let judgment = trust.judge_evidence(
        &db,
        evaluated.evidence,
        SemanticDiagnosticSpan::Item(ItemKind::Const(named)),
        &mut seen,
        &mut incomplete,
    );
    assert!(judgment.incomplete.is_empty());
    let diagnostics = judgment.into_diagnostics();
    assert_eq!(diagnostics.len(), 1);
    let complete = diagnostics[0].to_complete(&db);
    assert!(
        complete.message.contains("aliased_u") && !complete.message.contains("manifest_u"),
        "expected dependency alias in diagnostic message, got: {}",
        complete.message
    );
    assert!(
        complete
            .notes
            .iter()
            .any(|note| note.contains("`aliased_mid` allows `aliased_u`")),
        "expected granting voucher alias in diagnostic notes, got: {:?}",
        complete.notes
    );
}
