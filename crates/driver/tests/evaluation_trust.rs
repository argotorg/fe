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
use fe_driver::{DriverDataBase, init_ingot};
use hir::{
    analysis::semantic::{
        EvaluationTrust, GenericSubst, SemanticDiagnosticSpan, eval_body_owner_const,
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

    // Case A: a root that allows the whole dependency graph suppresses the limit.
    {
        let (temp, db) = setup(&[("a", true)]);
        let (leaf, named, evaluated) = eval_incomplete(&db, temp.path());
        let a = db
            .workspace()
            .containing_ingot(
                &db,
                Url::from_directory_path(temp.path().join("a")).unwrap(),
            )
            .unwrap();
        let trust = EvaluationTrust::for_roots(&db, leaf.all_modules(&db)[0], &[a]);
        let mut seen = FxHashSet::default();
        let mut incomplete = FxHashSet::default();
        let judgment = trust.judge_evidence(
            &db,
            evaluated.evidence,
            SemanticDiagnosticSpan::Item(ItemKind::Const(named)),
            &mut seen,
            &mut incomplete,
        );
        assert!(
            judgment.is_empty(),
            "root covering the dependency graph should not report incomplete check"
        );
    }

    // Case B: roots without dependency trust report 16-0019 in order, once per request.
    {
        let (temp, db) = setup(&[("b", false), ("c", false)]);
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
        for order in [["b", "c"], ["c", "b"]] {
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
            let names: Vec<_> = judgment
                .incomplete
                .iter()
                .map(|limit| ingot_name(&db, limit.root))
                .collect();
            assert_eq!(names, order);
            let diagnostics = judgment.into_diagnostics();
            assert_eq!(diagnostics.len(), 2);
            for diag in diagnostics {
                assert_eq!(
                    diag.to_complete(&db).error_code,
                    GlobalErrorCode::new(DiagnosticPass::SemanticAccess, 19)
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
}
