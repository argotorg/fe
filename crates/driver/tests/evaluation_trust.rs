//! The unsafe trust of the roots that reach a package, judged for one request.
//!
//! A denial belongs to a root: when two applications lack the permission for
//! the package whose unsafe code a request used, both are named, whatever the
//! order of the roots, and an application that has the permission is not.

use std::{fs, path::Path};

use common::{
    InputDb,
    stdlib::{HasBuiltinCore, HasBuiltinStd},
};
use fe_driver::{DriverDataBase, init_ingot};
use hir::{
    analysis::semantic::{
        EvaluationTrust, GenericSubst, SemanticDiagnosticSpan, UntrustedUnsafeUse,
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

/// Package names, in order, of the roots a judgement denied.
fn denied_roots(db: &DriverDataBase, denied: &[UntrustedUnsafeUse<'_>]) -> Vec<String> {
    denied
        .iter()
        .map(|used| {
            used.root
                .base(db)
                .path_segments()
                .and_then(|mut segments| segments.rfind(|segment| !segment.is_empty()))
                .unwrap()
                .to_string()
        })
        .collect()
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
        let denied = trust.judge_evidence(&db, evaluated.evidence, requesting.clone(), &mut seen);
        let names = denied_roots(&db, &denied);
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
                .judge_evidence(&db, evaluated.evidence, requesting.clone(), &mut seen)
                .is_empty(),
            "a request already reported is not reported again"
        );
    }
}
