// Integration entry point for the pinned exporter. The Fe driver resolves the
// actual test ingot, including the libraries and every reachable test helper.
use common::{
    InputDb,
    stdlib::{HasBuiltinCore, HasBuiltinStd},
};
use driver::{DriverDataBase, init_ingot};
use hir::{
    hir_def::{Func, HirIngot, ItemKind},
    span::LazySpan,
};
use std::{env, fs, path::PathBuf};
use url::Url;

fn main() {
    let path = PathBuf::from(env::var_os("FE_LEAN_SUITE").unwrap())
        .canonicalize()
        .unwrap();
    let out = PathBuf::from(env::var_os("FE_LEAN_OUT").unwrap());
    let db = &mut DriverDataBase::default();
    let libraries = env::var("FE_LEAN_INGOTS").unwrap();
    common::stdlib::load_library_from_path(db, libraries.as_str().into()).unwrap();
    let libs = PathBuf::from(&libraries);
    let library = path == libs.join("core") || path == libs.join("std");
    let ingot = if path == libs.join("core") {
        db.builtin_core()
    } else if path == libs.join("std") {
        db.builtin_std()
    } else {
        let url = Url::from_directory_path(path).unwrap();
        assert!(!init_ingot(db, &url), "failed to resolve the test ingot");
        db.workspace().containing_ingot(db, url).unwrap()
    };
    let filter = env::var("FE_LEAN_TEST").ok();
    let mode = |f: Func<'_>, key| {
        ItemKind::from(f)
            .attrs(db)
            .and_then(|attrs| attrs.get_attr(db, "test"))
            .is_some_and(|a| a.has_arg(db, key))
    };
    let marked = |f| mode(f, "lean") || mode(f, "sym");
    let has_marked = ingot.all_funcs(db).iter().any(|&f| marked(f));
    let mut tests: Vec<_> = ingot
        .all_funcs(db)
        .iter()
        .copied()
        .filter(|&f| f.is_test(db) && (!has_marked || marked(f)))
        .filter(|f| {
            filter.as_ref().is_none_or(|name| {
                f.name(db).to_opt().is_some_and(|id| id.data(db) == name)
                    || f.scope().pretty_path(db).as_ref() == Some(name)
            })
        })
        .collect();
    if env::var_os("FE_LEAN_LIST").is_some() {
        tests.sort_by_key(|f| f.scope().pretty_path(db));
        let mut entries = Vec::new();
        for test in tests.into_iter().filter(|&f| mode(f, "lean")) {
            let span = test.span().resolve(db).expect("test source");
            let file = span.file.path(db).as_ref().expect("test module path");
            entries.push(serde_json::json!({
                "qualified": test.scope().pretty_path(db).unwrap(),
                "name": test.name(db).unwrap().data(db),
                "file": file.as_str(),
            }));
        }
        fs::write(
            out.join("properties.json"),
            serde_json::to_vec(&entries).unwrap(),
        )
        .unwrap();
        return;
    }
    if tests.is_empty() || (filter.is_some() && tests.len() != 1) {
        eprintln!(
            "expected a unique matching Fe test for {filter:?}, found {}",
            tests.len()
        );
        std::process::exit(1);
    }
    if !library {
        let diagnostics = db.run_on_ingot(ingot);
        if diagnostics.has_errors(db) {
            eprintln!("{}", diagnostics.format_diags(db));
            std::process::exit(1);
        }
    }
    let (mut model, entries, modules) =
        fe_lean_export::export_tests(db, &tests).unwrap_or_else(|err| {
            eprintln!("UNSUPPORTED: {}", err.0);
            std::process::exit(1);
        });
    // The current Fe checks the entire source library before export. Also check
    // the older exporter's view of every module whose functions it translated.
    if library {
        for module in modules {
            let diagnostics = db.run_on_top_mod(module);
            if diagnostics.has_errors(db) {
                eprintln!(
                    "UNSUPPORTED by the pinned exporter:\n{}",
                    diagnostics.format_diags(db)
                );
                std::process::exit(1);
            }
        }
    }
    let validity = match env::var("FE_LEAN_INITIAL_MEMORY").as_deref() {
        Ok("empty") => "ValidFreshMemory",
        Ok("any") | Err(env::VarError::NotPresent) => "Valid",
        other => panic!("unsupported initial memory setting: {other:?}"),
    };
    let mut obligations = vec![];
    for (name, root) in entries {
        assert!(
            name.bytes().all(|c| c.is_ascii_alphanumeric() || c == b'_'),
            "unsupported test name {name}"
        );
        assert!(!obligations.contains(&name), "duplicate test name {name}");
        let goal = format!("Goal_{name}");
        model.push_str(&format!(
            "\nnamespace FeTests\ndef {goal} : Prop := FeTest.{validity} {root}\nend FeTests\n"
        ));
        obligations.push(name);
    }
    fs::write(out.join("TestModel.lean"), model).unwrap();
    fs::write(
        out.join("tests.json"),
        serde_json::to_string(&obligations).unwrap(),
    )
    .unwrap();
}
