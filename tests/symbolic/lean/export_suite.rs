// Integration entry point for the pinned exporter. The Fe driver resolves the
// actual test ingot, including the libraries and every reachable test helper.
use common::InputDb;
use driver::{DriverDataBase, init_ingot};
use hir::hir_def::HirIngot;
use std::{env, fs, path::PathBuf};
use url::Url;

#[test]
fn export_lean_tests() {
    let path = PathBuf::from(env::var_os("FE_LEAN_SUITE").unwrap())
        .canonicalize()
        .unwrap();
    let out = PathBuf::from(env::var_os("FE_LEAN_OUT").unwrap());
    let db = &mut DriverDataBase::default();
    let libraries = env::var("FE_LEAN_INGOTS").unwrap();
    common::stdlib::load_library_from_path(db, libraries.as_str().into()).unwrap();
    let url = Url::from_directory_path(path).unwrap();
    assert!(!init_ingot(db, &url), "failed to resolve the test ingot");
    let ingot = db.workspace().containing_ingot(db, url).unwrap();
    let diagnostics = db.run_on_ingot(ingot);
    assert!(
        !diagnostics.has_errors(db),
        "{}",
        diagnostics.format_diags(db)
    );
    let tests: Vec<_> = ingot
        .all_funcs(db)
        .iter()
        .copied()
        .filter(|f| f.is_test(db))
        .collect();
    let (mut model, entries) = fe_lean_export::export_tests(db, &tests).unwrap();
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
