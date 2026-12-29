//! Web IDL edits affect both the generated methods and their callers.

use common::{InputDb, compilation::Target, ingot::IngotBaseUrl};
use fe_driver::DriverDataBase;
use std::{fs, path::Path, sync::Arc};
use url::Url;

fn load(ingot: &str) -> (DriverDataBase, Url) {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../ingots")
        .join(ingot)
        .canonicalize()
        .unwrap();
    let root = Url::from_directory_path(path).unwrap();
    let mut db = DriverDataBase::default();
    // These clients refer to imports generated only for the WebAssembly host.
    fe_driver::project_target::set_target(&mut db, Target::Wasm);
    assert!(!fe_driver::init_ingot(&mut db, &root));
    (db, root)
}

fn check(db: &DriverDataBase, root: &Url, expected: Option<&str>) {
    // An edit can invalidate both the Fe method in lib.fe and the import in wasm.fe.
    let diags = db.run_on_ingot(root.ingot(db).unwrap());
    if let Some(message) = expected {
        let output = diags.format_diags(db);
        assert!(
            diags.has_errors(db) && output.contains(message),
            "expected {message}:\n{output}"
        );
    } else {
        assert!(!diags.has_errors(db), "{}", diags.format_diags(db));
    }
}

#[test]
fn queue_bindings_follow_interface_edits_and_recover() {
    let (mut db, root) = load("webgpu_queue");
    let asset = root.join("idl/webgpu.webidl").unwrap();
    let source = fs::read_to_string(asset.to_file_path().unwrap()).unwrap();
    check(&db, &root, None);

    // A valid replacement of the same length leaves the caller using the old name.
    let changed = source.replace("submit(", "commit(");
    assert_ne!(source, changed);
    for (text, expected) in [
        (changed.as_str(), "webidl__gpu_queue__submit"),
        (
            "interface GPUDevice {\n  attribute unsigned long count;\n};\n",
            "webidl error at line 2, col 3: writable attributes are not supported",
        ),
        (
            "interface GPUDevice {};\npartial interface Missing {\n  undefined ping();\n};\n",
            "webidl error at line 2, col 19: dangling `partial interface`",
        ),
        (
            "interface GPUDevice {\n  undefined setRate(double hz);\n};\n",
            "webidl error at line 2, col 21: unsupported Web IDL type",
        ),
        (
            "interface GPUDevice {\n  undefined ping();\n};\ninterface mixin Extra {\n  undefined ping();\n};\nGPUDevice includes Extra;\n",
            "webidl error at line 5, col 13: duplicate member name",
        ),
        (
            "interface A_ {};\ninterface A {\n  undefined _release();\n};\n",
            "canonical Wasm import collision with synthetic `release`",
        ),
        (
            "interface A__B {};\ninterface A {\n  undefined b__release();\n};\n",
            "canonical Wasm import collision with synthetic `release`",
        ),
    ] {
        db.workspace()
            .update_asset(&mut db, asset.clone(), Arc::from(text.as_bytes()));
        check(&db, &root, Some(expected));
    }
    db.workspace()
        .update_asset(&mut db, asset, Arc::from(source.as_bytes()));
    check(&db, &root, None);
}

#[test]
fn a_client_cannot_create_a_queue_from_a_slot() {
    let (mut db, root) = load("webidl/tests/clients");
    let url = root.join("src/lib.fe").unwrap();
    let source = fs::read_to_string(url.to_file_path().unwrap()).unwrap();
    check(&db, &root, None);
    let call = "pub fn new_queue() -> GPUQueue { GPUQueue::from_raw(99) }";
    db.workspace()
        .update(&mut db, url.clone(), format!("{source}\n{call}\n"));
    check(&db, &root, Some("from_raw"));
    db.workspace().update(&mut db, url, source);
    check(&db, &root, None);
}
