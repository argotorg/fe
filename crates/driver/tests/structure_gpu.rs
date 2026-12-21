//! Verifies that `ingots/structure` and its pure-`u32` GPU consumer
//! (`ingots/structure/tests/gpu_check`) check cleanly under `Target::Gpu`
//! without requiring `std::root::U64`.

use std::path::PathBuf;

use common::InputDb;
use common::compilation::Target;
use fe_driver::DriverDataBase;
use salsa::Setter;
use url::Url;

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .to_path_buf()
}

fn check_ingot_on_gpu(rel_path: &str) {
    let ingot_dir = repo_root().join(rel_path).canonicalize().unwrap();
    let ingot_url = Url::from_directory_path(&ingot_dir).unwrap();

    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Gpu);
    let init_failed = fe_driver::init_ingot(&mut db, &ingot_url);
    assert!(!init_failed, "init_ingot failed for {rel_path}");

    let ingot = db
        .workspace()
        .containing_ingot(&db, ingot_url)
        .expect("ingot should be loaded");
    let diags = db.run_on_ingot(ingot);
    assert!(
        diags.is_empty(),
        "expected `{rel_path}` to check cleanly on Target::Gpu, got:\n{}",
        diags.format_diags(&db)
    );
}

#[test]
fn structure_checks_cleanly_under_target_gpu() {
    check_ingot_on_gpu("ingots/structure");
}

#[test]
fn structure_gpu_consumer_checks_cleanly_under_target_gpu() {
    check_ingot_on_gpu("ingots/structure/tests/gpu_check");
}
