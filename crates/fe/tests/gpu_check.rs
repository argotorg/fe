use std::{fs, process::Command};

#[test]
fn check_gpu_without_codegen() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    fs::create_dir(root.join("src")).unwrap();
    fs::write(
        root.join("fe.toml"),
        "[ingot]\nname = \"device\"\nversion = \"0.1.0\"\ntarget = \"gpu\"\n",
    )
    .unwrap();
    fs::write(root.join("src/lib.fe"), "pub fn bare(_ value: u64) {}").unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_fe"))
        .current_dir(root)
        .arg("check")
        .output()
        .unwrap();
    let err = String::from_utf8_lossy(&result.stderr);
    assert!(!result.status.success() && err.contains("3-0102"), "{err}");
}
