#[cfg(unix)]
use std::os::unix::fs::symlink;
use std::{fs, process::Command, time::Duration};

use tempfile::tempdir;

fn fe_bin() -> &'static str {
    env!("CARGO_BIN_EXE_fe")
}

fn setup_workspace_project(root: &std::path::Path) -> (std::path::PathBuf, std::path::PathBuf) {
    let data = root.join("data");
    let lookup = root.join("lookup");
    fs::create_dir_all(data.join("src")).unwrap();
    fs::create_dir_all(lookup.join("src")).unwrap();

    fs::write(
        root.join("fe.toml"),
        "[workspace]\nmembers = [\"data\", \"lookup\"]\n",
    )
    .unwrap();
    fs::write(
        data.join("fe.toml"),
        "[ingot]\nname = \"data\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(
        data.join("src/lib.fe"),
        "pub struct Item {\n    pub flag_ok: bool,\n    pub count: u32,\n}\n",
    )
    .unwrap();

    fs::write(
        lookup.join("fe.toml"),
        "[ingot]\nname = \"lookup\"\nversion = \"0.1.0\"\n\n[dependencies]\ndata = { path = \"../data\" }\n",
    )
    .unwrap();
    fs::write(
        lookup.join("src/lib.fe"),
        r#"
use core::meta::ident_len
use core::num::IntDowncast
use core::reflect::{Reflect, field_count, type_name}
use data::Item

fn meta_header() -> (usize, [u8; 4]) uses (Reflect) {
    var b: [u8; 4] = [0xaa; 4]
    b[0] = ident_len(type_name(Item)).downcast_truncate()
    b[1] = field_count(Item).downcast_truncate()
    (2, b)
}

pub const HEADER: (usize, [u8; 4]) uses (Reflect) = meta_header()
pub const PAYLOAD: (usize, [u8; 5]) = (3, [0x01, 0x00, 0xff, 0x99, 0x88])
pub const BAD: (usize, [u8; 2]) = (5, [0, 1])
"#,
    )
    .unwrap();
    (root.to_path_buf(), lookup)
}

#[test]
fn cli_emit_artifact_end_to_end_and_guards() {
    let tmp = tempdir().unwrap();
    let (ws_root, lookup) = setup_workspace_project(tmp.path());
    let out_dir = tmp.path().join("out");

    // `fe check` never publishes artifact files.
    let check_out = Command::new(fe_bin())
        .args(["check", lookup.to_str().unwrap()])
        .output()
        .unwrap();
    assert!(
        check_out.status.success(),
        "fe check failed:\n{}",
        String::from_utf8_lossy(&check_out.stderr)
    );
    assert!(!out_dir.join("header.bin").exists());

    // Repeated emission with zero contracts (and zero external tool launches).
    let build1 = Command::new(fe_bin())
        .args([
            "build",
            lookup.to_str().unwrap(),
            "--emit-artifact",
            "HEADER=header.bin",
            "--emit-artifact",
            "PAYLOAD=payload.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(
        build1.status.success(),
        "fe build --emit-artifact failed:\n{}",
        String::from_utf8_lossy(&build1.stderr)
    );
    let header_path = out_dir.join("header.bin");
    let payload_path = out_dir.join("payload.bin");
    assert_eq!(fs::read(&header_path).unwrap(), vec![4u8, 2u8]);
    assert_eq!(fs::read(&payload_path).unwrap(), vec![0x01u8, 0x00, 0xff]);

    // Second identical run skips rewriting and keeps mtime intact.
    let mtime1 = fs::metadata(&header_path).unwrap().modified().unwrap();
    std::thread::sleep(Duration::from_millis(20));
    let build2 = Command::new(fe_bin())
        .args([
            "build",
            lookup.to_str().unwrap(),
            "--emit-artifact",
            "HEADER=header.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(build2.status.success());
    let mtime2 = fs::metadata(&header_path).unwrap().modified().unwrap();
    assert_eq!(mtime1, mtime2);

    // Workspace root without `-i` fails cleanly when multiple members exist.
    let ws_no_ingot = Command::new(fe_bin())
        .args([
            "build",
            ws_root.to_str().unwrap(),
            "--emit-artifact",
            "PAYLOAD=ws.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(!ws_no_ingot.status.success());
    assert!(String::from_utf8_lossy(&ws_no_ingot.stderr).contains("-i <ingot>"));

    // Workspace root with `-i lookup` succeeds.
    let ws_ok = Command::new(fe_bin())
        .args([
            "build",
            ws_root.to_str().unwrap(),
            "-i",
            "lookup",
            "--emit-artifact",
            "PAYLOAD=ws.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(
        ws_ok.status.success(),
        "workspace -i failed:\n{}",
        String::from_utf8_lossy(&ws_ok.stderr)
    );
    assert_eq!(
        fs::read(out_dir.join("ws.bin")).unwrap(),
        vec![0x01u8, 0x00, 0xff]
    );

    // Standalone `.fe` file works.
    let standalone_file = tmp.path().join("solo.fe");
    fs::write(
        &standalone_file,
        "pub const BIN: (usize, [u8; 3]) = (2, [0x42, 0x43, 0x44])\n",
    )
    .unwrap();
    let solo_ok = Command::new(fe_bin())
        .args([
            "build",
            standalone_file.to_str().unwrap(),
            "--standalone",
            "--emit-artifact",
            "BIN=solo.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(
        solo_ok.status.success(),
        "standalone failed:\n{}",
        String::from_utf8_lossy(&solo_ok.stderr)
    );
    assert_eq!(fs::read(out_dir.join("solo.bin")).unwrap(), b"BC");

    // Reject accidental combinations with backend / contract / emit / report flags.
    for extra in [
        vec!["--backend", "sonatina"],
        vec!["--contract", "Foo"],
        vec!["--emit", "bytecode"],
        vec!["--report"],
    ] {
        let mut args = vec![
            "build",
            lookup.to_str().unwrap(),
            "--emit-artifact",
            "HEADER=header.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ];
        args.extend(extra);
        let res = Command::new(fe_bin()).args(args).output().unwrap();
        assert!(!res.status.success());
        assert!(String::from_utf8_lossy(&res.stderr).contains("--emit-artifact"));
    }

    // Reject traversal and nested output paths.
    for bad in ["PAYLOAD=../evil.bin", "PAYLOAD=sub/payload.bin"] {
        let res = Command::new(fe_bin())
            .args([
                "build",
                lookup.to_str().unwrap(),
                "--emit-artifact",
                bad,
                "--out-dir",
                out_dir.to_str().unwrap(),
            ])
            .output()
            .unwrap();
        assert!(!res.status.success(), "should reject {bad}");
    }

    // Reject symlink target.
    #[cfg(unix)]
    {
        let sym = out_dir.join("sym.bin");
        symlink(&header_path, &sym).unwrap();
        let sym_res = Command::new(fe_bin())
            .args([
                "build",
                lookup.to_str().unwrap(),
                "--emit-artifact",
                "PAYLOAD=sym.bin",
                "--out-dir",
                out_dir.to_str().unwrap(),
            ])
            .output()
            .unwrap();
        assert!(!sym_res.status.success());
        assert!(String::from_utf8_lossy(&sym_res.stderr).contains("symlink"));
    }

    // Reject non-ASCII output filenames so ASCII case-folding covers the entire
    // accepted destination domain.
    let unicode_res = Command::new(fe_bin())
        .args([
            "build",
            lookup.to_str().unwrap(),
            "--emit-artifact",
            "HEADER=État.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(!unicode_res.status.success());
    assert!(String::from_utf8_lossy(&unicode_res.stderr).contains("ASCII"));

    // Reject case-colliding output filenames before writing either file.
    let case_res = Command::new(fe_bin())
        .args([
            "build",
            lookup.to_str().unwrap(),
            "--emit-artifact",
            "HEADER=Model.bin",
            "--emit-artifact",
            "PAYLOAD=model.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(!case_res.status.success());
    assert!(String::from_utf8_lossy(&case_res.stderr).contains("case-colliding"));
    assert!(!out_dir.join("Model.bin").exists());
    assert!(!out_dir.join("model.bin").exists());

    // Preflight rejects source file collision on the second output before
    // writing the first output.
    let src_dir = lookup.join("src");
    let col_res = Command::new(fe_bin())
        .args([
            "build",
            lookup.to_str().unwrap(),
            "--emit-artifact",
            "PAYLOAD=should_not_exist.bin",
            "--emit-artifact",
            "HEADER=lib.fe",
            "--out-dir",
            src_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(!col_res.status.success());
    assert!(String::from_utf8_lossy(&col_res.stderr).contains("collides"));
    assert!(!src_dir.join("should_not_exist.bin").exists());

    // Failed root leaves existing header.bin untouched.
    let fail_res = Command::new(fe_bin())
        .args([
            "build",
            lookup.to_str().unwrap(),
            "--emit-artifact",
            "BAD=header.bin",
            "--out-dir",
            out_dir.to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert!(!fail_res.status.success());
    assert_eq!(fs::read(&header_path).unwrap(), vec![4u8, 2u8]);
}
