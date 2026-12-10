use std::{fs, process::Command};

const LOOP_CONTRACT: &str = r#"
use core::hint::black_box
use std::abi::sol

msg RunMsg {
    #[selector = sol("run(uint256)")]
    Run { seed: u256 } -> u256,
}

pub contract LoopDemo {
    recv RunMsg {
        Run { seed } -> u256 {
            var acc: u256 = seed
            for i in 0..12 {
                let mixed: u256 = (acc << 3) ^ (acc >> 5) ^ ((i as u256) + 17)
                acc = black_box(mixed)
            }
            acc
        }
    }
}
"#;

#[test]
fn build_optimize_runs_cli_validation_and_metadata_roundtrip() {
    let dir = tempfile::tempdir().unwrap();
    let source = dir.path().join("demo.fe");
    fs::write(&source, LOOP_CONTRACT).unwrap();

    // Reject -O 0 and -O s combined with --optimize-runs.
    let reject_o0 = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["build", "-O", "0", "--optimize-runs", "200", "--out-dir"])
        .arg(dir.path().join("out-o0"))
        .arg(&source)
        .output()
        .unwrap();
    assert!(!reject_o0.status.success());
    let stderr = String::from_utf8_lossy(&reject_o0.stderr);
    assert!(
        stderr.contains("cannot be used with `-O 0`"),
        "unexpected stderr: {stderr}"
    );

    let reject_os = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["build", "-O", "s", "--optimize-runs", "200", "--out-dir"])
        .arg(dir.path().join("out-os"))
        .arg(&source)
        .output()
        .unwrap();
    assert!(!reject_os.status.success());
    let stderr_os = String::from_utf8_lossy(&reject_os.stderr);
    assert!(
        stderr_os.contains("cannot be used with `-O s`"),
        "unexpected stderr: {stderr_os}"
    );

    // Build at runs=1 and runs=1_000_000 and verify runtime bytecode grows.
    let out_low = dir.path().join("out-low");
    let low = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args([
            "build",
            "-O",
            "2",
            "--optimize-runs",
            "1",
            "--emit",
            "runtime-bytecode,metadata",
            "--out-dir",
        ])
        .arg(&out_low)
        .arg(&source)
        .output()
        .unwrap();
    assert!(
        low.status.success(),
        "{}",
        String::from_utf8_lossy(&low.stderr)
    );
    let low_rt = fs::read_to_string(out_low.join("LoopDemo.runtime.bin"))
        .unwrap()
        .trim()
        .to_string();

    let out_high = dir.path().join("out-high");
    let high = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args([
            "build",
            "-O",
            "2",
            "--optimize-runs",
            "1000000",
            "--emit",
            "runtime-bytecode,metadata",
            "--out-dir",
        ])
        .arg(&out_high)
        .arg(&source)
        .output()
        .unwrap();
    assert!(
        high.status.success(),
        "{}",
        String::from_utf8_lossy(&high.stderr)
    );
    let high_rt = fs::read_to_string(out_high.join("LoopDemo.runtime.bin"))
        .unwrap()
        .trim()
        .to_string();
    assert!(
        high_rt.len() > low_rt.len(),
        "expected unrolled high-runs runtime ({}) to exceed low-runs runtime ({})",
        high_rt.len(),
        low_rt.len()
    );

    // Metadata records `runs` only when explicitly specified and round-trips via --from-metadata.
    let high_meta: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(out_high.join("LoopDemo.metadata.json")).unwrap())
            .unwrap();
    assert_eq!(high_meta["settings"]["optimizer"]["runs"], 1_000_000);

    let out_rebuilt = dir.path().join("out-rebuilt");
    let rebuilt = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args([
            "build",
            "--from-metadata",
            out_high.join("LoopDemo.metadata.json").to_str().unwrap(),
            "--emit",
            "runtime-bytecode",
            "--out-dir",
        ])
        .arg(&out_rebuilt)
        .output()
        .unwrap();
    assert!(
        rebuilt.status.success(),
        "{}",
        String::from_utf8_lossy(&rebuilt.stderr)
    );
    let rebuilt_rt = fs::read_to_string(out_rebuilt.join("LoopDemo.runtime.bin"))
        .unwrap()
        .trim()
        .to_string();
    assert_eq!(rebuilt_rt, high_rt);

    // Default metadata omits `runs`.
    let out_default = dir.path().join("out-default");
    let default_build = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["build", "-O", "2", "--emit", "metadata", "--out-dir"])
        .arg(&out_default)
        .arg(&source)
        .output()
        .unwrap();
    assert!(
        default_build.status.success(),
        "{}",
        String::from_utf8_lossy(&default_build.stderr)
    );
    let default_meta: serde_json::Value = serde_json::from_str(
        &fs::read_to_string(out_default.join("LoopDemo.metadata.json")).unwrap(),
    )
    .unwrap();
    assert!(default_meta["settings"]["optimizer"].get("runs").is_none());

    // Explicit `"runs": null` in metadata must be rejected.
    let mut null_runs_meta = default_meta;
    null_runs_meta["settings"]["optimizer"]["runs"] = serde_json::Value::Null;
    let null_meta_path = dir.path().join("null_runs.metadata.json");
    fs::write(
        &null_meta_path,
        serde_json::to_string_pretty(&null_runs_meta).unwrap(),
    )
    .unwrap();
    let reject_null = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args([
            "build",
            "--from-metadata",
            null_meta_path.to_str().unwrap(),
            "--emit",
            "runtime-bytecode",
            "--out-dir",
        ])
        .arg(dir.path().join("out-null"))
        .output()
        .unwrap();
    assert!(!reject_null.status.success());
    let stderr_null = String::from_utf8_lossy(&reject_null.stderr);
    assert!(
        stderr_null.contains("invalid metadata `settings.optimizer.runs`"),
        "unexpected stderr: {stderr_null}"
    );
}
