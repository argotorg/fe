use std::path::{Path, PathBuf};
use std::process::Command;

fn repo_root() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .expect("crates directory")
        .parent()
        .expect("repository root")
}

fn fixture(name: &str) -> PathBuf {
    repo_root().join("ingots/json/tests/abi_summary").join(name)
}

fn run_fe(args: &[&str], case: &str) -> (bool, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(args)
        .arg(fixture(case))
        .env("NO_COLOR", "1")
        .output()
        .expect("run fe binary");
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    (output.status.success(), text)
}

#[test]
fn json_abi_summary_kit_cases() {
    let (ok, output) = run_fe(&["test", "--jobs", "1"], "positive");
    assert!(ok, "positive JSON ABI cases failed:\n{output}");
    assert!(
        output.contains("abi_summary_decodes_escaped_fields")
            && output.contains("1 passed; 0 failed"),
        "expected all four successful JSON cases to pass:\n{output}"
    );

    for (case, expected) in [
        ("duplicate_decoded_key", "duplicate decoded `type` key"),
        (
            "overloaded_name",
            "overloaded ABI function names are unsupported",
        ),
        ("bad_surrogate", "unpaired high surrogate in JSON string"),
    ] {
        let (ok, output) = run_fe(&["check"], case);
        assert!(!ok, "case `{case}` should fail compilation:\n{output}");
        assert!(
            output.contains(expected),
            "case `{case}` should report `{expected}`:\n{output}"
        );
    }
}
