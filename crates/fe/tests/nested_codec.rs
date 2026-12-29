use std::path::Path;
use std::process::Command;

fn check(path: &Path) -> (bool, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["--color", "never", "check"])
        .arg(path)
        .output()
        .expect("check the nested encoder control");
    let diagnostics = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    (output.status.success(), diagnostics)
}

#[test]
fn nested_encoder_quotations_report_the_limit_at_both_wide_derives() {
    let fixture =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../ingots/abi/tests/nested_encoders");
    let (ok, small) = check(&fixture);
    assert!(ok, "the two-field control must compile:\n{small}");

    // When the quotation depth limit is retired, keep both nested folds and
    // change this assertion to require the twenty-field control to compile.
    let (ok, wide) = check(&fixture.join("wide"));
    assert!(!ok, "the wide control now compiles, update the regression");
    let failures: Vec<_> = wide
        .split("error[")
        .filter(|error| error.starts_with("8-0090]: quotation expansion limit exceeded"))
        .collect();
    assert_eq!(failures.len(), 2, "unexpected wide diagnostics:\n{wide}");
    for codec in ["SolEncode", "SszEncode"] {
        let request = format!("impl {codec} for Wide20 with (Nested)");
        assert!(
            failures.iter().any(|error| error.contains(&request)),
            "missing quotation diagnostic at {request}:\n{wide}"
        );
    }
}
