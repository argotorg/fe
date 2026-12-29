use std::path::{Path, PathBuf};
use std::process::Command;

fn fixture(name: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../ingots/actor/tests/protocol_paths")
        .join(name)
        .canonicalize()
        .expect("protocol fixture exists")
}

fn check(name: &str) -> (bool, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["check", "--color", "never"])
        .arg(fixture(name))
        .env("NO_COLOR", "1")
        .output()
        .expect("run fe check");
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    (output.status.success(), text)
}

fn assert_marker_at(source: &str, output: &str, marker: &str, message: &str) {
    let diagnostic = output
        .split("\n\n")
        .find(|block| block.contains(message))
        .unwrap_or_else(|| panic!("missing `{message}` diagnostic:\n{output}"));
    let marker_line = source
        .lines()
        .enumerate()
        .filter(|(_, line)| line.trim() == marker)
        .map(|(index, _)| index)
        .last()
        .expect("fixture contains offending marker")
        + 1;
    let primary = diagnostic
        .lines()
        .find(|line| line.contains("src/lib.fe:"))
        .unwrap_or_else(|| panic!("missing source location for `{message}`:\n{output}"));
    assert!(
        primary.contains(&format!("src/lib.fe:{marker_line}:")),
        "diagnostic should point at `{marker}` on line {marker_line}:\n{output}"
    );
}

#[test]
fn actor_protocol_paths_keep_marker_and_depth_diagnostics() {
    for (name, marker, message) in [
        ("duplicate", "#[compose]", "duplicate #[compose] attribute"),
        ("non_enum", "#[compose]", "protocol must be an enum"),
        (
            "depth",
            "#[compose]",
            "nested #[compose] beyond 2 levels is not supported",
        ),
        (
            "malformed",
            "#[compose(foo)]",
            "#[compose] does not accept arguments",
        ),
        (
            "value_first",
            "#[compose = 1]",
            "#[compose] does not accept arguments",
        ),
        (
            "cycle",
            "#[compose]",
            "cyclical #[compose] on an active protocol path",
        ),
        (
            "ancestor",
            "#[compose]",
            "cyclical #[compose] on an active protocol path",
        ),
    ] {
        let source = std::fs::read_to_string(fixture(name).join("src/lib.fe")).unwrap();
        let (ok, output) = check(name);
        assert!(!ok, "{name} marker should fail:\n{output}");
        assert_marker_at(&source, &output, marker, message);
    }
}

#[test]
fn actor_protocol_paths_allow_sibling_reuse_and_empty_groups() {
    let (ok, output) = check("siblings");
    assert!(
        ok,
        "sibling reuse should preserve leaf and group order, including empty groups:\n{output}"
    );
}

#[test]
fn composed_children_share_a_selector_space_only_within_a_wire() {
    for (name, entry) in [
        ("wire_sol_collision", "impl SolEntry<ProbeActor> for Root"),
        (
            "wire_ssz_collision",
            "impl SszEntry<ProbeActor, SszInert> for Root",
        ),
    ] {
        let (ok, output) = check(name);
        assert!(
            !ok,
            "{name} should reject a collision on its wire:\n{output}"
        );
        let errors: Vec<_> = output
            .lines()
            .filter(|line| line.starts_with("error["))
            .collect();
        assert_eq!(
            errors,
            ["error[8-0035]: unreachable pattern"],
            "{name} should reject only the second selector arm:\n{output}"
        );
        assert!(
            output.contains(entry),
            "expected the diagnostic at {entry}:\n{output}"
        );
    }

    let (ok, output) = check("wire_independent");
    assert!(
        ok,
        "equal numeric selectors across the independent Solidity and SSZ wires should pass:\n{output}"
    );
}
