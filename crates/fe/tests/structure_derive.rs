//! Each invalid request runs separately so an earlier expansion failure cannot
//! hide the diagnostic that the next case is meant to exercise.

use std::{fs, path::Path, process::Command};

fn check(source: &str, expected: Option<&str>) {
    let dir = tempfile::tempdir().unwrap();
    let structure = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../ingots/structure");
    let dep = dir.path().join("structure");
    fs::create_dir_all(dep.join("src")).unwrap();
    fs::copy(structure.join("fe.toml"), dep.join("fe.toml")).unwrap();
    for file in fs::read_dir(structure.join("src")).unwrap() {
        let file = file.unwrap();
        fs::copy(file.path(), dep.join("src").join(file.file_name())).unwrap();
    }

    let root = dir.path().join("consumer");
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("fe.toml"),
        r#"[ingot]
name = "structure_consumer"
version = "0.1.0"

[dependencies]
structure = { path = "../structure" }
"#,
    )
    .unwrap();
    fs::write(
        root.join("src/lib.fe"),
        format!("use structure::{{ByRepr, ByReprInto, Fft, Index, Pair, Par1, Shape}}\n{source}\n"),
    )
    .unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["--color", "never", "check"])
        .arg(root)
        .output()
        .unwrap();
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    match expected {
        Some(message) => assert!(
            !out.status.success() && text.contains(message),
            "expected {message} for {source}:\n{text}"
        ),
        None => assert!(out.status.success(), "{source}:\n{text}"),
    }
}

#[test]
fn nominal_containers_require_a_complete_unary_shape() {
    for (record, family, message) in [
        (
            "struct Empty<A> {}",
            "Empty",
            "does not support empty containers",
        ),
        (
            "struct Partial<X, A> { x: X, a: A }",
            "Partial<u32>",
            "does not support partially applied nominal containers",
        ),
        (
            "struct Rec<A> { next: Rec<A> }",
            "Rec",
            "does not support recursive container shapes",
        ),
        (
            "struct Boxed<A> { item: A }\nstruct Wrap<A> { value: Boxed<A> }",
            "Wrap",
            "unsupported container field shape",
        ),
    ] {
        check(
            &format!("{record}\nimpl Shape for {family} with (ByRepr)"),
            Some(message),
        );
    }
}

#[test]
fn hidden_fields_are_checked_on_both_sides_of_a_conversion() {
    let declarations = r#"mod hidden {
    pub struct Half<A> { pub left: A, right: A }
}
struct Duo<A> { pub left: A, pub right: A }"#;
    for request in [
        "impl Shape for hidden::Half with (ByRepr)",
        "impl Index for hidden::Half with (ByRepr)",
        "impl Fft for Duo with (ByReprInto<hidden::Half>)",
    ] {
        check(
            &format!("{declarations}\n{request}"),
            Some("ByRepr requires all fields to be accessible"),
        );
    }
}

#[test]
fn transform_requires_an_explicit_compatible_output_family() {
    let duo = "struct Duo<A> { pub left: A, pub right: A }";
    check(
        &format!("{duo}\nimpl Fft for Duo with (ByReprInto<Pair>)"),
        None,
    );
    check(
        &format!("{duo}\nimpl Fft for Duo with (ByRepr)"),
        Some("`ByRepr` does not implement `core::derive::Derive` for trait `Fft`"),
    );
    check(
        &format!("{duo}\nimpl Fft for Duo with (ByReprInto<Par1>)"),
        Some("6-0003"),
    );
}
