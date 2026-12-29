//! An asset can change a generated name without changing the length of the input.

use common::InputDb;
use fe_driver::DriverDataBase;
use std::{fs, path::Path, sync::Arc};
use url::Url;

fn consumer(root: &Path, name: &str, input: &[u8]) -> Url {
    let dir = root.join(name);
    fs::create_dir_all(dir.join("src")).unwrap();
    fs::create_dir_all(dir.join("abi")).unwrap();
    fs::write(
        dir.join("fe.toml"),
        format!(
            r#"[ingot]
name = "{name}"
version = "0.1.0"
assets = ["abi/input.json"]

[dependencies]
json = {{ path = "../json" }}
"#
        ),
    )
    .unwrap();
    // Reuse the single-asset provider from the CLI fixtures with different input bytes.
    fs::write(
        dir.join("src/lib.fe"),
        include_str!("../../../ingots/json/tests/abi_summary/overloaded_name/src/lib.fe"),
    )
    .unwrap();
    fs::write(dir.join("abi/input.json"), input).unwrap();
    Url::from_directory_path(dir).unwrap()
}

fn check_summary(db: &DriverDataBase, root: &Url, expected: &str) {
    let file = db
        .workspace()
        .get(db, &root.join("src/lib.fe").unwrap())
        .unwrap();
    let module = db.top_mod(file);
    let diags = db.run_on_top_mod(module);
    assert!(!diags.has_errors(db), "{}", diags.format_diags(db));
    let names: Vec<_> = module
        .all_funcs(db)
        .iter()
        .filter_map(|f| f.name(db).to_opt())
        .map(|name| name.data(db).to_string())
        .filter(|s| s != "generate")
        .collect();
    assert_eq!(names, [expected], "exports of {root}");
}

fn check_error(db: &DriverDataBase, root: &Url, expected: &str) {
    let file = db
        .workspace()
        .get(db, &root.join("src/lib.fe").unwrap())
        .unwrap();
    let diags = db.run_on_top_mod(db.top_mod(file));
    let text = diags.format_diags(db);
    assert!(
        diags.has_errors(db) && text.contains(expected),
        "expected {expected}:\n{text}"
    );
}

fn project() -> tempfile::TempDir {
    let tmp = tempfile::tempdir().unwrap();
    let ingots = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../ingots");
    for dep in ["byte_source", "json"] {
        let dir = tmp.path().join(dep);
        fs::create_dir_all(dir.join("src")).unwrap();
        for path in ["fe.toml", "src/lib.fe"] {
            fs::copy(ingots.join(dep).join(path), dir.join(path)).unwrap();
        }
    }
    tmp
}

#[test]
fn same_length_edits_change_only_the_owning_ingot() {
    let tmp = project();
    let original = br#"[{"type":"function","name":"f"}]"#;
    let changed = br#"[{"type":"function","name":"h"}]"#;
    assert_eq!(original.len(), changed.len());
    let a = consumer(tmp.path(), "first", original);
    let b = consumer(tmp.path(), "second", br#"[{"type":"function","name":"g"}]"#);
    // Identical source and asset bytes must still depend on the owning package.
    let twin = consumer(tmp.path(), "twin", original);
    let asset = a.join("abi/input.json").unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &a));
    assert!(!fe_driver::init_ingot(&mut db, &b));
    assert!(!fe_driver::init_ingot(&mut db, &twin));
    check_summary(&db, &a, "f");
    check_summary(&db, &b, "g");
    check_summary(&db, &twin, "f");

    db.workspace()
        .update_asset(&mut db, asset.clone(), Arc::from(changed.as_slice()));
    check_summary(&db, &b, "g");
    check_summary(&db, &a, "h");
    check_summary(&db, &twin, "f");
    // An independent load of the edited bytes must publish the same names.
    let fresh = consumer(tmp.path(), "fresh", changed);
    let mut cold = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut cold, &fresh));
    check_summary(&cold, &fresh, "h");

    db.workspace().remove_asset(&mut db, &asset).unwrap();
    check_error(&db, &a, "declared asset `abi/input.json` is not loaded");
    check_summary(&db, &b, "g");
    check_summary(&db, &twin, "f");

    db.workspace()
        .update_asset(&mut db, asset, Arc::from(original.as_slice()));
    check_summary(&db, &a, "f");
    check_summary(&db, &b, "g");
    check_summary(&db, &twin, "f");
}

#[test]
fn json_strings_are_validated_and_compared_after_decoding() {
    let tmp = project();
    let literal = r#"[{"type":"function","name":"f","extra":"😀"}]"#;
    let root = consumer(tmp.path(), "strings", literal.as_bytes());
    let asset = root.join("abi/input.json").unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &root));
    check_summary(&db, &root, "f");

    let escaped = br#"[{"type":"function","name":"\u0066","extra":"\uD83D\uDE00"}]"#;
    db.workspace()
        .update_asset(&mut db, asset.clone(), Arc::from(escaped.as_slice()));
    check_summary(&db, &root, "f");

    let cases: &[(&[u8], &str)] = &[
        (
            br#"[{"name":"a","n\u0061me":"b"}]"#,
            "duplicate decoded `name` key",
        ),
        (
            br#"[{"\u0069nputs":[],"inputs":[]}]"#,
            "duplicate decoded `inputs` key",
        ),
        (
            br#"[{"outputs":[],"out\u0070uts":[]}]"#,
            "duplicate decoded `outputs` key",
        ),
        (
            br#"[{"type":"function","name":"f"},{"type":"function","name":"\u0066"}]"#,
            "overloaded ABI function names are unsupported",
        ),
        (
            br#"[{"extra":"\uDE00"}]"#,
            "unpaired low surrogate in JSON string",
        ),
        // After a three-byte euro sign, the second byte of the encoded surrogate
        // is at byte column 12. Even ignored fields must contain valid UTF-8.
        (
            b"[{\"x\":\"\xe2\x82\xac\xed\xa0\x80\"}]",
            "json error at line 1, col 12: invalid UTF-8 scalar encoding in JSON string",
        ),
    ];
    for &(bytes, expected) in cases {
        db.workspace()
            .update_asset(&mut db, asset.clone(), Arc::from(bytes));
        check_error(&db, &root, expected);
    }
    db.workspace()
        .update_asset(&mut db, asset, Arc::from(literal.as_bytes()));
    check_summary(&db, &root, "f");
}

#[test]
fn abi_summaries_validate_skipped_fields_and_the_entire_document() {
    let tmp = project();
    let valid = br#"[{"type":"function","name":"f","extra":[true,{"x":123}]}]"#;
    let root = consumer(tmp.path(), "syntax", valid);
    let asset = root.join("abi/input.json").unwrap();
    let mut db = DriverDataBase::default();
    assert!(!fe_driver::init_ingot(&mut db, &root));
    check_summary(&db, &root, "f");

    let cases: &[(&[u8], &str)] = &[
        (
            b"[\n  { \"type\": \"function\" \"name\": \"broken\" }\n]",
            "json error at line 2, col 24: expected `,` or `}` in ABI entry object",
        ),
        (
            b"[] trailing",
            "unexpected trailing content after JSON root",
        ),
        (
            br#"[{"type":"event","name":"E","inputs":[]}] trailing"#,
            "unexpected trailing content after JSON root",
        ),
        (br#"[{"extra":[}]"#, "expected JSON value"),
        (
            br#"[{"extra":trueee}]"#,
            "unexpected trailing character after JSON literal",
        ),
        (
            br#"[{"extra":123abc}]"#,
            "unexpected trailing character in JSON number",
        ),
        (
            br#"[{"extra":"bad\qescape"}]"#,
            "invalid escape sequence in JSON string",
        ),
        (
            br#"[{"extra":"bad\uZZZ1"}]"#,
            "invalid hex digit in JSON unicode escape",
        ),
        (
            b"[{\"extra\":\"raw\x01ctrl\"}]",
            "unescaped control character in JSON string",
        ),
    ];
    for &(bytes, expected) in cases {
        db.workspace()
            .update_asset(&mut db, asset.clone(), Arc::from(bytes));
        check_error(&db, &root, expected);
    }
    db.workspace()
        .update_asset(&mut db, asset, Arc::from(valid.as_slice()));
    check_summary(&db, &root, "f");
}
