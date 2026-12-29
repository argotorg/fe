//! Rechecking a protocol after a selector edit must agree with a fresh analysis.

use common::{InputDb, diagnostics::Severity};
use fe_driver::DriverDataBase;
use std::{fs, path::Path};
use url::Url;

fn check(db: &DriverDataBase, url: &Url, source: &str, collision: Option<&str>) -> String {
    let file = db.workspace().get(db, url).unwrap();
    let diagnostics = db.run_on_top_mod(db.top_mod(file));
    let formatted = diagnostics.format_diags(db);
    let Some(entry) = collision else {
        assert!(!diagnostics.has_errors(db), "{formatted}");
        return formatted;
    };

    let errors: Vec<_> = diagnostics
        .finalize(db)
        .into_iter()
        .filter(|diag| diag.severity == Severity::Error)
        .collect();
    let [error] = errors.as_slice() else {
        panic!("expected one unreachable pattern on {entry}, got:\n{formatted}");
    };
    assert_eq!(error.error_code.to_string(), "8-0035", "{formatted}");
    let span = error
        .primary_span()
        .expect("collision identifies the entry request");
    assert_eq!(span.file, file, "{formatted}");
    assert!(
        source[std::ops::Range::<usize>::from(span.range)].starts_with(entry),
        "{formatted}"
    );
    formatted
}

#[test]
fn selector_edits_invalidate_only_the_affected_wire_and_recover() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../ingots/actor/tests/protocol_paths/wire_independent")
        .canonicalize()
        .unwrap();
    let original = fs::read_to_string(root.join("src/lib.fe")).unwrap();
    let root = Url::from_directory_path(root).unwrap();
    let url = root.join("src/lib.fe").unwrap();
    let load = || {
        let mut db = DriverDataBase::default();
        assert!(!fe_driver::init_ingot(&mut db, &root));
        db
    };
    let mut warm = load();
    let clean = check(&warm, &url, &original, None);

    // The two children use the same numbers in opposite order on the two wires.
    for (wire, from, to, entry) in [
        ("SolWire", 78, 77, "impl SolEntry<ProbeActor> for Root"),
        (
            "SszWire",
            77,
            78,
            "impl SszEntry<ProbeActor, SszInert> for Root",
        ),
    ] {
        // Keep the editor buffer's line endings and change only this wire's selector.
        let header = format!("impl {wire} for Second {{");
        let (prefix, body) = original.split_once(&header).unwrap();
        let selector = |n| format!("const SELECTOR: u32 = {n}");
        assert!(body.trim_start().starts_with(&selector(from)));
        let updated = body.replacen(&selector(from), &selector(to), 1);
        let edited = format!("{prefix}{header}{updated}");
        warm.workspace()
            .update(&mut warm, url.clone(), edited.clone());
        let actual = check(&warm, &url, &edited, Some(entry));

        // Apply the same editor buffer before the first analysis in a fresh database.
        let mut fresh = load();
        fresh
            .workspace()
            .update(&mut fresh, url.clone(), edited.clone());
        assert_eq!(actual, check(&fresh, &url, &edited, Some(entry)));

        warm.workspace()
            .update(&mut warm, url.clone(), original.clone());
        assert_eq!(clean, check(&warm, &url, &original, None));
    }
}
