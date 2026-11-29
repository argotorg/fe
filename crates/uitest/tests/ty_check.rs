#[path = "common/prepared_source.rs"]
mod prepared_source;

use std::collections::BTreeSet;

use common::{
    InputDb,
    compilation::{Arch, Os, Platform, Target},
    ingot::IngotKind,
};
use driver::DriverDataBase;
use salsa::Setter;
use test_utils::{fixture_shards, fixtures::Fixture, snap_test};
use url::Url;

#[cfg(target_arch = "wasm32")]
use test_utils::url_utils::UrlExt;

fixture_shards!(
    ty_check,
    concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/ty_check"),
    "**/*.fe",
    DriverDataBase::default,
    run_ty_check,
);

fn run_ty_check(db: &mut DriverDataBase, fixture: &Fixture) {
    let diags = diagnostics(db, fixture.path(), fixture.content());
    snap_test!(diags, fixture.path());
}

/// The diagnostics of a program checked as a standalone file.
fn diagnostics(db: &mut DriverDataBase, path: &str, content: &str) -> String {
    prepared_source::diagnostics(
        db,
        Url::from_file_path(path).expect("path should be absolute"),
        content,
        |db, file| db.run_on_top_mod(db.top_mod(file)).format_diags(db),
    )
}

/// The error headlines of a program checked as a standalone file, in order.
#[cfg(not(target_arch = "wasm32"))]
fn error_headlines(db: &mut DriverDataBase, path: &str, content: &str) -> Vec<String> {
    diagnostics(db, path, content)
        .lines()
        .filter(|line| line.starts_with("error[") || line.starts_with("warning["))
        .map(str::to_string)
        .collect()
}

// `fe fmt` keeps the meaning of the const `where` fixtures: formatting twice
// gives the same text as formatting once, and the formatted program reports
// the same errors. Fixtures that do not parse are left alone by `fe fmt`.
#[cfg(not(target_arch = "wasm32"))]
fixture_shards!(
    formatting_keeps_meaning,
    concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/ty_check/const_where"),
    "**/*.fe",
    DriverDataBase::default,
    check_formatting_keeps_meaning,
);

#[cfg(not(target_arch = "wasm32"))]
fn check_formatting_keeps_meaning(db: &mut DriverDataBase, fixture: &Fixture) {
    let config = fmt::Config::default();
    let content = fixture.content();
    let Ok(formatted) = fmt::format_str(content, &config) else {
        return;
    };
    let reformatted = fmt::format_str(&formatted, &config).expect("formatted source should parse");
    assert_eq!(formatted, reformatted, "formatting twice changed the text");
    assert_eq!(
        error_headlines(db, fixture.path(), content),
        error_headlines(db, fixture.path(), &formatted),
        "formatting changed the errors:\n{formatted}"
    );
}

// An `#[indexed]` event field whose type has no `TopicValue` implementation is
// reported once, at the field, and not inside the library's event provider.
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn event_indexed_field_without_topic_value_is_reported_at_the_field() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fixtures/ty_check/topic_value.fe"
    );
    let source = "\
enum Color { Red, Blue }

#[event]
struct Painted {
    #[indexed]
    c: Color,
    x: u256,
}
";
    let diags = diagnostics(&mut DriverDataBase::default(), path, source);
    assert_eq!(diags.matches("error[").count(), 1, "{diags}");
    assert!(
        diags.contains("error[10-0013]: unsupported ABI field type"),
        "{diags}"
    );
    assert!(diags.contains("topic_value.fe:6:8"), "{diags}");
    assert!(
        diags.contains("^^^^^ `Color` does not implement `TopicValue`"),
        "{diags}"
    );
    assert!(!diags.contains("derive/event.fe"), "{diags}");
    assert!(!diags.contains("6-0003"), "{diags}");

    // A type that implements `TopicValue` is accepted.
    let accepted = format!(
        "{source}\nimpl std::evm::TopicValue for Color {{\n    fn as_topic(self) -> u256 {{ 0 }}\n}}\n"
    );
    let diags = diagnostics(&mut DriverDataBase::default(), path, &accepted);
    assert!(!diags.contains("error["), "{diags}");
}

// Natively, `main` and the functions that C calls or that call C must have
// signatures native code can compile. The EVM has no such functions to check.
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn native_signatures() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/native/signatures.fe");
    let content = include_str!("../fixtures/native/signatures.fe");
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Native);
    snap_test!(diagnostics(&mut db, path, content), path);

    let evm = diagnostics(&mut DriverDataBase::default(), path, content);
    assert!(!evm.contains("to or from C"), "{evm}");
    assert!(!evm.contains("native `main`"), "{evm}");
}

// A variadic `extern` function takes C integers and raw pointers after its
// parameters, natively. On the EVM it is an error.
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn native_variadic() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/native/variadic.fe");
    let content = include_str!("../fixtures/native/variadic.fe");
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Native);
    let native = diagnostics(&mut db, path, content);
    assert!(
        !native.contains("only supported on the native target"),
        "{native}"
    );
    snap_test!(native, path);

    let evm = diagnostics(&mut DriverDataBase::default(), path, content);
    assert!(evm.contains("only supported on the native target"), "{evm}");
}

// `std` declares C functions without checks, as it does compiler intrinsics,
// but not variadic ones: each fixed parameter takes one C integer register.
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn std_variadic_signatures() {
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Native);
    let root = Url::parse("file:///variadic_std/").unwrap();
    db.workspace().touch(
        &mut db,
        root.join("fe.toml").unwrap(),
        Some("[ingot]\nname = \"std\"\nversion = \"0.1.0\"\n".to_string()),
    );
    let file = db.workspace().touch(
        &mut db,
        root.join("src/lib.fe").unwrap(),
        Some(
            "extern {\n    fn fixed(_ a: u8) -> bool\n    fn narrow(_ a: u8, ...) -> bool\n}\n"
                .to_string(),
        ),
    );
    let top_mod = db.top_mod(file);
    assert_eq!(top_mod.ingot(&db).kind(&db), IngotKind::Std);
    let diags = db.run_on_top_mod(top_mod).format_diags(&db);
    assert_eq!(
        diags.matches("cannot pass this type to or from C").count(),
        2,
        "{diags}"
    );
    assert_eq!(diags.matches("lib.fe:3:").count(), 2, "{diags}");
}

// A WebAssembly export takes the effects of the root effect, `std::wasm::Host`,
// where a C caller provides none. The other rules for exports hold on both.
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn wasm_exports_take_effects() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fixtures/ty_check/export_attr.fe"
    );
    let content = include_str!("../fixtures/ty_check/export_attr.fe");
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Wasm);
    let wasm = diagnostics(&mut db, path, content);
    assert!(!wasm.contains("cannot take effects"), "{wasm}");
    assert!(wasm.contains("cannot be generic"), "{wasm}");
    assert!(wasm.contains("must be `pub`"), "{wasm}");

    let evm = diagnostics(&mut DriverDataBase::default(), path, content);
    assert!(evm.contains("cannot take effects"), "{evm}");
}

// `#[cfg]` keeps the items whose predicates hold for the target and platform.
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn cfg_selects_items() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/cfg/select.fe");
    let content = include_str!("../fixtures/cfg/select.fe");
    let platform = |os, arch| Some(Platform { os, arch });
    for (target, platform, kept) in [
        (Target::Evm, None, &["evm"][..]),
        (Target::Native, None, &["native", "native_mod"]),
        (Target::Wasm, None, &["wasm"]),
        (
            Target::Native,
            platform(Os::Linux, Arch::X86_64),
            &[
                "linux",
                "native",
                "native_linux",
                "native_mod",
                "unix",
                "x86_64",
            ],
        ),
        (
            Target::Native,
            platform(Os::Linux, Arch::Aarch64),
            &[
                "aarch64",
                "linux",
                "native",
                "native_linux",
                "native_mod",
                "unix",
            ],
        ),
        (
            Target::Native,
            platform(Os::Macos, Arch::Aarch64),
            &["aarch64", "macos", "native", "native_mod", "unix"],
        ),
    ] {
        let mut db = DriverDataBase::default();
        db.compilation_settings().set_target(&mut db).to(target);
        db.compilation_settings().set_platform(&mut db).to(platform);
        let diags = diagnostics(&mut db, path, content);
        let reported = diags
            .split(|c: char| !(c.is_alphanumeric() || c == '_'))
            .filter_map(|word| word.strip_suffix("_kept"))
            .collect::<BTreeSet<_>>();
        assert_eq!(
            reported,
            kept.iter().copied().collect(),
            "{target:?} {platform:?}:\n{diags}"
        );
    }
}

#[cfg(target_family = "wasm")]
mod wasm {
    use super::*;
    use dir_test::{Fixture, dir_test};
    use test_utils::url_utils::UrlExt;
    use url::Url;
    use wasm_bindgen_test::wasm_bindgen_test;

    #[dir_test(
        dir: "$CARGO_MANIFEST_DIR/fixtures/ty_check",
        glob: "*.fe",
        postfix: "wasm"
    )]
    #[dir_test_attr(
        #[wasm_bindgen_test]
    )]
    fn run_ty_check(fixture: Fixture<&str>) {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(
            &mut db,
            <Url as UrlExt>::from_file_path_lossy(fixture.path()),
            Some(fixture.content().to_string()),
        );

        let top_mod = db.top_mod(file);
        db.run_on_top_mod(top_mod);
    }
}
