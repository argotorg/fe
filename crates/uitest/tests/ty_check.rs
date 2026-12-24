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
    let file = db.workspace().touch(
        db,
        Url::from_file_path(path).expect("path should be absolute"),
        Some(content.to_string()),
    );
    let top_mod = db.top_mod(file);
    db.run_on_top_mod(top_mod).format_diags(db)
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
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn effect_blanket_provider() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fixtures/effect_blanket_provider.fe"
    );
    let source = include_str!("../fixtures/effect_blanket_provider.fe");
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");

    let errors = error_headlines(
        &mut DriverDataBase::default(),
        concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/fixtures/effect_blanket_errors.fe"
        ),
        include_str!("../fixtures/effect_blanket_errors.fe"),
    );
    assert_eq!(
        errors,
        [
            "error[8-0036]: missing effect `Access<H>` required by `read`",
            "error[8-0075]: keyed effect binding `Access<u32>` requires `bool` to implement `Access<u32>`",
        ]
    );
}
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn partial_providers_report_the_missing_effect_before_const_evaluation() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/partial_providers.fe");
    let source = include_str!("../fixtures/partial_providers.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    assert_eq!(
        errors,
        ["error[8-0036]: missing effect `Left` required by `total`"]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn partial_providers_on_loop_steps_report_missing_effects() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fixtures/partial_loop_providers.fe"
    );
    let source = include_str!("../fixtures/partial_loop_providers.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    assert_eq!(
        errors,
        ["start", "has", "next", "at"]
            .map(|step| format!("error[8-0036]: missing effect `Left` required by `{step}`"))
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn array_repeat_diagnostics() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fixtures/array_repeat_diagnostics.fe"
    );
    let content = include_str!("../fixtures/array_repeat_diagnostics.fe");
    let mut headlines = error_headlines(&mut DriverDataBase::default(), path, content);
    headlines.sort();
    assert_eq!(
        headlines,
        [
            "error[8-0000]: type mismatch",
            "error[8-0071]: array repetition requires `Copy`",
            "error[8-0071]: array repetition requires `Copy`",
            "error[8-0071]: array repetition requires `Copy`",
        ]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn closure_access_capture_diagnostics() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fixtures/closure_access_capture_diagnostics.fe"
    );
    let content = include_str!("../fixtures/closure_access_capture_diagnostics.fe");
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::from_file_path(path).expect("path should be absolute"),
        Some(content.to_string()),
    );
    let top_mod = db.top_mod(file);

    let mut hir_headlines: Vec<String> = db
        .run_on_top_mod(top_mod)
        .format_diags(&db)
        .lines()
        .filter(|line| line.starts_with("error[") || line.starts_with("warning["))
        .map(str::to_string)
        .collect();
    hir_headlines.sort();
    assert_eq!(
        hir_headlines,
        [
            "error[8-0111]: a closure cannot capture the access `r`",
            "error[8-0111]: a closure cannot capture the access `rest`",
            "error[8-0111]: a closure cannot capture the access `rest`",
            "error[8-0147]: a value of `D::Step<ref>` can only be passed on",
        ]
    );

    let mir_diags = db.mir_diagnostics_for_top_mod(top_mod);
    let mut mir_headlines: Vec<String> = db
        .format_complete_diagnostics(&mir_diags)
        .lines()
        .filter(|line| line.starts_with("error[") || line.starts_with("warning["))
        .map(str::to_string)
        .collect();
    mir_headlines.sort();
    assert_eq!(
        mir_headlines,
        ["error[16-0002]: move conflict in `fn real_move_conflict`"]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn size_equalities_compose_only_through_shared_paths() {
    let source = include_str!("../fixtures/size_equalities.fe");
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/size_equalities.fe");
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");
    let errors = error_headlines(
        &mut DriverDataBase::default(),
        concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/fixtures/size_equalities_errors.fe"
        ),
        include_str!("../fixtures/size_equalities_errors.fe"),
    );
    assert_eq!(
        errors,
        ["error[8-0093]: const requirement is not satisfied"; 5]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn ctfe_admission_generic_drop() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/generic_drop.fe");
    let source = r#"
use core::ops::Drop

fn len<T, const N: usize>() -> usize {
    let unused = Option<T>::None
    N
}

fn accept<T, const N: usize>(_ bytes: [u8; len<T, N>()]) {}

fn check() {
    accept<u8, 4>([0; 4])
}

struct Token { id: u256 }
impl Drop for Token {
    fn drop(own self) {}
}
"#;
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");
    let source = format!("{source}type Bad = [u8; len<Token, 4>()]\n");
    let errors = error_headlines(&mut DriverDataBase::default(), path, &source);
    assert_eq!(
        errors,
        ["error[16-0017]: compile-time destructor in `fn len`"]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn ctfe_admission_code_region() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/code_region.fe");
    let source = r#"
use std::evm::{code_region_len, code_region_offset}

#[contract_runtime(Foo)]
fn runtime() {}

fn size(_ n: usize) -> usize {
    let unused = unsafe { code_region_len(runtime) }
    n
}

fn offset(_ n: usize) -> usize {
    let unused = unsafe { code_region_offset(runtime) }
    n
}

fn bad_size<const N: usize>(_ bytes: [u8; size(N)]) {}
fn bad_offset<const N: usize>(_ bytes: [u8; offset(N)]) {}
"#;
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    assert_eq!(
        errors,
        ["error[3-0024]: unsupported call in const context"; 2]
    );
}

#[test]
fn computed_type_default() {
    let source = r#"
fn pick() -> Type { u8 }
struct Holder<T = pick()> {
    value: T,
}
fn accept(_ x: own Holder) -> Holder<u8> { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/computed_type_default.fe");
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");

    // An invalid default can suppress mismatches, so check the inferred type too.
    let wrong = source.replace("Holder<u8>", "Holder<u16>");
    let result = diagnostics(&mut DriverDataBase::default(), path, &wrong);
    assert!(result.contains("Holder<u8>"), "{result}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn dynamic_erased_defaults() {
    let source = r#"
type Erase<T> = u8
struct S<const N: usize, T = Erase<[u8; 1 / N]>> {}
type A<const N: usize, T = Erase<[u8; 1 / N]>> = T

fn make(_ n: usize) -> Type { S<n> }
fn alias(_ n: usize) -> Type { A<n> }

type Bad = make(0)
type BadAlias = alias(0)
fn good(_ x: own make(1)) -> S<1, u8> { x }
fn good_alias(_ x: alias(1)) -> u8 { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/defaults.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    assert_eq!(
        errors,
        ["error[3-0025]: division by zero in const context"; 2]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn deep_projection_alone_and_with_sibling() {
    let source = r#"
trait Has {
    type Item
}

struct Tag {}
impl Has for Tag {
    type Item = Type
}

struct Cell<T: Has> {
    item: T::Item,
}

struct Next<T> {}
impl<T: Has> Has for Next<T> {
    type Item = Cell<T>
}

type N1 = Next<Tag>
type Eight<T> = Next<Next<Next<Next<Next<Next<Next<Next<T>>>>>>>>
type N64 = Eight<Eight<Eight<Eight<Eight<Eight<Eight<Eight<Tag>>>>>>>>

fn reflect_deep() -> Type { Cell<N64> }
fn reflect_shared_tree() -> Type { (Cell<N64>, Cell<N1>) }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/deep.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    let deep = format!(
        "error[3-0099]: runtime shape traversal limit exceeded for `Cell<{}Tag{}>`",
        "Next<".repeat(64),
        ">".repeat(64)
    );
    assert_eq!(
        errors,
        [
            deep.clone(),
            deep.clone(),
            "error[3-0099]: `Cell<Next<Tag>>` is a compile-time-only type".into()
        ]
    );
    let runtime = source.replace("type Item = Type", "type Item = u8");
    assert_eq!(
        error_headlines(&mut DriverDataBase::default(), path, &runtime),
        [deep.clone(), deep]
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn dynamic_alias_capture() {
    let source = r#"
type Pick<T, const B: bool> = if B {
    type A<U> = (T, U)
    let t: Type = u8
    A<t>
} else { u8 }
fn wrong<const B: bool>(_ x: own Pick<u8, B>) -> Pick<u16, B> { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/capture.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    assert_eq!(errors, ["error[8-0000]: type mismatch"]);
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn dynamic_computed_default() {
    let source = r#"
fn checked(_ n: usize) -> Type {
    assert(n > 0)
    u8
}
type Erase<const N: usize, T = checked(N)> = u8
fn erase(_ n: usize) -> Type { Erase<n> }
struct Record<const N: usize, T = checked(N)> { value: T }
fn record(_ n: usize) -> Type { Record<n> }
fn good(_ x: erase(1)) -> u8 { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/computed.fe");
    // The erased alias rejects the argument during instantiation. The record
    // retains the default, so normalizing it reports the assertion itself.
    for (call, expected) in [
        (
            "erase(0)",
            "error[3-0052]: invalid operation in const context",
        ),
        (
            "record(0)",
            "error[3-0036]: assertion failed in const context",
        ),
    ] {
        let program = format!("{source}type Bad = {call}\n");
        let errors = error_headlines(&mut DriverDataBase::default(), path, &program);
        assert_eq!(errors, [expected], "{call}");
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn dynamic_caller_premise() {
    let source = r#"
trait Flag { const OK: bool }
struct Bounded<T: Flag> where T::OK { value: T }
fn make(_ t: Type) -> Type { Bounded<t> }
fn caller<T: Flag>(_ x: own make(T)) -> Bounded<T> where T::OK { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/premise.fe");
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn neutral_with_distinguishes_effect_providers() {
    let source = r#"
pub trait Flag { fn enabled(ref self) -> bool }
pub trait Other {}
pub struct Switch { pub on: bool }
impl Flag for Switch {
    fn enabled(ref self) -> bool { self.on }
}
impl Other for Switch {}
pub fn pick() -> Type uses (f: Flag) {
    if f.enabled() { u8 } else { u16 }
}

mod left {
    use super::Flag as First
    use super::Other as Second
    use super::Switch
    use super::pick
    pub type Pick<const B: bool> = if B {
        with (First = Switch { on: true }, Second = Switch { on: false }) { pick() }
    } else { u32 }
}
mod right {
    use super::Other as First
    use super::Flag as Second
    use super::Switch
    use super::pick
    pub type Pick<const B: bool> = if B {
        with (First = Switch { on: true }, Second = Switch { on: false }) { pick() }
    } else { u32 }
}
fn wrong<const B: bool>(_ x: own left::Pick<B>) -> right::Pick<B> { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/providers.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    assert_eq!(errors, ["error[8-0000]: type mismatch"]);
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn computed_impl_header() {
    let source = r#"
struct Item {}
trait Marker {}
fn selected() -> Type { Item }
impl Marker for selected() {}
fn require_marker<T: Marker>() {}
fn check() { require_marker<Item>() }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/computed_impl.fe");
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn dynamic_adt_defaults() {
    let source = r#"
struct Box<T = u8> { value: T }
struct Pair<T, U = u8> { first: T, second: U }
fn make(_ t: Type) -> Type { Box<t> }
fn make_pair(_ t: Type) -> Type { Pair<t> }
type Wrapped<T = u8> = Box<T>
fn wrap(_ t: Type) -> Type { Wrapped<t> }
fn check_alias(_ x: own wrap(u16)) -> Box<u16> { x }
fn check_box(_ x: own make(u16)) -> Box<u16> { x }
fn check_pair(_ x: own make_pair(u16)) -> Pair<u16, u8> { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/dynamic_defaults.fe");
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");
    let excess = source.replace("Box<t>", "Box<t, u8>");
    let errors = error_headlines(&mut DriverDataBase::default(), path, &excess);
    assert!(!errors.is_empty());

    let source = r#"
struct Unit {}
struct Pair<T, U = u8> { first: T, second: U }
struct Arr<T, const L: usize> { values: [T; L] }
const N: usize = 2
fn make(_ t: Type, _ n: usize) -> Type { Arr<t, N> }
"#;
    let result = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(result.is_empty(), "{result}");
    for (app, code) in [
        ("Pair<t, 1>", "3-0013"),
        ("Pair<t, N>", "3-0013"),
        ("Pair<t, n>", "8-0000"),
        ("Arr<t, bool>", "3-0012"),
        ("Arr<t, true>", "3-0011"),
        ("Unit<t>", "2-0011"),
    ] {
        let invalid = source.replace("Arr<t, N>", app);
        let errors = error_headlines(&mut DriverDataBase::default(), path, &invalid);
        assert_eq!(errors.len(), 1, "{app}: {errors:?}");
        assert!(
            errors[0].starts_with(&format!("error[{code}]")),
            "{app}: {errors:?}"
        );
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn recursive_computed_impl_alias() {
    let source = r#"
trait Marker {}
type Loop = selected()
fn selected() -> Type { Loop }
impl Marker for Loop {}
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/recursive_impl.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, source);
    assert!(!errors.is_empty());
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn resolved_type_constant_runtime_boundary() {
    let source = r#"
fn one(_ t: Type) -> u256 { 1 }
const ONE: u256 = one(u8)

#[test]
fn check() { let _ = ONE }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/constant_runtime.fe");
    let check = |content: &str| {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(
            &mut db,
            Url::from_file_path(path).unwrap(),
            Some(content.to_string()),
        );
        let module = db.top_mod(file);
        let hir = db.run_on_top_mod(module);
        assert!(!hir.has_errors(&db), "{}", hir.format_diags(&db));
        db.format_complete_diagnostics(&db.mir_diagnostics_for_top_mod(module))
    };
    let valid = check(source);
    assert!(valid.is_empty(), "{valid}");
    let direct = check(&source.replace("let _ = ONE", "let _ = one(u8)"));
    assert!(
        direct.contains("`Type` is a compile-time-only type"),
        "{direct}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn resolved_type_inherent_return_kind() {
    let source = r#"
struct Factory<T> {}
impl<T> Factory<T> {
    fn id(_ x: own T) -> T { x }
}
struct Wrapper<T> { value: T }
type Out = Factory<Type<* -> *>>::id(Wrapper)<u8>
fn check(_ x: own Out) -> Wrapper<u8> { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/inherent_kind.fe");
    let errors = diagnostics(&mut DriverDataBase::default(), path, source);
    assert!(errors.is_empty(), "{errors:?}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn neutral_operator_modes() {
    let source = r#"
pub struct Flag {}
pub const X: Flag = Flag {}
impl core::ops::Neg for Flag {
    type Output = bool
    fn neg(own self) -> bool { true }
}
impl core::ops::WrappingNeg for Flag {
    type Output = bool
    fn wrapping_neg(own self) -> bool { false }
}
impl core::ops::Add for Flag {
    type Output = bool
    fn add(own self, _ other: own Flag) -> bool { true }
}
impl core::ops::WrappingAdd for Flag {
    type Output = bool
    fn wrapping_add(own self, _ other: own Flag) -> bool { false }
}
mod left {
    use super::X
    pub type Pick<const B: bool> = if B { if X + X { u8 } else { u16 } } else { u32 }
}
#[arithmetic(unchecked)]
mod right {
    use super::X
    pub type Pick<const B: bool> = if B { if X + X { u8 } else { u16 } } else { u32 }
}
fn wrong<const B: bool>(_ x: own left::Pick<B>) -> right::Pick<B> { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/operators.fe");
    for condition in [
        "X + X",
        "-X",
        "(255 as u8) + 1 == 0",
        "{ var n: u8 = 255\n n += 1\n n == 0 }",
    ] {
        let case = source.replace("X + X", condition);
        let errors = error_headlines(&mut DriverDataBase::default(), path, &case);
        assert_eq!(errors, ["error[8-0000]: type mismatch"], "{condition}");
        let checked = case.replace("#[arithmetic(unchecked)]", "");
        let errors = diagnostics(&mut DriverDataBase::default(), path, &checked);
        assert!(errors.is_empty(), "{condition}: {errors}");
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn constructor_argument_preserves_fixed_alias() {
    let source = r#"
struct Wrap<T> { value: T }
type Filled = Wrap<u8>
fn id(_ x: Type<* -> *>) -> Type<* -> *> { x }
type Out = id(Filled)<u16>
fn check(_ x: own Out) -> Wrap<u16> { x }
"#;
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/constructor.fe");
    for alias in ["Filled = Wrap<u8>", "Filled<T = u8> = Wrap<T>"] {
        let case = source.replace("Filled = Wrap<u8>", alias);
        let errors = diagnostics(&mut DriverDataBase::default(), path, &case);
        assert!(
            errors.contains("expected `Type<(* -> *)>` type here, but `Type` is given"),
            "{errors}"
        );
    }
    let valid = source.replace("id(Filled)", "id(Wrap)");
    let errors = diagnostics(&mut DriverDataBase::default(), path, &valid);
    assert!(errors.is_empty(), "{errors}");
}

#[test]
fn private_computed_receiver() {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/private_computed_receiver.fe");
    for root in ["vault::choose()", "(vault::choose())"] {
        let source = format!(
            "mod vault {{
    struct Private {{}}
    pub const fn choose() -> Type {{ Private }}
}}

fn test_private() {{
    {root}::missing()
}}"
        );
        let diags = diagnostics(&mut DriverDataBase::default(), path, &source);
        let label = format!("{} computed type is not visible", "^".repeat(root.len()));
        assert!(diags.contains(&label), "{diags}");
    }
}
