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
            "error[8-0036]: missing effect `Access<u32>` required by `read`",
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
fn user_meta_diag_site_allows_decl_and_rejects_boundaries() {
    let decl_only = "enum DiagSite { Type(Type), }";
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/meta.fe");
    let errors = error_headlines(&mut DriverDataBase::default(), path, decl_only);
    assert!(errors.is_empty(), "{errors:?}");

    let leaked = "enum DiagSite { Type(Type), }\nconst LEAK: DiagSite = DiagSite::Type(u8)";
    let leaked_errors = error_headlines(&mut DriverDataBase::default(), path, leaked);
    assert!(
        leaked_errors.contains(&"error[3-0099]: `DiagSite` is a compile-time-only type".into()),
        "{leaked_errors:?}"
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

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_anti_shadowing_and_host_restrictions() {
    let check = |target: Target, name: &str, content: &str| -> Vec<String> {
        let mut db = DriverDataBase::default();
        db.compilation_settings().set_target(&mut db).to(target);
        let path = format!(
            "{}/fixtures/ty_check/__virtual_{name}.fe",
            env!("CARGO_MANIFEST_DIR")
        );
        error_headlines(&mut db, &path, content)
    };

    // 1. Keyed `with (WideningMul = ...)` is rejected.
    let keyed_shadow = check(
        Target::Native,
        "root_only_keyed_with",
        r#"
use std::root::{WideningMul, mul_wide_u32}

struct Fake {}

#[test]
fn tries_keyed_shadow() uses (w: WideningMul) {
    let f = Fake {}
    let _ = with (WideningMul = f) {
        mul_wide_u32(3, 4)
    }
}
"#,
    );
    assert!(
        keyed_shadow.iter().any(|h| h
            .contains("error[8-0168]: root-only effect `WideningMul` cannot be bound with `with`")),
        "expected root-only keyed `with` error, got: {keyed_shadow:?}"
    );

    // 2. Unkeyed `with (w)` where `w` satisfies `RootOnlySeal` is rejected.
    let unkeyed_shadow = check(
        Target::Native,
        "root_only_unkeyed_with",
        r#"
use std::root::{WideningMul, mul_wide_u32}

#[test]
fn tries_unkeyed_shadow() uses (w: WideningMul) {
    let _ = with (w) {
        mul_wide_u32(3, 4)
    }
}
"#,
    );
    assert!(
        unkeyed_shadow
            .iter()
            .any(|h| h.contains("error[8-0168]:") && h.contains("cannot be bound with `with`")),
        "expected root-only unkeyed `with` error, got: {unkeyed_shadow:?}"
    );

    // 3. Ordinary lexical `uses` still shadows and restores cleanly alongside `WideningMul`.
    let ordinary_shadow = check(
        Target::Native,
        "ordinary_uses_shadows",
        r#"
use std::root::{WideningMul, mul_wide_u32}

trait Bias {
    fn bias(self) -> u32
}

struct B1 {}
struct B2 {}

impl Bias for B1 {
    fn bias(self) -> u32 { 1 }
}

impl Bias for B2 {
    fn bias(self) -> u32 { 2 }
}

fn read_bias() -> u32 uses (b: Bias) {
    b.bias()
}

#[test]
fn ordinary_shadow_ok() uses (WideningMul) {
    let b1 = B1 {}
    let b2 = B2 {}
    let _ = with (Bias = b1) {
        let before = read_bias()
        let (lo, hi) = mul_wide_u32(3, 4)
        let inside = with (Bias = b2) {
            let _ = mul_wide_u32(lo, hi)
            read_bias()
        }
        let after = read_bias()
        before + inside + after
    }
}
"#,
    );
    assert!(
        ordinary_shadow.is_empty(),
        "expected ordinary `with` shadowing to succeed, got: {ordinary_shadow:?}"
    );

    // 4. Absent root capability is rejected.
    let absent_root = check(
        Target::Wasm,
        "absent_root",
        r#"
use std::root::mul_wide_u32

#[test]
fn missing_widening_mul() {
    let _ = mul_wide_u32(3, 4)
}
"#,
    );
    assert!(
        !absent_root.is_empty(),
        "expected error when `WideningMul` is absent"
    );

    // 5. Cross-target `Host` and `Evm` in non-effect param, return, struct field, and local positions.
    let host_positions = check(
        Target::Wasm,
        "cross_target_host_positions",
        r#"
use std::native::Host as NativeHost
use std::gpu::Host as GpuHost
use std::evm::effects::Evm

struct BadField {
    h: NativeHost,
}

fn bad_param(_ h: NativeHost) {}
fn bad_evm_param(_ e: Evm) {}
fn bad_ret() -> GpuHost { core::panic() }
"#,
    );
    assert!(
        host_positions
            .iter()
            .filter(|h| h.starts_with("error[3-0101]:"))
            .count()
            >= 4,
        "expected at least 4 root-provider value-position errors, got: {host_positions:?}"
    );

    // 6. Ambiguous (`NeedsConfirmation`) root trait effect is rejected on entry.
    let ambig_root = check(
        Target::Native,
        "ambiguous_root_effect",
        r#"
use std::native::Host

trait Ambig<T> {}
impl Ambig<u32> for Host {}
impl Ambig<u64> for Host {}

#[test]
fn ambiguous_entry() uses (a: Ambig<_>) {}
"#,
    );
    assert!(
        !ambig_root.is_empty(),
        "expected ambiguous root trait effect to be rejected"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_gpu_u64_gate() {
    let check_gpu = |name: &str, content: &str| -> Vec<String> {
        let mut db = DriverDataBase::default();
        db.compilation_settings()
            .set_target(&mut db)
            .to(Target::Gpu);
        let path = format!(
            "{}/fixtures/ty_check/__virtual_gpu_{name}.fe",
            env!("CARGO_MANIFEST_DIR")
        );
        error_headlines(&mut db, &path, content)
    };

    // 1. Bare `u64` struct field, param, return, literal, cast, and operator are rejected on GPU.
    let bare_u64 = check_gpu(
        "bare_u64",
        r#"
struct BadStruct {
    x: u64,
}

const BAD_CONST: u64 = 1

fn bad_sig(_ a: u64) -> u64 {
    a + 1
}

fn bad_ops(_ a: u32, _ b: u32) -> u32 {
    let x: u64 = (a as u64) * (b as u64)
    let _ = 42u64
    x.downcast_truncate()
}
"#,
    );
    assert!(
        bare_u64.iter().any(|h| h.starts_with("error[3-0102]:"))
            && bare_u64.iter().any(|h| h.starts_with("error[8-0169]:")),
        "expected GPU `u64` type (3-0102) and body (8-0169) errors, got: {bare_u64:?}"
    );

    // 2. Helper declaring `uses (std::root::U64)` is accepted in isolation on GPU,
    //    but a GPU entry cannot request `std::root::U64` (not provided by `std::gpu::Host`).
    let helper_ok = check_gpu(
        "u64_helper_ok",
        r#"
use std::root::U64

fn add64(_ a: u64, _ b: u64) -> u64 uses (U64) {
    a + b
}
"#,
    );
    assert!(
        helper_ok.is_empty(),
        "expected helper with `uses (std::root::U64)` to typecheck on GPU, got: {helper_ok:?}"
    );

    let entry_u64_rejected = check_gpu(
        "u64_entry_rejected",
        r#"
use std::root::U64

#[test]
fn gpu_entry_needs_u64() uses (U64) {}
"#,
    );
    assert!(
        !entry_u64_rejected.is_empty(),
        "expected GPU entry requesting `U64` to be rejected"
    );

    // 3. GPU entry using `WideningMul` succeeds without `u64`, and cannot access `std::io::Stdout`.
    let gpu_widening_ok = check_gpu(
        "widening_ok",
        r#"
use std::root::{WideningMul, mul_wide_u32}

#[test]
fn gpu_mul_ok() uses (WideningMul) {
    let (lo, hi) = mul_wide_u32(3, 4)
    let _ = lo + hi
}
"#,
    );
    assert!(
        gpu_widening_ok.is_empty(),
        "expected GPU `WideningMul` entry to succeed, got: {gpu_widening_ok:?}"
    );

    let gpu_no_stdout = check_gpu(
        "no_stdout",
        r#"
use std::io::Stdout

#[test]
fn gpu_cannot_use_stdout() uses (out: mut Stdout) {}
"#,
    );
    assert!(
        !gpu_no_stdout.is_empty(),
        "expected GPU entry requesting `std::io::Stdout` to be rejected"
    );

    // 4. `std::root::NativeMul32` is gated out on `Target::Gpu`.
    let gpu_native_mul = check_gpu(
        "native_mul_gated",
        r#"
fn gpu_u64_via_native_mul(_ a: u32, _ b: u32) -> (u32, u32) {
    std::root::NativeMul32::mul_wide(a, b)
}
"#,
    );
    assert!(
        !gpu_native_mul.is_empty(),
        "expected `std::root::NativeMul32` to be unavailable on GPU"
    );

    // 5. Non-operator `u64` calls, written generic type args (`size_of<u64>()`),
    //    `const` bodies, associated-type projections, `TypeAlias`, assoc types,
    //    and `where` bounds are all rejected individually on `Target::Gpu`.
    let check_gpu_full = |name: &str, content: &str| -> String {
        let mut db = DriverDataBase::default();
        db.compilation_settings()
            .set_target(&mut db)
            .to(Target::Gpu);
        let path = format!(
            "{}/fixtures/ty_check/__virtual_gpu_{name}.fe",
            env!("CARGO_MANIFEST_DIR")
        );
        diagnostics(&mut db, &path, content)
    };
    let gpu_cases: &[(&str, &str, &str, usize)] = &[
        (
            "bypass_call",
            "use core::hash::fold_hash\nuse core::num_intrinsics::checked_add_u64\nfn f() { let _ = checked_add_u64(fold_hash(1u32), fold_hash(2u32)) }\n",
            "checked_add_u64",
            1,
        ),
        (
            "bypass_size_of",
            "fn f() -> usize { core::ptr::size_of<u64>() }\n",
            "size_of<u64>",
            1,
        ),
        (
            "bypass_const_body",
            "const N: usize = core::ptr::size_of<u64>()\n",
            "const N: usize",
            1,
        ),
        ("bypass_type_alias", "type MyU64 = u64\n", "type MyU64", 1),
        (
            "bypass_assoc_and_struct_proj",
            "trait Wrap { type T }\nstruct K {}\nimpl Wrap for K { type T = u64 }\n\nstruct Sneaky { x: K::T }\n",
            "struct Sneaky",
            2,
        ),
        (
            "bypass_enum_proj",
            "trait Wrap { type T }\nstruct K {}\nimpl Wrap for K { type T = u64 }\n\nenum SneakyEnum { A(K::T) }\n",
            "enum SneakyEnum",
            2,
        ),
        (
            "bypass_where_bound",
            "trait HasArg<X> {}\nfn bad_where<T>() where T: HasArg<u64> {}\n",
            "fn bad_where",
            1,
        ),
        (
            "bypass_generic_adt_proj",
            "trait Wrap { type T }\nstruct K {}\nimpl Wrap for K { type T = u64 }\n\nstruct Boxed<T: Wrap> { x: T::T }\nfn f(_ b: Boxed<K>) {}\n",
            "fn f(_ b: Boxed<K>)",
            2,
        ),
        (
            "bypass_transitive_generic_adt_proj",
            "trait Wrap { type T }\nstruct K {}\nimpl Wrap for K { type T = u64 }\n\nstruct Inner<U: Wrap> { x: U::T }\nstruct Outer<T: Wrap> { inner: Inner<T> }\nfn f(_ o: Outer<K>) {}\n",
            "fn f(_ o: Outer<K>)",
            2,
        ),
    ];
    for &(case_name, src, expected_site, min_blocks) in gpu_cases {
        let diag_text = check_gpu_full(case_name, src);
        let gpu_blocks: Vec<String> = diag_blocks(&diag_text)
            .into_iter()
            .filter(|b| b.starts_with("error[3-0102]:") || b.starts_with("error[8-0169]:"))
            .collect();
        assert!(
            gpu_blocks.len() >= min_blocks && gpu_blocks.iter().any(|b| b.contains(expected_site)),
            "expected at least {min_blocks} GPU `u64` error block(s) (3-0102 or 8-0169) with a block pointing at `{expected_site}` for case `{case_name}`, got:\n{diag_text}"
        );
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn diag_blocks(diag_text: &str) -> Vec<String> {
    let mut blocks: Vec<String> = Vec::new();
    for line in diag_text.lines() {
        let starts_diag = line.starts_with("error[")
            || line.starts_with("warning[")
            || line.starts_with("bug[")
            || line.starts_with("note[");
        if starts_diag {
            blocks.push(line.to_string());
        } else if let Some(current) = blocks.last_mut() {
            current.push('\n');
            current.push_str(line);
        }
    }
    blocks
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_v2_soundness_regressions() {
    let check = |target: Target, name: &str, content: &str| -> Vec<String> {
        let mut db = DriverDataBase::default();
        db.compilation_settings().set_target(&mut db).to(target);
        let path = format!(
            "{}/fixtures/ty_check/__virtual_v2_{name}.fe",
            env!("CARGO_MANIFEST_DIR")
        );
        error_headlines(&mut db, &path, content)
    };

    // 1. Local `mod std` cannot shadow canonical `std::root::RootOnlySeal` or
    //    hijack target root provider resolution.
    let mod_std_shadow = check(
        Target::Native,
        "mod_std_shadow",
        r#"
use std::root::{WideningMul, mul_wide_u32}

mod shadowed {
    use super::{WideningMul, mul_wide_u32}

    mod std {
        pub mod root {
            pub trait RootOnlySeal {}
        }
        pub mod native {
            pub struct Host {}
        }
    }

    struct Ordinary {}
    impl std::root::RootOnlySeal for Ordinary {}

    trait LocalEff {
        fn ping(self) -> u32
    }
    impl LocalEff for Ordinary {
        fn ping(self) -> u32 { 1 }
    }

    fn read_local() -> u32 uses (e: LocalEff) { e.ping() }

    #[test]
    fn ordinary_not_falsely_rejected() {
        let o = Ordinary {}
        let _ = with (o) { read_local() }
    }

    #[test]
    fn real_root_still_rejected_under_local_mod_std() uses (w: WideningMul) {
        let _ = with (w) { mul_wide_u32(1, 2) }
    }
}
"#,
    );
    assert_eq!(
        mod_std_shadow
            .iter()
            .filter(|h| h.starts_with("error[8-0168]:"))
            .count(),
        1,
        "expected exactly 1 `8-0168` (on real `w`, not on `Ordinary` implementing local `mod std` trait); got: {mod_std_shadow:?}"
    );

    // 2. Keyed `with (Host = h)` is rejected with `8-0168`, and generic
    //    value-arg smuggling `consume(h)` is rejected with `3-0101`.
    let host_keyed_and_smuggle = check(
        Target::Native,
        "host_keyed_and_smuggle",
        r#"
use std::native::Host

fn consume<T>(_ x: T) {}

#[test]
fn bad_host_uses() uses (h: Host) {
    consume(h)
    let _ = with (Host = h) { 1u32 }
}
"#,
    );
    assert!(
        host_keyed_and_smuggle
            .iter()
            .any(|h| h.starts_with("error[3-0101]:")),
        "expected `3-0101` for generic `consume(h)`, got: {host_keyed_and_smuggle:?}"
    );
    assert!(
        host_keyed_and_smuggle
            .iter()
            .any(|h| h.starts_with("error[8-0168]:")),
        "expected `8-0168` for keyed `with (Host = h)`, got: {host_keyed_and_smuggle:?}"
    );

    // 3. `Host` behind a type alias or associated type projection is rejected.
    let host_projections = check(
        Target::Native,
        "host_projections",
        r#"
use std::native::Host

type MyHost = Host

trait Wrap {
    type T
}
struct K {}
impl Wrap for K {
    type T = Host
}
struct Sneaky {
    h: K::T,
}
"#,
    );
    assert!(
        host_projections
            .iter()
            .filter(|h| h.starts_with("error[3-0101]:"))
            .count()
            >= 3,
        "expected `3-0101` on type alias, assoc type, and projected struct field; got: {host_projections:?}"
    );

    // 4. Generic ADT instantiation with projected `Target::RootEffect` (`Wrap<EvmTarget>`)
    //    is rejected on non-EVM targets (`[P2-1]`).
    let generic_adt_root = check(
        Target::Wasm,
        "generic_adt_evm_target",
        r#"
use core::contracts::Target
use std::evm::EvmTarget

struct Wrap<T: Target> {
    x: T::RootEffect,
}

fn takes_wrap(_ w: Wrap<EvmTarget>) {}
"#,
    );
    assert!(
        generic_adt_root
            .iter()
            .any(|h| h.starts_with("error[3-0101]:")),
        "expected `3-0101` on instantiated `Wrap<EvmTarget>`, got: {generic_adt_root:?}"
    );

    // 4b. Transitive generic ADT forwarding (`Outer<T> { inner: Inner<T> }` where
    //     `Inner<U> { x: U::RootEffect }`) instantiated as `Outer<EvmTarget>` is
    //     rejected on non-EVM targets.
    let transitive_adt_root = check(
        Target::Wasm,
        "transitive_generic_adt_evm_target",
        r#"
use core::contracts::Target
use std::evm::EvmTarget

struct Inner<U: Target> {
    x: U::RootEffect,
}

struct Outer<T: Target> {
    inner: Inner<T>,
}

fn takes_outer(_ o: Outer<EvmTarget>) {}
"#,
    );
    assert!(
        transitive_adt_root
            .iter()
            .any(|h| h.starts_with("error[3-0101]:")),
        "expected `3-0101` on transitive `Outer<EvmTarget>`, got: {transitive_adt_root:?}"
    );

    // 4c. Distinct instantiations of the same generic ADT (`Chain<A> -> *Chain<B>`
    //     where `A` holds a dummy host and `B` holds `EvmTarget::RootEffect`)
    //     are both visited because `active` keys by instantiated `TyId`,
    //     not `AdtDef` alone.
    let same_adt_distinct_inst = {
        let mut db = DriverDataBase::default();
        db.compilation_settings()
            .set_target(&mut db)
            .to(Target::Wasm);
        let path = format!(
            "{}/fixtures/ty_check/__virtual_v2_chain_distinct_inst.fe",
            env!("CARGO_MANIFEST_DIR")
        );
        diagnostics(
            &mut db,
            &path,
            r#"
use core::contracts::{ContractHost, Target}
use core::ptr::MemSpan
use std::abi::Sol
use std::evm::{CallData, EvmTarget}

struct DummyHost {}
impl ContractHost for DummyHost {
    type Input = CallData
    type InitInput = CallData
    fn input(self) -> Self::Input { loop {} }
    fn init_input<F>(mut self, _: F) -> ref Self::InitInput { loop {} }
    fn create_contract<F>(mut self, _: F) -> ! { loop {} }
    fn abort(self) -> ! { loop {} }
    fn return_bytes(self, data: MemSpan) -> ! { loop {} }
}

struct DummyTarget {}
impl Target for DummyTarget {
    type RootEffect = DummyHost
    type DefaultAbi = Sol
}

trait Step {
    type Next: Step
    type Tgt: Target
}

struct B {}
struct A {}

impl Step for B {
    type Next = B
    type Tgt = EvmTarget
}

impl Step for A {
    type Next = B
    type Tgt = DummyTarget
}

struct Chain<S: Step> {
    head: <S::Tgt as Target>::RootEffect,
    next: *Chain<S::Next>,
}

fn takes_chain(_ c: Chain<A>) {}
"#,
        )
    };
    let chain_blocks = diag_blocks(&same_adt_distinct_inst);
    // An unconstrained sequence of associated types has no finite shape
    // proof. The concrete A -> B -> B cycle does, and exposes the provider.
    assert_eq!(chain_blocks.len(), 2, "{same_adt_distinct_inst}");
    assert!(
        chain_blocks.iter().any(|block| block
            .starts_with("error[3-0099]: runtime shape traversal limit exceeded")
            && block.contains("next: *Chain<S::Next>")),
        "{same_adt_distinct_inst}"
    );
    assert!(
        chain_blocks
            .iter()
            .any(|block| block.starts_with("error[3-0101]:")
                && block.contains("fn takes_chain(_ c: Chain<A>)")),
        "{same_adt_distinct_inst}"
    );

    // 4d. Polymorphic recursion (`Grow<T> -> *Grow<(T, T)>`) terminates cleanly
    //     under `PROJECTION_DEPTH_LIMIT` / `PROJECTION_WORK_LIMIT` with
    //     cycle-safe memoization and emits no `3-0101` error.
    let poly_rec = check(
        Target::Wasm,
        "poly_recursion_terminates",
        r#"
struct Grow<T> {
    next: *Grow<(T, T)>,
}

fn takes_grow(_ g: Grow<u32>) {}
"#,
    );
    assert!(
        !poly_rec.iter().any(|h| h.starts_with("error[3-0101]:")),
        "expected no `3-0101` on `Grow<u32>`, got: {poly_rec:?}"
    );

    // 4e. 9-struct acyclic diamond DAG (`2^8` paths through `S1..S8` plus a
    //     top-level `bad: u64` sibling field on `S0`) must not exhaust the
    //     walk budget or skip `bad: u64` on `Target::Gpu`.
    let diamond_dag_diags = {
        let mut db = DriverDataBase::default();
        db.compilation_settings()
            .set_target(&mut db)
            .to(Target::Gpu);
        let path = format!(
            "{}/fixtures/ty_check/__virtual_v2_diamond_dag_gpu.fe",
            env!("CARGO_MANIFEST_DIR")
        );
        diagnostics(
            &mut db,
            &path,
            r#"
struct S8 { x: u32 }
struct S7 { a: S8, b: S8 }
struct S6 { a: S7, b: S7 }
struct S5 { a: S6, b: S6 }
struct S4 { a: S5, b: S5 }
struct S3 { a: S4, b: S4 }
struct S2 { a: S3, b: S3 }
struct S1 { a: S2, b: S2 }

struct S0 { a: S1, bad: u64 }

fn takes_s0(_ s: S0) {}
"#,
        )
    };
    let diamond_blocks = diag_blocks(&diamond_dag_diags);
    assert!(
        diamond_blocks
            .iter()
            .any(|b| b.starts_with("error[3-0102]:") && b.contains("fn takes_s0(_ s: S0)")),
        "expected `3-0102` diagnostic block on `fn takes_s0(_ s: S0)` for 9-struct diamond DAG, got:\n{diamond_dag_diags}"
    );

    // 4f. Wide acyclic struct with more than 256 fields (`f0..f259: u32`,
    //     followed by `bad: u64`) must still catch `bad: u64` on `Target::Gpu`.
    let wide_struct_diags = {
        let mut db = DriverDataBase::default();
        db.compilation_settings()
            .set_target(&mut db)
            .to(Target::Gpu);
        let path = format!(
            "{}/fixtures/ty_check/__virtual_v2_wide_struct_gpu.fe",
            env!("CARGO_MANIFEST_DIR")
        );
        let mut src = String::from("struct Wide {\n");
        for i in 0..260 {
            src.push_str(&format!("    f{i}: u32,\n"));
        }
        src.push_str("    bad: u64,\n}\n\nfn takes_wide(_ w: Wide) {}\n");
        diagnostics(&mut db, &path, &src)
    };
    let wide_blocks = diag_blocks(&wide_struct_diags);
    assert!(
        wide_blocks
            .iter()
            .any(|b| b.starts_with("error[3-0102]:") && b.contains("fn takes_wide(_ w: Wide)")),
        "expected `3-0102` diagnostic block on `fn takes_wide(_ w: Wide)` for 261-field struct, got:\n{wide_struct_diags}"
    );

    // 5. User `impl Trait for Evm` method compiles cleanly on `Target::Evm` (`[P2-2]`).
    let evm_user_impl = check(
        Target::Evm,
        "evm_user_impl",
        r#"
use std::evm::effects::Evm

trait Ping {
    fn ping(self) -> u256
}

impl Ping for Evm {
    fn ping(self) -> u256 { 7 }
}

#[test]
fn call_ping() uses (p: Ping) {
    let _ = p.ping()
}
"#,
    );
    assert!(
        evm_user_impl.is_empty(),
        "expected user `impl Ping for Evm` to typecheck cleanly on EVM, got: {evm_user_impl:?}"
    );

    // 6. Substitution transparency: `<NativeHost as WideningMul>::Provider` in a
    //    generic type argument is allowed because its normalized projection is
    //    `NativeMul32`, not `Host` (`[P2-3]`).
    let proj_transparency = check(
        Target::Native,
        "projection_transparency",
        r#"
use std::native::Host as NativeHost
use std::root::{NativeMul32, WideningMul}

trait Tag {
    fn tag() -> u32
}
impl Tag for NativeMul32 {
    fn tag() -> u32 { 1 }
}

fn tag_of<P: Tag>() -> u32 {
    P::tag()
}

#[test]
fn direct_projection_arg_ok() {
    let _ = tag_of<<NativeHost as WideningMul>::Provider>()
}
"#,
    );
    assert!(
        proj_transparency.is_empty(),
        "expected `<NativeHost as WideningMul>::Provider` to be allowed via substitution transparency, got: {proj_transparency:?}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
fn root_diagnostics(target: Target, source: &str) -> String {
    let mut db = DriverDataBase::default();
    db.compilation_settings().set_target(&mut db).to(target);
    diagnostics(
        &mut db,
        concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/root_boundary.fe"),
        source,
    )
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_deep_gated_leaf() {
    for depth in [63, 64, 65] {
        let ty = format!("{}u64{}", "[".repeat(depth), "; 1]".repeat(depth));
        let errors = root_diagnostics(Target::Gpu, &format!("fn deep(_ value: {ty}) {{}}"));
        assert!(errors.contains("error[3-0102]"), "{depth}: {errors}");
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_discarded_values() {
    for expr in ["[h; 0]", "[h; 1]", "[h; 2]", "[h]", "(h,)", "h", "{ h }"] {
        let errors = root_diagnostics(
            Target::Native,
            &format!(
                "use std::native::Host\n#[test]\nfn probe() uses (h: Host) {{\n{expr}\n()\n}}"
            ),
        );
        assert!(errors.contains("error[3-0101]"), "{expr}: {errors}");
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_contract_policy() {
    let errors = root_diagnostics(Target::Gpu, "contract WrongTarget {}");
    assert!(
        errors.contains("contracts require the EVM target"),
        "{errors}"
    );
    let errors = root_diagnostics(
        Target::Evm,
        "struct Empty {}\ncontract C uses (e: Empty) {}",
    );
    assert!(errors.contains("error[8-0054]"), "{errors}");
    let errors = root_diagnostics(
        Target::Evm,
        "struct Empty {}\n#[contract_runtime(M)]\nfn runtime() uses (e: mut Empty) {}",
    );
    assert!(errors.contains("error[8-0153]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_missing_provider() {
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Native);
    db.workspace().update(
        &mut db,
        Url::parse("builtin-std:/src/native.fe").unwrap(),
        String::new(),
    );
    let errors = diagnostics(
        &mut db,
        concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/missing_root.fe"),
        "trait Request {}\n#[test]\nfn probe() uses (r: Request) {}",
    );
    assert!(
        errors.contains("cannot resolve the root provider"),
        "{errors}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_hidden_provider() {
    let errors = root_diagnostics(
        Target::Native,
        "use std::root::WideningMul\nfn consume<T>(_ x: T) {}\nfn probe() uses (w: WideningMul) { consume(w) }",
    );
    assert!(errors.contains("error[3-0101]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_implied_capability() {
    let errors = root_diagnostics(
        Target::Gpu,
        "use std::root::U64\ntrait Wide: U64 {}\nfn probe(_ x: u64) -> u64 uses (Wide) { x }",
    );
    assert!(errors.is_empty(), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_ordinary_entry_provider() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::native::Host
trait Ping {}
impl Ping for Host {}
fn consume<T>(_ x: T) {}
#[test]
fn probe() uses (p: Ping) { consume(p) }
"#,
    );
    assert!(errors.contains("error[3-0101]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_delegate_self() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::native::Host
use std::root::WideningMul
trait Delegate { fn run(self) -> (u32, u32) }
impl Delegate for Host {
    fn run(self) -> (u32, u32) { self.mul_wide(1, 2) }
}
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_const_generics() {
    let errors = root_diagnostics(
        Target::Gpu,
        "struct Buffer<const N: u64> {}\nfn probe<const N: u64>() {}",
    );
    assert_eq!(errors.matches("error[3-0102]").count(), 2, "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_generic_default() {
    let errors = root_diagnostics(
        Target::Gpu,
        "fn width<T = u64>() -> usize { core::ptr::size_of<T>() }\nfn probe() -> usize { width() }",
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_effect_type() {
    let errors = root_diagnostics(Target::Gpu, "fn probe() uses (x: u64) {}");
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_entry_row() {
    let source = r#"
use std::root::U64
trait Handles { uses E }
struct Stage {}
impl Handles for Stage { uses E = (U64) }
#[test]
fn probe() uses (<Stage as Handles>::E) {}
"#;
    let errors = root_diagnostics(Target::Gpu, source);
    assert!(errors.contains("error[8-0153]"), "{errors}");
    let native = root_diagnostics(Target::Native, source);
    assert!(native.is_empty(), "{native}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_trait_effect_type() {
    let errors = root_diagnostics(
        Target::Gpu,
        "trait Request<T> {}\nfn probe() uses (r: Request<u64>) {}",
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_capability_row() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use std::root::U64
trait Handles { uses E }
struct Stage {}
impl Handles for Stage { uses E = (U64) }
fn helper(_ x: u64) -> u64 uses (<Stage as Handles>::E) { x }
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_row_argument() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
trait Handles { uses E }
struct Stage<T> {}
impl<T> Handles for Stage<T> { uses E = (x: T) }
fn helper() uses (<Stage<u64> as Handles>::E) {}
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_phantom_and_impl() {
    let errors = root_diagnostics(
        Target::Gpu,
        "struct Marker<T> {}\nfn probe(_ x: Marker<u64>) {}\ntrait Tag {}\nimpl Tag for u64 {}",
    );
    for site in ["fn probe", "impl Tag"] {
        assert!(
            diag_blocks(&errors)
                .iter()
                .any(|block| block.starts_with("error[3-0102]") && block.contains(site)),
            "{errors}"
        );
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_predicate_and_row_subjects() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use std::root::WideningMul
trait Handles { uses E }
struct Stage<T> {}
impl<T> Handles for Stage<T> { uses E = (WideningMul) }
fn row() uses (<Stage<u64> as Handles>::E) {}
fn bound<T>() where (T, u64): Copy {}
"#,
    );
    for site in ["fn row", "fn bound"] {
        assert!(
            diag_blocks(&errors)
                .iter()
                .any(|block| block.starts_with("error[3-0102]") && block.contains(site)),
            "{errors}"
        );
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_erased_alias_argument() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
type Ignore<T> = u8
fn probe(_ x: Ignore<u64>) {}
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_associated_row_definition() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
trait Handles { uses E }
struct Stage<T> {}
impl<T: UnsignedAbs> Handles for Stage<T> { uses E = (x: T::Output) }
struct Pipeline {}
impl Handles for Pipeline { uses E = (<Stage<i64> as Handles>::E) }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_associated_constant_receiver() {
    let errors = root_diagnostics(
        Target::Gpu,
        "use core::num::IntWord\nfn mask() -> u256 { u64::MASK }",
    );
    assert!(errors.contains("error[8-0169]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_associated_function_receiver() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
trait Tag { fn tag() -> u32 }
impl<T> Tag for T { fn tag() -> u32 { 0 } }
fn probe() -> u32 { u64::tag() }
"#,
    );
    assert!(errors.contains("error[8-0169]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_explicit_delegation() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::native::Host
use std::root::WideningMul
trait Delegate { fn run(self) -> (u32, u32) }
impl Delegate for Host {
    fn run(self) -> (u32, u32) { WideningMul::mul_wide(self, 1, 2) }
}
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_declared_shape() {
    let errors = root_diagnostics(
        Target::Gpu,
        "trait Has { shape Step }\nstruct S {}\nimpl Has for S { shape Step = (own u64, own u32) }",
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_declared_signature() {
    let errors = root_diagnostics(
        Target::Native,
        "use std::native::Host\nstruct Marker<T> {}\ntrait Example { fn probe(_ x: Marker<Host>) }",
    );
    assert!(errors.contains("error[3-0101]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_phantom_provider_alias() {
    let errors = root_diagnostics(
        Target::Native,
        "use std::native::Host\nstruct Marker<T> {}\ntype Hidden = Marker<Host>\nfn probe(_ x: Hidden) {}",
    );
    assert!(errors.contains("error[3-0101]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_entry_manual_target() {
    for effects in ["", " uses (std::root::WideningMul)"] {
        let errors = root_diagnostics(
            Target::Gpu,
            &format!("#[contract_runtime(M)]\nfn runtime(){effects} {{}}"),
        );
        assert!(
            errors.contains("contracts require the EVM target"),
            "{errors}"
        );
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_function_reference() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
trait Tag { fn tag() -> u32 }
impl<T> Tag for T { fn tag() -> u32 { 0 } }
fn apply<F: Fn() -> u32>(_ f: F) -> u32 uses (F::E) { f() }
fn probe() -> u32 { apply(u64::tag) }
"#,
    );
    assert!(errors.contains("error[8-0169]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_higher_kinded_argument() {
    let errors = root_diagnostics(Target::Gpu, "type Alias<F: * -> *> = F<u64>");
    assert!(errors.contains("error[3-0102]"), "{errors}");
    let errors = root_diagnostics(
        Target::Native,
        "use std::native::Host\nstruct Wrapper<F: * -> *> { x: F<Host> }",
    );
    assert!(errors.contains("error[3-0101]"), "{errors}");
}
