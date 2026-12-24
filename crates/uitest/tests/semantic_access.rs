use common::{InputDb, compilation::Target};
use driver::DriverDataBase;
use salsa::Setter;
use test_utils::{fixture_shards, fixtures::Fixture, snap_test};
use url::Url;

#[cfg(target_arch = "wasm32")]
use test_utils::url_utils::UrlExt;

fixture_shards!(
    semantic_access,
    concat!(env!("CARGO_MANIFEST_DIR"), "/fixtures/semantic_access"),
    "**/*.fe",
    DriverDataBase::default,
    run_semantic_access,
);

fn run_semantic_access(db: &mut DriverDataBase, fixture: &Fixture) {
    snap_test!(
        diagnostics(db, fixture.path(), fixture.content()),
        fixture.path()
    );
}

/// The diagnostics of a program checked as a standalone file: its HIR
/// errors, or else its semantic access errors.
fn diagnostics(db: &mut DriverDataBase, path: &str, content: &str) -> String {
    let file = db.workspace().touch(
        db,
        Url::from_file_path(path).expect("path should be absolute"),
        Some(content.to_string()),
    );
    let top_mod = db.top_mod(file);
    let hir = db.run_on_top_mod(top_mod);
    if hir.has_errors(db) {
        hir.format_diags(db)
    } else {
        let diags = db.mir_diagnostics_for_top_mod(top_mod);
        db.format_complete_diagnostics(&diags)
    }
}

// A variadic call reads its extra arguments, which only native code makes.
#[cfg(not(target_arch = "wasm32"))]
#[test]
fn native_variadic_extras_are_read() {
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fixtures/native/variadic_access.fe"
    );
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Native);
    let diags = diagnostics(
        &mut db,
        path,
        include_str!("../fixtures/native/variadic_access.fe"),
    );
    snap_test!(diags, path);
}

#[cfg(target_family = "wasm")]
mod wasm {
    use super::*;
    use dir_test::{Fixture, dir_test};
    use test_utils::url_utils::UrlExt;
    use wasm_bindgen_test::wasm_bindgen_test;

    #[dir_test(
        dir: "$CARGO_MANIFEST_DIR/fixtures/semantic_access",
        glob: "*.fe",
        postfix: "wasm"
    )]
    #[dir_test_attr(
        #[wasm_bindgen_test]
    )]
    fn run_semantic_access(fixture: Fixture<&str>) {
        let mut db = DriverDataBase::default();
        let file = db.workspace().touch(
            &mut db,
            <Url as UrlExt>::from_file_path_lossy(fixture.path()),
            Some(fixture.content().to_string()),
        );

        let top_mod = db.top_mod(file);
        db.mir_diagnostics_for_top_mod(top_mod);
    }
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
fn target_root_abilities_forwarded_provider() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::native::Host
trait Ping {}
impl Ping for Host {}
fn consume<T>(_ x: T) {}
fn helper() uses (p: Ping) { consume(p) }
#[test]
fn probe() uses (p: Ping) { helper() }
"#,
    );
    assert!(
        errors.contains("error[3-0101]") && errors.contains("consume(p)"),
        "{errors}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_generic_receiver() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::native::Host
trait Leak { fn leak(self) }
fn consume<T>(_ x: T) {}
impl<T> Leak for T { fn leak(self) { consume(self) } }
#[test]
fn probe() uses (h: Host) { h.leak() }
"#,
    );
    assert!(
        errors.contains("error[3-0101]") && errors.contains("consume(self)"),
        "{errors}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_result() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
fn helper<T: UnsignedAbs>(_ x: T) { let _ = x.unsigned_abs() }
#[test]
fn probe() { helper<i64>(1) }
"#,
    );
    assert!(
        errors.contains("error[3-0102]") && errors.contains("x.unsigned_abs()"),
        "{errors}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_argument() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
fn width<T: UnsignedAbs>() -> usize { core::ptr::size_of<T::Output>() }
#[test]
fn probe() { let _ = width<i64>() }
"#,
    );
    assert!(
        errors.contains("error[3-0102]") && errors.contains("size_of<T::Output>"),
        "{errors}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_const() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
const fn width<T: UnsignedAbs>() -> usize { core::ptr::size_of<T::Output>() }
const N: usize = width<i64>()
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_pattern() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
fn helper<T: UnsignedAbs>() { let unused: T::Output }
#[test]
fn probe() { helper<i64>() }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_host_argument() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::native::Host
trait Inspect { fn inspect(self) -> usize }
impl<T> Inspect for T { fn inspect(self) -> usize { core::ptr::size_of<T>() } }
#[test]
fn probe() uses (h: Host) { let _ = h.inspect() }
"#,
    );
    assert!(
        errors.contains("error[3-0101]") && errors.contains("size_of<T>"),
        "{errors}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_effect_key() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
trait Request<T> {}
struct Provider {}
impl<T> Request<T> for Provider {}
fn helper<T: UnsignedAbs>() uses (r: Request<T::Output>) {}
#[test]
fn probe() { with (Provider {}) { helper<i64>() } }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_associated_call() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
struct Marker<X> {}
impl<X> Marker<X> { fn run() {} }
fn helper<T: UnsignedAbs>() { Marker<T::Output>::run() }
#[test]
fn probe() { helper<i64>() }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_predicate() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
fn helper<T: UnsignedAbs>() where T::Output: Copy {}
#[test]
fn probe() { helper<i64>() }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_signature() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
use std::root::U64
fn sink<T: UnsignedAbs>(_ x: T::Output) {}
fn probe(_ x: u64) uses (U64) { sink<i64>(x) }
"#,
    );
    assert!(
        errors.contains("error[3-0102]") && errors.contains("fn sink"),
        "{errors}"
    );
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_projection_sibling() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
type Ignore<T> = u8
fn width<A: UnsignedAbs, B: UnsignedAbs>() -> usize {
    core::ptr::size_of<(A::Output, Ignore<B::Output>)>()
}
#[test]
fn probe() { let _ = width<i32, i64>() }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_specialized_signature_alias() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
type Ignore<T> = u8
fn helper<T: UnsignedAbs>(_ x: Ignore<T::Output>) {}
#[test]
fn probe() { helper<i64>(0) }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_explicit_signature_argument() {
    let errors = root_diagnostics(
        Target::Native,
        "use std::native::Host\nstruct Marker<T> {}\nfn probe(_ x: Marker<Host>) {}",
    );
    assert!(errors.contains("error[3-0101]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_instance_unkeyed() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::native::Host
trait Ping {}
impl Ping for Host {}
fn helper() uses (p: Ping) { with (p) {} }
#[test]
fn probe() uses (p: Ping) { helper() }
"#,
    );
    assert!(errors.contains("error[8-0168]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_instance_effect_alias() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
type Ignore<T> = u8
trait Request<T> {}
struct Provider {}
impl<T> Request<T> for Provider {}
fn helper<T: UnsignedAbs>() uses (r: Request<Ignore<T::Output>>) {}
#[test]
fn probe() { with (Provider {}) { helper<i64>() } }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_erased_predicate() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
type Ignore<T> = u8
trait Request<T> {}
impl Request<u8> for i64 {}
fn helper<T: UnsignedAbs>() where T: Request<Ignore<T::Output>> {}
#[test]
fn probe() { helper<i64>() }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_erased_binding() {
    let errors = root_diagnostics(
        Target::Gpu,
        r#"
use core::num::UnsignedAbs
type Ignore<T> = u8
trait Request { type Item }
struct Provider {}
impl Request for Provider { type Item = u8 }
fn helper<T: UnsignedAbs>() uses (r: Request<Item = Ignore<T::Output>>) {}
#[test]
fn probe() { with (Provider {}) { helper<i64>() } }
"#,
    );
    assert!(errors.contains("error[3-0102]"), "{errors}");
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn target_root_abilities_entry_mixed_row() {
    let errors = root_diagnostics(
        Target::Native,
        r#"
use std::root::{U64, WideningMul}
trait Handles { uses E }
struct Stage {}
impl Handles for Stage { uses E = (U64) }
#[test]
fn probe() uses (WideningMul, <Stage as Handles>::E) {}
"#,
    );
    assert!(errors.is_empty(), "{errors}");
}
