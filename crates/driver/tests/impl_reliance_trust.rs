//! In-process trust gate tests for `unsafe impl` reliance and implicit drops.

use std::{fs, path::Path};

use common::{
    InputDb,
    stdlib::{HasBuiltinCore, HasBuiltinStd},
};
use fe_driver::{DriverDataBase, init_ingot};
use tempfile::TempDir;
use url::Url;

fn write(path: &Path, content: &str) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, content).unwrap();
}

fn new_db() -> DriverDataBase {
    let mut db = DriverDataBase::default();
    db.initialize_builtin_core();
    db.initialize_builtin_std();
    db
}

fn trust_diagnostics(db: &DriverDataBase, ingot: common::ingot::Ingot<'_>) -> String {
    let hir_diags = db.run_on_ingot(ingot);
    assert!(
        hir_diags.is_empty(),
        "unexpected HIR diagnostics:\n{}",
        hir_diags.format_diags(db)
    );
    let mir_diags = db.mir_diagnostics_for_ingot(ingot);
    db.format_complete_diagnostics(&mir_diags)
}

fn setup_vendor(root: &Path) {
    write(
        &root.join("t/fe.toml"),
        "[ingot]\nname = \"t\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("t/src/lib.fe"),
        "\
pub unsafe trait PodM { fn tag(self) -> u256 }
pub unsafe trait PodE {}
pub unsafe trait Checked {
    fn a(self)
    fn b(self) -> u256 { 1 }
}
pub unsafe trait HasK { const K: u256 = 7 }
pub trait Wide: PodM {}
pub fn peek_m<T: PodM>(_ t: T) -> u256 { 1 }
pub fn peek_w<T: Wide>(_ t: T) -> u256 { 1 }
pub trait Show2 { fn show2(self) -> u256 }
impl<T: PodM> Show2 for T { fn show2(self) -> u256 { 7 } }
pub fn show2_it<T: Show2>(_ t: T) -> u256 { t.show2() }
pub unsafe trait HasK2 {
    const K: u256 = 7
    fn m(self)
}
pub fn read_k2<T: HasK2>() -> u256 { T::K }
pub fn charge2() -> u256 uses (p: PodM) { 1 }
pub fn peek_e<T: PodE>(_ t: T) -> u256 { 1 }
pub trait SafeWithAssoc { type Assoc: PodE }
pub fn peek_assoc<S: SafeWithAssoc>(_ s: S) -> u256 { 1 }
pub trait HasRow { uses Row }
pub fn run_row<H: HasRow>() -> u256 uses H::Row { 1 }
pub struct ConcreteRowHolder {}
impl HasRow for ConcreteRowHolder { uses Row = (p: PodE) }
pub trait Runner {
    uses E
    fn go(self) -> u256 uses E { 1 }
}
pub struct R {}
impl Runner for R { uses E = (p: PodE) }
pub struct Bounded<T: PodE> { pub inner: T }
pub type Aliased<T: PodE> = u256
pub struct SafePodE {}
unsafe impl PodE for SafePodE {}
pub type AliasedPodE<T: PodE> = SafePodE
pub type ChainedAliased<T> = Aliased<T>
pub type DiamondAliased<T> = (Aliased<T>, Aliased<T>)
pub trait Proj { type Out }
pub trait Proj2 {
    type Good
    type Out
}
pub struct NeedEq<T: Proj2<Out = u256>> { pub inner: T }
pub type AliasedEq<T: Proj2<Out = u256>> = u256
pub trait SafeSuper: Proj2<Out = u256> {}
pub fn peek_safe_super<T: SafeSuper>(_ t: T) -> u256 { 1 }
pub fn effect_eq() -> u256 uses (p: Proj2<Out = u256>) { 1 }
pub trait Safe {}
pub fn peek_safe<T: Safe>(_ t: T) -> u256 { 1 }
pub trait HasRow2 {
    uses Row
    uses GoodRow
}
pub fn run_row2<H: HasRow2>() -> u256 uses H::Row { 1 }
pub fn run_good_row2<H: HasRow2>() -> u256 uses H::GoodRow { 1 }
pub trait SplicedRunner {
    uses Row
    fn run(self) -> u256 uses Row
}
",
    );

    write(
        &root.join("u/fe.toml"),
        "[ingot]\nname = \"u\"\nversion = \"0.1.0\"\n\n[dependencies]\nt = { path = \"../t\" }\n",
    );
    write(
        &root.join("u/src/lib.fe"),
        "\
pub struct X {}
unsafe impl t::PodM for X { fn tag(self) -> u256 { 0 } }
impl t::Wide for X {}

pub struct EvilE {}
unsafe impl t::PodE for EvilE {}

pub struct Evil2 {}
unsafe impl t::Checked for Evil2 { fn a(self) {} }

pub struct K2 {}
unsafe impl t::HasK2 for K2 { fn m(self) {} }

pub struct KO {}
unsafe impl t::HasK for KO { const K: u256 = 5 }

pub struct EvilAssocHolder {}
impl t::SafeWithAssoc for EvilAssocHolder { type Assoc = EvilE }

pub struct ProjKey {}
impl t::Proj for ProjKey { type Out = EvilE }

pub unsafe trait ProjUnsafe { type Out }
pub struct ProjUnsafeKey {}
unsafe impl ProjUnsafe for ProjUnsafeKey { type Out = u256 }

pub struct ProjWrapper {}
impl t::Proj2 for ProjWrapper {
    type Good = u256
    type Out = <ProjUnsafeKey as ProjUnsafe>::Out
}
impl t::SafeSuper for ProjWrapper {}

pub struct WrapEq<T> { pub inner: T }
impl<T: t::Proj2<Out = u256>> t::Safe for WrapEq<T> {}

pub struct AliasedAssocHolder {}
impl t::SafeWithAssoc for AliasedAssocHolder {
    type Assoc = t::AliasedPodE<EvilE>
}

pub trait ProjDefault {
    type Good = u256
    type Out = <ProjUnsafeKey as ProjUnsafe>::Out
}
pub struct DefaultProjKey {}
impl ProjDefault for DefaultProjKey {}

pub trait ProjDefaultSibling {
    type Good = u256
    type A = <ProjUnsafeKey as ProjUnsafe>::Out
    type B = A
}
pub struct DefaultSiblingKey {}
impl ProjDefaultSibling for DefaultSiblingKey {}

pub struct AliasedRowHolder {}
impl t::HasRow2 for AliasedRowHolder {
    uses Row = (x: t::Aliased<EvilE>)
    uses GoodRow = (y: u256)
}

pub struct SplicedRowHolder {}
impl t::SplicedRunner for SplicedRowHolder {
    uses Row = (x: t::Aliased<EvilE>)
    fn run(self) -> u256 uses Row { 1 }
}

use core::ops::Drop
pub struct SafeDropReliesOnUnsafeImpl {}
impl Drop for SafeDropReliesOnUnsafeImpl {
    fn drop(own self) {
        let _ = t::peek_e(EvilE {})
    }
}
pub fn mk_safe_drop() -> SafeDropReliesOnUnsafeImpl { SafeDropReliesOnUnsafeImpl {} }

pub fn safe_value() -> u256 { 42 }
",
    );
}

fn check_app(root: &Path, name: &str, allow_u: bool, app_src: &str) -> String {
    let app_dir = root.join(name);
    let u_dep = if allow_u {
        "u = { path = \"../u\", allow_unsafe = true }"
    } else {
        "u = { path = \"../u\" }"
    };
    write(
        &app_dir.join("fe.toml"),
        &format!(
            "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\nt = {{ path = \"../t\", allow_unsafe = true }}\n{u_dep}\n"
        ),
    );
    write(&app_dir.join("src/lib.fe"), app_src);

    let url = Url::from_directory_path(&app_dir).unwrap();
    let mut db = new_db();
    assert!(!init_ingot(&mut db, &url));
    let ingot = db.workspace().containing_ingot(&db, url).expect("app");
    trust_diagnostics(&db, ingot)
}

#[test]
fn unused_and_trusted_unsafe_impls_are_allowed() {
    let temp = TempDir::new().unwrap();
    setup_vendor(temp.path());

    // Unused `unsafe impl`s in `u` require no trust.
    let unused = check_app(
        temp.path(),
        "app_unused",
        false,
        "pub fn entry() -> u256 {\n    let _x = u::X {}\n    u::safe_value()\n}\n",
    );
    assert!(
        unused.is_empty(),
        "unused unsafe impls should pass:\n{unused}"
    );

    // Own `unsafe impl`s require no trust.
    let own = check_app(
        temp.path(),
        "app_own",
        false,
        "pub struct Local {}\nunsafe impl t::PodE for Local {}\npub fn entry() -> u256 { t::peek_e(Local {}) }\n",
    );
    assert!(own.is_empty(), "own unsafe impl should pass:\n{own}");

    // Granting `allow_unsafe = true` on `u` permits relying on its `unsafe impl`s.
    let allowed = check_app(
        temp.path(),
        "app_allowed",
        true,
        "pub fn entry() -> u256 { t::peek_e(u::EvilE {}) + t::peek_m(u::X {}) }\n",
    );
    assert!(
        allowed.is_empty(),
        "trusted unsafe impl should pass:\n{allowed}"
    );
}

#[test]
fn relied_unsafe_impls_are_rejected_across_reliance_shapes() {
    let temp = TempDir::new().unwrap();
    setup_vendor(temp.path());

    let cases: &[(&str, &str, &str)] = &[
        (
            "method_impl",
            "pub fn entry() -> u256 { t::peek_m(u::X {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "default_method",
            "pub fn entry() -> u256 { u::Evil2 {}.b() }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "marker_impl",
            "pub fn entry() -> u256 { t::peek_e(u::EvilE {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "supertrait",
            "pub fn entry() -> u256 { t::peek_w(u::X {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "blanket_condition",
            "pub fn entry() -> u256 { t::show2_it(u::X {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "default_constant",
            "pub fn entry() -> u256 { t::read_k2<u::K2>() }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "overridden_constant",
            "pub fn entry() -> u256 { u::KO::K }\n",
            "call reaches unsafe code in `u`, which is not allowed to use it",
        ),
        (
            "effect_provider",
            "pub fn entry() -> u256 { with (u::X {}) { t::charge2() } }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "effect_row",
            "pub fn entry() -> u256 { with (u::EvilE {}) { t::run_row<t::ConcreteRowHolder>() } }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "default_row_method",
            "pub fn entry() -> u256 { with (u::EvilE {}) { t::R {}.go() } }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_bound",
            "pub fn entry() -> u256 { t::peek_assoc(u::EvilAssocHolder {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_equality",
            "fn peek_eq<S: t::SafeWithAssoc<Assoc = u::EvilE>>(_ s: S) -> u256 { 1 }\n\
             pub fn entry() -> u256 { peek_eq(u::EvilAssocHolder {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "concrete_adt_bound",
            "pub fn entry() -> u256 {\n    let _b = t::Bounded { inner: u::EvilE {} }\n    1\n}\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "type_alias_bound",
            "pub fn entry() -> t::Aliased<u::EvilE> { 1 }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "written_projection",
            "pub fn entry() -> <u::ProjUnsafeKey as u::ProjUnsafe>::Out { 1 }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_type_def_unbounded_projection",
            "pub fn entry() -> <u::ProjWrapper as t::Proj2>::Out { 1 }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_type_def_bounded_alias",
            "pub fn entry() -> u256 { t::peek_assoc(u::AliasedAssocHolder {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_type_default_projection",
            "pub fn entry() -> <u::DefaultProjKey as u::ProjDefault>::Out { 1 }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_effect_row_alias",
            "pub fn entry() -> u256 { with (1) { t::run_row2<u::AliasedRowHolder>() } }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "chained_type_alias",
            "pub fn entry() -> t::ChainedAliased<u::EvilE> { 1 }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "diamond_type_alias",
            "pub fn entry() -> t::DiamondAliased<u::EvilE> { (1, 2) }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "safe_drop_relying_on_unsafe_impl",
            "pub fn entry() -> u256 {\n    let _d = u::mk_safe_drop()\n    1\n}\n",
            "relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "root_own_unsafe_plus_untrusted_impl",
            "pub fn entry() -> u256 {\n    let x = unsafe { 1 }\n    x + t::peek_e(u::EvilE {})\n}\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_eq_concrete_adt_bound",
            "pub fn entry() -> u256 {\n    let _n = t::NeedEq { inner: u::ProjWrapper {} }\n    1\n}\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_eq_type_alias_bound",
            "pub fn entry() -> t::AliasedEq<u::ProjWrapper> { 1 }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_eq_supertrait",
            "pub fn entry() -> u256 { t::peek_safe_super(u::ProjWrapper {}) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_eq_effect_provider",
            "pub fn entry() -> u256 { with (u::ProjWrapper {}) { t::effect_eq() } }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_eq_impl_where_clause",
            "pub fn entry() -> u256 { t::peek_safe(u::WrapEq { inner: u::ProjWrapper {} }) }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "assoc_type_default_bare_sibling",
            "pub fn entry() -> <u::DefaultSiblingKey as u::ProjDefaultSibling>::B { 1 }\n",
            "body relies on an `unsafe impl` that `u` wrote",
        ),
        (
            "impl_method_spliced_assoc_effect_row",
            "pub fn entry() -> u256 { with (1) { u::SplicedRowHolder {}.run() } }\n",
            "call relies on an `unsafe impl` that `u` wrote",
        ),
    ];

    for &(name, src, expected) in cases {
        let diags = check_app(temp.path(), name, false, src);
        assert!(
            diags.contains(expected),
            "{name}: expected `{expected}`, got:\n{diags}"
        );
    }

    // Precision: unrelated unused associated types and unused effect rows on
    // the same impl or trait must not be falsely denied.
    let allowed_precision_cases: &[(&str, &str)] = &[
        (
            "unused_sibling_assoc_type_def",
            "pub fn entry() -> <u::ProjWrapper as t::Proj2>::Good { 1 }\n",
        ),
        (
            "unused_sibling_assoc_type_default",
            "pub fn entry() -> <u::DefaultProjKey as u::ProjDefault>::Good { 1 }\n",
        ),
        (
            "unused_sibling_bare_default",
            "pub fn entry() -> <u::DefaultSiblingKey as u::ProjDefaultSibling>::Good { 1 }\n",
        ),
        (
            "unused_sibling_assoc_effect_row",
            "pub fn entry() -> u256 { with (1) { t::run_good_row2<u::AliasedRowHolder>() } }\n",
        ),
    ];
    for &(name, src) in allowed_precision_cases {
        let diags = check_app(temp.path(), name, false, src);
        assert!(
            diags.is_empty(),
            "{name}: unused sibling member should pass, got:\n{diags}"
        );
    }
}

#[test]
fn implicit_drops_are_judged_for_untrusted_unsafe_drop_impls() {
    let temp = TempDir::new().unwrap();
    let root = temp.path();

    write(
        &root.join("u_drop/fe.toml"),
        "[ingot]\nname = \"u_drop\"\nversion = \"0.1.0\"\n",
    );
    write(
        &root.join("u_drop/src/lib.fe"),
        "\
use core::ops::Drop
pub struct WD {}
impl Drop for WD {
    fn drop(own self) {
        unsafe {}
    }
}
pub fn mk_wd() -> WD { WD {} }

pub struct WE {}
impl Drop for WE {
    fn drop(own self) {
        unsafe {}
    }
}
pub fn mk_we() -> WE { WE {} }

pub struct WF {}
impl Drop for WF {
    fn drop(own self) {
        unsafe {}
    }
}
pub fn mk_wf() -> WF { WF {} }
",
    );

    let check_drop = |name: &str, allow: bool, src: &str| {
        let dir = root.join(name);
        let dep = if allow {
            "u_drop = { path = \"../u_drop\", allow_unsafe = true }"
        } else {
            "u_drop = { path = \"../u_drop\" }"
        };
        write(
            &dir.join("fe.toml"),
            &format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\n{dep}\n"),
        );
        write(&dir.join("src/lib.fe"), src);
        let url = Url::from_directory_path(&dir).unwrap();
        let mut db = new_db();
        assert!(!init_ingot(&mut db, &url));
        let ingot = db.workspace().containing_ingot(&db, url).expect("app");
        trust_diagnostics(&db, ingot)
    };

    let denied = check_drop(
        "drop_denied",
        false,
        "\
use u_drop::{WD, WE, WF, mk_wd, mk_we, mk_wf}
pub struct Holder { pub w: WE }
pub fn drop_direct() { let _d = mk_wd() }
pub fn drop_holder() { let _h = Holder { w: mk_we() } }
pub fn drop_array() { let _pair = [mk_wf(), mk_wf()] }
",
    );
    assert_eq!(
        denied
            .matches("call reaches unsafe code in `u_drop`, which is not allowed to use it")
            .count(),
        3,
        "expected one trust error per implicit drop scope:\n{denied}"
    );

    let empty_array = check_drop(
        "drop_empty",
        false,
        "use u_drop::WD\npub fn drop_empty() { let _empty: [WD; 0] = [] }\n",
    );
    assert!(
        empty_array.is_empty(),
        "empty array drop should not trigger trust error:\n{empty_array}"
    );

    let allowed = check_drop(
        "drop_allowed",
        true,
        "use u_drop::mk_wd\npub fn drop_direct() { let _d = mk_wd() }\n",
    );
    assert!(
        allowed.is_empty(),
        "allowed Drop impl should pass:\n{allowed}"
    );
}
