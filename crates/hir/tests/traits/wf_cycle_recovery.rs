use camino::Utf8PathBuf;
use common::diagnostics::{CompleteDiagnostic, cmp_complete_diagnostics};
use fe_hir::{
    hir_def::TopLevelMod,
    test_db::{HirAnalysisTestDb, initialize_test_analysis_pass},
};

fn diagnostics_for<'db>(
    db: &'db HirAnalysisTestDb,
    top_mod: TopLevelMod<'db>,
) -> Vec<CompleteDiagnostic> {
    let mut manager = initialize_test_analysis_pass();
    let mut diags: Vec<_> = manager
        .run_on_module(db, top_mod)
        .into_iter()
        .map(|diag| diag.to_complete(db))
        .collect();
    diags.sort_by(cmp_complete_diagnostics);
    diags
}

fn check_valid(name: &str, src: &str) {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(name), src);
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

fn check_diags(name: &str, src: &str) -> Vec<CompleteDiagnostic> {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(name), src);
    let (top_mod, _) = db.top_mod(file);
    diagnostics_for(&db, top_mod)
}

#[test]
fn check_ty_wf_self_referential_const_fn_valid() {
    check_valid(
        "wf_cycle_ty_valid.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
const fn count() -> usize {
    let _y: S<u8> = S {}
    1
}
struct S<T> where T: Helper {}
type Trigger = S<u8>
"#,
    );
}

#[test]
fn check_ty_wf_nested_self_referential_const_fn_valid() {
    check_valid(
        "wf_cycle_ty_nested_valid.fe",
        r#"
struct Box<T> {}
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
const fn count() -> usize {
    let _y: S<u8> = S {}
    1
}
struct S<T> where T: Helper {}
type Trigger = Box<S<u8>>
"#,
    );
}

#[test]
fn check_ty_wf_oscillating_ill_formed_converges() {
    let diags = check_diags(
        "wf_cycle_ty_oscillating_ill.fe",
        r#"
struct Box<T> {}
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
struct S<T> where T: Helper {}
const fn count() -> usize {
    let _y: S<u8> = S {}
    let _z: u8 = true
    1
}
type Trigger = Box<S<u8>>
"#,
    );
    assert!(
        !diags.is_empty(),
        "expected diagnostics for ill-formed cycle, got none"
    );
}

#[test]
fn check_trait_inst_wf_struct_ctor_valid() {
    check_valid(
        "wf_cycle_trait_inst_struct_ctor_valid.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
trait Foo<T> where T: Helper {}
impl Foo<u8> for u8 {}
struct Trigger<X: Foo<u8>>()
const fn count() -> usize {
    let _t = Trigger<u8>()
    1
}
"#,
    );
}

#[test]
fn check_trait_inst_wf_struct_ctor_oscillating_ill_formed() {
    let diags = check_diags(
        "wf_cycle_trait_inst_struct_ctor_ill.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
trait Foo<T> where T: Helper {}
struct Trigger<X: Foo<u8>>()
const fn count() -> usize {
    let _t = Trigger<u8>()
    1
}
"#,
    );
    assert!(
        diags
            .iter()
            .any(|d| d.message == "trait bound is not satisfied"),
        "expected unsatisfied trait bound, got: {diags:#?}"
    );
}

#[test]
fn check_trait_inst_wf_enum_ctor_valid() {
    check_valid(
        "wf_cycle_trait_inst_enum_ctor_valid.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
trait Foo<T> where T: Helper {}
impl Foo<u8> for u8 {}
enum Trigger<X: Foo<u8>> {
    A(),
}
const fn count() -> usize {
    let _t = Trigger<u8>::A()
    1
}
"#,
    );
}

#[test]
fn check_trait_inst_wf_outer_struct_ctor_valid() {
    check_valid(
        "wf_cycle_trait_inst_outer_struct_ctor_valid.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
trait Outer<A> {}
impl<A> Outer<A> for u8 {}
struct S<T> where T: Helper {}
struct Trigger<X: Outer<S<u8>>>()
const fn count() -> usize {
    let _t = Trigger<u8>()
    1
}
"#,
    );
}

#[test]
fn check_trait_inst_wf_where_clause_valid() {
    check_valid(
        "wf_cycle_trait_inst_where_valid.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X where X: Need<{ count() }> {}
trait Foo<T> where T: Helper {}
impl Foo<u8> for u8 {}
struct Trigger<X>() where X: Foo<u8>
const fn count() -> usize {
    let _t = Trigger<u8>()
    1
}
"#,
    );
}

#[test]
fn check_trait_inst_wf_anon_const_oscillating_ill_formed() {
    let diags = check_diags(
        "wf_cycle_trait_inst_anon_osc_ill.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X
where
    X: Need<{
        let _t = Trigger<u8>()
        1
    }>,
{}
trait Foo<T> where T: Helper {}
struct Trigger<X: Foo<u8>>()
"#,
    );
    assert!(
        diags
            .iter()
            .any(|d| d.message == "trait bound is not satisfied"),
        "expected unsatisfied trait bound, got: {diags:#?}"
    );
}

#[test]
fn check_trait_inst_wf_anon_const_valid() {
    check_valid(
        "wf_cycle_trait_inst_anon_osc_valid.fe",
        r#"
trait Need<const N: usize> {}
impl Need<1> for u8 {}
trait Helper {}
impl<X> Helper for X
where
    X: Need<{
        let _t = Trigger<u8>()
        1
    }>,
{}
trait Foo<T> where T: Helper {}
impl Foo<u8> for u8 {}
struct Trigger<X: Foo<u8>>()
"#,
    );
}
