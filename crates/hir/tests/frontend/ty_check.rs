use std::path::Path;

use common::diagnostics::{CompleteDiagnostic, cmp_complete_diagnostics};
use fe_hir::analysis::ty::{
    ty_check::{check_contract_recv_arm_body, check_func_body},
    ty_def::{Kind, TyId},
};
use fe_hir::hir_def::{Expr, Partial, TopLevelMod};
use fe_hir::span::LazySpan;
use fe_hir::test_db::{HirAnalysisTestDb, initialize_test_analysis_pass};
use salsa::Setter;
use test_utils::{fixture_shards, fixtures::Fixture, snap_test};

fixture_shards!(
    ty_check_standalone,
    concat!(env!("CARGO_MANIFEST_DIR"), "/test_files/ty_check"),
    "**/*.fe",
    HirAnalysisTestDb::default,
    ty_check_standalone,
);

fn ty_check_standalone(db: &mut HirAnalysisTestDb, fixture: &Fixture) {
    let path = Path::new(fixture.path());
    let file_name = path.file_name().and_then(|file| file.to_str()).unwrap();
    let file = db.new_stand_alone(file_name.into(), fixture.content());
    let (top_mod, mut prop_formatter) = db.top_mod(file);

    db.assert_no_diags(top_mod);

    for &func in top_mod.all_funcs(db) {
        if let Some(body) = func.body(db) {
            let typed_body = &check_func_body(db, func).1;
            collect_body_props(db, body, typed_body, &mut prop_formatter);
        }
    }

    for &contract in top_mod.all_contracts(db) {
        let recvs = contract.recvs(db);
        for (recv_idx, recv) in recvs.data(db).iter().enumerate() {
            for (arm_idx, arm) in recv.arms.data(db).iter().enumerate() {
                let typed_body =
                    &check_contract_recv_arm_body(db, contract, recv_idx as u32, arm_idx as u32).1;
                collect_body_props(db, arm.body, typed_body, &mut prop_formatter);
            }
        }
    }

    let res = prop_formatter.finish(db);
    snap_test!(res, fixture.path());
}

#[test]
fn never_type_is_not_type_applicable() {
    let db = HirAnalysisTestDb::default();
    let never = TyId::never(&db);

    assert!(matches!(never.kind(&db), Kind::Star));
    assert!(never.applicable_ty(&db).is_none());
}

#[test]
fn never_for_iterator_reports_type_must_be_known() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "never_for_iterator_reports_type_must_be_known.fe".into(),
        r#"
extern {
    fn revert() -> !
}

fn trigger() {
    for x in unsafe { revert() } {}
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);

    assert!(
        diags
            .iter()
            .any(|diag| diag.message == "type must be known"),
        "{diags:#?}"
    );
    assert!(
        !diags
            .iter()
            .any(|diag| diag.message == "`Collection` needs to be implemented for !"),
        "{diags:#?}"
    );
}

#[test]
fn invalid_const_fn_body_diagnostics_do_not_panic_during_const_eval() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "invalid_const_fn_body_diagnostics_do_not_panic_during_const_eval.fe".into(),
        r#"
const fn invalid_const() -> usize {
    pass
    missing_value
}

struct NeedsConst<const N: usize> {}

fn trigger() {
    let _x: NeedsConst<{ invalid_const() }>
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);

    assert!(
        diagnostics_contain(&diags, "undefined variable `pass`"),
        "{diags:#?}"
    );
    assert!(
        diagnostics_contain(&diags, "undefined variable `missing_value`"),
        "{diags:#?}"
    );
    assert!(!diagnostics_contain(&diags, "const eval"), "{diags:#?}");
}

#[test]
fn int_literal_to_pointer_cast_is_rejected() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "int_literal_to_pointer_cast_is_rejected.fe".into(),
        r#"
fn trigger() -> *u256 {
    0x40 as *u256
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);

    assert!(
        diagnostics_contain(&diags, "cannot cast `{integer}` to `*u256` with `as`"),
        "{diags:#?}"
    );
}

#[test]
fn nested_pointer_syntax_lowers_both_pointer_layers() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "nested_pointer_syntax_lowers_both_pointer_layers.fe".into(),
        r#"
fn deref_once(value: **u256) -> *u256 {
    unsafe { *value }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}
#[test]
fn mutable_method_receivers_reject_immutable_owned_places() {
    for receiver in ["self.counter", "counter", "counters[0]"] {
        let source = format!(
            "struct Counter {{ value: u256 }}\n\
             impl Counter {{ fn increment(mut self) {{ self.value += 1 }} }}\n\
             struct Wrapper {{ counter: Counter }}\n\
             impl Wrapper {{\n\
                 fn invalid(own self, counter: own Counter, counters: own [Counter; 1]) {{\n\
                     {receiver}.increment()\n\
                 }}\n\
             }}"
        );
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("immutable_method_receiver.fe".into(), &source);
        let (top_mod, _) = db.top_mod(file);
        let diags = diagnostics_for(&db, top_mod);
        assert!(
            diagnostics_contain(&diags, "cannot borrow"),
            "{source}\n{diags:#?}"
        );
        assert_eq!(diags.len(), 1, "{source}\n{diags:#?}");
        assert!(!diagnostics_contain(&diags, "var"), "{diags:#?}");
        assert!(!diagnostics_contain(&diags, "normalized"), "{diags:#?}");
    }
}

#[test]
fn mutable_method_receivers_allow_mutable_places_and_temporaries() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "mutable_method_receiver.fe".into(),
        r#"
struct Counter { value: u256 }
impl Counter { fn increment(mut self) { self.value += 1 } }
struct Wrapper { counter: Counter }
impl Wrapper {
    fn valid(var own self) { self.counter.increment() }
}
fn make() -> Counter { Counter { value: 0 } }
fn valid(var counter: own Counter, pointer: *Counter) {
    counter.increment()
    unsafe { (*pointer).increment() }
    make().increment()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}
#[test]
fn pointer_equality_uses_the_eq_trait() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "pointer_equality_uses_the_eq_trait.fe".into(),
        r#"
fn equal<T>(_ lhs: T, _ rhs: T) -> bool where T: core::ops::Eq {
    lhs == rhs
}

fn trigger(lhs: *u256, rhs: *u256) -> bool {
    equal(lhs, rhs) && lhs != rhs
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn pointer_impl_methods_preserve_view_mode_after_trait_substitution() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "pointer_impl_methods_preserve_view_mode_after_trait_substitution.fe".into(),
        r#"
trait Same<T = Self> {
    fn same(self, _ other: T) -> bool
}

impl<T> Same for *T {
    fn same(self, _ other: *T) -> bool {
        false
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn pointer_equality_requires_matching_pointee_types() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "pointer_equality_requires_matching_pointee_types.fe".into(),
        r#"
fn trigger(lhs: *u8, rhs: *u256) -> bool {
    lhs == rhs
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);

    assert!(
        diagnostics_contain(&diags, "expected `*u8`, but `*u256` is given"),
        "{diags:#?}"
    );
}

#[test]
fn oversized_type_size_is_rejected() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "oversized_type_size_is_rejected.fe".into(),
        r#"
fn trigger() -> u256 {
    core::size_of<[[u256; 0x80000000]; 0x80000000]>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);

    assert!(
        diagnostics_contain(&diags, "type is too large"),
        "{diags:#?}"
    );
}

#[test]
fn const_array_oob_write_is_rejected() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "const_array_oob_write_is_rejected.fe".into(),
        r#"
fn trigger() {
    var x: [u256; 3] = [10; 3]
    x[5] = 1
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);

    assert!(
        diagnostics_contain(&diags, "index `5` is out of bounds for array of length `3`"),
        "{diags:#?}"
    );
}

#[test]
fn generic_operator_ambiguity_preserves_checked_candidates() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "generic_operator_ambiguity_preserves_checked_candidates.fe".into(),
        r#"
use core::ops::Add

struct Box<T> {
    value: T,
}

impl<T: Copy> Copy for Box<T> {}

impl<T> Box<T> {
    fn new(value: T) -> Box<T> {
        Box { value: value }
    }
}

impl<T: Copy> Add for Box<T> {
    fn add(own self, _ other: own Box<T>) -> Box<T> {
        self
    }
}

impl<T: Copy> Add<T> for Box<T> {
    fn add(own self, _ other: own T) -> Box<T> {
        self + Box::new(value: other)
    }
}

fn probe() -> u256 {
    let box: Box<u256> = Box::new(value: 1)
    (box + 2).value
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn operator_selection_prunes_unsatisfied_blanket_impls() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "operator_selection_prunes_unsatisfied_blanket_impls.fe".into(),
        r#"
use core::ops::Add

trait Marker {}

struct S {
    value: u256,
}

impl Copy for S {}

impl Add for S {
    fn add(own self, _ other: own S) -> S {
        self
    }
}

impl<T: Marker> Add for T {
    fn add(own self, _ other: own T) -> T {
        self
    }
}

fn probe() -> u256 {
    let s = S { value: 1 }
    (s + s).value
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn trait_answer_cutoff_does_not_commit_a_deduplicated_partial_type() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "trait_answer_cutoff_does_not_commit_a_deduplicated_partial_type.fe".into(),
        r#"
trait Pick<T> {}

struct Subject {}
struct A {}
struct B {}

impl Pick<A> for Subject {}
impl Pick<A> for Subject {}
impl Pick<B> for Subject {}

extern {
    fn todo() -> !
}

fn pick<T, U: Pick<T>>(_value: U) -> T {
    unsafe { todo() }
}

fn probe(subject: Subject) {
    let _value = pick(subject)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let probe = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "probe")
        })
        .expect("missing `probe` function");
    let body = probe.body(&db).expect("missing `probe` body");
    let call = body
        .exprs(&db)
        .keys()
        .find(|expr| matches!(expr.data(&db, body), Partial::Present(Expr::Call(..))))
        .expect("missing `pick` call");
    let typed_body = &check_func_body(&db, probe).1;

    assert!(
        typed_body.expr_ty(&db, call).has_var(&db),
        "a truncated answer set must not determine the call's return type"
    );
}

#[test]
fn trait_answer_cutoff_commits_after_fallback_proves_one_instance() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "trait_answer_cutoff_commits_after_fallback_proves_one_instance.fe".into(),
        r#"
trait Pick<T> {}

struct Subject {}
struct A {}

impl Pick<A> for Subject {}
impl Pick<A> for Subject {}
impl Pick<A> for Subject {}

extern {
    fn todo() -> !
}

fn pick<T, U: Pick<T>>(_value: U) -> T {
    unsafe { todo() }
}

fn probe(subject: Subject) {
    let _value = pick(subject)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let probe = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "probe")
        })
        .expect("missing `probe` function");
    let body = probe.body(&db).expect("missing `probe` body");
    let call = body
        .exprs(&db)
        .keys()
        .find(|expr| matches!(expr.data(&db, body), Partial::Present(Expr::Call(..))))
        .expect("missing `pick` call");
    let call_ty = check_func_body(&db, probe).1.expr_ty(&db, call);

    assert_eq!(
        call_ty.pretty_print(&db).to_string(),
        "A",
        "a saturated fallback with one distinct instance should determine the return type",
    );
}

#[test]
fn incomplete_single_answer_does_not_commit_inference() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "incomplete_single_answer_does_not_commit_inference.fe".into(),
        r#"
trait Pick<T> {}

struct Subject {}
struct A {}
struct Wrap<T> {}

impl Pick<A> for Subject {}
impl<SelfT, T> Pick<T> for SelfT
where
    Wrap<SelfT>: Pick<T>
{}

extern {
    fn todo() -> !
}

fn pick<T, U: Pick<T>>(_value: U) -> T {
    unsafe { todo() }
}

fn probe(subject: Subject) {
    let _value = pick(subject)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let probe = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "probe")
        })
        .expect("missing `probe` function");
    let body = probe.body(&db).expect("missing `probe` body");
    let call = body
        .exprs(&db)
        .keys()
        .find(|expr| matches!(expr.data(&db, body), Partial::Present(Expr::Call(..))))
        .expect("missing `pick` call");
    let call_ty = check_func_body(&db, probe).1.expr_ty(&db, call);

    assert!(
        call_ty.has_var(&db),
        "a partial answer from a depth-limited solve must not determine the return type",
    );
}

#[test]
fn incomplete_cutoff_fallback_does_not_commit_inference() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "incomplete_cutoff_fallback_does_not_commit_inference.fe".into(),
        r#"
trait Pick<T> {}

struct Subject {}
struct A {}
struct Wrap<T> {}

impl Pick<A> for Subject {}
impl Pick<A> for Subject {}
impl<SelfT, T> Pick<T> for SelfT
where
    Wrap<SelfT>: Pick<T>
{}

extern {
    fn todo() -> !
}

fn pick<T, U: Pick<T>>(_value: U) -> T {
    unsafe { todo() }
}

fn probe(subject: Subject) {
    let _value = pick(subject)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let probe = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "probe")
        })
        .expect("missing `probe` function");
    let body = probe.body(&db).expect("missing `probe` body");
    let call = body
        .exprs(&db)
        .keys()
        .find(|expr| matches!(expr.data(&db, body), Partial::Present(Expr::Call(..))))
        .expect("missing `pick` call");
    let call_ty = check_func_body(&db, probe).1.expr_ty(&db, call);

    assert!(
        call_ty.has_var(&db),
        "an incomplete distinct-instance fallback must not determine the return type",
    );
}

#[test]
fn diverging_match_arm_does_not_fix_the_result_type_to_never() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "diverging_match_arm_does_not_fix_the_result_type_to_never.fe".into(),
        r#"
enum E {
    A,
    B,
}

fn probe(e: E) -> u256 {
    let value = match e {
        E::A => { return 0 }
        E::B => { 1 }
    }
    value + 1
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn option_map_should_infer_the_inner_type_from_closure() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "option_map_should_infer_the_inner_type_from_closure.fe".into(),
        r#"
use core::option
use core::functional::Fn
struct Doubler {}
impl Fn(own u256) -> u256 for Doubler { fn call(self, _ x: own u256) -> u256 { x * 2 } }

fn map_no_annotation() {
    let n = Option::Some(42)
    let m = n.map(Doubler {})
    assert!(m.unwrap() == 84)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn bound_inferred_call_result_is_usable_without_a_binding() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "bound_inferred_call_result_is_usable_without_a_binding.fe".into(),
        r#"
trait Pick<T> {}

struct Subject {}
struct Picker {}

impl Pick<u256> for Subject {}

extern {
    fn todo() -> !
}

fn pick<T, U: Pick<T>>(_ value: U) -> T {
    unsafe { todo() }
}

impl Picker {
    fn pick<T, U: Pick<T>>(self, _ value: U) -> T {
        unsafe { todo() }
    }
}

fn probe() -> u256 {
    let value = pick(Subject {}) + 1
    assert!(value == 1)
    let picker = Picker {}
    picker.pick(Subject {}) + 1
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    db.assert_no_diags(top_mod);
}

#[test]
fn eagerly_solved_bound_resolves_the_recorded_projection() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "eagerly_solved_bound_resolves_the_recorded_projection.fe".into(),
        r#"
trait Pick<T> {}
trait HasOutput {
    type Output
}

struct Subject {}
struct A {}
struct B {}
struct Picker {}

// Two implementors keep `T: HasOutput` from determining `T` on its own, so
// `T::Output` is still an unresolved projection when the call is recorded.
impl HasOutput for A {
    type Output = u256
}
impl HasOutput for B {
    type Output = bool
}

impl Pick<A> for Subject {}

extern {
    fn todo() -> !
}

fn pick<T: HasOutput, U: Pick<T>>(_ value: U) -> T::Output {
    unsafe { todo() }
}

impl Picker {
    fn pick<T: HasOutput, U: Pick<T>>(self, _ value: U) -> T::Output {
        unsafe { todo() }
    }
}

fn probe() {
    let _value = pick(Subject {})
    let picker = Picker {}
    let _method_value = picker.pick(Subject {})
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let probe = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "probe")
        })
        .expect("missing `probe` function");
    let body = probe.body(&db).expect("missing `probe` body");
    let call = body
        .exprs(&db)
        .keys()
        .find(|expr| matches!(expr.data(&db, body), Partial::Present(Expr::Call(..))))
        .expect("missing `pick` call");
    let method_call = body
        .exprs(&db)
        .keys()
        .find(|expr| matches!(expr.data(&db, body), Partial::Present(Expr::MethodCall(..))))
        .expect("missing `picker.pick` call");
    let typed_body = &check_func_body(&db, probe).1;

    assert_eq!(
        typed_body.expr_ty(&db, call).pretty_print(&db).to_string(),
        "u256",
        "solving `Subject: Pick<T>` at the call site must also resolve the recorded \
         `T::Output`, which folding the unification table alone cannot do",
    );
    assert_eq!(
        typed_body
            .expr_ty(&db, method_call)
            .pretty_print(&db)
            .to_string(),
        "u256",
        "a method call resolved without deferral must resolve its recorded \
         `T::Output` the same way a free function call does",
    );
}

#[test]
fn deferred_method_projection_is_retyped_after_bounds_are_solved() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "deferred_method_projection_is_retyped_after_bounds_are_solved.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Pick<T> {}
trait HasOutput {
    type Output
}

struct A {}
struct B {}
struct Subject {}

// Two implementors keep `P: HasOutput` from determining `P` on its own, so
// `P::Output` is still an unresolved projection when the method resolves.
impl HasOutput for A {
    type Output = u256
}
impl HasOutput for B {
    type Output = bool
}

impl Pick<A> for Subject {}

struct S {}

// Two implementors of `Foo` make `s.foo(..)` ambiguous during the body pass,
// so the call is deferred until `resolve_deferred`. The marker argument, not
// the return type, is what picks the candidate: a concrete expected type
// cannot unify against `P::Output` while `P` is still open.
trait Foo<M> {
    fn foo<P: HasOutput, Q: Pick<P>>(self, _ marker: M, _ value: Q) -> P::Output
}

impl Foo<u8> for S {
    fn foo<P: HasOutput, Q: Pick<P>>(self, _ marker: u8, _ value: Q) -> P::Output {
        unsafe { todo() }
    }
}

impl Foo<bool> for S {
    fn foo<P: HasOutput, Q: Pick<P>>(self, _ marker: bool, _ value: Q) -> P::Output {
        unsafe { todo() }
    }
}

fn probe() {
    let s = S {}
    let _value = s.foo(true, Subject {})
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let probe = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "probe")
        })
        .expect("missing `probe` function");
    let body = probe.body(&db).expect("missing `probe` body");
    let call = body
        .exprs(&db)
        .keys()
        .find(|expr| matches!(expr.data(&db, body), Partial::Present(Expr::MethodCall(..))))
        .expect("missing `foo` call");
    let call_ty = check_func_body(&db, probe).1.expr_ty(&db, call);

    assert_eq!(
        call_ty.pretty_print(&db).to_string(),
        "u256",
        "bounds solved while resolving a deferred method must also retype the \
         recorded method call, which folding the unification table alone cannot do",
    );
}

#[test]
fn direct_call_should_not_report_type_mismatch() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "direct_call_should_not_report_type_mismatch.fe".into(),
        r#"
trait Pick<T> {}

trait HasOutput {
    type Output
}

struct A {}
struct B {}
struct Subject {}

impl HasOutput for A {
    type Output = u256
}

impl HasOutput for B {
    type Output = bool
}

impl Pick<A> for Subject {}

extern {
    fn todo() -> !
}

fn pick<T: HasOutput, U: Pick<T>>(_ value: U) -> T::Output {
    unsafe { todo() }
}

fn probe() {
    let _value: u256 = pick(Subject {})
}
"#,
    );

    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn deferred_method_is_resolved_to_the_expected_type() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "deferred_method_is_resolved_to_the_expected_type.fe".into(),
        r#"
trait Pick<T> {}

trait HasOutput {
    type Output
}

struct A {}
struct B {}
struct Subject {}
struct S {}

impl HasOutput for A {
    type Output = u256
}

impl HasOutput for B {
    type Output = bool
}

impl Pick<A> for Subject {}

extern {
    fn todo() -> !
}

trait Foo<M> {
    fn foo<P: HasOutput, Q: Pick<P>>(
        self,
        _ marker: M,
        _ value: Q,
    ) -> P::Output
}

impl Foo<u8> for S {
    fn foo<P: HasOutput, Q: Pick<P>>(
        self,
        _ marker: u8,
        _ value: Q,
    ) -> P::Output {
        unsafe { todo() }
    }
}

impl Foo<bool> for S {
    fn foo<P: HasOutput, Q: Pick<P>>(
        self,
        _ marker: bool,
        _ value: Q,
    ) -> P::Output {
        unsafe { todo() }
    }
}

fn probe() {
    let s = S {}
    let value: u256 = s.foo(true, Subject {})
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn deferred_method_return_mismatch_after_bounds_are_solved_is_diagnosed() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "deferred_method_return_mismatch_after_bounds_are_solved_is_diagnosed.fe".into(),
        r#"
trait Pick<T> {}

trait HasOutput {
    type Output
}

struct A {}
struct B {}
struct Subject {}
struct S {}

impl HasOutput for A {
    type Output = u256
}

impl HasOutput for B {
    type Output = bool
}

impl Pick<B> for Subject {}

extern {
    fn todo() -> !
}

trait Foo<M> {
    fn foo<P: HasOutput, Q: Pick<P>>(
        self,
        _ marker: M,
        _ value: Q,
    ) -> P::Output
}

impl Foo<u8> for S {
    fn foo<P: HasOutput, Q: Pick<P>>(
        self,
        _ marker: u8,
        _ value: Q,
    ) -> P::Output {
        unsafe { todo() }
    }
}

impl Foo<bool> for S {
    fn foo<P: HasOutput, Q: Pick<P>>(
        self,
        _ marker: bool,
        _ value: Q,
    ) -> P::Output {
        unsafe { todo() }
    }
}

fn probe() -> u256 {
    let s = S {}
    s.foo(true, Subject {})
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);

    assert!(
        diagnostics_contain(&diags, "expected `u256`, but `bool` is given"),
        "{diags:#?}",
    );
}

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

fn diagnostics_contain(diags: &[CompleteDiagnostic], needle: &str) -> bool {
    diags.iter().any(|diag| {
        diag.message.contains(needle)
            || diag
                .sub_diagnostics
                .iter()
                .any(|sub_diag| sub_diag.message.contains(needle))
            || diag.notes.iter().any(|note| note.contains(needle))
    })
}

fn collect_body_props<'db>(
    db: &'db HirAnalysisTestDb,
    body: fe_hir::hir_def::Body<'db>,
    typed_body: &fe_hir::analysis::ty::ty_check::TypedBody<'db>,
    prop_formatter: &mut fe_hir::test_db::HirPropertyFormatter<'db>,
) {
    for expr in body.exprs(db).keys() {
        let span = expr.span(body);
        if span.resolve(db).is_none() {
            continue;
        }

        let ty = typed_body.expr_ty(db, expr);
        prop_formatter.push_prop(body.top_mod(db), span.into(), ty.pretty_print(db).clone());
    }

    for pat in body.pats(db).keys() {
        let span = pat.span(body);
        if span.resolve(db).is_none() {
            continue;
        }

        let ty = typed_body.pat_ty(db, pat);
        prop_formatter.push_prop(body.top_mod(db), span.into(), ty.pretty_print(db).clone());
    }
}

#[test]
fn memory_owner_storage_and_allocator_are_private() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "memory_owner_privacy.fe".into(),
        r#"
use core::MemBuffer
fn forge(pointer: *u8) -> MemBuffer {
    MemBuffer { ptr: pointer, len: 64, capacity: 64 }
}
fn expose(buffer: MemBuffer) -> *u8 { buffer.ptr }
fn deallocate(pointer: *u8) { core::ptr::dealloc_raw(pointer) }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    for name in ["ptr", "len", "capacity", "dealloc_raw"] {
        assert!(
            diags
                .iter()
                .any(|diag| diag.message == format!("`{name}` is not visible")),
            "{diags:#?}"
        );
    }
}

#[test]
fn uninhabited_match_exhaustiveness_and_empty_match_never() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "uninhabited_match.fe".into(),
        r#"
use core::result::Result

enum Empty {}
enum AllEmpty {
    A(!),
    B(Empty),
    C(u256, Empty),
}
struct Mixed {
    a: u256,
    b: !,
}

fn match_never(_ x: !) -> u256 {
    let v: u256 = match x {}
    v
}

fn match_empty(_ e: Empty) -> u256 {
    let v: u256 = match e {}
    v
}

fn match_all_empty(_ a: AllEmpty) -> u256 {
    match a {}
}

fn match_mixed(_ m: Mixed) -> u256 {
    match m {}
}

fn match_array(_ arr: [Empty; 3]) -> u256 {
    match arr {}
}

fn match_ref_empty(_ r: ref Empty) -> u256 {
    match r {}
}

fn match_result_omit_err(_ r: Result<Empty, u256>) -> u256 {
    match r {
        Result::Ok(v) => v
    }
}

fn match_result_explicit_err(_ r: Result<Empty, u256>) -> u256 {
    match r {
        Result::Ok(v) => v
        Result::Err(e) => match e {}
    }
}

fn match_result_wildcard_err(_ r: Result<Empty, u256>) -> u256 {
    match r {
        Result::Ok(v) => v
        Result::Err(_) => 0
    }
}

fn match_never_wildcard(_ x: !) -> u256 {
    match x {
        _ => 7
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");

    // Shadowed arms over uninhabited variants must still report unreachable pattern.
    let shadowed = db.new_stand_alone(
        "uninhabited_shadowed.fe".into(),
        r#"
use core::result::Result

enum Empty {}

fn shadowed_err(_ r: Result<Empty, u256>) -> u256 {
    match r {
        Result::Ok(v) => v
        Result::Err(_) => 0
        Result::Err(_) => 1
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(shadowed);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "unreachable pattern"),
        "{diags:#?}"
    );
}

#[test]
fn uninhabited_contract_state_and_clearable() {
    let mut db = HirAnalysisTestDb::default();
    let invalid = db.new_stand_alone(
        "uninhabited_state_invalid.fe".into(),
        r#"
use core::marker::Clearable
use core::result::Result
use std::evm::{StorageMap, TSlot}

enum Empty {}
enum AllEmpty {
    A(!),
    B(Empty),
}
struct Mixed {
    a: u256,
    b: !,
}
enum Flipped {
    Err(Empty),
    Ok(u256),
}

fn require_clearable<T: Clearable>() {}

fn bad_clearable() {
    require_clearable<Empty>()
    require_clearable<!>()
    require_clearable<AllEmpty>()
    require_clearable<Mixed>()
    require_clearable<[Empty; 3]>()
    require_clearable<Flipped>()
}

msg M {
    #[selector = 1]
    Ping -> u256,
}

pub contract Bad {
    mut a: Empty,
    mut b: !,
    mut c: AllEmpty,
    mut d: Mixed,
    mut e: [Empty; 3],
    mut f: Flipped,
    mut g: StorageMap<u256, Empty>,
    mut h: TSlot<Flipped>,
    i: Empty,

    recv M {
        Ping -> u256 { 0 }
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(invalid);
    let diags: Vec<_> = fe_hir::analysis::initialize_analysis_pass()
        .run_on_module(&db, top_mod)
        .into_iter()
        .map(|diag| diag.to_complete(&db))
        .collect();
    for expected in [
        "contract state cannot hold `Empty`",
        "contract state cannot hold `!`",
        "contract state cannot hold `AllEmpty`",
        "contract state cannot hold `Mixed`",
        "contract state cannot hold `[Empty; 3]`",
        "contract state cannot hold `Flipped`",
        "`Empty` doesn't implement `Clearable`",
        "`!` doesn't implement `Clearable`",
        "`AllEmpty` doesn't implement `Clearable`",
        "`Mixed` doesn't implement `Clearable`",
        "`[Empty; 3]` doesn't implement `Clearable`",
        "`Flipped` doesn't implement `Clearable`",
    ] {
        assert!(
            diagnostics_contain(&diags, expected),
            "missing diagnostic `{expected}` in:\n{diags:#?}"
        );
    }

    let valid = db.new_stand_alone(
        "uninhabited_state_valid.fe".into(),
        r#"
use core::marker::Clearable
use core::option::Option
use core::result::Result
use std::evm::{StorageMap, TSlot}

enum Empty {}

fn require_clearable<T: Clearable>() {}

fn ok_clearable() {
    require_clearable<Option<Empty>>()
    require_clearable<Result<Empty, u256>>()
    require_clearable<[Empty; 0]>()
}

msg M {
    #[selector = 1]
    Ping -> u256,
}

pub contract Good {
    mut opt: Option<Empty>,
    mut res: Result<Empty, u256>,
    mut zero_arr: [Empty; 0],
    mut map: StorageMap<u256, Result<Empty, u256>>,
    mut tslot: TSlot<Option<Empty>>,

    recv M {
        Ping -> u256 { 0 }
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(valid);
    let diags: Vec<_> = fe_hir::analysis::initialize_analysis_pass()
        .run_on_module(&db, top_mod)
        .into_iter()
        .map(|diag| diag.to_complete(&db))
        .collect();
    assert!(diags.is_empty(), "{diags:#?}");
}

// The trait solver asks `is_uninhabited` of a `Clearable` goal's type, and
// `is_uninhabited` normalizes that type's fields through the solver: here
// `S<X>: Clearable` needs `X::Out`, whose impl is bounded by `S<X>: Clearable`.
#[test]
fn uninhabited_query_cycle_through_clearable() {
    let mut db = HirAnalysisTestDb::default();
    let source = |out: &str| {
        format!(
            r#"
use core::marker::Clearable
use core::option::Option

trait Tr {{
    type Out
}}

struct S<T: Tr> {{
    f: T::Out,
}}

struct X {{}}

impl Tr for X where S<X>: Clearable {{
    type Out = {out}
}}

fn need<T: Clearable>() {{}}

fn read(_ s: own S<X>) -> S<X> {{
    s
}}

fn clear() {{
    need<S<X>>()
}}

fn matched(_ o: own Option<S<X>>) -> u256 {{
    match o {{
        Option::Some(_) => 1
        Option::None => 0
    }}
}}
"#
        )
    };

    // Under least-fixpoint `tablesolve`, `S<X>: Clearable` requires normalizing
    // `X::Out`, whose impl requires `S<X>: Clearable`, so neither holds without
    // panicking on a Salsa cycle.
    let inhabited = db.new_stand_alone("uninhabited_cycle.fe".into(), &source("u256"));
    let (top_mod, _) = db.top_mod(inhabited);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "`S<X>` doesn't implement `Clearable`"),
        "{diags:#?}"
    );
    assert!(
        diagnostics_contain(&diags, "`X` doesn't implement `Tr`"),
        "{diags:#?}"
    );

    // `S<X>` is clearable only if `X::Out` is `!`, which makes it not
    // clearable, so the bound fails as it would without the query.
    let paradox = db.new_stand_alone("uninhabited_cycle_never.fe".into(), &source("!"));
    let (top_mod, _) = db.top_mod(paradox);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "`X` doesn't implement `Tr`"),
        "{diags:#?}"
    );
}

#[test]
fn tablesolve_normalizes_to_recursive_and_blanket_cases() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_normalizes_to_cases.fe".into(),
        r#"
use core::marker::Clearable

trait Mark {}
impl<X> Mark for X {}

trait Seq {
    type Tail
}
trait Tr {
    type Out
}

struct Nil {}
struct Cons<T> { t: T }
struct Wrap<T> { t: T }
struct W<T> { t: T }
struct S { x: u8 }

impl<T> Seq for Cons<T> { type Tail = T }
impl<T> Seq for Wrap<T> { type Tail = T }

// Codex #8: terminating recursive generic impl is not divergent and resolves concrete instantiations.
trait RecTr {
    type Out
}
struct RecW<T> { t: T }
impl RecTr for RecW<Nil> { type Out = u8 }
impl<T: Seq> RecTr for RecW<T>
where
    RecW<T::Tail>: RecTr,
{
    type Out = <RecW<T::Tail> as RecTr>::Out
}

fn codex8(_ x: <RecW<Cons<Nil>> as RecTr>::Out) -> u8 {
    x
}

// Codex #9: blanket `impl<X> Mark for X {}` proves `<Wrap<X> as Seq>::Tail: Mark`.
trait BlanketTr {
    type Out
}
struct BW<T> { t: T }
impl<T> BlanketTr for BW<T>
where
    <Wrap<T> as Seq>::Tail: Mark,
{
    type Out = u8
}

fn codex9<X>(_ x: <BW<X> as BlanketTr>::Out) -> u8
where
    BW<X>: BlanketTr,
{
    x
}

// Codex #10: `U: Pick<P, P>` cannot match `U: Pick<u8, u16>`.
trait Pick<X, Y> {}
trait Assoc { type A }
trait PickTr { type Out }
struct PW<T> { t: T }
impl<T> PickTr for PW<T> { type Out = u8 }
impl<T: Pick<u8, u16>> PickTr for PW<T> { type Out = u16 }

fn codex10_param<U: Pick<P, P>, P>(_ x: <PW<U> as PickTr>::Out) -> u8 {
    x
}

fn codex10_proj<U: Pick<<V as Assoc>::A, <V as Assoc>::A>, V: Assoc>(
    _ x: <PW<U> as PickTr>::Out,
) -> u8 {
    x
}

// Codex #12: non-Self impl header projection normalizes.
trait HeaderAssoc { type A }
struct HS {}
impl HeaderAssoc for HS { type A = u8 }
trait HeaderTr<T> { type Out }
struct HW {}
impl HeaderTr<<HS as HeaderAssoc>::A> for HW { type Out = bool }

fn codex12(_ x: <HW as HeaderTr<u8>>::Out) -> bool {
    x
}

// Codex #15: `Clearable` where clause in `NormalizesTo`.
trait ClearTr { type Out }
struct CW<T> { t: T }
impl<T> ClearTr for CW<T>
where
    [S; 0]: Clearable,
{
    type Out = u8
}

fn codex15<T>(_ x: <CW<T> as ClearTr>::Out) -> u8
where
    CW<T>: ClearTr,
{
    x
}

// Former #1872 regression 1: rival impl refuted by projection where-clause.
trait Foo { type X }
trait Bar {}
trait RivalTr { type Out }
struct RW<T> { t: T }
impl Foo for u8 { type X = u16 }
impl RivalTr for RW<u8> { type Out = u8 }
impl<T: Foo> RivalTr for RW<T>
where
    <T as Foo>::X: Bar,
{
    type Out = bool
}

fn rival_refuted(_ x: <RW<u8> as RivalTr>::Out) -> u8 {
    x
}

// Former #1872 regression 2: projection where-clause proved by assumed bound.
trait StrictMark {}
trait WrapTr { type Out }
struct WW<T> { t: T }
impl<T> WrapTr for WW<T>
where
    <Wrap<T> as Seq>::Tail: StrictMark,
{
    type Out = u8
}

fn h<T: StrictMark>(_ x: <WW<T> as WrapTr>::Out) -> u8
where
    WW<T>: WrapTr,
{
    x
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_normalizes_to_equality_diamond_memoizes() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_equality_diamond.fe".into(),
        r#"
trait Tr {
    type Out
}

fn codex11<
    T0: Tr<Out = (T1::Out, T1::Out, T1::Out)>,
    T1: Tr<Out = (T2::Out, T2::Out, T2::Out)>,
    T2: Tr<Out = (T3::Out, T3::Out, T3::Out)>,
    T3: Tr<Out = (T4::Out, T4::Out, T4::Out)>,
    T4: Tr<Out = (T5::Out, T5::Out, T5::Out)>,
    T5: Tr<Out = (T6::Out, T6::Out, T6::Out)>,
    T6: Tr<Out = (T7::Out, T7::Out, T7::Out)>,
    T7: Tr<Out = (T8::Out, T8::Out, T8::Out)>,
    T8: Tr<Out = (T9::Out, T9::Out, T9::Out)>,
    T9: Tr<Out = C0::Out>,
    C0: Tr<Out = C1::Out>,
    C1: Tr<Out = C2::Out>,
    C2: Tr<Out = C3::Out>,
    C3: Tr<Out = C4::Out>,
    C4: Tr<Out = C5::Out>,
    C5: Tr<Out = C6::Out>,
    C6: Tr<Out = C7::Out>,
    C7: Tr<Out = C8::Out>,
    C8: Tr<Out = C9::Out>,
    C9: Tr<Out = u8>,
>(_ x: own T0::Out) -> T0::Out {
    x
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_normalizes_to_growing_impl_header_terminates() {
    let mut db = HirAnalysisTestDb::default();
    // Codex #13: growing non-Self impl header projection terminates cleanly without stack overflow.
    let file = db.new_stand_alone(
        "tablesolve_growing_impl_header.fe".into(),
        r#"
trait Tr<T> {
    type Out
}
struct W<T> { t: T }

impl<T> Tr<<W<(T,)> as Tr<u8>>::Out> for W<T> {
    type Out = u8
}

fn codex13(_ x: <W<u8> as Tr<u8>>::Out) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "type normalization limit exceeded"),
        "{diags:#?}"
    );
}

#[test]
fn tablesolve_non_injective_projection_equality() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_non_injective_projection_equality.fe".into(),
        r#"
trait Iterator {
    type Item
}

struct Skip<I> { inner: I }
impl<I: Iterator> Iterator for Skip<I> {
    type Item = I::Item
}

struct Map<I> { inner: I }
impl<I: Iterator> Iterator for Map<I> {
    type Item = I::Item
}

fn require_item<I: Iterator, J: Iterator<Item = I::Item>>() {}

fn check<I: Iterator>() {
    require_item<I, Skip<I>>()
    require_item<I, Map<Skip<I>>>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_undecided_projection_waits_for_inference_and_where_clause_does_not_bind_query_var() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_undecided_projection_waits.fe".into(),
        r#"
trait Gate {
    type Assoc
}
impl Gate for u8 {
    type Assoc = u8
}

trait Pass {
    type Out
}
struct Boxed<T> {
    t: T,
}
impl<T: Gate> Pass for Boxed<T> {
    type Out = T::Assoc
}

fn make_boxed<T>() -> Boxed<T> {
    todo()
}

fn pass_out<T>(_ b: Boxed<T>) -> <Boxed<T> as Pass>::Out
where
    Boxed<T>: Pass,
{
    todo()
}

fn take_bool_boxed(_ b: Boxed<bool>) {}

// `Boxed<?0>::Out` must not resolve to `u8` via `?0: Gate` when `?0` later unifies with `bool`.
fn gate_rejects_bool() {
    let b = make_boxed()
    let _x = pass_out(b)
    take_bool_boxed(b)
}

trait Mark {}
trait Tr {
    type Out
}
struct Nil {}
struct W<T> {
    t: T,
}
impl Tr for W<Nil> {
    type Out = u8
}
impl<T: Mark> Tr for W<T> {
    type Out = bool
}

trait Consume {}
impl Consume for u8 {}

fn make_w<T>() -> W<T> {
    todo()
}

fn use_out<T>(_ w: W<T>)
where
    W<T>: Tr,
    <W<T> as Tr>::Out: Consume,
{
}

fn take_nil(_ w: W<Nil>) {}

// `W<?0>::Out: Consume` hits an undecided projection (`BindsQueryVar`) before `take_nil(w)`,
// so it waits instead of prematurely failing.
fn trait_goal_waits_on_undecided_projection() {
    let w = make_w()
    use_out(w)
    take_nil(w)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "bool: Gate"),
        "expected Gate diagnostic for Boxed<bool>, got: {diags:#?}"
    );
    assert!(
        !diags.iter().any(|d| d.message.contains("type mismatch")),
        "unexpected type mismatch diagnostic: {diags:#?}"
    );
    assert!(
        !diags.iter().any(|d| d.message.contains("Consume")),
        "trait_goal_waits_on_undecided_projection should have passed: {diags:#?}"
    );
}

#[test]
fn tablesolve_competing_fixed_header_answer_impls_do_not_commit_early() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_competing_fixed_header_answer_impls.fe".into(),
        r#"
trait A {}
trait B {}
struct X {}
struct Y {}
impl A for X {}
impl B for Y {}

trait Foo {
    type Out
}
impl<T: A> Foo for T {
    type Out = u8
}
impl<T: B> Foo for T {
    type Out = bool
}

fn make<T>() -> T {
    todo()
}

fn out_of<T: Foo>(_ x: T) -> <T as Foo>::Out {
    todo()
}

fn take_y(_ y: Y) {}
fn take_bool(_ b: bool) {}

fn test() {
    let v = make()
    let o = out_of(v)
    take_y(v)
    take_bool(o)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_undecided_nested_normalizes_to_does_not_discharge_early() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_undecided_nested_normalizes_to.fe".into(),
        r#"
trait A {}
trait B {}
struct X {}
struct Y {}
impl A for X {}
impl B for Y {}

trait Tr {
    type Out
}
struct W<T> {
    t: T,
}
impl<T: A> Tr for W<T> {
    type Out = u8
}
impl<T: B> Tr for W<T> {
    type Out = bool
}

trait Conv<T> {}
struct S {}
impl Conv<u8> for S {}

fn make<T>() -> W<T> {
    todo()
}
fn go<T, U>(_ w: W<T>, _ u: U)
where
    W<T>: Tr,
    U: Conv<<W<T> as Tr>::Out>,
{
}
fn take_y(_ w: W<Y>) {}

fn test() {
    let w = make()
    go(w, S {})
    take_y(w)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "Conv<bool>"),
        "expected Conv<bool> diagnostic, got: {diags:#?}"
    );
}

#[test]
fn tablesolve_cyclic_equality_assumptions_in_candidate_terminate() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_cyclic_equality_assumptions.fe".into(),
        r#"
trait Tr {
    type Out
}
trait Foo<U> {}

fn need<T: Foo<u8>>(_ t: T) {}

fn f<
    A: Tr<Out = <B as Tr>::Out>,
    B: Tr<Out = <A as Tr>::Out>,
    T: Foo<<A as Tr>::Out> + Foo<u8>,
>(_ t: T) {
    need(t)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_many_projections_in_one_goal_linear() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_many_projections_linear.fe".into(),
        r#"
trait Tr {
    type Out
}
trait Mark {}
trait Foo {}

struct S {}
impl Tr for S {
    type Out = u8
}

impl Mark for (u8, u8, u8, u8, u8, u8, u8, u8, u8, u8, u8, u8, u8, u8) {}

struct P<A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14> {
    a1: A1,
}

impl<
    A1: Tr, A2: Tr, A3: Tr, A4: Tr, A5: Tr, A6: Tr, A7: Tr,
    A8: Tr, A9: Tr, A10: Tr, A11: Tr, A12: Tr, A13: Tr, A14: Tr,
> Foo for P<A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14>
where
    (
        A1::Out, A2::Out, A3::Out, A4::Out, A5::Out, A6::Out, A7::Out,
        A8::Out, A9::Out, A10::Out, A11::Out, A12::Out, A13::Out, A14::Out,
    ): Mark,
{}

fn need<T: Foo>() {}

fn test() {
    need<P<S, S, S, S, S, S, S, S, S, S, S, S, S, S>>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_undecided_projection_on_dead_branch_does_not_leak_ambiguity() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_undecided_projection_no_leak.fe".into(),
        r#"
trait Q {
    type A
}
trait Tr<T> {}
struct W<X> {
    x: X,
}
impl<X: Q> Tr<X::A> for W<X> {}
impl Tr<u8> for bool {}

trait It {
    type Item
}
struct S {}
impl It for S {
    type Item = bool
}

trait Foo {}
struct F<I> {
    i: I,
}
impl<I: It<Item = U>, U: Tr<u8>> Foo for F<I> {}

fn need<T: Foo>(_ x: T) {}

fn test(_ x: F<S>) {
    need(x)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_normalize_assumption_binding_query_var_prevents_early_impl_commit() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_normalize_assumption_binds_query_var.fe".into(),
        r#"
trait A {}
struct X {}
impl A for X {}

trait Tr {
    type Out
}
struct W<T> {
    t: T,
}
impl<T: A> Tr for W<T> {
    type Out = u8
}

fn make<T>() -> W<T> {
    todo()
}
fn out<T: Tr>(_ w: W<T>) -> <W<T> as Tr>::Out {
    todo()
}
fn same<T>(_ a: W<T>, _ b: W<T>) {}

fn bad<T>(_ p: W<T>) -> u8
where
    W<T>: Tr<Out = bool>,
{
    let w = make()
    let o = out(w)
    same(w, p)
    o
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "expected `u8`, but `bool` is given"),
        "expected type mismatch returning bool as u8, got: {diags:#?}"
    );
}

#[test]
fn tablesolve_recursive_normalize_impl_where_clause_respects_depth_budget() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_recursive_normalize_impl_where_clause.fe".into(),
        r#"
trait Mark {}
trait Tr {
    type Out
}
trait Tr2 {
    type Out
}
struct W<T> {
    t: T,
}
impl<T> Tr for W<T>
where
    <W<(T,)> as Tr>::Out: Mark,
{
    type Out = u8
}
impl<T> Tr2 for W<T>
where
    <W<T> as Tr2>::Out: Mark,
{
    type Out = u8
}

fn probe_growing(_ x: <W<u8> as Tr>::Out) {}
fn probe_cyclic(_ x: <W<u8> as Tr2>::Out) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "type normalization limit exceeded"),
        "expected depth limit diagnostic, got: {diags:#?}"
    );
}

#[test]
fn tablesolve_non_injective_projection_pair_does_not_bind_arg() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_non_injective_projection_pair.fe".into(),
        r#"
trait Tr {
    type Out
}
struct W<T> {
    t: T,
}
impl<T> Tr for W<T> {
    type Out = u8
}

trait Rel<X> {}
trait Need {}

struct Pair<U, T> {
    u: U,
    t: T,
}
impl<U, T> Need for Pair<U, T>
where
    U: Rel<<W<T> as Tr>::Out>,
{}

fn make_pair<U, T>(_ u: U) -> Pair<U, T> {
    todo()
}
fn require_need<P: Need>(_ p: P) {}
fn take_u16_pair<U>(_ p: Pair<U, u16>) {}

fn check<U>(_ u: U)
where
    U: Rel<<W<bool> as Tr>::Out>,
{
    let p = make_pair(u)
    require_need(p)
    take_u16_pair(p)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_unsat_candidate_constraint_does_not_emit_undecided_projection() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_unsat_candidate_constraint_undecided.fe".into(),
        r#"
trait Missing {}
trait Tr {
    type Out
}
struct W<T> {
    t: T,
}
impl Tr for W<u8> {
    type Out = u8
}
impl Tr for W<u16> {
    type Out = u16
}

trait Pick<X, Y> {}
struct Tag {}
impl Pick<u8, u8> for Tag {}
impl<T> Pick<u8, <W<T> as Tr>::Out> for Tag
where
    W<T>: Tr,
    bool: Missing,
{}

trait PickNorm<X, Y> {
    type Res
}
struct NormTag {}
impl PickNorm<u8, u8> for NormTag {
    type Res = u8
}
impl<T> PickNorm<u8, <W<T> as Tr>::Out> for NormTag
where
    W<T>: Tr,
    bool: Missing,
{
    type Res = u16
}

fn make_val<X>() -> X {
    todo()
}
fn infer_pick<S, X>(_ s: S, _ x: X)
where
    S: Pick<X, u8>,
{}

fn test_trait_impl() {
    let x = make_val()
    infer_pick(Tag {}, x)
}

fn norm_res() -> <NormTag as PickNorm<u8, u8>>::Res {
    0
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_normalizes_to_doubling_impl_header_terminates() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_doubling_impl_header.fe".into(),
        r#"
trait Tr<T> {
    type Out
}
struct W<T> { t: T }

impl<T> Tr<<W<(T, T)> as Tr<u8>>::Out> for W<T> {
    type Out = u8
}

fn probe(_ x: <W<u8> as Tr<u8>>::Out) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let start = std::time::Instant::now();
    let diags = diagnostics_for(&db, top_mod);
    let elapsed = start.elapsed();
    assert!(
        elapsed < std::time::Duration::from_secs(1),
        "expected fast termination, took {elapsed:?}"
    );
    assert!(
        diagnostics_contain(&diags, "type normalization limit exceeded"),
        "{diags:#?}"
    );
}

#[test]
fn tablesolve_opposite_side_projection_normalizes_when_left_is_rigid() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_opposite_side_projection.fe".into(),
        r#"
trait Iterator {
    type Item
}
struct Skip<I> {
    inner: I,
}
impl<I: Iterator> Iterator for Skip<I> {
    type Item = I::Item
}

trait Rel<X> {}
trait Need {}
struct Pair<U, I> {
    u: U,
    i: I,
}
impl<I: Iterator, U: Rel<<Skip<I> as Iterator>::Item>> Need for Pair<U, I> {}

fn require_need<P: Need>(_ p: P) {}
fn check<I: Iterator, U: Rel<I::Item>>(_ p: Pair<U, I>) {
    require_need(p)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_deferred_header_equality_rechecked_after_candidate_subgoals() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_deferred_header_equality.fe".into(),
        r#"
trait Tr {
    type Out
}
struct W<T> {
    t: T,
}
impl Tr for W<u8> {
    type Out = u8
}

trait Pick<X, Y> {}
struct Tag {}
impl Pick<u16, u16> for Tag {}
impl<T> Pick<u8, <W<T> as Tr>::Out> for Tag
where
    W<T>: Tr,
{}

trait MatchPick<X, Y> {}
impl<T> MatchPick<u8, <W<T> as Tr>::Out> for Tag
where
    W<T>: Tr,
{}

trait PickNorm<X, Y> {
    type Res
}
struct NormTag {}
impl PickNorm<u16, u16> for NormTag {
    type Res = u16
}
impl<T> PickNorm<u16, <W<T> as Tr>::Out> for NormTag
where
    W<T>: Tr,
{
    type Res = u8
}

fn make_val<X>() -> X {
    todo()
}
fn infer_pick<S, X>(_ s: S, _ x: X)
where
    S: Pick<X, u16>,
{}
fn infer_match_pick<S, X>(_ s: S, _ x: X)
where
    S: MatchPick<X, u8>,
{}
fn take_u16(_ x: u16) {}
fn take_u8(_ x: u8) {}

fn test_impossible_candidate_rejected() {
    let x = make_val()
    infer_pick(Tag {}, x)
    take_u16(x)
}

fn test_matching_candidate_confirmed() {
    let x = make_val()
    infer_match_pick(Tag {}, x)
    take_u8(x)
}

fn test_norm_res() -> u16 {
    let x: <NormTag as PickNorm<u16, u16>>::Res = 0
    x
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_deferred_header_partially_bound_query_var_stays_undecided() {
    let mut db = HirAnalysisTestDb::default();
    let defer_file = db.new_stand_alone(
        "tablesolve_deferred_header_partial_var_defer.fe".into(),
        r#"
trait Tr {
    type Out
}
struct W<T> {
    t: T,
}
struct X {}
struct Y {}
impl Tr for W<X> {
    type Out = u8
}
impl Tr for W<Y> {
    type Out = bool
}

struct Wrap<T> {
    x: T,
}
trait Conv<P, Out> {}
struct S {}
impl<T> Conv<Wrap<T>, <W<T> as Tr>::Out> for S
where
    W<T>: Tr,
{}

fn make<Z>() -> Z {
    todo()
}
fn go<Q, Z>(_ q: Q, _ z: Z)
where
    Q: Conv<Z, u8>,
{}
fn take_wrap_y(_ w: Wrap<Y>) {}

fn test_bare_then_y() {
    let z = make()
    go(S {}, z)
    take_wrap_y(z)
}
"#,
    );
    let (top_mod, _) = db.top_mod(defer_file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "trait bound is not satisfied"),
        "expected deferred Conv<Wrap<Y>, u8> bound error, got: {diags:#?}"
    );
    assert!(
        !diagnostics_contain(&diags, "expected `Wrap<Y>`, but `Wrap<X>` is given"),
        "must not commit Wrap<X> early from undecided branch: {diags:#?}"
    );

    let competing_file = db.new_stand_alone(
        "tablesolve_deferred_header_partial_var_competing.fe".into(),
        r#"
use core::marker::Clearable

trait Tr {
    type Out
}
struct W<T> {
    t: T,
}
struct X {}
struct Y {}
impl Tr for W<X> {
    type Out = u8
}
impl Tr for W<Y> {
    type Out = bool
}

struct Wrap<T> {
    x: T,
}
struct Other<T> {
    x: T,
}
trait Conv<P, Out> {}
struct S {}
impl<T> Conv<Wrap<T>, <W<T> as Tr>::Out> for S
where
    W<T>: Tr,
{}
impl<T: Clearable> Conv<Other<T>, u8> for S {}

fn make<Z>() -> Z {
    todo()
}
fn go<Q, Z>(_ q: Q, _ z: Z)
where
    Q: Conv<Z, u8>,
{}
fn take_other(_ o: Other<u8>) {}

fn test_valid() {
    let z = make()
    go(S {}, z)
    take_other(z)
}
"#,
    );
    let (top_mod, _) = db.top_mod(competing_file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_converging_two_sided_projection_pairs_deduplicate() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_converging_two_sided_pairs.fe".into(),
        r#"
trait Tr {
    type A1
    type A2
    type A3
    type A4
    type A5
    type A6
    type A7
    type A8
    type A9
    type A10
    type A11
    type A12
    type A13
    type A14
}
struct W<T> {
    t: T,
}
struct Skip<I> {
    inner: I,
}
impl<X> Tr for W<X> {
    type A1 = u8
    type A2 = u8
    type A3 = u8
    type A4 = u8
    type A5 = u8
    type A6 = u8
    type A7 = u8
    type A8 = u8
    type A9 = u8
    type A10 = u8
    type A11 = u8
    type A12 = u8
    type A13 = u8
    type A14 = u8
}
impl<I: Tr> Tr for Skip<I> {
    type A1 = I::A1
    type A2 = I::A2
    type A3 = I::A3
    type A4 = I::A4
    type A5 = I::A5
    type A6 = I::A6
    type A7 = I::A7
    type A8 = I::A8
    type A9 = I::A9
    type A10 = I::A10
    type A11 = I::A11
    type A12 = I::A12
    type A13 = I::A13
    type A14 = I::A14
}

trait Rel<X> {}
trait Need {}
trait NeedDeep {}
struct Pair<U, T> {
    u: U,
    t: T,
}
impl<U, T> Need for Pair<U, T>
where
    U: Rel<(
        <W<T> as Tr>::A1,
        <W<T> as Tr>::A2,
        <W<T> as Tr>::A3,
        <W<T> as Tr>::A4,
        <W<T> as Tr>::A5,
        <W<T> as Tr>::A6,
        <W<T> as Tr>::A7,
        <W<T> as Tr>::A8,
        <W<T> as Tr>::A9,
        <W<T> as Tr>::A10,
        <W<T> as Tr>::A11,
        <W<T> as Tr>::A12,
        <W<T> as Tr>::A13,
        <W<T> as Tr>::A14,
    )>,
{}

impl<U, T> NeedDeep for Pair<U, T>
where
    U: Rel<(
        <Skip<W<T>> as Tr>::A1,
        <Skip<W<T>> as Tr>::A2,
        <Skip<W<T>> as Tr>::A3,
        <Skip<W<T>> as Tr>::A4,
        <Skip<W<T>> as Tr>::A5,
        <Skip<W<T>> as Tr>::A6,
        <Skip<W<T>> as Tr>::A7,
        <Skip<W<T>> as Tr>::A8,
    )>,
{}

fn make_pair<U, T>(_ u: U) -> Pair<U, T> {
    todo()
}
fn require_need<P: Need>(_ p: P) {}
fn require_need_deep<P: NeedDeep>(_ p: P) {}
fn take_u16_pair<U>(_ p: Pair<U, u16>) {}

fn check_many<U>(_ u: U)
where
    U: Rel<(
        <W<bool> as Tr>::A1,
        <W<bool> as Tr>::A2,
        <W<bool> as Tr>::A3,
        <W<bool> as Tr>::A4,
        <W<bool> as Tr>::A5,
        <W<bool> as Tr>::A6,
        <W<bool> as Tr>::A7,
        <W<bool> as Tr>::A8,
        <W<bool> as Tr>::A9,
        <W<bool> as Tr>::A10,
        <W<bool> as Tr>::A11,
        <W<bool> as Tr>::A12,
        <W<bool> as Tr>::A13,
        <W<bool> as Tr>::A14,
    )>,
{
    let p = make_pair(u)
    require_need(p)
    take_u16_pair(p)
}

fn check_deep<U>(_ u: U)
where
    U: Rel<(
        <Skip<W<bool>> as Tr>::A1,
        <Skip<W<bool>> as Tr>::A2,
        <Skip<W<bool>> as Tr>::A3,
        <Skip<W<bool>> as Tr>::A4,
        <Skip<W<bool>> as Tr>::A5,
        <Skip<W<bool>> as Tr>::A6,
        <Skip<W<bool>> as Tr>::A7,
        <Skip<W<bool>> as Tr>::A8,
    )>,
{
    let p = make_pair(u)
    require_need_deep(p)
    take_u16_pair(p)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let start = std::time::Instant::now();
    let diags = diagnostics_for(&db, top_mod);
    let elapsed = start.elapsed();
    assert!(
        elapsed < std::time::Duration::from_secs(2),
        "expected linear deduplication, took {elapsed:?}"
    );
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_structural_normalizer_folds_closure_trait_consts() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_structural_normalizer_closure_consts.fe".into(),
        r#"
use core::functional::Fn

trait Preset {}
trait Size {
    const N: usize
}
struct W<T> {
    x: T,
}
impl<T: Preset> Size for W<T> {
    const N: usize = 4
}
impl Size for u8 {
    const N: usize = 8
}

trait Give<U> {}
struct Holder<T> {
    x: T,
}
impl<T: Preset> Give<W<T>> for Holder<T> {}

trait Both<H, U, F> {}
struct S {}
impl<T: Preset, U, F> Both<Holder<T>, U, F> for S
where
    F: Fn() -> [u8; 4],
    Holder<T>: Give<U>,
{}

fn make_u<U>() -> U {
    todo()
}
fn make_arr<U: Size>(_ u: U) -> [u8; U::N] {
    todo()
}
fn check_both<Q, H, U, F>(_ q: Q, _ h: H, _ u: U, _ f: F)
where
    Q: Both<H, U, F>,
{}

fn test<T: Preset>(_ h: Holder<T>) {
    let u = make_u()
    let f = || { make_arr(u) }
    check_both(S {}, h, u, f)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn tablesolve_divergent_assoc_ty_reported_with_illformed_impl_header() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_divergent_assoc_ty_illformed_header.fe".into(),
        r#"
trait Marker {}
struct NoM {}
struct NeedM<T: Marker> { x: T }
struct Wrap<T> { x: T }
trait Grow { type Out }

impl<T> Grow for (NeedM<NoM>, Wrap<T>) {
    type Out = <(NeedM<NoM>, Wrap<Wrap<T>>) as Grow>::Out
}

fn f(_ x: <(NeedM<NoM>, Wrap<u8>) as Grow>::Out) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_eq!(
        diags
            .iter()
            .filter(|diag| diag.message.contains("type normalization limit exceeded"))
            .count(),
        1,
        "expected normalization limit diagnostic once, got: {diags:#?}"
    );
}

#[test]
fn tablesolve_divergent_assoc_ty_reported_with_private_impl_header() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_divergent_assoc_ty_private_header.fe".into(),
        r#"
mod hidden {
    struct Priv {}
    pub type PubPriv = Priv
}
struct Wrap<T> { x: T }
trait Grow { type Out }

impl<T> Grow for (hidden::Priv, Wrap<T>) {
    type Out = <(hidden::Priv, Wrap<Wrap<T>>) as Grow>::Out
}

fn f(_ x: <(hidden::PubPriv, Wrap<u8>) as Grow>::Out) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_eq!(
        diags
            .iter()
            .filter(|diag| diag.message.contains("type normalization limit exceeded"))
            .count(),
        1,
        "expected normalization limit diagnostic once, got: {diags:#?}"
    );
}

#[test]
fn tablesolve_divergent_assoc_ty_reported_alongside_rhs_error() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_divergent_assoc_ty_rhs_error.fe".into(),
        r#"
mod hidden {
    struct Priv {}
}
struct Wrap<T> { x: T }
trait Grow { type Out }

impl<T> Grow for Wrap<T> {
    type Out = (hidden::Priv, <Wrap<Wrap<T>> as Grow>::Out)
}

fn f(_ x: <Wrap<u8> as Grow>::Out) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "is not visible"),
        "expected visibility diagnostic on RHS, got: {diags:#?}"
    );
    assert_eq!(
        diags
            .iter()
            .filter(|diag| diag.message.contains("type normalization limit exceeded"))
            .count(),
        1,
        "expected normalization limit diagnostic once, got: {diags:#?}"
    );
}

#[test]
fn tablesolve_divergent_assoc_ty_not_duplicated_on_unregistered_impl() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "tablesolve_divergent_assoc_ty_unregistered_impl.fe".into(),
        r#"
struct Wrap<T> {
    x: T,
}
trait Grow {
    type Out
}

impl<T> Grow for Wrap<T> {
    type Out = <Wrap<Wrap<T>> as Grow>::Out
}

impl<T> UnknownTrait for Wrap<T> {
    type Out = <Wrap<u8> as Grow>::Out
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diagnostics_contain(&diags, "`UnknownTrait` is not found"),
        "expected unknown trait diagnostic, got: {diags:#?}"
    );
    assert_eq!(
        diags
            .iter()
            .filter(|diag| diag.message.contains("type normalization limit exceeded"))
            .count(),
        1,
        "expected normalization limit diagnostic only at Grow impl, got: {diags:#?}"
    );
}

/// Const fns whose body writes a type that evaluates a const fn again, as a
/// constant in a type, are a cycle through typing. Typing the body needs the
/// evaluation, and the evaluation needs the typed body. It is reported as the
/// cycle in a type, at the written types, the same way whichever function is
/// checked first and warm or fresh, never as a panic or silently.
#[test]
fn a_const_fn_whose_body_type_evaluates_itself_is_a_typing_cycle() {
    const CYCLE: &str = "cycle detected while resolving this type";
    struct Case {
        name: &'static str,
        source: &'static str,
        /// The const fns, and the function that uses one of them, if any.
        const_fns: &'static [&'static str],
        user: Option<&'static str>,
        /// The types written in the source that may carry the report.
        written: &'static [&'static str],
        /// A replacement that makes the source acyclic.
        acyclic: (&'static str, &'static str),
    }
    let cases = [
        Case {
            name: "self_call",
            source: "struct Arr<const N: usize> {}\n\
                     const fn g(_ n: usize) -> usize { core::size_of<Arr<{g(0)}>>() }\n\
                     fn use_g(_ x: own Arr<{g(1)}>) {}\n",
            const_fns: &["g"],
            user: Some("use_g"),
            written: &["Arr<{g(0)}>", "Arr<{g(1)}>"],
            acyclic: ("{g(0)}", "{0}"),
        },
        Case {
            name: "short_circuit",
            source: "struct Arr<const N: usize> {}\n\
                     const fn g(_ n: usize) -> usize { if n == 0 { 0 } else { core::size_of<Arr<{g(0)}>>() } }\n\
                     fn use_g(_ x: own Arr<{g(1)}>) {}\n",
            const_fns: &["g"],
            user: Some("use_g"),
            written: &["Arr<{g(0)}>", "Arr<{g(1)}>"],
            acyclic: ("{g(0)}", "{0}"),
        },
        Case {
            name: "zero_arg",
            source: "struct Arr<const N: usize> {}\n\
                     const fn g() -> usize { core::size_of<Arr<{g()}>>() }\n\
                     fn use_g(_ x: own Arr<{g()}>) {}\n",
            const_fns: &["g"],
            user: Some("use_g"),
            written: &["Arr<{g()}>"],
            acyclic: ("{g()}", "{0}"),
        },
        Case {
            name: "unused",
            source: "struct Arr<const N: usize> {}\n\
                     const fn g(_ n: usize) -> usize { core::size_of<Arr<{g(0)}>>() }\n",
            const_fns: &["g"],
            user: None,
            written: &["Arr<{g(0)}>"],
            acyclic: ("{g(0)}", "{0}"),
        },
        Case {
            name: "mutual",
            source: "struct Arr<const N: usize> {}\n\
                     const fn g(_ n: usize) -> usize { core::size_of<Arr<{h(0)}>>() }\n\
                     const fn h(_ n: usize) -> usize { core::size_of<Arr<{g(0)}>>() }\n\
                     fn use_g(_ x: own Arr<{g(1)}>) {}\n",
            const_fns: &["g", "h"],
            user: Some("use_g"),
            written: &["Arr<{h(0)}>", "Arr<{g(0)}>", "Arr<{g(1)}>"],
            acyclic: ("{h(0)}", "{0}"),
        },
        Case {
            name: "storage_slots",
            source: "struct Arr<const N: usize> {}\n\
                     const fn g(_ n: usize) -> usize { core::intrinsic::storage_slots<Arr<{g(0)}>>() as usize }\n\
                     fn use_g(_ x: own Arr<{g(1)}>) {}\n",
            const_fns: &["g"],
            user: Some("use_g"),
            written: &["Arr<{g(0)}>", "Arr<{g(1)}>"],
            acyclic: (
                "core::intrinsic::storage_slots<Arr<{g(0)}>>() as usize",
                "0",
            ),
        },
    ];

    /// The diagnostics as (primary span text, primary span start, message),
    /// with `first` checked before the module's own passes.
    fn signature(
        db: &HirAnalysisTestDb,
        file: common::file::File,
        first: &str,
    ) -> Vec<(String, usize, String)> {
        let (top_mod, _) = db.top_mod(file);
        let function = top_mod
            .all_funcs(db)
            .iter()
            .copied()
            .find(|function| {
                function
                    .name(db)
                    .to_opt()
                    .is_some_and(|name| name.data(db) == first)
            })
            .expect("the function to check first");
        // Demand this body before module analysis, so the order in which
        // the module's passes reach the cycle cannot hide a dependence on it.
        let _ = check_func_body(db, function);
        let text = file.text(db);
        let mut result: Vec<_> = diagnostics_for(db, top_mod)
            .into_iter()
            .map(|diag| {
                let range = diag
                    .sub_diagnostics
                    .iter()
                    .find_map(|label| label.span.as_ref())
                    .map(|span| span.range);
                (
                    range
                        .map(|range| text[range].to_string())
                        .unwrap_or_default(),
                    range.map_or(0, |range| usize::from(range.start())),
                    diag.message,
                )
            })
            .collect();
        result.sort();
        result
    }

    for case in &cases {
        let (old, new) = case.acyclic;
        let acyclic = case.source.replace(old, new);
        assert_ne!(acyclic, case.source, "{}", case.name);
        let line_of = |prefix: &str| {
            let start = case
                .source
                .find(prefix)
                .unwrap_or_else(|| panic!("{}: no line {prefix}", case.name));
            let end = start + case.source[start..].find('\n').unwrap();
            start..end
        };
        let mut firsts: Vec<&str> = case.const_fns.to_vec();
        firsts.extend(case.user);
        let mut reference: Option<Vec<(String, usize, String)>> = None;
        for (index, first) in firsts.into_iter().enumerate() {
            let mut warm_db = HirAnalysisTestDb::default();
            let file = warm_db.new_stand_alone("evaluates_itself.fe".into(), "");
            // The first demand is also checked across edits: the source, the
            // acyclic source, and the source again, each against a fresh
            // database. The other demands start on a fresh database.
            let states: &[(&str, bool)] = if index == 0 {
                &[
                    (case.source, true),
                    (acyclic.as_str(), false),
                    (case.source, true),
                ]
            } else {
                &[(case.source, true)]
            };
            for &(text, cyclic) in states {
                let place = format!("{}, {first} first, cyclic {cyclic}", case.name);
                file.set_text(&mut warm_db).to(text.to_owned());
                let warm = signature(&warm_db, file, first);
                if index == 0 {
                    let mut fresh_db = HirAnalysisTestDb::default();
                    let fresh_file = fresh_db.new_stand_alone("evaluates_itself.fe".into(), text);
                    let fresh = signature(&fresh_db, fresh_file, first);
                    assert_eq!(warm, fresh, "{place}: warm and fresh differ");
                }
                if !cyclic {
                    assert!(warm.is_empty(), "{place}: {warm:#?}");
                    continue;
                }
                assert!(!warm.is_empty(), "{place}: no diagnostic");
                for (primary, _, message) in &warm {
                    assert!(message.contains(CYCLE), "{place}: {message}");
                    assert!(
                        case.written.iter().any(|ty| ty.contains(primary.as_str())),
                        "{place}: {primary:?}"
                    );
                }
                for name in case.const_fns.iter().copied().chain(case.user) {
                    let item = line_of(&format!(
                        "{} {name}(",
                        if name == "use_g" { "fn" } else { "const fn" }
                    ));
                    assert!(
                        warm.iter().any(|(_, start, _)| item.contains(start)),
                        "{place}: nothing reported inside {name}: {warm:#?}"
                    );
                }
                match &reference {
                    Some(expected) => assert_eq!(&warm, expected, "{place}: differs"),
                    None => reference = Some(warm),
                }
            }
        }
    }
}

/// A const fn whose body writes a type that calls the const fn that calls it
/// again, only on a branch the evaluation does not take, is no cycle: calls
/// are evaluated, and the call that would close the cycle is never run. It is
/// accepted whichever function is checked first, warm or fresh.
#[test]
fn a_call_on_an_untaken_branch_is_not_a_typing_cycle() {
    let sources = [
        (
            "with_arg",
            "struct Arr<const N: usize> {}\n\
             const fn k(_ b: bool) -> usize { if b { 1 } else { g(0) } }\n\
             const fn g(_ n: usize) -> usize { core::size_of<Arr<{k(true)}>>() }\n\
             fn use_g(_ x: own Arr<{g(1)}>) {}\n",
        ),
        (
            "zero_arg",
            "struct Arr<const N: usize> {}\n\
             const fn k() -> usize { if true { 1 } else { g() } }\n\
             const fn g() -> usize { core::size_of<Arr<{k()}>>() }\n\
             fn use_g(_ x: own Arr<{g()}>) {}\n",
        ),
    ];

    /// The messages of the diagnostics, with `first` checked before the
    /// module's own passes.
    fn messages(db: &HirAnalysisTestDb, file: common::file::File, first: &str) -> Vec<String> {
        let (top_mod, _) = db.top_mod(file);
        let function = top_mod
            .all_funcs(db)
            .iter()
            .copied()
            .find(|function| {
                function
                    .name(db)
                    .to_opt()
                    .is_some_and(|name| name.data(db) == first)
            })
            .expect("the function to check first");
        let _ = check_func_body(db, function);
        let mut result: Vec<_> = diagnostics_for(db, top_mod)
            .into_iter()
            .map(|diag| diag.message)
            .collect();
        result.sort();
        result
    }

    for (name, source) in sources {
        for first in ["k", "g", "use_g"] {
            let mut warm_db = HirAnalysisTestDb::default();
            let file = warm_db.new_stand_alone("untaken_branch.fe".into(), "");
            // The source, an edit that closes the cycle, and the source again.
            let cyclic = source
                .replace("if b { 1 }", "if b { g(1) }")
                .replace("if true { 1 }", "if true { g() }");
            assert_ne!(cyclic, source, "{name}");
            for (text, accepted) in [(source, true), (cyclic.as_str(), false), (source, true)] {
                let place = format!("{name}, {first} first, accepted {accepted}");
                file.set_text(&mut warm_db).to(text.to_owned());
                let warm = messages(&warm_db, file, first);
                let mut fresh_db = HirAnalysisTestDb::default();
                let fresh_file = fresh_db.new_stand_alone("untaken_branch.fe".into(), text);
                let fresh = messages(&fresh_db, fresh_file, first);
                assert_eq!(warm, fresh, "{place}: warm and fresh differ");
                if accepted {
                    assert!(warm.is_empty(), "{place}: {warm:#?}");
                } else {
                    assert!(!warm.is_empty(), "{place}: no diagnostic");
                }
            }
        }
    }
}

/// A cycle through a body's typing is named as that cycle only. A fault in a
/// body's type that is not one (an arithmetic fault, a recursive constant
/// item) keeps its own report.
#[test]
fn typing_cycle_name_leaves_value_cycles_alone() {
    /// The distinct reports as (primary span text, message), each once for
    /// each place it is made.
    fn reports(source: &str) -> Vec<(String, String)> {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("value_cycles.fe".into(), source);
        let (top_mod, _) = db.top_mod(file);
        let text = file.text(&db);
        let mut seen = std::collections::BTreeSet::new();
        diagnostics_for(&db, top_mod)
            .into_iter()
            .filter_map(|diag| {
                let range = diag
                    .sub_diagnostics
                    .iter()
                    .find_map(|label| label.span.as_ref())
                    .map(|span| span.range)?;
                seen.insert((usize::from(range.start()), diag.message.clone()))
                    .then(|| (text[range].to_string(), diag.message))
            })
            .collect()
    }

    let div = reports(
        "struct Arr<const N: usize> {}\n\
         const fn h(_ n: usize) -> usize { core::size_of<Arr<{1 / 0}>>() }\n\
         fn use_h(_ x: own Arr<{h(1)}>) {}\n",
    );
    assert_eq!(div.len(), 1, "{div:#?}");
    assert!(div[0].1.contains("division by zero"), "{div:#?}");

    let recursive = reports(
        "struct Arr<const N: usize> {}\n\
         const C: usize = C + 1\n\
         const fn h(_ n: usize) -> usize { core::size_of<Arr<{C}>>() }\n\
         fn use_h(_ x: own Arr<{h(1)}>) {}\n",
    );
    assert_eq!(recursive.len(), 1, "{recursive:#?}");
    assert!(
        recursive[0].1.contains("recursive constant definition"),
        "{recursive:#?}"
    );
    assert_eq!(recursive[0].0, "C", "{recursive:#?}");

    let item = reports(
        "const C: usize = C + 1\n\
         const D: usize = C\n\
         struct Arr<const N: usize> {}\n\
         fn use_d(_ x: own Arr<{D}>) {}\n",
    );
    assert_eq!(item.len(), 2, "{item:#?}");
    assert!(
        item.iter()
            .all(|(_, message)| message.contains("recursive constant definition")),
        "{item:#?}"
    );
}
