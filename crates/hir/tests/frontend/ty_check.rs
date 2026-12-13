use std::path::Path;

use common::diagnostics::{CompleteDiagnostic, cmp_complete_diagnostics};
use fe_hir::analysis::ty::{
    ty_check::{check_contract_recv_arm_body, check_func_body},
    ty_def::{Kind, TyId},
};
use fe_hir::hir_def::{Expr, Partial, TopLevelMod};
use fe_hir::span::LazySpan;
use fe_hir::test_db::{HirAnalysisTestDb, initialize_test_analysis_pass};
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
fn impl_written_const_argument_mismatches() {
    let mut db = HirAnalysisTestDb::default();
    let source = include_str!("../../test_files/impl_written_const_argument_mismatches.fe");
    let name = "impl_written_const_argument_mismatches.fe";
    let file = db.new_stand_alone(name.into(), source);
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    let expected: Vec<_> = source
        .match_indices("Provider<true>")
        .map(|(i, _)| i)
        .collect();
    assert_eq!(diags.len(), 3, "{diags:#?}");
    for (diag, start) in diags.iter().zip(expected) {
        assert_eq!(diag.error_code.to_string(), "3-0011");
        assert_eq!(
            usize::from(diag.primary_span().unwrap().range.start()),
            start
        );
        assert!(diagnostics_contain(
            std::slice::from_ref(diag),
            "expected `usize` type here, but `bool` is given",
        ));
    }

    // The same positions with a `usize` argument are valid. A separate
    // database and file name keep the earlier file contents from being reused.
    let valid = source.replace("Provider<true>", "Provider<1>");
    let mut valid_db = HirAnalysisTestDb::default();
    let file = valid_db.new_stand_alone("impl_written_const_argument_valid.fe".into(), &valid);
    let (top_mod, _) = valid_db.top_mod(file);
    let diags = diagnostics_for(&valid_db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn malformed_default_is_diagnosed_at_declaration() {
    let mut db = HirAnalysisTestDb::default();
    let source = include_str!("../../test_files/malformed_default_at_declaration.fe");
    let file = db.new_stand_alone("malformed_default_at_declaration.fe".into(), source);
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    let [diag] = diags.as_slice() else {
        panic!("expected one diagnostic at the declaration, got {diags:#?}");
    };
    assert_eq!(diag.error_code.to_string(), "3-0012");
    assert_eq!(
        usize::from(diag.primary_span().unwrap().range.start()),
        source.find("String<u8>").unwrap(),
    );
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

    let inhabited = db.new_stand_alone("uninhabited_cycle.fe".into(), &source("u256"));
    let (top_mod, _) = db.top_mod(inhabited);
    let diags = diagnostics_for(&db, top_mod);
    assert!(diags.is_empty(), "{diags:#?}");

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
fn a_written_family_follows_the_visibility_of_a_written_type() {
    // The trait of a family is checked where an ordinary path is checked, so a
    // private trait in a family reports exactly where a private struct reports.
    let header = "mod inner {\n    VIS struct S {}\n    pub struct W<T> {}\n    pub struct V<T, U> {}\n    VIS trait Secret {}\n}\ntrait HasItem {\n    type Item\n}\ntrait Marker {}\nstruct Family<P: * -> Constraint> {}\n";
    let codes = |vis: &str, body: &str| {
        let mut db = HirAnalysisTestDb::default();
        let source = format!("{}{body}", header.replace("VIS", vis));
        let file = db.new_stand_alone("written_types.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect::<Vec<_>>()
    };

    // Each written-type position checks visibility, including effect keys.
    // The ordinary type and the family report the same diagnostics.
    for body in [
        "impl Marker for W<X> {}\n",
        "impl W<X> {}\n",
        "fn f() { let _: W<X> = inner::W {} }\n",
        "fn f() { let _f = |_x: W<X>| {} }\n",
        "fn f(_ x: W<X>) {}\n",
        "struct Holder { field: W<X> }\n",
        "type Alias = W<X>\n",
        "fn f() uses (e: W<X>) {}\n",
    ] {
        let ordinary = codes("", &body.replace("W<X>", "inner::W<inner::S>"));
        let family = codes(
            "",
            &body.replace("W<X>", "inner::W<Family<trait inner::Secret>>"),
        );
        assert_eq!(family, ordinary, "{body}");
        assert!(ordinary.iter().any(|code| code == "2-0003"), "{body}");
        // The same program with public names has no diagnostics.
        assert_eq!(
            codes(
                "pub",
                &body.replace("W<X>", "inner::W<Family<trait inner::Secret>>")
            ),
            Vec::<String>::new(),
            "{body}"
        );
    }
    // A `where` subject also checks visibility. A concrete subject reports
    // the concrete-type restriction alongside the private name.
    assert_eq!(
        codes(
            "",
            "fn f<T>() where inner::V<T, inner::W<Family<trait inner::Secret>>>: Marker {}\n"
        ),
        ["2-0003"]
    );
    assert_eq!(
        codes(
            "pub",
            "fn f<T>() where inner::V<T, inner::W<Family<trait inner::Secret>>>: Marker {}\n"
        ),
        Vec::<String>::new()
    );
    let mut direct = codes("", "fn f() where trait inner::Secret: Marker {}\n");
    direct.sort();
    let mut ordinary_direct = codes("", "fn f() where inner::S: Marker {}\n");
    ordinary_direct.sort();
    assert_eq!(ordinary_direct, ["2-0003", "6-0005"]);
    assert_eq!(direct, ordinary_direct);

    let duplicate = codes(
        "pub",
        "fn f(_ x: Family<trait HasItem<Item = u8, Item = u16>>) {}\n",
    );
    assert_eq!(duplicate, ["3-0086"]);

    // Ordinary annotations keep compiling, and written-type visibility holds
    // for a private name in a `let` type without a family.
    let controls = codes(
        "pub",
        "fn g() { let _: inner::W<u8> = inner::W {}\n    let _: (u8, bool) = (1, true)\n    let _: [u8; 2] = [1, 2] }\n",
    );
    assert_eq!(controls, Vec::<String>::new());
    let unchanged = codes("", "fn g() { let _: inner::W<inner::S> = inner::W {} }\n");
    assert_eq!(unchanged, ["2-0003"]);
}

#[test]
fn inherent_impls_on_constraint_types_are_refused() {
    let codes = |source: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("inherent_constraint.fe".into(), source);
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect::<Vec<_>>()
    };

    // A trait family and a constraint term take no inherent implementation.
    for source in [
        "trait Foo {}\nimpl trait Foo {\n    pub fn bar() -> u256 { 1 }\n}\n",
        "trait Foo {}\ntype Goal<P: * -> Constraint, A> = P<A>\nimpl Goal<trait Foo, u8> {\n    pub fn bar() -> u256 { 1 }\n}\n",
    ] {
        let codes = codes(source);
        assert!(
            codes.iter().any(|code| code == "6-0011"),
            "{source}: {codes:?}"
        );
    }

    // A struct that takes a trait family as an argument is an ordinary type.
    let codes = codes(
        "trait Foo {}\nstruct Goal<P: * -> Constraint, A> {}\nimpl Goal<trait Foo, u8> {\n    pub fn bar() -> u256 { 1 }\n}\n",
    );
    assert_eq!(codes, Vec::<String>::new());
}

#[test]
fn constant_types_are_no_goal_or_family() {
    let messages = |source: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("constant_kind.fe".into(), source);
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).message)
            .collect::<Vec<_>>()
    };
    let codes = |source: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("constant_kind.fe".into(), source);
        let (module, _) = db.top_mod(file);
        let mut passes = initialize_test_analysis_pass();
        passes
            .run_on_module(&db, module)
            .into_iter()
            .map(|diag| diag.to_complete(&db).error_code.to_string())
            .collect::<Vec<_>>()
    };
    let star = "expected `*` kind in this context";

    // An associated constant of a trait has a type of kind `*`.
    let in_trait = messages(
        "trait Eq {}\ntrait Bad<G: (Constraint), P: * -> Constraint> {\n    const A: G\n    const B: P\n    const C: trait Eq\n}\n",
    );
    assert_eq!(
        in_trait.iter().filter(|message| *message == star).count(),
        3,
        "{in_trait:?}"
    );

    // So does a top-level constant, which is not evaluated against another kind.
    let top_level = messages("trait Eq {}\nconst X: trait Eq = 1\n");
    assert_eq!(
        top_level.iter().filter(|message| *message == star).count(),
        1,
        "{top_level:?}"
    );
    // The constant is refused without an internal error, whose codes are the
    // 16-series.
    let top_level_codes = codes("trait Eq {}\nconst X: trait Eq = 1\n");
    assert!(
        !top_level_codes.iter().any(|code| code.starts_with("16-")),
        "{top_level_codes:?}"
    );

    // Ordinary constants have no diagnostics.
    let ordinary = messages("trait Ok<T> {\n    const A: T\n}\nconst Y: u8 = 1\n");
    assert_eq!(ordinary, Vec::<String>::new());

    // A type constructor also has non-`*` kind, so the constant-type check on
    // the base refuses it uniformly without an internal error.
    let constructor_in_trait = messages("trait T {\n    const D: Option\n}\n");
    assert_eq!(constructor_in_trait, vec![star.to_string()]);
    let constructor = messages("const C: Option = 1\n");
    assert_eq!(constructor, vec![star.to_string()]);
    let constructor_codes = codes("const C: Option = 1\n");
    assert!(
        !constructor_codes.iter().any(|code| code.starts_with("16-")),
        "{constructor_codes:?}"
    );
}
