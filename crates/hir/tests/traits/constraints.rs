use std::path::Path;

use common::diagnostics::{CompleteDiagnostic, cmp_complete_diagnostics};
use dir_test::{Fixture, dir_test};
use fe_hir::{
    hir_def::TopLevelMod,
    test_db::{HirAnalysisTestDb, initialize_test_analysis_pass},
};

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/constraints",
    glob: "*.fe"
)]
fn constraints_standalone(fixture: Fixture<&str>) {
    let mut db = HirAnalysisTestDb::default();
    let path = Path::new(fixture.path());
    let file_name = path.file_name().and_then(|file| file.to_str()).unwrap();
    let file = db.new_stand_alone(file_name.into(), fixture.content());
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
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

fn assert_unsatisfied_bound(diags: &[CompleteDiagnostic], expected: &str) {
    assert!(
        diags.iter().any(|diag| {
            diag.message == "trait bound is not satisfied"
                && diag
                    .sub_diagnostics
                    .iter()
                    .any(|sub| sub.message.contains(expected))
        }),
        "expected unsatisfied bound containing `{expected}`, got diagnostics: {diags:#?}"
    );
}

fn assert_required_by_bound(diags: &[CompleteDiagnostic], callable_name: &str) {
    let expected = format!("required by this bound on `{callable_name}`");
    assert!(
        diags.iter().any(|diag| {
            diag.sub_diagnostics
                .iter()
                .any(|sub| sub.message.contains(&expected))
        }),
        "expected call-bound note containing `{expected}`, got diagnostics: {diags:#?}"
    );
}

#[test]
fn free_function_calls_check_instantiated_constraints_without_effects() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_calls_check_instantiated_constraints_without_effects.fe".into(),
        r#"
trait Other {}

fn needs<T>(x: T)
where
    T: Other
{}

fn caller() {
    let x: u8 = 1
    needs(x)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_unsatisfied_bound(&diags, "`u8` doesn't implement `Other`");
}

#[test]
fn free_function_calls_accept_satisfied_constraints_without_effects() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_calls_accept_satisfied_constraints_without_effects.fe".into(),
        r#"
trait Other {}

impl Other for u8 {}

fn needs<T>(x: T)
where
    T: Other
{}

fn caller() {
    let x: u8 = 1
    needs(x)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn free_function_call_constraints_defer_through_if_join() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_call_constraints_defer_through_if_join.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Other {}

fn make<T>() -> T
where
    T: Other
{
    unsafe { todo() }
}

fn caller(flag: bool) {
    let one: u8 = 1
    let x = if flag { make() } else { one }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_unsatisfied_bound(&diags, "`u8` doesn't implement `Other`");
}

#[test]
fn free_function_call_constraints_accept_if_join_after_inference() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_call_constraints_accept_if_join_after_inference.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Other {}

impl Other for u8 {}

fn make<T>() -> T
where
    T: Other
{
    unsafe { todo() }
}

fn caller(flag: bool) {
    let one: u8 = 1
    let x = if flag { make() } else { one }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn free_function_call_constraints_defer_through_array_literals() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_call_constraints_defer_through_array_literals.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Other {}

fn make<T>() -> T
where
    T: Other
{
    unsafe { todo() }
}

fn caller() {
    let one: u8 = 1
    let xs = [make(), one]
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_unsatisfied_bound(&diags, "`u8` doesn't implement `Other`");
}

#[test]
fn free_function_call_constraints_accept_array_literals_after_inference() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_call_constraints_accept_array_literals_after_inference.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Other {}

impl Other for u8 {}

fn make<T>() -> T
where
    T: Other
{
    unsafe { todo() }
}

fn caller() {
    let one: u8 = 1
    let xs = [make(), one]
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn free_function_call_constraints_processed_to_a_fixed_point() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_call_constraints_processed_to_a_fixed_point.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Link<T> {}

struct Leaf {}
struct Mid {}

impl Link<Mid> for Leaf {}
impl Link<u256> for Mid {}

// `U: Link<T>` is declared before `V: Link<U>` but is ambiguous until the
// latter binds `U`, so a single pass over the bounds leaves `T` unresolved.
fn chain<T, U: Link<T>, V: Link<U>>(_ value: V) -> T {
    unsafe { todo() }
}

fn caller() -> u256 {
    chain(Leaf {}) + 1
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn method_call_constraints_defer_through_if_join() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "method_call_constraints_defer_through_if_join.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Other {}

trait Make {
    fn make<T>(self) -> T
    where
        T: Other
}

struct Factory {}

impl Make for Factory {
    fn make<T>(self) -> T
    where
        T: Other
    {
        unsafe { todo() }
    }
}

fn caller(flag: bool) {
    let one: u8 = 1
    let x = if flag { Factory {}.make() } else { one }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_unsatisfied_bound(&diags, "`u8` doesn't implement `Other`");
}

#[test]
fn method_call_constraints_accept_if_join_after_inference() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "method_call_constraints_accept_if_join_after_inference.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Other {}

impl Other for u8 {}

trait Make {
    fn make<T>(self) -> T
    where
        T: Other
}

struct Factory {}

impl Make for Factory {
    fn make<T>(self) -> T
    where
        T: Other
    {
        unsafe { todo() }
    }
}

fn caller(flag: bool) {
    let one: u8 = 1
    let x = if flag { Factory {}.make() } else { one }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn free_function_call_constraints_diagnose_generic_body_bounds() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "free_function_call_constraints_diagnose_generic_body_bounds.fe".into(),
        r#"
extern {
    fn todo() -> !
}

trait Other {}

fn make<T>() -> T
where
    T: Other
{
    unsafe { todo() }
}

fn caller<U>() -> U {
    make()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_unsatisfied_bound(&diags, "`U` doesn't implement `Other`");
    assert_required_by_bound(&diags, "make");
}

#[test]
fn deferred_method_call_constraints_substitute_self_assoc_bounds() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "deferred_method_call_constraints_substitute_self_assoc_bounds.fe".into(),
        r#"
trait Other {}

trait MakeFromU8 {
    type Assoc

    fn make(self, tag: u8)
    where
        Self::Assoc: Other
}

trait MakeFromBool {
    type Assoc

    fn make(self, tag: bool)
    where
        Self::Assoc: Other
}

struct Factory {}

impl MakeFromU8 for Factory {
    type Assoc = u8

    fn make(self, tag: u8)
    where
        Self::Assoc: Other
    {}
}

impl MakeFromBool for Factory {
    type Assoc = bool

    fn make(self, tag: bool)
    where
        Self::Assoc: Other
    {}
}

fn caller(tag: u8) {
    let factory = Factory {}
    factory.make(tag)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_unsatisfied_bound(&diags, "`u8` doesn't implement `Other`");
    assert_required_by_bound(&diags, "make");
}

#[test]
fn deferred_method_call_constraint_solution_disambiguates_return_type() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "deferred_method_call_constraint_solution_disambiguates_return_type.fe".into(),
        r#"
trait PickA<T> {}
trait PickB<T> {}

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

impl PickA<A> for Subject {}
impl PickB<B> for Subject {}

extern {
    fn todo() -> !
}

trait FooA {
    fn foo<P: HasOutput, Q: PickA<P>>(self, _ value: Q) -> P::Output
}

trait FooB {
    fn foo<P: HasOutput, Q: PickB<P>>(self, _ value: Q) -> P::Output
}

impl FooA for S {
    fn foo<P: HasOutput, Q: PickA<P>>(self, _ value: Q) -> P::Output {
        unsafe { todo() }
    }
}

impl FooB for S {
    fn foo<P: HasOutput, Q: PickB<P>>(self, _ value: Q) -> P::Output {
        unsafe { todo() }
    }
}

fn probe() {
    let s = S {}
    let value: u256 = s.foo(Subject {})
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn unknown_associated_binding_is_reported() {
    let messages = |source: &str| {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("unknown_binding.fe".into(), source);
        let (top_mod, _) = db.top_mod(file);
        diagnostics_for(&db, top_mod)
    };
    let supers =
        "trait Super {\n    type Item\n    fn get(self) -> Self::Item\n}\ntrait Sub: Super {}\n";

    // A family is a goal, which an unknown binding could never satisfy. (A
    // bound with an unknown binding is accepted, as before.)
    let source = "trait Eq {}\nstruct Family<P: * -> Constraint> {}\ntype Phantom = Family<trait Eq<NoSuchAssoc = u8>>\n";
    let diags = messages(source);
    assert!(
        diags
            .iter()
            .any(|diag| diag.message == "`Eq` has no associated type `NoSuchAssoc`"),
        "{source}: {diags:#?}"
    );
    let source = "trait Eq {}\nfn f<T: Eq<NoSuchAssoc = u8>>() {}\n";
    let diags = messages(source);
    assert!(diags.is_empty(), "{source}: {diags:#?}");

    // An item declared only by a super trait is bound on that trait.
    let diags = messages(&format!(
        "{supers}struct Family<P: * -> Constraint> {{}}\ntype Phantom = Family<trait Sub<Item = u8>>\n"
    ));
    let reported = diags
        .iter()
        .find(|diag| diag.message == "`Sub` has no associated type `Item`")
        .unwrap_or_else(|| panic!("{diags:#?}"));
    assert!(
        reported
            .notes
            .iter()
            .any(|note| note.contains("`Item` is declared by `Super`")),
        "{reported:#?}"
    );

    // Binding it on the trait that declares it is accepted.
    let diags = messages(&format!(
        "{supers}fn g<T: Super<Item = u8>>(_ t: T) -> u8 {{ t.get() }}\n"
    ));
    assert!(diags.is_empty(), "{diags:#?}");

    // A shape bound at a mode is named as a shape.
    let diags = messages(
        "trait Super {\n    type Item\n    shape Step\n}\ntrait Sub: Super {}\nstruct Family<P: * -> Constraint> {}\n\ntype Bad1 = Family<trait Sub<Item = u8>>\ntype Bad2 = Family<trait Sub<Step<ref> = ref u8>>\n",
    );
    assert!(
        diags
            .iter()
            .any(|diag| diag.message == "`Sub` has no associated shape `Step`"),
        "{diags:#?}"
    );
    assert!(
        diags
            .iter()
            .any(|diag| diag.message == "`Sub` has no associated type `Item`"),
        "{diags:#?}"
    );
}

#[test]
fn qualified_application_checks_arguments() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "qualified_application_errors.fe".into(),
        r#"
trait Transform {
    type Out: * -> *
    type Scalar
}
fn over<S: Transform>(_ x: own <S as Transform>::Out<u32, u8>) {}
fn wrong<S: Transform>(_ x: own <S as Transform>::Out<4>) {}
fn named<S: Transform>(_ x: own <S as Transform>::Out<Item = u8>) {}
fn extra<S: Transform>(_ x: own <S as Transform>::Scalar<u32>) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_eq!(diags.len(), 4, "{diags:#?}");
    for expected in [
        "expected a normal type",
        "an associated type binding names a trait's associated type",
        "incorrect number of generic arguments for `Out`; expected 1, given 2",
        "incorrect number of generic arguments for `Scalar`; expected 0, given 1",
    ] {
        assert!(diags.iter().any(|d| d.message == expected), "{diags:#?}");
    }
}
