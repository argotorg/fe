use std::path::Path;

use common::diagnostics::{CompleteDiagnostic, cmp_complete_diagnostics};
use dir_test::{Fixture, dir_test};
use fe_hir::{
    analysis::ty::ty_def::TyData,
    hir_def::{ItemKind, TopLevelMod},
    semantic::param_env,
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

#[test]
fn repeated_projections_require_the_intermediate_trait_and_exact_bound() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "repeated_projection_errors.fe".into(),
        r#"
trait Marker {}
trait Other {}
trait Mirror {
    type Out: Marker
    type Extra
}

fn needs<T: Marker>() {}
fn other<T: Other>() {}

fn missing<T: Mirror>() {
    needs<<<T as Mirror>::Out as Mirror>::Out>()
}

fn unrelated<T: Mirror>() where T::Out: Mirror {
    other<T::Out::Out>()
}

fn wrong<T: Mirror>() where T::Out: Mirror {
    needs<T::Out::Extra>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_unsatisfied_bound(&diags, "`T::Out` doesn't implement `Mirror`");
    assert_unsatisfied_bound(&diags, "`T::Out::Out` doesn't implement `Other`");
    assert_unsatisfied_bound(&diags, "`T::Out::Extra` doesn't implement `Marker`");
}

#[test]
fn many_parameters_preserve_all_depth_two_bounds_without_cutoff() {
    let mut src = String::from("trait A { type Next: B }\ntrait B {\n");
    for i in 0..23 {
        src.push_str(&format!("    type N{i}: A\n"));
    }
    src.push_str("}\nfn needs_a<T: A>() {}\nfn check<");
    for i in 0..23 {
        if i > 0 {
            src.push_str(", ");
        }
        src.push_str(&format!("T{i}: A"));
    }
    src.push_str(">() {\n");
    for i in 0..23 {
        src.push_str(&format!("    needs_a<T{i}::Next::N{i}>()\n"));
    }
    src.push_str("}\n");

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("many_params_depth_two.fe".into(), &src);
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn large_acyclic_assoc_graph_preserves_all_bounds() {
    let mut src = String::from("trait Marker {}\ntrait Inner {\n");
    for i in 0..24 {
        src.push_str(&format!("    type M{i}: Marker\n"));
    }
    src.push_str("}\ntrait Outer {\n");
    for i in 0..24 {
        src.push_str(&format!("    type I{i}: Inner\n"));
    }
    src.push_str("}\nfn needs_marker<T: Marker>() {}\nfn check<T: Outer>() {\n");
    src.push_str("    needs_marker<T::I0::M0>()\n");
    src.push_str("    needs_marker<T::I23::M23>()\n");
    src.push_str("}\n");

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("large_acyclic_assoc_graph.fe".into(), &src);
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn mutually_recursive_multi_assoc_traits_stay_bounded() {
    let src = r#"
trait A { type Next: A + B + C + D }
trait B { type Next: A + B + C + D }
trait C { type Next: A + B + C + D }
trait D { type Next: A + B + C + D }
trait Marker {}
trait R {
    type A0: R
    type A1: R
    type A2: R
    type A3: R
    type A4: R
    type A5: R
    type A6: R
    type A7: R
    type Leaf: Marker
}
fn needs_d<T: D>() {}
fn needs_marker<T: Marker>() {}
fn check<T: A, U: R>() {
    needs_d<<T::Next as A>::Next>()
    needs_marker<U::A0::A7::Leaf>()
}
"#;

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("multi_assoc_cycles.fe".into(), src);
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn distinct_sibling_equalities_hold_in_both_declaration_orders() {
    for (first, second) in [("Left", "Right"), ("Right", "Left")] {
        let mut db = HirAnalysisTestDb::default();
        let src = format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait C {{
    type Other
    type Out: Sub<Elem = Self::Other>
}}
trait A {{
    type {first}: C
    type {second}: C
}}
fn needs_marker<T: Marker>() {{}}
fn check<T: A>() {{
    needs_marker<T::Left::Other>()
    needs_marker<T::Right::Other>()
}}
"#
        );
        let file = db.new_stand_alone("distinct_siblings.fe".into(), &src);
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }
}

#[test]
fn recursive_siblings_with_equality_keep_eager_bounds_bounded() {
    assert_bounded_recursive_bounds(
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait R<X> {
    type A0: R<X>
    type A1: R<X>
    type A2: R<X>
    type A3: R<X>
    type A4: R<X>
    type A5: R<X>
    type A6: R<X>
    type A7: R<X>
    type Out: Sub<Elem = X>
}
fn needs_marker<T: Marker>() {}
fn check<T: R<U>, U>() {
    needs_marker<U>()
}
"#,
    );
}

#[test]
fn recursive_siblings_with_changing_arguments_keep_eager_bounds_bounded() {
    let count = recursive_bound_count(
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait R<X> {
    type A: R<(X, u8)>
    type B: R<(X, u16)>
    type C: R<(X, u32)>
    type D: R<(X, u64)>
    type Out: Sub<Elem = X>
}
fn needs_marker<T: Marker>() {}
fn check<T: R<U>, U>() {
    needs_marker<U>()
}
"#,
    );
    // Four distinct edges yield 4 + 12 + 24 + 24 nonempty paths.
    // Include the seven predicates present before those paths expand.
    assert_eq!(count, 7 + 4 + 12 + 24 + 24);
}

#[test]
fn recursive_argument_swap_preserves_both_marker_bounds() {
    assert_bounded_recursive_bounds(
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait R<X, Y> {
    type Next: R<Y, X>
    type Out: Sub<Elem = X>
}
fn needs_marker<T: Marker>() {}
fn check<T: R<X, Y>, X, Y>() {
    needs_marker<X>()
    needs_marker<Y>()
}
"#,
    );
}

#[test]
fn recursive_argument_swap_preserves_factored_marker_bounds() {
    assert_bounded_recursive_bounds(
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait Bridge<X> { type Out: Sub<Elem = X> }
trait R<X, Y> {
    type Next: R<Y, X>
    type Via: Bridge<X>
}
fn needs_marker<T: Marker>() {}
fn check<T: R<X, Y>, X, Y>() {
    needs_marker<X>()
    needs_marker<Y>()
}
"#,
    );
}

#[test]
fn factored_sibling_equalities_keep_distinct_receivers() {
    assert_bounded_recursive_bounds(
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait Bridge<X> { type Out: Sub<Elem = X> }
trait C {
    type Other
    type Via: Bridge<Self::Other>
}
trait A {
    type Left: C
    type Right: C
}
fn needs_marker<T: Marker>() {}
fn check<T: A>() {
    needs_marker<T::Left::Other>()
    needs_marker<T::Right::Other>()
}
"#,
    );
}

#[test]
fn cross_swap_preserves_marker_bounds_in_both_declaration_orders() {
    let left = "type Left: C<X, Y>";
    let right = "type Right: B<Y, X>";
    for (first, second) in [(left, right), (right, left)] {
        assert_bounded_recursive_bounds(&format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait B<X, Y> {{
    type Out: Sub<Elem = X>
    type Next: C<Y, X>
}}
trait C<X, Y> {{
    type Out: Sub<Elem = Y>
    type Next: B<X, Y>
}}
trait Root<X, Y> {{
    {first}
    {second}
}}
fn needs_marker<T: Marker>() {{}}
fn check<T: Root<X, Y>, X, Y>() {{
    needs_marker<X>()
    needs_marker<Y>()
}}
"#
        ));
    }
}

#[test]
fn growing_cycle_preserves_marker_bounds_in_both_declaration_orders() {
    let left = "type Left: C<X>";
    let right = "type Right: B<X>";
    for (first, second) in [(left, right), (right, left)] {
        assert_bounded_recursive_bounds(&format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait B<Z>: Sub<Elem = Z> {{ type Next: C<Z> }}
trait C<X> {{ type Next: B<(X, u8)> }}
trait Root<X> {{
    {first}
    {second}
}}
fn needs_marker<T: Marker>() {{}}
fn check<T: Root<X>, X>() {{
    needs_marker<X>()
    needs_marker<(X, u8)>()
}}
"#
        ));
    }
}

#[test]
fn factored_growing_cycle_preserves_marker_bounds_in_both_declaration_orders() {
    let left = "type Left: C<X>";
    let right = "type Right: B<X>";
    for (first, second) in [(left, right), (right, left)] {
        assert_bounded_recursive_bounds(&format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait B<Z>: Sub<Elem = Z> {{ type Next: C<Z> }}
trait C<X> {{ type Next: B<(X, u8)> }}
trait Hub<X> {{
    {first}
    {second}
}}
trait Root<X> {{ type Via: Hub<X> }}
fn needs_marker<T: Marker>() {{}}
fn check<T: Root<X>, X>() {{
    needs_marker<X>()
    needs_marker<(X, u8)>()
}}
"#
        ));
    }
}

#[test]
fn cyclic_sibling_growing_cycle_preserves_marker_bounds_in_both_declaration_orders() {
    let left = "type Left: D<X>";
    let right = "type Right: B<X>";
    for (first, second) in [(left, right), (right, left)] {
        assert_bounded_recursive_bounds(&format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait B<Z>: Sub<Elem = Z> {{ type Next: C<Z> }}
trait D<X> {{ type Back: C<X> }}
trait C<X> {{
    type Next: B<(X, u8)>
    type Loop: D<X>
}}
trait Hub<X> {{
    {first}
    {second}
}}
trait Root<X> {{ type Via: Hub<X> }}
fn needs_marker<T: Marker>() {{}}
fn check<T: Root<X>, X>() {{
    needs_marker<X>()
    needs_marker<(X, u8)>()
}}
"#
        ));
    }
}

#[test]
fn interleaved_exit_does_not_publish_unfinished_scc_in_both_orders() {
    let left = "type Left: D<X>";
    let right = "type Right: B<X>";
    for (first, second) in [(left, right), (right, left)] {
        assert_bounded_recursive_bounds(&format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait Exit<X> {{ type Out: Sub<Elem = X> }}
trait B<Z>: Sub<Elem = Z> {{ type Next: C<Z> }}
trait D<X> {{ type Back: C<X> }}
trait C<X> {{
    type Next: B<(X, u8)>
    type Extra: Exit<X>
    type Loop: D<X>
}}
trait Hub<X> {{
    {first}
    {second}
}}
trait Root<X> {{ type Via: Hub<X> }}
fn needs_marker<T: Marker>() {{}}
fn check<T: Root<X>, X>() {{
    needs_marker<X>()
    needs_marker<(X, u8)>()
}}
"#
        ));
    }
}

#[test]
fn recursive_clique_with_unrelated_self_bound_stays_bounded() {
    let count = assert_bounded_recursive_bounds(
        r#"
trait Marker {}
trait Tag<T> {}
trait Sub { type Elem: Marker }
trait Exit<X> {
    type Other
    type Extra: Tag<Self::Other>
    type Out: Sub<Elem = X>
}
trait A<X> { type Step: B<X> + C<X> + D<X> + Exit<X> }
trait B<X> { type Step: A<X> + C<X> + D<X> + Exit<X> }
trait C<X> { type Step: A<X> + B<X> + D<X> + Exit<X> }
trait D<X> { type Step: A<X> + B<X> + C<X> + Exit<X> }
fn needs_marker<T: Marker>() {}
fn check<T: A<U>, U>() { needs_marker<U>() }
"#,
    );
    assert!(count <= 20, "eagerly collected {count} predicates");
}

#[test]
fn recursive_clique_with_independent_exits_stays_bounded() {
    for extra in ["", " + Exit<X>"] {
        let src = format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait Exit<X> {{ type Out: Sub<Elem = X> }}
trait A<X> {{ type Step: B<X> + C<X> + D<X>{extra} }}
trait B<X> {{ type Step: A<X> + C<X> + D<X>{extra} }}
trait C<X> {{ type Step: A<X> + B<X> + D<X>{extra} }}
trait D<X> {{ type Step: A<X> + B<X> + C<X> + Exit<X> }}
fn needs_marker<T: Marker>() {{}}
fn check<T: A<U>, U>() {{
    needs_marker<U>()
}}
"#
        );
        let count = assert_bounded_recursive_bounds(&src);
        assert!(count <= 20, "eagerly collected {count} predicates");
    }
}

#[test]
fn mutually_recursive_clique_with_root_equality_stays_bounded() {
    assert_bounded_recursive_bounds(
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait A<X> {
    type Next: B<X> + C<X> + D<X>
    type Out: Sub<Elem = X>
}
trait B<X> { type Next: A<X> + C<X> + D<X> }
trait C<X> { type Next: A<X> + B<X> + D<X> }
trait D<X> { type Next: A<X> + B<X> + C<X> }
fn needs_marker<T: Marker>() {}
fn check<T: A<U>, U>() {
    needs_marker<U>()
}
"#,
    );
}

fn assert_bounded_recursive_bounds(src: &str) -> usize {
    let count = recursive_bound_count(src);
    assert!(count < 64, "eagerly collected {count} predicates");
    count
}

fn recursive_bound_count(src: &str) -> usize {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("recursive_siblings.fe".into(), src);
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|n| n.data(&db) == "check")
        })
        .unwrap();
    let count = param_env(&db, ItemKind::Func(check)).list(&db).len();
    db.assert_no_diags(top_mod);
    count
}

#[test]
fn recursive_return_edge_preserves_finite_equality_transfer() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "recursive_return_edge.fe".into(),
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait A<X> { type B: B<X> }
trait B<X> { type C: C<X> }
trait C<X> {
    type Back: B<X>
    type Out: Sub<Elem = X>
}
fn needs_marker<T: Marker>() {}
fn check<T: A<U>, U>() {
    needs_marker<U>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn acyclic_depth_two_equality_transfer_and_composite_subject_preserve_bounds() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "acyclic_equality_transfer.fe".into(),
        r#"
trait Marker {}
trait Sub {
    type Elem: Marker
}
trait BoundSub<X>: Sub<Elem = X> {}
trait BoundSubCyclic<X>: Sub<Elem = X> {
    type Next: BoundSubCyclic<X>
}
trait C<X> {
    type Out: Sub<Elem = X>
}
trait CCyclicSibling<X> {
    type Loop: CCyclicSibling<X>
    type Out: Sub<Elem = X>
}
trait CCyclicTarget<X> {
    type Out: BoundSubCyclic<X>
}
trait WrapC<X> {
    type Out: BoundSub<X>
}
trait SiblingC {
    type Other
    type Out: Sub<Elem = Self::Other>
}
trait A<X> {
    type B: C<X>
}
trait ACyclicSibling<X> {
    type B: CCyclicSibling<X>
}
trait ACyclicTarget<X> {
    type B: CCyclicTarget<X>
}
trait WrapA<X> {
    type B: WrapC<X>
}
trait SiblingA {
    type B: SiblingC
}
struct Pair<L, R> {
    left: L,
    right: R,
}
trait Bar {}
trait Foo: Bar {
    type Out: Marker
}

fn needs_marker<T: Marker>() {}
fn needs_bar<T: Bar>() {}

fn param_transfer<T: A<U>, U>() {
    needs_marker<U>()
}

fn cyclic_sibling_transfer<T: ACyclicSibling<U>, U>() {
    needs_marker<U>()
}

fn cyclic_target_transfer<T: ACyclicTarget<U>, U>() {
    needs_marker<U>()
}

fn supertrait_transfer<T: WrapA<U>, U>() {
    needs_marker<U>()
}

fn sibling_transfer<T: SiblingA>() {
    needs_marker<T::B::Other>()
}

fn composite_subject<T: A<u8>>() where Pair<T::B, u8>: Foo {
    needs_bar<Pair<T::B, u8>>()
    needs_marker<<Pair<T::B, u8> as Foo>::Out>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn depth_three_implied_equality_and_depth_one_normalized_bounds_have_no_ambiguity() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "implied_equality_no_ambiguity.fe".into(),
        r#"
trait Marker {}
trait Sub {
    type Out: Marker
}
trait BoundSub: Sub<Out = u8> {}
trait Wrap {
    type Mid: BoundSub
}
trait Outer {
    type Inner: Wrap
}
impl Marker for u8 {}
fn needs_marker<T: Marker>() {}
fn depth_three_implied<T: Outer>() {
    needs_marker<T::Inner::Mid::Out>()
}

trait Base<X> {
    type Item
    const K: u256
    fn base_method(self, _ x: X) -> Self::Item
}
trait Derived<X>: Base<X> {}
trait Mirror {
    type A
    type Out: Derived<Self::A>
}
fn depth_one_normalized<T: Mirror<A = u8>>(_ x: T::Out) -> u256 {
    let _: T::Out::Item = x.base_method(1)
    T::Out::K
}

fn depth_one_explicit_supertrait<T: Mirror<A = u8>>(_ x: T::Out) -> u256 where T::Out: Derived<T::A> {
    let _: T::Out::Item = x.base_method(1)
    T::Out::K
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn depth_two_state_pin_and_effect_rows_resolve_without_spurious_failures() {
    use fe_hir::analysis::ty::provider::is_state_pin;
    use fe_hir::hir_def::ItemKind;

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "depth_two_pin_and_effects.fe".into(),
        r#"
use core::marker::Pinned

trait InnerPin {
    type Leaf: Pinned
}
trait OuterPin {
    type Mid: InnerPin
}
struct DeepState<T: OuterPin> {
    marker: u256,
}
impl<T: OuterPin> Pinned for DeepState<T> {
    type Space = T::Mid::Leaf::Space
}

trait HasRow<X> {
    uses E
    fn ping() uses E
}
trait MidRow<X> {
    type Leaf: HasRow<X>
}
trait OuterRow<X> {
    type Mid: MidRow<X>
}
trait Holder {
    type Key
    type Inner: OuterRow<Self::Key>
}

fn ping_u8<R: HasRow<u8>>() uses (R::E) {}

fn use_depth_two_row<H: Holder<Key = u8>>() uses (H::Inner::Mid::Leaf::E) {
    H::Inner::Mid::Leaf::ping()
    ping_u8<H::Inner::Mid::Leaf>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let pin_impls: Vec<_> = top_mod
        .all_items(&db)
        .iter()
        .copied()
        .filter_map(|item| match item {
            ItemKind::ImplTrait(it) => Some(it),
            _ => None,
        })
        .collect();
    assert_eq!(pin_impls.len(), 1);
    assert!(is_state_pin(&db, pin_impls[0]));

    let bad_file = db.new_stand_alone(
        "not_state_pin.fe".into(),
        r#"
use core::marker::Pinned

trait FakePin {
    type Space
}
trait InnerBad {
    type Leaf: FakePin
}
trait OuterBad {
    type Mid: InnerBad
}
struct NotState<T: OuterBad> {
    marker: u256,
}
impl<T: OuterBad> Pinned for NotState<T> {
    type Space = T::Mid::Leaf::Space
}
"#,
    );
    let (bad_mod, _) = db.top_mod(bad_file);
    let bad_pin_impls: Vec<_> = bad_mod
        .all_items(&db)
        .iter()
        .copied()
        .filter_map(|item| match item {
            ItemKind::ImplTrait(it) => Some(it),
            _ => None,
        })
        .collect();
    assert_eq!(bad_pin_impls.len(), 1);
    assert!(!is_state_pin(&db, bad_pin_impls[0]));
}

#[test]
fn depth_two_projection_concrete_ctfe_evaluates_cleanly() {
    use fe_hir::analysis::semantic::{
        EvalOutcome, GenericSubst, SemConstScalar, SemConstValue, eval_body_owner_const,
    };
    use fe_hir::analysis::ty::ty_check::BodyOwner;
    use fe_hir::hir_def::{ItemKind, Partial};
    use num_bigint::BigInt;

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "depth_two_ctfe.fe".into(),
        r#"
trait Base {
    const K: u256
    const fn val(self) -> u256
}
trait Marker: Base {}
trait Mirror {
    type Out: Marker
}

const fn twice<T: Mirror>(_ x: T::Out::Out) -> u256 where T::Out: Mirror {
    x.val() + T::Out::Out::K
}

struct Leaf {}
impl Base for Leaf {
    const K: u256 = 7
    const fn val(self) -> u256 {
        42
    }
}
impl Marker for Leaf {}

struct Mid {}
impl Base for Mid {
    const K: u256 = 3
    const fn val(self) -> u256 {
        1
    }
}
impl Marker for Mid {}
impl Mirror for Mid {
    type Out = Leaf
}

struct Root {}
impl Mirror for Root {
    type Out = Mid
}

const RESULT: u256 = twice<Root>(Leaf {})
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let result_const = top_mod
        .all_items(&db)
        .iter()
        .copied()
        .filter_map(|item| match item {
            ItemKind::Const(c) => Some(c),
            _ => None,
        })
        .find(|c| matches!(c.name(&db), Partial::Present(n) if n.data(&db) == "RESULT"))
        .expect("missing `RESULT` const");
    let EvalOutcome::Ready(val) =
        eval_body_owner_const(&db, BodyOwner::Const(result_const), GenericSubst::none(&db))
    else {
        panic!("expected READY const eval");
    };
    let SemConstValue::Scalar {
        value: SemConstScalar::Int { value },
        ..
    } = val.value(&db)
    else {
        panic!("expected integer scalar result");
    };
    assert_eq!(value, &BigInt::from(49u64));
}

#[test]
fn implied_equality_with_unnormalized_non_self_arg_has_no_ambiguity() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "implied_eq_non_self_arg.fe".into(),
        r#"
trait Marker {}
trait Sub<X> {
    type Out: Marker
}
trait BoundSub<X>: Sub<X, Out = u8> {}
trait Wrap<X> {
    type Loop: Wrap<X>
    type Mid: BoundSub<X>
}
trait Outer {
    type A
    type Inner
}
impl Marker for u8 {}
fn needs_marker<T: Marker>() {}
fn f<T: Outer<A = u16>>() where T::Inner: Wrap<T::A> {
    needs_marker<<T::Inner::Mid as Sub<u16>>::Out>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn depth_two_capability_receivers_and_trait_default_self_resolve_methods() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "depth_two_capabilities.fe".into(),
        r#"
trait Marker {
    fn read_ref(self) -> u256
    fn write_mut(mut self)
}
trait Mirror {
    type Out: Marker
}

fn by_ref<T: Mirror>(_ x: ref T::Out::Out) -> u256 where T::Out: Mirror {
    x.read_ref()
}

fn by_mut<T: Mirror>(_ x: mut T::Out::Out) where T::Out: Mirror {
    x.write_mut()
}

fn by_default<T: Mirror>(_ x: T::Out::Out) -> u256 where T::Out: Mirror {
    x.read_ref()
}

trait SelfCaller: Mirror {
    fn call_through_self(x: ref Self::Out::Out) -> u256 where Self::Out: Mirror {
        x.read_ref()
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn inherited_assoc_type_bound_instantiates_owner_params_not_caller_params() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "inherited_assoc_bound_param_scope.fe".into(),
        r#"
trait Base<X> {
    type Item
}
trait Derived<X>: Base<X> {}
trait Owner<X> {
    type Out: Derived<X>
}

fn f<X, T: Owner<u8>>(_ x: T::Out::Item) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn finite_nonrepeating_same_trait_projection_preserves_equality_transfer() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "finite_same_trait_projection_equality.fe".into(),
        r#"
trait Marker {
    fn mark(self) -> u256
}
trait Sub {
    type Elem: Marker
}
trait R<X> {
    type A: R<Self>
    type C: R<Self>
    type Out: Sub<Elem = X>
}

fn use_ta<U, T: R<U>>(_ x: T::A) -> u256 {
    x.mark()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn const_expr_self_dependency_does_not_leak_synthetic_self_into_assumptions() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "const_expr_self_dependency.fe".into(),
        r#"
trait Marker {
    fn mark(self) -> u256
}
trait Sub {
    type Elem: Marker
}
trait C {
    const N: usize
    type Out: Sub<Elem = [u8; Self::N]>
}
trait A {
    type Inner: C
}

fn use_arr<T: A>(_ x: [u8; T::Inner::N]) -> u256 {
    x.mark()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn assoc_const_on_higher_kinded_projection() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "assoc_const_on_higher_kinded_projection.fe".into(),
        r#"
trait HasTag where Self: * -> * { const K: u8 }
trait Mid { type Out: * -> * + HasTag }
trait Outer { type Inner: Mid }
fn unapplied<T: Outer>() -> u8 { T::Inner::Out::K }
fn applied<T: Outer>() -> u8 { T::Inner::Out<u8>::K }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn assoc_const_uses_owner_arguments() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "assoc_const_uses_owner_arguments.fe".into(),
        r#"
trait Base<X> { const K: u256 }
trait Mid<X>: Base<X> {}
trait Derived<X>: Mid<X> {}
trait Owner<X> { type Out: Derived<X> }
fn f<X, T: Owner<u8>>() -> u256 { T::Out::K }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn growing_recursive_node_emits_local_equalities() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "growing_recursive_node_emits_local_equalities.fe".into(),
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait R<X> {
    type A: R<(X, u8)>
    type C: R<(X, u16)>
    type Out: Sub<Elem = X>
}
trait Root<X> { type Via: R<X> }
fn needs_marker<T: Marker>() {}
fn check<U, T: Root<U>>() {
    needs_marker<(U, u8)>()
    needs_marker<((U, u8), u16)>()
    needs_marker<((U, u16), u8)>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn default_method_self_is_a_real_equality_argument() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "default_method_self_is_a_real_equality_argument.fe".into(),
        r#"
trait Marker {}
trait Sub { type Elem: Marker }
trait Outer { type Inner }
fn needs_marker<T: Marker>() {}
trait R<X> {
    type Out: Sub<Elem = X>
    fn check<V: Outer>() where V::Inner: R<Self> {
        needs_marker<Self>()
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn independent_binding_survives_repeated_projection() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "independent.fe".into(),
        r#"
trait Step { type Next: Step }
trait Marker {}
trait Sub {
    type Elem
    type Other: Marker
}
trait Root<U>: Step {
    type Out: Sub<Elem = Self::Next::Next, Other = U>
}
fn needs_marker<T: Marker>() {}
fn check<U, T: Root<U>>() { needs_marker<U>() }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn projected_row_combines_explicit_and_implied_candidates() {
    for bound in ["A", "B"] {
        let mut db = HirAnalysisTestDb::default();
        let source = r#"
trait A { uses E }
trait B { uses E }
trait Mid { type Out: A }
trait Outer { type Inner: Mid }
fn check<T: Outer>() uses (T::Inner::Out::E) where T::Inner::Out: BOUND {}
"#
        .replace("BOUND", bound);
        let file = db.new_stand_alone("rows.fe".into(), &source);
        let (top_mod, _) = db.top_mod(file);
        if bound == "A" {
            db.assert_no_diags(top_mod);
        } else {
            let diags = diagnostics_for(&db, top_mod);
            assert!(
                diags
                    .iter()
                    .any(|diag| diag.message == "ambiguous effect row"),
                "{diags:#?}"
            );
        }
    }
}

#[test]
fn projected_method_keeps_implied_trait_visible() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "projected_method.fe".into(),
        r#"
mod m {
    pub trait A { fn tag(self) -> u256 }
    pub trait B { fn tag(self) -> u256 }
}
use m::B
trait Mid { type Out: m::A }
trait Outer { type Inner: Mid }
fn check<T: Outer>(x: T::Inner::Out) -> u256 where T::Inner::Out: B {
    x.tag()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert!(
        diags
            .iter()
            .any(|diag| diag.message == "multiple trait candidates found"),
        "{diags:#?}"
    );
}

#[test]
fn explicit_parameter_keeps_finite_repeated_projection_equality() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "finite_equality.fe".into(),
        r#"
trait Step { type Next: Step }
trait Sub { type Elem }
trait Root: Step { type Out: Sub<Elem = Self::Next::Next> }
fn check<U, T: Root<Out = U>>(x: <U as Sub>::Elem) -> T::Next::Next { x }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn declaration_bounds_use_owner_constraints() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "declaration_bounds_use_owner_constraints.fe".into(),
        r#"
trait Id { type Item }
trait Base {
    type Elem
    const VALUE: u256
}
trait Owner<X: Id> {
    type Out: Base<Elem = X::Item>
    fn get(x: Self::Out::Elem) -> X::Item { x }
    fn value() -> u256 { Self::Out::VALUE }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn parameter_keeps_repeated_projection_equality_from_supertrait() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "supertrait_equality.fe".into(),
        r#"
trait Base { type Elem }
trait R: Base<Elem = Self::Next::Next> { type Next: R }
fn f<T: R>(x: <T as Base>::Elem) -> T::Next::Next { x }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn implied_effect_row_normalizes_qualified_receiver() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "qualified_row.fe".into(),
        r#"
trait HasRow { uses E }
trait Mid<X> { type Out: HasRow }
trait Outer {
    type Key
    type Inner: Mid<Self::Key>
}
fn check<T: Outer<Key = u8>>() uses (<T::Inner as Mid<T::Key>>::Out::E) {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn projected_receiver_inherits_supertrait_equality_on_demand() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "projected_supertrait.fe".into(),
        r#"
trait Base { type Elem }
trait R: Base<Elem = Self::Next::Next> { type Next: R }
trait Outer { type Inner: R }
fn f<T: Outer>(x: <T::Inner as Base>::Elem) -> T::Inner::Next::Next { x }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn applied_receiver_keeps_repeated_projection_equality() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "applied_receiver.fe".into(),
        r#"
struct Wrap<U> { value: U }
trait Sub { type Elem }
trait Step { type Next: Step }
trait Root: Step { type Out: Sub<Elem = Self::Next::Next> }
fn f<T: Root<Out = Wrap<U>>, U>(x: <Wrap<U> as Sub>::Elem) -> T::Next::Next { x }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn growing_recursive_binding_on_applied_receiver_stays_bounded() {
    assert_bounded_recursive_bounds(
        r#"
struct Wrap<U> { value: U }
trait Step { type Next: Step }
trait R: Step { type Out: R<Out = Wrap<Self::Next::Next>> }
fn check<T: R<Out = Wrap<U>>, U>() {}
"#,
    );
}

#[test]
fn mutually_recursive_bindings_on_applied_receivers_stay_bounded() {
    assert_bounded_recursive_bounds(
        r#"
struct Wrap<U> { value: U }
trait Step { type Next: Step }
trait A: Step { type Out: B<Out = Wrap<Self::Next::Next>> }
trait B: Step { type Out: A<Out = Wrap<Self::Next::Next>> }
fn check<T: A<Out = Wrap<U>>, U>() {}
"#,
    );
}

#[test]
fn explicit_projection_bound_inherits_supertrait_equality() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "explicit_projection.fe".into(),
        r#"
trait Base { type Elem }
trait R: Base<Elem = Self::Next::Next> { type Next: R }
trait Outer { type Inner }
fn f<T: Outer>(x: <T::Inner as Base>::Elem) -> T::Inner::Next::Next where T::Inner: R { x }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn nested_projection_forwards_inherited_shape_access() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "nested_shape.fe".into(),
        r#"
trait Base { shape Step }
trait Returns: Base {
    fn at(self) -> Self::Step<ref>
}
trait Mid { type Out: Returns }
trait Outer { type Inner: Mid }
struct Wrap<T: Outer> { value: T::Inner::Out }
impl<T: Outer> Base for Wrap<T> {
    shape Step = T::Inner::Out::Step
}
impl<T: Outer> Returns for Wrap<T> {
    fn at(self) -> Self::Step<ref> { self.value.at() }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn nested_projection_normalizes_inherited_shape_access() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "nested_shape.fe".into(),
        r#"
trait Base<X> {
    type Other: Returns<X>
    shape Step
}
trait Returns<X>: Base<X> {
    fn at(self) -> Self::Step<ref>
}
trait Mid {
    type Key
    type Out: Returns<Self::Key>
}
trait Outer { type Inner: Mid<Key = u8> }
struct Wrap<T: Outer> { value: T::Inner::Out }
impl<T: Outer> Base<u8> for Wrap<T> {
    type Other = T::Inner::Out
    shape Step = T::Inner::Out::Step
}
impl<T: Outer> Returns<u8> for Wrap<T> {
    fn at(self) -> Self::Step<ref> { self.value.at() }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn constructor_growth_in_recursive_equality() {
    let count = recursive_bound_count(
        r#"
struct Wrap<U> { value: U }
trait R { type Out: R<Out = Wrap<Self>> }
fn check<T: R<Out = Wrap<U>>, U>() {}
"#,
    );
    // The receiver alternates between T and U under successive Wrap layers.
    assert_eq!(count, 5);
}

#[test]
fn constructor_growth_in_projected_bound_with_binding() {
    let count = recursive_bound_count(
        r#"
struct Wrap<U> { value: U }
trait R2<X> {
    type Tag
    type Out: R2<Wrap<X>, Tag = u8>
}
fn check<T: R2<U>, U>() {}
"#,
    );
    assert_eq!(count, 2);
}

#[test]
fn constructor_growth_in_supertrait_cycle() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "super_cycle.fe".into(),
        r#"
struct Wrap<U> { value: U }
trait Sup<X>: Sup<Wrap<X>> {}
fn check<T: Sup<U>, U>() {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    assert_eq!(param_env(&db, ItemKind::Func(check)).list(&db).len(), 3);
    assert!(
        diagnostics_for(&db, top_mod)
            .iter()
            .any(|diag| diag.message == "cyclic trait bounds are not allowed")
    );
}

#[test]
fn growing_receiver_retains_implied_equality() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "growing_receiver.fe".into(),
        r#"
struct Wrap<U> { value: U }
trait R {
    type Tag
    type Out: R<Tag = u8>
}
fn check<T: R<Out = Wrap<T>>>(x: <Wrap<T> as R>::Tag) -> u8 { x }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    let env = param_env(&db, ItemKind::Func(check));
    assert!(
        env.list(&db)
            .iter()
            .any(|pred| pred.pretty_print(&db, true) == "Wrap<T>: R<Tag = u8>"),
        "{}",
        env.pretty_print(&db)
    );
    db.assert_no_diags(top_mod);
}

#[test]
fn growing_receiver_supertrait() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "growing_super.fe".into(),
        r#"
struct Wrap<U> { value: U }
trait Sup {}
trait R: Sup {
    type Tag
    type Out: R<Tag = u8>
}
fn need<X: Sup>() {}
fn check<T: R<Out = Wrap<T>>>() { need<Wrap<T>>() }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn growing_binding_with_unchanged_receiver() {
    // Debug builds need more than the default test thread stack for this projection.
    std::thread::Builder::new()
        .stack_size(8 * 1024 * 1024)
        .spawn(check_growing_binding)
        .unwrap()
        .join()
        .unwrap();
}

fn check_growing_binding() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "growing_binding.fe".into(),
        r#"
struct Wrap<T> { value: T }

trait R {
    type Tag
    type Out: R<Out = Self, Tag = Wrap<Self::Tag>>
}

fn check<T: R<Out = T, Tag = u8>>() {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    let env = param_env(&db, ItemKind::Func(check));
    assert_eq!(env.list(&db).len(), 3);
    assert!(
        env.list(&db)
            .iter()
            .any(|pred| pred.pretty_print(&db, true) == "T: R<Out = T, Tag = Wrap<u8>>"),
        "{}",
        env.pretty_print(&db)
    );
    db.assert_no_diags(top_mod);
}

#[test]
fn growing_arguments_with_opaque_projection_binding() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "growing_arguments.fe".into(),
        r#"
struct Wrap<T> { value: T }
trait F<X> { type Item }
trait R<X>: F<X> + F<Wrap<X>> {
    type Out: R<Wrap<X>, Out = Self, Tag = <Self as F<Wrap<X>>>::Item>
    type Tag
}
fn check<T: R<X, Out = T, Tag = <T as F<X>>::Item>, X>() {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    let env = param_env(&db, ItemKind::Func(check));
    let bounds: Vec<_> = env
        .list(&db)
        .iter()
        .map(|p| p.pretty_print(&db, true))
        .filter(|s| s.starts_with("T: R<"))
        .collect();
    assert_eq!(
        bounds,
        [
            "T: R<X, Out = T, Tag = T::Item>",
            "T: R<Wrap<X>, Out = T, Tag = T::Item>",
            "T: R<Wrap<Wrap<X>>, Out = T, Tag = T::Item>"
        ]
    );
    db.assert_no_diags(top_mod);
}

#[test]
fn growing_binding_with_changing_projection() {
    // As above, recursive projection normalization needs more stack in debug builds.
    std::thread::Builder::new()
        .stack_size(8 * 1024 * 1024)
        .spawn(check_growing_binding_with_changing_projection)
        .unwrap()
        .join()
        .unwrap();
}

fn check_growing_binding_with_changing_projection() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "growing_binding_with_projection.fe".into(),
        r#"
struct Wrap<T> { value: T }
trait F<X> { type Item }
trait R: F<Self::Grow> + F<Wrap<Self::Grow>> {
    type Grow
    type Tag
    type Out: R<
        Out = Self,
        Grow = Wrap<Self::Grow>,
        Tag = <Self as F<Wrap<Self::Grow>>>::Item
    >
}
fn check<T: R<Out = T, Grow = u8, Tag = <T as F<u8>>::Item>>() {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    let env = param_env(&db, ItemKind::Func(check));
    let bounds: Vec<_> = env
        .list(&db)
        .iter()
        .map(|p| p.pretty_print(&db, true))
        .filter(|s| s.starts_with("T: R<"))
        .collect();
    assert_eq!(
        bounds,
        [
            "T: R<Out = T, Grow = u8, Tag = T::Item>",
            "T: R<Out = T, Grow = Wrap<u8>, Tag = T::Item>",
            "T: R<Out = T, Grow = Wrap<Wrap<u8>>, Tag = T::Item>"
        ]
    );
    db.assert_no_diags(top_mod);
}

#[test]
fn growing_projection_binding_with_equal_arguments() {
    recursive_bound_count(
        r#"
trait F<X> { type Item }
trait R: F<Self::Tag> {
    type Tag
    type Out: R<Out = Self, Tag = <Self as F<Self::Tag>>::Item>
}
fn check<T: R<Out = T, Tag = u8>>() {}
"#,
    );
}

#[test]
fn finite_projection_transition_preserves_marker() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "finite_projection.fe".into(),
        r#"
struct Wrap<X> { value: X }
trait F<X> { type Item }
trait Mark<X> {}
trait R<X>: Mark<X> + F<Wrap<u8>> {
    type Out: R<<Self as F<Wrap<u8>>>::Item, Out = Self>
}
fn check<T: F<u8> + R<<T as F<u8>>::Item, Out = T>>() {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    let env = param_env(&db, ItemKind::Func(check));
    // Both projections print as T::Item. Check the underlying F argument too.
    assert!(
        env.list(&db).iter().any(|pred| {
            pred.pretty_print(&db, true) == "T: Mark<T::Item>"
                && matches!(pred.args(&db)[1].data(&db), TyData::AssocTy(item)
                    if item.trait_.args(&db)[1].pretty_print(&db) == "Wrap<u8>")
        }),
        "{}",
        env.pretty_print(&db)
    );
    db.assert_no_diags(top_mod);
}

#[test]
fn independent_derivation_expands_pruned_predicate_in_both_root_orders() {
    check_independent_derivation("Wrap<Wrap<u8>>");
}

#[test]
fn independent_derivation_reexpands_depth_one_predicate_in_both_root_orders() {
    check_independent_derivation("Wrap<u8>");
}

fn check_independent_derivation(seed_arg: &str) {
    assert_nested_mark(
        "independent_derivation.fe",
        r#"
struct Wrap<X> { value: X }
trait Mark<X> {}
trait R<X>: Mark<X> {
    type Out: R<Wrap<X>, Out = Self>
}
trait Seed: R<SEED_ARG, Out = Self> {}
fn f<T: Seed + R<u8, Out = T>>() {}
fn g<T: R<u8, Out = T> + Seed>() {}
"#
        .replace("SEED_ARG", seed_arg)
        .as_str(),
    );
}

#[test]
fn independent_derivation_through_bridge_in_both_root_orders() {
    assert_nested_mark(
        "bridge.fe",
        r#"
struct Wrap<X> { value: X }
trait Mark<X> {}
trait R<X>: Mark<X> {
    type Start: R<Wrap<X>, Next = Self>
    type Next: Bridge<X, Out = Self>
}
trait Bridge<X> {
    type Out: R<Wrap<X>, Next = Self>
}
trait Seed: R<Wrap<u8>, Next = Self> {}

fn f<T: Seed + R<u8, Start = T>>() {}
fn g<T: R<u8, Start = T> + Seed>() {}
"#,
    );
}

fn assert_nested_mark(name: &str, src: &str) {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(name.into(), src);
    let (top_mod, _) = db.top_mod(file);
    let funcs = top_mod.all_funcs(&db);
    assert_eq!(funcs.len(), 2);
    for &func in funcs.iter() {
        let env = param_env(&db, ItemKind::Func(func));
        assert!(
            env.list(&db)
                .iter()
                .any(|pred| pred.pretty_print(&db, true) == "T: Mark<Wrap<Wrap<u8>>>"),
            "{}",
            env.pretty_print(&db)
        );
    }
    db.assert_no_diags(top_mod);
}

#[test]
fn implied_trait_is_visible_on_an_unrelated_receiver() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "implied_visibility.fe".into(),
        r#"
mod m {
    pub trait A { fn tag(self) -> u8 }
    pub trait B { fn tag(self) -> u8 }
    impl A for u8 { fn tag(self) -> u8 { 1 } }
    impl B for u8 { fn tag(self) -> u8 { 2 } }
}
use m::B
trait Mid { type Out: m::A }
trait Outer { type Inner: Mid }
fn f<T: Outer>(_ x: u8) -> u8 { x.tag() }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_eq!(
        diags.iter().map(|d| d.message.as_str()).collect::<Vec<_>>(),
        ["multiple trait candidates found"]
    );
}

#[test]
fn implied_trait_makes_associated_constant_ambiguous() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "implied_const_visibility.fe".into(),
        r#"
mod m {
    pub trait A { const K: u8 }
    pub trait B { const K: u8 }
    impl A for u8 { const K: u8 = 1 }
    impl B for u8 { const K: u8 = 2 }
}
use m::B
trait Mid { type Out: m::A }
trait Outer { type Inner: Mid }
fn f<T: Outer>() -> u8 { u8::K }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags = diagnostics_for(&db, top_mod);
    assert_eq!(
        diags.iter().map(|d| d.message.as_str()).collect::<Vec<_>>(),
        ["multiple trait candidates found"]
    );
}

#[test]
fn concrete_implied_bounds_do_not_import_methods() {
    for (bounds, constraint) in [
        ("trait Root { type Out: m::A }", "Root<Out = u8>"),
        (
            "trait Mid { type Inner: m::A }\ntrait Root { type Out: Mid<Inner = u8> }",
            "Root",
        ),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "concrete_visibility.fe".into(),
            &r#"
mod m {
    pub trait A { fn tag(self) -> u8 }
    pub trait B { fn tag(self) -> u8 }
    impl A for u8 { fn tag(self) -> u8 { 1 } }
    impl B for u8 { fn tag(self) -> u8 { 2 } }
}
use m::B
BOUNDS
fn f<T: CONSTRAINT>(_ x: u8) -> u8 { x.tag() }
"#
            .replace("BOUNDS", bounds)
            .replace("CONSTRAINT", constraint),
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }
}

#[test]
fn second_growth_preserves_unused_equality_exit() {
    for (supers, exit) in [
        ("", "type Out: Sub<Elem = X>"),
        ("", "type Out: Bridge<X>"),
        (": ViaSuper<X>", ""),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "second_growth_exit.fe".into(),
            &r#"
trait Marker { fn mark(self) -> u256 }
trait Sub { type Elem: Marker }
trait Bridge<X> { type Next: Sub<Elem = X> }
trait ViaSuper<X>: Bridge<X> {}
trait R<X>SUPERS {
    type A: R<Self>
    type C: R<Self>
    type D: R<Self>
    EXIT
}
fn f<U, T: R<U>>(_ x: T::A::C) -> u256 { x.mark() }
"#
            .replace("SUPERS", supers)
            .replace("EXIT", exit),
        );
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }
}

#[test]
fn converging_type_arguments_preserve_equality_exit() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "converging_types.fe".into(),
        r#"
struct Wrap<X> { value: X }
trait Marker { fn mark(self) -> u8 }
trait Sub { type Elem: Marker }
trait R<X, Y, Z> {
    type Next: R<Y, Z, Z, Next = Self>
    type Out: Sub<Elem = X>
}
fn check<U, T: R<U, Wrap<U>, Wrap<Wrap<U>>, Next = T>>(_ x: Wrap<Wrap<U>>) -> u8 {
    x.mark()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn changing_const_argument_bounds_recursive_expansion() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "changing_const.fe".into(),
        r#"
trait Step { type Next: Step }
trait R<const N: usize>: Step {
    type Tag
    type Out: R<{N + 1}, Out = Self, Tag = Self::Next::Next>
}
fn check<T: R<0, Out = T>>() {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    let env = param_env(&db, ItemKind::Func(check));
    assert_eq!(env.list(&db).len(), 5);
}

#[test]
fn inherited_constant_preserves_repeated_projection_argument() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "inherited_constant.fe".into(),
        r#"
trait Step { type Next: Step }
trait Base<X> { const K: u8 }
impl<X, Y> Base<X> for Y { const K: u8 = 1 }
trait Derived<X: Step>: Base<X::Next> {}
trait Owner: Step {
    type Out: Derived<Self::Next>
    fn value() -> u8 { Self::Out::K }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn const_rotation_transfers_all_array_bounds() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "const_rotation.fe".into(),
        r#"
trait Marker { fn mark(self) -> u256 }
trait Sub { type Elem: Marker }
trait R<X, const A: usize, const B: usize, const C: usize> {
    type Next: R<X, B, C, A, Next = Self>
    type Out: Sub<Elem = [X; A]>
}
fn check<X, T: R<X, 1, 2, 3, Next = T>>(_ x: [X; 3]) -> u256 { x.mark() }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn synthetic_receiver_bounds_growing_supertrait_consequences() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "synthetic_cycle.fe".into(),
        r#"
struct Wrap<X, Y> { x: X, y: Y }
trait Step { type Next: Step }
trait Root { type Via }
trait R<X, Y: Step>: R<Wrap<X, Y::Next::Next>, Y, Tag = u8> { type Tag }
fn check<T: Root, U: Step>() where T::Via: R<U::Next::Next, U> {}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let check = top_mod.all_funcs(&db)[0];
    let _ = param_env(&db, ItemKind::Func(check));
    assert!(
        diagnostics_for(&db, top_mod)
            .iter()
            .any(|diag| diag.message == "cyclic trait bounds are not allowed")
    );
}

#[test]
fn const_shift_transfers_final_array_bound() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "const_shift.fe".into(),
        r#"
trait Marker { fn mark(self) -> u256 }
trait Sub { type Elem: Marker }
trait R<X, const A: usize, const B: usize> {
    type Next: R<X, B, 0, Next = Self>
    type Out: Sub<Elem = [X; A]>
}
fn check<X, T: R<X, 1, 2, Next = T>>(_ x: [X; 0]) -> u256 { x.mark() }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn decreasing_and_rotating_const_growth_is_bounded() {
    for (params, next, initial) in [
        ("const N: usize", "{N - 1}", "100"),
        ("const A: usize, const B: usize", "B, {A + 1}", "1, 2"),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "const_growth.fe".into(),
            &r#"
trait Step { type Next: Step }
trait R<PARAMS>: Step {
    type Tag
    type Out: R<NEXT, Out = Self, Tag = Self::Next::Next>
}
fn check<T: R<INITIAL, Out = T>>() {}
"#
            .replace("PARAMS", params)
            .replace("NEXT", next)
            .replace("INITIAL", initial),
        );
        let (top_mod, _) = db.top_mod(file);
        let check = top_mod.all_funcs(&db)[0];
        let env = param_env(&db, ItemKind::Func(check));
        assert_eq!(env.list(&db).len(), 5, "{next}");
    }
}

#[test]
fn qualified_projection_normalizes_arguments_for_recovered_bounds() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "qualified_projection.fe".into(),
        r#"
trait Marker {
    fn tag() -> u8
    const K: u8
}
trait HasTag where Self: * -> * { const K: u8 }
trait Mid<X> {
    type Out: Marker
    type Family: * -> * + HasTag
}
trait Outer {
    type Key
    type Inner
}
fn check<T: Outer<Key = u8>>() -> (u8, u8) where T::Inner: Mid<T::Key> {
    (<T::Inner as Mid<T::Key>>::Out::tag(), <T::Inner as Mid<T::Key>>::Out::K)
}
fn applied<T: Outer<Key = u8>>() -> u8 where T::Inner: Mid<T::Key> {
    <T::Inner as Mid<T::Key>>::Family<u8>::K
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn permutation_cycles_preserve_all_marker_bounds() {
    for bindings in ["", ", Rotate = Self, Swap = Self"] {
        let root = bindings.replace("Self", "T");
        let src = format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait R<A, B, C, D, E, F, G, H> {{
    type Rotate: R<B, C, D, E, F, G, H, A{bindings}>
    type Swap: R<B, A, C, D, E, F, G, H{bindings}>
    type Out: Sub<Elem = A>
}}
fn check<A, B, C, D, E, F, G, H, T: R<A, B, C, D, E, F, G, H{root}>>() {{}}
"#
        );
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("permutations.fe".into(), &src);
        let (top_mod, _) = db.top_mod(file);
        let check = top_mod.all_funcs(&db)[0];
        let env = param_env(&db, ItemKind::Func(check));
        assert!(env.list(&db).len() < 512, "{bindings}");
        let markers = env
            .list(&db)
            .iter()
            .filter(|pred| pred.def(&db).name(&db).unwrap().data(&db) == "Marker")
            .count();
        assert_eq!(markers, 8, "{bindings}");
        db.assert_no_diags(top_mod);
    }
}

#[test]
fn equality_transfers_bounds_with_the_projected_receiver() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "projected_receiver.fe".into(),
        r#"
trait Marker {}
trait Link<Target> { fn link(self) -> u8 }
trait Sub { type Elem: Link<Self> + Marker }
trait R<U> { type Out: Sub<Elem = U> }
trait Outer<U> { type Inner: R<U> }
trait Deep<U> { type Next: Outer<U> }
trait Root<U> { type First: Deep<U> }

fn need_link<U, X>(_ u: U) -> u8 where U: Link<X> { u.link() }
fn check<U, T: Outer<U>>(_ u: U) -> u8 {
    need_link<U, T::Inner::Out>(u)
}
fn check_deep<U, T: Root<U>>(_ u: U) -> u8 {
    need_link<U, T::First::Next::Inner::Out>(u)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}

#[test]
fn permutation_cutoff_preserves_unused_equality_exits() {
    for bindings in ["", ", S = Self, Turn = Self, End = Self"] {
        let root = bindings.replace("Self", "T");
        let src = format!(
            r#"
trait Marker {{ fn mark(self) -> u8 }}
trait Sub {{ type Elem: Marker }}
trait R<A, B, C, D, E> {{
    type S: R<B, A, C, D, E{bindings}>
    type Turn: R<C, D, E, A, B{bindings}>
    type End: R<A, E, C, D, B{bindings}>
    type Out: Sub<Elem = (A, B, C, D, E)>
}}
fn check<A, B, C, D, E, T: R<A, B, C, D, E{root}>>(_ x: (C, D, E, B, A)) -> u8 {{
    x.mark()
}}
"#
        );
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("unused_exit.fe".into(), &src);
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
    }
}

#[test]
fn distinct_swaps_bound_permutation_expansion() {
    for bindings in [
        "",
        ", S1 = Self, S2 = Self, S3 = Self, S4 = Self, S5 = Self, S6 = Self, S7 = Self",
    ] {
        let root = bindings.replace("Self", "T");
        let src = format!(
            r#"
trait Marker {{}}
trait Sub {{ type Elem: Marker }}
trait R<A, B, C, D, E, F, G, H> {{
    type S1: R<B, A, C, D, E, F, G, H{bindings}>
    type S2: R<C, B, A, D, E, F, G, H{bindings}>
    type S3: R<D, B, C, A, E, F, G, H{bindings}>
    type S4: R<E, B, C, D, A, F, G, H{bindings}>
    type S5: R<F, B, C, D, E, A, G, H{bindings}>
    type S6: R<G, B, C, D, E, F, A, H{bindings}>
    type S7: R<H, B, C, D, E, F, G, A{bindings}>
    type Out: Sub<Elem = (A, B, C, D, E, F, G, H)>
}}
fn check<A, B, C, D, E, F, G, H, T: R<A, B, C, D, E, F, G, H{root}>>() {{}}
"#
        );
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("distinct_swaps.fe".into(), &src);
        let (top_mod, _) = db.top_mod(file);
        let check = top_mod.all_funcs(&db)[0];
        let env = param_env(&db, ItemKind::Func(check));
        assert!(env.list(&db).len() < 512, "{bindings}");
        let predicates = env.list(&db);
        let root_args = predicates
            .iter()
            .find(|p| p.def(&db).name(&db).unwrap().data(&db) == "R")
            .unwrap()
            .args(&db)[1..]
            .to_vec();
        let swapped_first_two = [
            root_args[1],
            root_args[0],
            root_args[2],
            root_args[3],
            root_args[4],
            root_args[5],
            root_args[6],
            root_args[7],
        ];
        let mut r_count = 0usize;
        let mut saw_swapped_first_two = false;
        for pred in predicates
            .iter()
            .filter(|p| p.def(&db).name(&db).unwrap().data(&db) == "R")
        {
            r_count += 1;
            let r_args = &pred.args(&db)[1..];
            saw_swapped_first_two |= r_args == swapped_first_two.as_slice();
            assert!(
                predicates.iter().any(|p| {
                    p.def(&db).name(&db).unwrap().data(&db) == "Marker"
                        && p.self_ty(&db).is_tuple(&db)
                        && p.self_ty(&db).decompose_ty_app(&db).1 == r_args
                }),
                "missing Marker for {pred:?} with bindings {bindings}"
            );
        }
        assert!(r_count > 1, "expected derived permutations: {bindings}");
        assert!(
            saw_swapped_first_two,
            "missing S1 swapped tuple Marker: {bindings}"
        );
        db.assert_no_diags(top_mod);
    }
}

#[test]
fn ancestor_receiver_guarantees_shape_access() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "ancestor_shape.fe".into(),
        r#"
trait Base { shape Step }
trait R {
    type Value: Base
    fn get(self) -> Self::Value::Step<ref>
}
trait Mid { type Out: R }
trait Outer { type Inner: Mid }
trait Returns: Base { fn at(self) -> Self::Step<ref> }
struct Wrap<T: Outer> { value: T::Inner::Out }
impl<T: Outer> Base for Wrap<T> {
    shape Step = T::Inner::Out::Value::Step
}
impl<T: Outer> Returns for Wrap<T> {
    fn at(self) -> Self::Step<ref> { self.value.get() }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
}
