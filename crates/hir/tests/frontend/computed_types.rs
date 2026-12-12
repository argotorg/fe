//! Recursive type functions across edits: every result must equal a fresh
//! database's, and a cycle must be reported the same way in either
//! declaration order and from either first use.

use camino::Utf8PathBuf;
use common::file::File;
use fe_hir::analysis::ty::ty_check::check_func_body;
use fe_hir::hir_def::ItemKind;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};
use salsa::Setter;

const PATH: &str = "computed_types.fe";

fn fresh(source: &str) -> String {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(PATH), source);
    let (top, _) = db.top_mod(file);
    format_diagnostics(&db, &db.run_on_top_mod(top))
}

/// Checks each source in turn on one database, comparing every result with a
/// fresh database's, and returns the results.
fn edits(sources: &[&str]) -> Vec<String> {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(PATH), "");
    sources
        .iter()
        .map(|source| {
            file.set_text(&mut db).to((*source).to_owned());
            let (top, _) = db.top_mod(file);
            let actual = format_diagnostics(&db, &db.run_on_top_mod(top));
            assert_eq!(actual, fresh(source), "warm and fresh differ:\n{source}");
            actual
        })
        .collect()
}

#[test]
fn payload_edits_change_and_restore_the_computed_type() {
    let template = r#"
struct Pair<A, B> {}
struct Term<const I: usize> {}
const fn label(_ i: usize) -> usize { i + BIAS }
recursive type fn Tree<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Pair<Term<{label(N - 1)}>, Tree<{N - 1}>>
    }
}
fn consume(x: own Tree<3>) -> Pair<Term<3>, Pair<Term<2>, Pair<Term<1>, bool>>> { x }
"#;
    let one = template.replace("BIAS", "1");
    let two = template.replace("BIAS", "2");
    let results = edits(&[&one, &two, &one]);
    assert!(results[0].is_empty(), "{}", results[0]);
    assert_eq!(
        results[1].matches("type mismatch").count(),
        1,
        "{}",
        results[1]
    );
    assert!(results[2].is_empty(), "{}", results[2]);
}

#[test]
fn requirements_survive_parameters_the_result_drops() {
    let template = r#"
trait Marker {}
struct Good {}
struct Bad {}
impl Marker for Good {}
recursive type fn Tree<T, const N: usize>() -> (*) where T: Marker {
    match N {
        0 => bool
        _ => Tree<T, {N - 1}>
    }
}
fn consume(x: own Tree<CANDIDATE, 2>) -> bool { x }
fn generic<TBOUND>(x: own Tree<T, 2>) -> bool { x }
"#;
    let source = |candidate: &str, bound: &str| {
        template
            .replace("CANDIDATE", candidate)
            .replace("TBOUND", bound)
    };
    let accepted = source("Good", "T: Marker");
    let results = edits(&[
        &accepted,
        &source("Bad", "T: Marker"),
        &accepted,
        &source("Good", "T"),
        &accepted,
    ]);
    for (index, expected) in [
        (0, None),
        (1, Some("`Bad`")),
        (2, None),
        (3, Some("`T`")),
        (4, None),
    ] {
        match expected {
            None => assert!(results[index].is_empty(), "{}", results[index]),
            Some(subject) => {
                assert_eq!(
                    results[index].matches("error[").count(),
                    1,
                    "{}",
                    results[index]
                );
                assert!(
                    results[index].contains(&format!("{subject} doesn't implement `Marker`")),
                    "{}",
                    results[index]
                );
            }
        }
    }
}

#[test]
fn projections_in_arms_follow_implementations_in_either_spelling() {
    let template = r#"
trait Item { type Out }
struct A {}
struct B {}
impl Item for A { type Out = A_OUTPUT }
impl Item for B { type Out = bool }
recursive type fn Tree<T, const N: usize>() -> (*) where T: Item {
    match N {
        0 => PROJECTION
        _ => Tree<T, {N - 1}>
    }
}
fn a(x: own Tree<A, 2>) -> u256 { x }
fn b(x: own Tree<B, 2>) -> bool { x }
fn generic<T: Item>(x: own Tree<T, 2>) -> <T as Item>::Out { x }
"#;
    for projection in ["T::Out", "<T as Item>::Out"] {
        let source = |output: &str| {
            template
                .replace("PROJECTION", projection)
                .replace("A_OUTPUT", output)
        };
        let results = edits(&[&source("u256"), &source("bool"), &source("u256")]);
        assert!(results[0].is_empty(), "{}", results[0]);
        assert_eq!(
            results[1].matches("type mismatch").count(),
            1,
            "{}",
            results[1]
        );
        assert!(results[2].is_empty(), "{}", results[2]);
    }
}

#[test]
fn implementation_headers_cannot_name_computed_types() {
    let template = r#"
struct Pair<A, B> {}
struct Wrap<T> {}
recursive type fn Tree<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Pair<bool, Tree<{N - 1}>>
    }
}
type Alias = Tree<1>
trait Mark { fn value() -> u256 }
trait Other<T> {}
IMPLEMENTATION
"#;
    let accepted = "impl Mark for Pair<bool, bool> { fn value() -> u256 { 11 } }";
    for rejected in [
        "impl Mark for Tree<1> { fn value() -> u256 { 11 } }",
        "impl Mark for Alias { fn value() -> u256 { 11 } }",
        "impl<const N: usize> Mark for Wrap<Tree<N>> { fn value() -> u256 { 11 } }",
        "impl Other<Tree<1>> for Wrap<bool> {}",
        "impl Tree<1> { fn value(self) -> u256 { 11 } }",
    ] {
        let results = edits(&[
            &template.replace("IMPLEMENTATION", accepted),
            &template.replace("IMPLEMENTATION", rejected),
            &template.replace("IMPLEMENTATION", accepted),
        ]);
        assert!(results[0].is_empty(), "{}", results[0]);
        assert_eq!(
            results[1].matches("error[").count(),
            1,
            "{rejected}\n{}",
            results[1]
        );
        assert!(
            results[1].contains("computed types are not allowed in implementation headers"),
            "{}",
            results[1]
        );
        assert!(results[2].is_empty(), "{}", results[2]);
    }
}

/// One header rule for both kinds of implementation: a computed type reached
/// through a projection with a generic argument is refused in an inherent
/// header as in a trait header, so a type never has a method under one
/// spelling only; and the refusal does not hide an error in the trait path.
#[test]
fn the_header_rule_is_the_same_for_inherent_and_trait_implementations() {
    let prelude = r#"
struct Pair<A, B> {}
recursive type fn Tree<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Pair<bool, Tree<{N - 1}>>
    }
}
trait Get { type O }
struct W<const K: usize> {}
impl<const K: usize> Get for W<K> { type O = Tree<K> }
"#;
    let inherent = format!(
        "{prelude}impl<const K: usize> <W<K> as Get>::O {{ fn get(self) -> u256 {{ 1 }} }}\n"
    );
    let actual = fresh(&inherent);
    assert_eq!(actual.matches("error[3-0098]").count(), 1, "{actual}");
    assert_eq!(actual.matches("error[").count(), 1, "{actual}");

    let two_spellings = format!(
        "{inherent}fn generic<const K: usize>(x: own Tree<K>) -> u256 {{ x.get() }}\nfn ground(x: own Tree<1>) -> u256 {{ x.get() }}\n"
    );
    let actual = fresh(&two_spellings);
    assert_eq!(actual.matches("error[3-0098]").count(), 1, "{actual}");
    assert_eq!(actual.matches("error[2-0010]").count(), 2, "{actual}");
    assert_eq!(actual.matches("error[").count(), 3, "{actual}");

    let other_errors = r#"
trait Mark { fn value() -> u256 }
struct Pair<A, B> {}
recursive type fn Tree<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Pair<bool, Tree<{N - 1}>>
    }
}
impl NoSuchTrait for Tree<1> {}
impl Mark for Tree<2> {}
impl Mark for Tree<3> { fn value() -> u256 { 1 } fn extra() {} }
"#;
    let actual = fresh(other_errors);
    assert_eq!(actual.matches("error[2-0002]").count(), 1, "{actual}");
    assert!(actual.contains("`NoSuchTrait` is not found"), "{actual}");
    assert_eq!(actual.matches("error[3-0098]").count(), 3, "{actual}");
    assert_eq!(actual.matches("error[").count(), 4, "{actual}");

    // An unknown name elsewhere in the header neither hides the computed type
    // nor is hidden by it: each header reports both, once.
    let unknown_names = r#"
trait Mark { fn value() -> u256 }
trait Other<T> {}
struct Pair<A, B> {}
recursive type fn Tree<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Pair<bool, Tree<{N - 1}>>
    }
}
impl Other<Undefined> for Tree<1> {}
impl Other<Tree<1>> for Pair<Undefined, bool> {}
impl Pair<Tree<1>, Undefined2> { fn get(self) {} }
impl Mark for Pair<Tree<1>, Undefined3> { fn value() -> u256 { 1 } }
"#;
    let actual = fresh(unknown_names);
    assert_eq!(actual.matches("error[2-0002]").count(), 4, "{actual}");
    assert_eq!(actual.matches("error[3-0098]").count(), 4, "{actual}");
    assert_eq!(actual.matches("error[").count(), 8, "{actual}");
}

/// A call argument whose parameter type is a computed application on a const
/// parameter that only a later argument fixes is checked once that parameter
/// is known, as a projection on it is; the earlier and the explicit spellings
/// agree, and a value that does not match is refused once.
#[test]
fn a_call_argument_waits_for_a_later_argument_to_fix_the_computed_type() {
    let prelude = r#"
pub struct Leaf { pub v: u8 }
pub struct Node<A> { pub l: A, pub r: A }
recursive type fn VTree<const N: usize>() -> (*) {
    match N {
        0 => Leaf
        _ => Node<VTree<{N - 1}>>
    }
}
pub struct Size<const N: usize> {}
fn take<const N: usize>(_ x: own VTree<N>, _ s: own Size<N>) {}
fn take2<const N: usize>(_ s: own Size<N>, _ x: own VTree<N>) {}
"#;
    for call in [
        "take(x, Size<1> {})",
        "take2(Size<1> {}, x)",
        "take<1>(x, Size<1> {})",
    ] {
        let accepted = format!("{prelude}fn f(x: own Node<Leaf>) {{ {call} }}\n");
        let actual = fresh(&accepted);
        assert!(actual.is_empty(), "{call}\n{actual}");

        let refused = accepted
            .replace("Size<1>", "Size<2>")
            .replace("<1>(", "<2>(");
        let actual = fresh(&refused);
        assert_eq!(
            actual.matches("error[8-0000]").count(),
            1,
            "{call}\n{actual}"
        );
        assert_eq!(actual.matches("error[").count(), 1, "{call}\n{actual}");
    }
}

#[test]
fn a_literal_recursive_subject_reduces_without_rechecking_the_definition() {
    let source = r#"
recursive type fn Tree<T, const N: usize>() -> (*) {
    match N {
        0 => T
        _ => Tree<T, {0}>
    }
}
fn forward(x: own Tree<bool, 3>) -> bool { x }
fn backward(x: own bool) -> Tree<bool, 3> { x }
"#;
    assert!(fresh(source).is_empty(), "{}", fresh(source));
}

#[test]
fn one_mistake_in_a_definition_is_reported_once() {
    for (step, reason) in [
        (
            "Node<Tree<O, {N + 1}>>",
            "the recursive subject must strictly decrease",
        ),
        (
            "Node<Tree<{O + 1}, {N - 1}>>",
            "recursive calls must forward invariant parameters unchanged and in order",
        ),
    ] {
        let source = format!(
            "struct Node<T> {{}}
recursive type fn Tree<const O: usize, const N: usize>() -> (*) {{
    match N {{
        0 => bool
        _ => {step}
    }}
}}
fn use_it(x: own Tree<1, 2>) -> Tree<1, 2> {{ x }}"
        );
        let actual = fresh(&source);
        assert!(actual.contains(reason), "{source}\n{actual}");
        assert_eq!(actual.matches("error[").count(), 1, "{source}\n{actual}");
    }
}

#[test]
fn a_return_type_that_faults_only_at_a_call_is_reported_at_the_call() {
    let source = r#"
struct Node<T> {}
recursive type fn Tree<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Node<Tree<{N - 1}>>
    }
}
fn h<const N: usize>(_ b: bool) -> Tree<{N - 5}> { h<N>(b) }
fn call_h(_ b: bool) -> u256 {
    if b { return 0 }
    h<2>(b)
}
"#;
    let actual = fresh(source);
    assert_eq!(actual.matches("error[").count(), 1, "{actual}");
    assert!(
        actual.contains("in the return type of this call"),
        "{actual}"
    );
    // An explicit `return` is not checked against a declared type that needs
    // normalization, a projection's included; that is a separate fix, so the
    // accepted form uses the tail expression alone.
    let accepted = source
        .replace("h<2>(b)", "h<7>(b)")
        .replace("-> u256", "-> Tree<2>")
        .replace("    if b { return 0 }\n", "");
    assert!(fresh(&accepted).is_empty(), "{}", fresh(&accepted));
}

/// The cycle diagnostics of a source, as the text each one points at with its
/// message and labels, sorted: declaration order changes positions, not this.
fn cycle_signature(db: &HirAnalysisTestDb, file: File, first: &str) -> Vec<(String, String)> {
    let (top, _) = db.top_mod(file);
    let function = top
        .all_items(db)
        .iter()
        .find_map(|item| match item {
            ItemKind::Func(function)
                if function
                    .name(db)
                    .to_opt()
                    .is_some_and(|name| name.data(db) == first) =>
            {
                Some(*function)
            }
            _ => None,
        })
        .expect("the function to check first");
    // Demand this use before module analysis, so the order in which the
    // module's passes reach the cycle cannot hide a dependence on it.
    let _ = check_func_body(db, function);
    let text = file.text(db);
    let mut signature: Vec<_> = db
        .run_on_top_mod(top)
        .iter()
        .map(|voucher| {
            let diagnostic = voucher.to_complete(db);
            let primary = diagnostic
                .sub_diagnostics
                .iter()
                .find_map(|label| label.span.as_ref())
                .map(|span| text[span.range].to_string())
                .unwrap_or_default();
            let labels: Vec<_> = diagnostic
                .sub_diagnostics
                .into_iter()
                .map(|label| label.message)
                .collect();
            (
                primary,
                format!("{}: {}", diagnostic.message, labels.join("; ")),
            )
        })
        .collect();
    signature.sort();
    signature
}

#[test]
fn a_payload_cycle_reads_the_same_in_either_order_and_after_edits() {
    let order_a = r#"
struct Cell<const N: usize> {}
const fn size_beta() -> usize { core::size_of<Beta<0>>() }
const fn size_alpha() -> usize { core::size_of<Alpha<0>>() }
recursive type fn Alpha<const N: usize>() -> (*) {
    match N {
        0 => Cell<{size_beta()}>
        _ => Alpha<{N - 1}>
    }
}
recursive type fn Beta<const N: usize>() -> (*) {
    match N {
        0 => Cell<{size_alpha()}>
        _ => Beta<{N - 1}>
    }
}
fn use_alpha(x: own Alpha<0>) {}
fn use_beta(x: own Beta<0>) {}
"#;
    let order_b = r#"
struct Cell<const N: usize> {}
const fn size_alpha() -> usize { core::size_of<Alpha<0>>() }
const fn size_beta() -> usize { core::size_of<Beta<0>>() }
recursive type fn Beta<const N: usize>() -> (*) {
    match N {
        0 => Cell<{size_alpha()}>
        _ => Beta<{N - 1}>
    }
}
recursive type fn Alpha<const N: usize>() -> (*) {
    match N {
        0 => Cell<{size_beta()}>
        _ => Alpha<{N - 1}>
    }
}
fn use_beta(x: own Beta<0>) {}
fn use_alpha(x: own Alpha<0>) {}
"#;
    let mut expected = None;
    for source in [order_a, order_b] {
        let acyclic = source.replace("core::size_of<Alpha<0>>()", "0");
        for first in ["use_alpha", "use_beta", "size_alpha", "size_beta"] {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone(Utf8PathBuf::from(PATH), "");
            for (text, cyclic) in [(source, true), (acyclic.as_str(), false), (source, true)] {
                file.set_text(&mut db).to(text.to_owned());
                let actual = cycle_signature(&db, file, first);
                let mut fresh_db = HirAnalysisTestDb::default();
                let fresh_file = fresh_db.new_stand_alone(Utf8PathBuf::from(PATH), text);
                assert_eq!(
                    actual,
                    cycle_signature(&fresh_db, fresh_file, first),
                    "warm and fresh differ, {first} first"
                );
                if !cyclic {
                    assert!(actual.is_empty(), "{actual:?}");
                    continue;
                }
                assert!(
                    actual.iter().all(|(_, message)| message
                        == "computed type depends on itself: computing this type requires its own result"),
                    "{actual:?}"
                );
                let written: Vec<_> = actual.iter().map(|(text, _)| text.as_str()).collect();
                assert_eq!(
                    written,
                    ["Alpha<0>", "Alpha<0>", "Beta<0>", "Beta<0>"],
                    "{actual:?}"
                );
                match &expected {
                    Some(expected) => assert_eq!(&actual, expected, "{first} first"),
                    None => expected = Some(actual),
                }
            }
        }
    }
}

#[test]
fn condition_edits_change_and_restore_unfolding() {
    let template = r#"
struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
recursive type fn Pow2<const N: usize>() -> (*) where COND {
    match N {
        0 => Unit
        _ => Cmp<Pow2<{N - 1}>, Pair>
    }
}
fn ok(_ x: own Pow2<3>) -> Cmp<Cmp<Cmp<Unit, Pair>, Pair>, Pair> { x }
"#;
    let loose = template.replace("COND", "N < 32");
    let tight = template.replace("COND", "N > 1");
    let results = edits(&[&loose, &tight, &loose]);
    assert!(results[0].is_empty(), "{}", results[0]);
    assert_eq!(results[1].matches("error[").count(), 1, "{}", results[1]);
    assert!(
        results[1].contains("const requirement is not satisfied")
            && results[1].contains("`Pow2<1>`"),
        "{}",
        results[1]
    );
    assert!(results[2].is_empty(), "{}", results[2]);
}

#[test]
fn a_condition_that_needs_its_application_is_a_cycle() {
    let template = r#"
struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
BEFORE
recursive type fn Pow2<const N: usize>() -> (*) WHERE {
    match N {
        0 => Unit
        _ => Cmp<Pow2<{N - 1}>, Pair>
    }
}
AFTER
fn use_it(_ x: own Pow2<3>) {}
"#;
    let fits = "const fn fits(_ n: usize) -> bool { core::size_of<Pow2<3>>() < 1000 }";
    let before = template
        .replace("BEFORE", fits)
        .replace("AFTER", "")
        .replace("WHERE", "where fits(N)");
    let after = template
        .replace("BEFORE", "")
        .replace("AFTER", fits)
        .replace("WHERE", "where fits(N)");
    let off = template
        .replace("BEFORE", fits)
        .replace("AFTER", "")
        .replace("WHERE", "");
    let results = edits(&[&before, &off, &before, &after]);
    for result in [&results[0], &results[2], &results[3]] {
        assert_eq!(result.matches("error[").count(), 2, "{result}");
        assert_eq!(result.matches("error[3-0079]").count(), 2, "{result}");
        assert!(
            result.contains("computed type depends on itself"),
            "{result}"
        );
    }
    assert!(results[1].is_empty(), "{}", results[1]);
}

#[test]
fn undecided_conditions_keep_the_application_opaque() {
    // `S<M, 1>` reads `M` in its condition, so inside a function generic over
    // `M` it is not unfolded: `same` accepts it as itself, `opaque` asks for its
    // unfolding and is refused. A caller at a known `M` gets the unfolding.
    let template = r#"
struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
recursive type fn S<const M: usize, const N: usize>() -> (*) CONDITION {
    match N {
        0 => Unit
        _ => Cmp<S<M, {N - 1}>, Pair>
    }
}
fn same<const M: usize>(x: own S<M, 1>) -> S<M, 1> GUARD { x }
fn opaque<const M: usize>(x: own S<M, 1>) -> Cmp<S<M, 0>, Pair> GUARD { x }
fn concrete(x: own S<4, 1>) -> Cmp<Unit, Pair> { x }
fn call3() -> Cmp<Unit, Pair> { same<3>(x: core::todo()) }
"#;
    let conditioned = template
        .replace("CONDITION", "where M > 0")
        .replace("GUARD", "where M > 0");
    let control = template.replace("GUARD", "").replace("CONDITION", "");
    let results = edits(&[&conditioned, &control]);
    let errors: Vec<_> = results[0]
        .lines()
        .filter(|line| line.starts_with("error["))
        .collect();
    assert_eq!(errors, ["error[8-0000]: type mismatch"], "{}", results[0]);
    // The error is at `opaque`.
    assert!(
        results[0].contains("computed_types.fe:12:"),
        "{}",
        results[0]
    );
    assert!(results[1].is_empty(), "{}", results[1]);
}

/// The primary span of each diagnostic of `file`, as byte offsets, with its
/// message, sorted.
fn diagnostic_places(db: &HirAnalysisTestDb, file: File) -> Vec<(usize, usize, String)> {
    let (top, _) = db.top_mod(file);
    let mut places: Vec<_> = db
        .run_on_top_mod(top)
        .iter()
        .map(|voucher| {
            let diagnostic = voucher.to_complete(db);
            let (start, end) = diagnostic
                .sub_diagnostics
                .iter()
                .find_map(|label| label.span.as_ref())
                .map(|span| {
                    (
                        usize::from(span.range.start()),
                        usize::from(span.range.end()),
                    )
                })
                .unwrap_or_default();
            (start, end, diagnostic.message)
        })
        .collect();
    places.sort();
    places
}

/// Checks `source`, a type function whose bound names an application of the
/// declaration itself, on one database through `source`, `source` without the
/// bound, and `source` again. Every result equals a fresh database's, every
/// diagnostic lies inside the declaration, and the control has none.
fn check_bound_naming_its_own_application(
    name: &str,
    source: &str,
    bound: &str,
    unsatisfiable: bool,
) {
    let control = source.replace(bound, "");
    assert_ne!(control, source, "{name}");
    let item_start = source.find("recursive type fn").unwrap();
    let item_end = item_start + source[item_start..].find("\n}\n").unwrap() + 3;
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(PATH), "");
    for text in [source, control.as_str(), source] {
        file.set_text(&mut db).to(text.to_owned());
        let actual = diagnostic_places(&db, file);
        let mut fresh_db = HirAnalysisTestDb::default();
        let fresh_file = fresh_db.new_stand_alone(Utf8PathBuf::from(PATH), text);
        assert_eq!(
            actual,
            diagnostic_places(&fresh_db, fresh_file),
            "{name}: warm and fresh differ"
        );
        if text == control {
            assert!(actual.is_empty(), "{name}: {actual:?}");
            continue;
        }
        if unsatisfiable {
            assert!(!actual.is_empty(), "{name}");
        } else {
            // Nothing, or the report that the bound check does not yet
            // recognise the declaration's own assumption.
            assert!(
                actual
                    .iter()
                    .all(|(_, _, message)| message == "trait bound is not satisfied"),
                "{name}: {actual:?}"
            );
        }
        for (start, end, message) in &actual {
            assert!(
                item_start <= *start && *end <= item_end,
                "{name}: outside the declaration: {message}"
            );
        }
    }
}

const BOUND_PRELUDE: &str = r#"struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
trait Tr<T> {}
struct K {}
impl<T> Tr<T> for K {}
"#;
const BOUND_ARMS: &str = r#" {
    match N {
        0 => Unit
        _ => Cmp<T<X, {N - 1}>, Pair>
    }
}
"#;

/// A bound of the declaration that names an application of the declaration
/// itself is checked at the declaration. Nothing in it needs the application
/// to be unfolded before the arms are known, so it is no cycle. Where the bound
/// holds only by the assumption the declaration states, the bound check does
/// not yet recognise it, and reports at the declaration.
#[test]
fn a_symbolic_bound_that_names_its_own_application_is_checked_at_the_declaration() {
    let source = format!(
        "{BOUND_PRELUDE}recursive type fn T<X, const N: usize>() -> (*) where X: Tr<T<X, 40>>{BOUND_ARMS}"
    );
    check_bound_naming_its_own_application("symbolic", &source, " where X: Tr<T<X, 40>>", false);
}

#[test]
fn a_ground_bound_that_names_its_own_application_is_checked_at_the_declaration() {
    let source = format!(
        "{BOUND_PRELUDE}recursive type fn T<X, const N: usize>() -> (*) where X: Tr<T<u8, 40>>, N < 32{BOUND_ARMS}\
         fn f(_ x: own T<K, 2>) {{}}\n"
    );
    check_bound_naming_its_own_application("ground", &source, "X: Tr<T<u8, 40>>, ", true);
}

const CYCLE: &str = "computed type depends on itself: computing this type requires its own result";

/// The same source with its `const fn` lines moved below everything else.
fn const_fns_last(source: &str) -> String {
    let (const_fns, rest): (Vec<_>, Vec<_>) = source
        .lines()
        .partition(|line| line.starts_with("const fn"));
    rest.into_iter()
        .chain(const_fns)
        .collect::<Vec<_>>()
        .join("\n")
        + "\n"
}

/// A const fn that a payload or a condition calls, and whose body writes an
/// application whose computation calls it again, makes that application depend
/// on itself, whichever function is checked first and in either declaration
/// order.
#[test]
fn a_const_fn_evaluated_again_while_its_body_is_typed_is_a_cycle() {
    const P15A: &str = r#"struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
const fn fits(_ n: usize) -> bool { n == 0 || core::size_of<P2<0>>() < 1000 }
recursive type fn P2<const N: usize>() -> (*) where fits(N) {
    match N {
        0 => Unit
        _ => Cmp<P2<{N - 1}>, Pair>
    }
}
fn use_it(x: own P2<3>) -> Cmp<Cmp<Cmp<Unit, Pair>, Pair>, Pair> { x }
"#;
    const SELF_FITS: &str = r#"struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
const fn self_fits(_ n: usize) -> bool { core::size_of<Q<3>>() < 1000 }
recursive type fn Q<const N: usize>() -> (*) where self_fits(N) {
    match N {
        0 => Unit
        _ => Cmp<Q<{N - 1}>, Pair>
    }
}
USES
"#;
    const SHARED: &str = r#"struct Cell<const N: usize> {}
const fn own_size() -> usize { core::size_of<Selfish<1>>() }
recursive type fn Selfish<const N: usize>() -> (*) {
    match N {
        0 => Cell<{own_size()}>
        _ => Selfish<{N - 1}>
    }
}
recursive type fn G<const N: usize>() -> (*) {
    match N {
        0 => Cell<{own_size()}>
        _ => G<{N - 1}>
    }
}
USES
"#;
    struct Row {
        name: &'static str,
        source: String,
        firsts: &'static [&'static str],
        /// What makes the source acyclic.
        acyclic: (&'static str, &'static str),
        expected: &'static [&'static str],
    }
    let smaller = Row {
        name: "a condition reaches a smaller application",
        source: P15A.to_owned(),
        firsts: &["use_it", "fits"],
        acyclic: ("core::size_of<P2<0>>()", "core::size_of<u8>()"),
        expected: &["P2<0>", "P2<3>"],
    };
    let larger = Row {
        name: "a condition reaches a larger application",
        source: SELF_FITS.replace("USES", "fn use_q(_ x: own Q<2>) {}"),
        firsts: &["use_q", "self_fits"],
        acyclic: ("core::size_of<Q<3>>()", "core::size_of<u8>()"),
        expected: &["Q<2>", "Q<3>"],
    };
    let both = Row {
        name: "both applications are used",
        source: SELF_FITS.replace(
            "USES",
            "fn use_q(_ x: own Q<2>) {}\nfn use_q3(_ x: own Q<3>) {}",
        ),
        firsts: &["use_q", "use_q3", "self_fits"],
        acyclic: ("core::size_of<Q<3>>()", "core::size_of<u8>()"),
        expected: &["Q<2>", "Q<3>", "Q<3>"],
    };
    let used = Row {
        name: "the used application is the one the condition reaches",
        source: SELF_FITS.replace("USES", "fn use_q3(_ x: own Q<3>) {}"),
        firsts: &["use_q3", "self_fits"],
        acyclic: ("core::size_of<Q<3>>()", "core::size_of<u8>()"),
        expected: &["Q<3>", "Q<3>"],
    };
    let two_sites = Row {
        name: "two payload sites call one const fn",
        source: SHARED.replace("USES", "fn use_g(_ x: own G<0>) {}"),
        firsts: &["use_g", "own_size"],
        acyclic: ("core::size_of<Selfish<1>>()", "core::size_of<u8>()"),
        expected: &["G<0>", "Selfish<1>"],
    };
    let cycle_known = Row {
        name: "the same, with the cycle used first",
        source: SHARED.replace(
            "USES",
            "fn use_s(_ x: own Selfish<1>) {}\nfn use_g(_ x: own G<0>) {}",
        ),
        firsts: &["use_g", "use_s", "own_size"],
        acyclic: ("core::size_of<Selfish<1>>()", "core::size_of<u8>()"),
        expected: &["G<0>", "Selfish<1>", "Selfish<1>"],
    };
    const P15E: &str = r#"struct Leaf {}
struct Node<A, B> {}
struct Term<const I: usize> {}
const fn sz(_ n: usize) -> usize { core::size_of<F<1>>() }
recursive type fn F<const N: usize>() -> (*) {
    match N {
        0 => Leaf
        _ => Node<Term<{sz(CALL)}>, F<{N - 1}>>
    }
}
fn w(_ x: own F<2>) {}
"#;
    let payload_subject = Row {
        name: "a payload calls the const fn with the subject",
        source: P15E.replace("CALL", "N"),
        firsts: &["w", "sz"],
        acyclic: ("core::size_of<F<1>>()", "core::size_of<u8>()"),
        expected: &["F<1>", "F<2>"],
    };
    let payload_literal = Row {
        name: "a payload calls the const fn with a literal",
        source: P15E.replace("CALL", "7"),
        firsts: &["w", "sz"],
        acyclic: ("core::size_of<F<1>>()", "core::size_of<u8>()"),
        expected: &["F<1>", "F<2>"],
    };
    let mut rows = vec![
        smaller,
        larger,
        both,
        used,
        two_sites,
        cycle_known,
        payload_subject,
        payload_literal,
    ];
    let row = rows
        .iter()
        .find(|row| row.name == "a condition reaches a larger application")
        .unwrap();
    let moved = Row {
        name: "with the const fn declared last",
        source: const_fns_last(&row.source),
        firsts: row.firsts,
        acyclic: row.acyclic,
        expected: row.expected,
    };
    let row = rows
        .iter()
        .find(|row| row.name == "a payload calls the const fn with the subject")
        .unwrap();
    let payload_moved = Row {
        name: "a payload calls the const fn with the subject, the const fn declared last",
        source: const_fns_last(&row.source),
        firsts: row.firsts,
        acyclic: row.acyclic,
        expected: row.expected,
    };
    rows.push(moved);
    rows.push(payload_moved);

    // Every mismatch is collected, so one run shows which rows and which first
    // functions differ.
    let mut problems = Vec::new();
    for row in &rows {
        let acyclic = row.source.replace(row.acyclic.0, row.acyclic.1);
        assert_ne!(acyclic, row.source, "{}", row.name);
        let mut first_result: Option<Vec<(String, String)>> = None;
        for first in row.firsts {
            let mut db = HirAnalysisTestDb::default();
            let file = db.new_stand_alone(Utf8PathBuf::from(PATH), "");
            for (text, cyclic) in [
                (row.source.as_str(), true),
                (acyclic.as_str(), false),
                (row.source.as_str(), true),
            ] {
                let place = format!("{}, {first} first, cyclic {cyclic}", row.name);
                file.set_text(&mut db).to(text.to_owned());
                let actual = cycle_signature(&db, file, first);
                let mut fresh_db = HirAnalysisTestDb::default();
                let fresh_file = fresh_db.new_stand_alone(Utf8PathBuf::from(PATH), text);
                if actual != cycle_signature(&fresh_db, fresh_file, first) {
                    problems.push(format!("{place}: warm and fresh differ: {actual:?}"));
                }
                if !cyclic {
                    if !actual.is_empty() {
                        problems.push(format!("{place}: {actual:?}"));
                    }
                    continue;
                }
                if actual.iter().any(|(_, message)| message != CYCLE) {
                    problems.push(format!("{place}: {actual:?}"));
                    continue;
                }
                let written: Vec<_> = actual.iter().map(|(text, _)| text.as_str()).collect();
                if written != row.expected {
                    problems.push(format!("{place}: {actual:?}"));
                }
                match &first_result {
                    Some(expected) if &actual != expected => {
                        problems.push(format!("{place}: differs from the first result"));
                    }
                    Some(_) => {}
                    None => first_result = Some(actual),
                }
            }
        }
    }
    assert!(problems.is_empty(), "{problems:#?}");
}

/// A const fn whose body writes an application that never reaches a call of
/// it is no cycle. The same application changed to reach the call is a cycle,
/// which is refused without a panic and reads the same warm and fresh.
#[test]
fn a_const_fn_naming_an_application_that_does_not_call_it_is_not_a_cycle() {
    const BASE_ONLY: &str = r#"struct Leaf {}
struct Node<A, B> {}
struct Term<const I: usize> {}
const fn sz(_ n: usize) -> usize { core::size_of<F<0>>() }
recursive type fn F<const N: usize>() -> (*) {
    match N {
        0 => Leaf
        _ => Node<Term<{sz(N)}>, F<{N - 1}>>
    }
}
fn w(x: own F<2>) -> Node<Term<0>, Node<Term<0>, Leaf>> { x }
"#;
    let cyclic = BASE_ONLY.replace("core::size_of<F<0>>()", "core::size_of<F<1>>()");
    let results = edits(&[BASE_ONLY, &cyclic, BASE_ONLY]);
    assert!(results[0].is_empty(), "{}", results[0]);
    assert!(results[2].is_empty(), "{}", results[2]);
    // The cyclic middle result is two reports of the cycle, at the two
    // applications whose computation needs the other.
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(PATH), &cyclic);
    let signature = cycle_signature(&db, file, "w");
    assert_eq!(signature.len(), 2, "{signature:?}");
    assert!(
        signature
            .iter()
            .all(|(_, message)| message.starts_with(CYCLE)),
        "{signature:?}"
    );
    let written: Vec<_> = signature.iter().map(|(text, _)| text.as_str()).collect();
    assert_eq!(written, ["F<1>", "F<2>"], "{signature:?}");
}

/// The diagnostics of a fresh database as (start of the primary span, message).
fn diagnostic_starts(source: &str) -> Vec<(usize, String)> {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(Utf8PathBuf::from(PATH), source);
    let (top, _) = db.top_mod(file);
    db.run_on_top_mod(top)
        .iter()
        .map(|voucher| {
            let diagnostic = voucher.to_complete(&db);
            let start = diagnostic
                .sub_diagnostics
                .iter()
                .find_map(|label| label.span.as_ref())
                .map_or(0, |span| usize::from(span.range.start()));
            (start, diagnostic.message)
        })
        .collect()
}

/// A bound that names the declaration's own application is proved only where
/// a use needs it. Computing the application never does: the constants of an
/// arm name none of the declaration's bounds. It is no panic and no cycle,
/// and no report lands in the function that uses the application. A condition
/// that does read the bound still depends on it, and is refused as such.
#[test]
fn a_bound_naming_its_own_application_does_not_block_computing_it() {
    const PRELUDE: &str = "struct Unit {}\nstruct Pair {}\nstruct Cmp<A, B> {}\ntrait Tr<T> {}\nstruct K {}\nimpl<T> Tr<T> for K {}\n";
    struct Row {
        name: &'static str,
        source: String,
        /// The text of the bound, deleted for the control.
        bound: &'static str,
        /// The text that starts the other item a report may be inside, if any.
        also_inside: Option<&'static str>,
    }
    let rows = [
        Row {
            name: "f4d",
            source: format!(
                "{PRELUDE}recursive type fn T<X, const N: usize>() -> (*) where X: Tr<T<X, 2>> {{\n    match N {{\n        0 => Unit\n        _ => Cmp<T<X, {{N - 1}}>, Pair>\n    }}\n}}\nfn f(x: own T<K, 2>) -> Cmp<Cmp<Unit, Pair>, Pair> {{ x }}\n"
            ),
            bound: " where X: Tr<T<X, 2>>",
            also_inside: None,
        },
        Row {
            name: "f4f",
            source: format!(
                "{PRELUDE}trait Out {{ type O }}\nstruct W {{}}\nimpl Out for W {{ type O = T<u8, 3> }}\nrecursive type fn T<X, const N: usize>() -> (*) where X: Tr<<W as Out>::O> {{\n    match N {{\n        0 => Unit\n        _ => Cmp<T<X, {{N - 1}}>, Pair>\n    }}\n}}\nfn f(x: own T<K, 2>) -> Cmp<Cmp<Unit, Pair>, Pair> {{ x }}\n"
            ),
            bound: " where X: Tr<<W as Out>::O>",
            also_inside: Some("impl Out for W"),
        },
        Row {
            name: "c1",
            source: format!(
                "{PRELUDE}recursive type fn T<X, const N: usize>() -> (*) where X: Tr<T<X, 2>>, N < 100 {{\n    match N {{\n        0 => Unit\n        _ => Cmp<T<X, {{N - 1}}>, Pair>\n    }}\n}}\nfn f(x: own T<K, 2>) -> Cmp<Cmp<Unit, Pair>, Pair> {{ x }}\n"
            ),
            bound: "X: Tr<T<X, 2>>, ",
            also_inside: None,
        },
        Row {
            name: "c4",
            source: format!(
                "{PRELUDE}trait HasPoints {{ const POINTS: usize }}\nstruct Eight {{}}\nimpl HasPoints for Eight {{ const POINTS: usize = 8 }}\nrecursive type fn T<X, P: HasPoints, const N: usize>() -> (*) where X: Tr<T<X, P, 2>>, {{ P::POINTS > N }} {{\n    match N {{\n        0 => Unit\n        _ => Cmp<T<X, P, {{N - 1}}>, Pair>\n    }}\n}}\nfn f(x: own T<K, Eight, 2>) -> Cmp<Cmp<Unit, Pair>, Pair> {{ x }}\n"
            ),
            bound: "X: Tr<T<X, P, 2>>, ",
            also_inside: None,
        },
    ];
    for row in &rows {
        let without_bound = row.source.replace(row.bound, "");
        assert_ne!(without_bound, row.source, "{}", row.name);
        let results = edits(&[&row.source, &without_bound, &row.source]);
        assert!(
            results[1].is_empty(),
            "{} without the bound: {}",
            row.name,
            results[1]
        );
        assert_eq!(results[0], results[2], "{}", row.name);

        let source = row.source.as_str();
        let item = source.find("recursive type fn").unwrap()..source.find("fn f(").unwrap();
        let also = row.also_inside.map(|start| {
            let from = source.find(start).unwrap();
            from..from + source[from..].find('\n').unwrap()
        });
        for (start, message) in diagnostic_starts(source) {
            assert!(
                item.contains(&start) || also.as_ref().is_some_and(|range| range.contains(&start)),
                "{}: a report outside the type function: {message}",
                row.name
            );
        }
    }

    // A condition that reads the bound still needs its proof, and is refused
    // as a requirement that depends on itself.
    let used = "struct Unit {}\nstruct Pair {}\nstruct Cmp<A, B> {}\ntrait Tr<T> { const C: usize }\nstruct K {}\nimpl<T> Tr<T> for K { const C: usize = 1 }\nrecursive type fn T<X, const N: usize>() -> (*) where X: Tr<T<X, 2>>, { X::C > 0 } {\n    match N {\n        0 => Unit\n        _ => Cmp<T<X, {N - 1}>, Pair>\n    }\n}\nfn f(x: own T<K, 2>) -> Cmp<Cmp<Unit, Pair>, Pair> { x }\n";
    let results = edits(&[used]);
    for code in ["error[3-0079]", "error[8-0093]", "error[8-0094]"] {
        assert_eq!(
            results[0].matches(code).count(),
            1,
            "{code}: {}",
            results[0]
        );
    }
    assert_eq!(results[0].matches("error[").count(), 3, "{}", results[0]);
}

#[test]
fn associated_type_projection_on_computed_type_unfolds_through_solver() {
    let template = r#"
struct Par1<T> {}
struct Pair<T> {}
struct Comp<G: * -> *, F: * -> *, A> {}
trait Fft where Self: * -> * { type Out }
impl Fft for Par1 { type Out = BASE_OUT }
impl Fft for Pair { type Out = bool }
impl<G: * -> *, F: * -> *> Fft for Comp<G, F> where G: Fft, F: Fft {
    type Out = (<G as Fft>::Out, <F as Fft>::Out)
}
recursive type fn RPow<H: * -> *, const N: usize>() -> (* -> *) {
    match N {
        0 => Par1
        _ => Comp<H, RPow<H, {N - 1}>>
    }
}
fn check(x: own <RPow<Pair, 2> as Fft>::Out) -> (bool, (bool, u256)) { x }
"#;
    let ok = template.replace("BASE_OUT", "u256");
    let bad = template.replace("BASE_OUT", "u8");
    let results = edits(&[&ok, &bad, &ok]);
    assert!(results[0].is_empty(), "{}", results[0]);
    assert_eq!(
        results[1].matches("type mismatch").count(),
        1,
        "{}",
        results[1]
    );
    assert!(results[2].is_empty(), "{}", results[2]);
}

#[test]
fn associated_types_in_arms_and_computed_types_in_impl_associated_types() {
    let template = r#"
trait Step { type Next }
struct Seed {}
struct Wrap<T> {}
impl Step for Seed { type Next = Wrap<LEAF_TY> }
recursive type fn Lift<T: Step, const N: usize>() -> (*) {
    match N {
        0 => <T as Step>::Next
        _ => Wrap<Lift<T, {N - 1}>>
    }
}
trait Build { type Out }
struct Gen {}
impl Build for Gen { type Out = Lift<Seed, 2> }
fn roundtrip(x: own <Gen as Build>::Out) -> Wrap<Wrap<Wrap<u256>>> { x }
"#;
    let ok = template.replace("LEAF_TY", "u256");
    let bad = template.replace("LEAF_TY", "bool");
    let results = edits(&[&ok, &bad, &ok]);
    assert!(results[0].is_empty(), "{}", results[0]);
    assert_eq!(
        results[1].matches("type mismatch").count(),
        1,
        "{}",
        results[1]
    );
    assert!(results[2].is_empty(), "{}", results[2]);
}

#[test]
fn mutual_type_fn_and_associated_type_cycle_reports_computed_type_cycle() {
    let source = r#"
trait Next { type Out }
struct S {}
impl Next for S { type Out = Loop<1> }
recursive type fn Loop<const N: usize>() -> (*) {
    match N {
        0 => <S as Next>::Out
        _ => Loop<{N - 1}>
    }
}
fn via_type_fn(_ x: own Loop<1>) {}
fn via_assoc_ty(_ x: own <S as Next>::Out) {}
"#;
    let acyclic = source.replace("<S as Next>::Out\n        _", "u256\n        _");
    let results = edits(&[source, &acyclic, source]);
    assert!(results[1].is_empty(), "{}", results[1]);
    assert_eq!(results[0], results[2]);
    assert_eq!(
        results[0].matches("error[3-0058]").count(),
        0,
        "must report cycle rather than normalization limit:\n{}",
        results[0]
    );
    assert!(
        results[0].matches("error[3-0079]").count() >= 2,
        "expected cycle errors at both uses:\n{}",
        results[0]
    );
}

#[test]
fn inference_variable_blocked_computed_type_defers_while_rigid_parameter_fails() {
    let defer_ok = r#"
struct Par1<T> {}
struct Pair<T> {}
struct Comp<G: * -> *, F: * -> *, A> {}
struct Witness<const N: usize> {}
trait Functor where Self: * -> * {}
impl Functor for Par1 {}
impl Functor for Pair {}
impl<G: * -> *, F: * -> *> Functor for Comp<G, F> where G: Functor, F: Functor {}
trait OutTy where Self: * -> * { type Out }
impl OutTy for Par1 { type Out = u256 }
impl OutTy for Pair { type Out = u256 }
impl<G: * -> *, F: * -> *> OutTy for Comp<G, F> { type Out = u256 }
recursive type fn RPow<H: * -> *, const N: usize>() -> (* -> *) {
    match N {
        0 => Par1
        _ => Comp<H, RPow<H, {N - 1}>>
    }
}
fn require_functor<const N: usize>(_ w: Witness<N>) where RPow<Pair, N>: Functor {}
fn project_out<const N: usize>(_ w: Witness<N>) -> <RPow<Pair, N> as OutTy>::Out
where
    RPow<Pair, N>: OutTy,
{
    core::todo()
}
fn defer_then_unify() {
    let w = Witness {}
    require_functor(w)
    let _v: u256 = project_out(w)
    let _: Witness<2> = w
}
"#;
    let rigid_fail = format!(
        "{defer_ok}\ntrait Tag where Self: * -> * {{}}\nfn need_tag<F: * -> *>() where F: Tag {{}}\nfn rigid_missing<const N: usize>() {{ need_tag<RPow<Pair, N>>() }}\n"
    );
    let results = edits(&[defer_ok, &rigid_fail, defer_ok]);
    assert!(results[0].is_empty(), "{}", results[0]);
    assert_eq!(
        results[1].matches("error[6-0003]").count(),
        1,
        "{}",
        results[1]
    );
    assert_eq!(results[1].matches("error[").count(), 1, "{}", results[1]);
    assert!(results[2].is_empty(), "{}", results[2]);
}

#[test]
fn deferred_header_recheck_handles_var_blocked_computed_types() {
    let source = r#"
recursive type fn PickTy<const N: usize>() -> (*) {
    match N {
        0 => u8
        1 => u16
        _ => PickTy<{N - 1}>
    }
}
struct Pin<const N: usize> {}
trait OnlyZero {}
impl OnlyZero for Pin<0> {}

trait Pick<X, const N: usize, Y> {}
struct Tag {}
impl Pick<u16, 1, u16> for Tag {}
impl<const N: usize> Pick<u8, N, u16> for Tag
where
    Pin<N>: OnlyZero,
{}

trait PickNorm<X, const N: usize, Y> {
    type Res
}
struct NormTag {}
impl PickNorm<u16, 1, u16> for NormTag {
    type Res = u16
}
impl<const N: usize> PickNorm<u16, N, u16> for NormTag
where
    Pin<N>: OnlyZero,
{
    type Res = u8
}

fn make_val<X>() -> X {
    core::todo()
}
fn infer_pick<S, X, const N: usize>(_ s: S, _ x: X)
where
    S: Pick<X, N, PickTy<N>>,
{}
fn take_u16(_ x: u16) {}

fn test_impossible_candidate_rejected() {
    let x = make_val()
    infer_pick(Tag {}, x)
    take_u16(x)
}

fn test_norm_res() -> u16 {
    let x: <NormTag as PickNorm<u16, 1, PickTy<1>>>::Res = 0
    x
}
"#;
    let diags = fresh(source);
    assert!(diags.is_empty(), "{diags}");
}

#[test]
fn ground_predicate_with_failing_computed_type_does_not_cascade_const_unknown() {
    let unmet_cond = r#"
struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
recursive type fn T3<const N: usize>() -> (*) where N > 0 {
    match N {
        0 => Unit
        _ => Cmp<T3<{N - 1}>, Pair>
    }
}
fn predt<const M: usize>() where { core::size_of<T3<2>>() > 0 } {}
"#;
    let unmet_diags = fresh(unmet_cond);
    assert_eq!(
        unmet_diags.matches("error[8-0093]").count(),
        1,
        "{unmet_diags}"
    );
    assert_eq!(
        unmet_diags.matches("error[8-0064]").count(),
        0,
        "{unmet_diags}"
    );
    assert_eq!(unmet_diags.matches("error[").count(), 1, "{unmet_diags}");

    let invalid_def = r#"
struct Pair {}
struct Cmp<A, B> {}
recursive type fn Bad<const N: usize>() -> (*) {
    match N {
        1 => Pair
        _ => Cmp<Bad<{N - 1}>, Pair>
    }
}
fn predd<const M: usize>() where { core::size_of<Bad<3>>() > 0 } {}
"#;
    let invalid_diags = fresh(invalid_def);
    assert_eq!(
        invalid_diags.matches("error[3-0097]").count(),
        1,
        "{invalid_diags}"
    );
    assert_eq!(
        invalid_diags.matches("error[8-0064]").count(),
        0,
        "{invalid_diags}"
    );
    assert_eq!(
        invalid_diags.matches("error[").count(),
        1,
        "{invalid_diags}"
    );

    // A ground condition that inspects the declaration's own application stays
    // unevaluated inside the definition and still reports 8-0064.
    let self_cond = r#"
struct Unit {}
struct Pair {}
struct Cmp<A, B> {}
recursive type fn SelfCond<const N: usize>() -> (*) where { core::size_of<SelfCond<2>>() < 100 } {
    match N {
        0 => Unit
        _ => Cmp<SelfCond<{N - 1}>, Pair>
    }
}
fn use_it(_ x: own SelfCond<1>) {}
"#;
    let self_diags = fresh(self_cond);
    assert_eq!(
        self_diags.matches("error[8-0064]").count(),
        1,
        "{self_diags}"
    );
}

#[test]
fn depth_and_work_limit_boundaries_match_shared_projection_budgets() {
    let base = r#"
struct Par1<T> {}
struct Pair<T> {}
struct Comp<G: * -> *, F: * -> *, A> {}
struct Branch<A, B> {}
struct Holder<F: * -> *> {}
recursive type fn RPow<H: * -> *, const N: usize>() -> (* -> *) {
    match N {
        0 => Par1
        _ => Comp<H, RPow<H, {N - 1}>>
    }
}
recursive type fn Bush<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Branch<Bush<{N - 1}>, Bush<{N - 1}>>
    }
}
"#;
    let within = format!(
        "{base}fn depth_ok(_ x: own Holder<RPow<Pair, 63>>) {{}}\nfn work_ok(_ x: own Bush<4>) {{}}\n"
    );
    let over_depth = format!("{base}fn depth_over(_ x: own Holder<RPow<Pair, 64>>) {{}}\n");
    let over_work = format!("{base}fn work_over(_ x: own Bush<16>) {{}}\n");
    let results = edits(&[&within, &over_depth, &over_work, &within]);
    assert!(results[0].is_empty(), "{}", results[0]);
    assert_eq!(
        results[1].matches("error[3-0058]").count(),
        1,
        "{}",
        results[1]
    );
    assert_eq!(
        results[2].matches("error[3-0058]").count(),
        1,
        "{}",
        results[2]
    );
    assert!(results[3].is_empty(), "{}", results[3]);
}
