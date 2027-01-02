use fe_hir::analysis::initialize_analysis_pass;
use fe_hir::analysis::semantic::SemanticAccessAnalysisPass;
use fe_hir::analysis::ty::ty_check::{BodyOwner, SmirLoweringIssue};
use fe_hir::span::LazySpan;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};

fn check_source(source: &str) -> String {
    check_result(source).text
}

struct Report {
    text: String,
    source: String,
    primaries: Vec<(String, std::ops::Range<usize>)>,
}

impl std::fmt::Display for Report {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.text)
    }
}

enum Admission<'a> {
    Unchecked,
    Ready,
    Blocked(&'a str, &'a str),
}

fn check_result(source: &str) -> Report {
    check_report(source, Admission::Unchecked)
}

fn check_admission(source: &str, blocked: Option<(&str, &str)>) -> Report {
    check_report(
        source,
        match blocked {
            Some((owner, site)) => Admission::Blocked(owner, site),
            None => Admission::Ready,
        },
    )
}

fn check_report(source: &str, admission: Admission<'_>) -> Report {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("owned_callable.fe".into(), source);
    let (top_mod, _) = db.top_mod(file);
    let mut pass_manager = initialize_analysis_pass();
    pass_manager.add_module_pass("SemanticAccess", Box::new(SemanticAccessAnalysisPass));
    let diags = pass_manager.run_on_module(&db, top_mod);
    let text = format_diagnostics(&db, &diags);
    if !matches!(admission, Admission::Unchecked) {
        let blocked = fe_hir::analysis::semantic::collect_blocked_semantic_bodies(&db, top_mod);
        if let Admission::Blocked(name, site) = admission {
            let mut sites = source.match_indices(site);
            let (start, _) = sites
                .next()
                .expect("fixture must contain the rejected node");
            assert!(
                sites.next().is_none(),
                "ambiguous rejection site {site} in {source}"
            );
            let expected = start..start + site.len();
            let found = blocked.iter().any(|entry| {
                let owner = entry.instance.key(&db).owner(&db);
                let Some(body) = owner.body(&db) else {
                    return false;
                };
                let parent = match owner {
                    BodyOwner::Closure { def, .. } => BodyOwner::closure_parent(&db, def),
                    _ => Some(owner),
                };
                let Some(BodyOwner::Func(function, _)) = parent else {
                    return false;
                };
                if function
                    .name(&db)
                    .to_opt()
                    .is_none_or(|id| id.data(&db) != name)
                {
                    return false;
                }
                entry.causes.iter().any(|issue| {
                    let span = match *issue {
                        SmirLoweringIssue::InvalidExpr(expr) => expr.span(body).resolve(&db),
                        SmirLoweringIssue::InvalidStmt(stmt) => stmt.span(body).resolve(&db),
                        _ => None,
                    };
                    span.is_some_and(|span| {
                        span.file == file && std::ops::Range::<usize>::from(span.range) == expected
                    })
                })
            });
            assert!(
                found,
                "expected a rejected node in {name} at {site}\n{source}\n{text}\n{blocked:?}"
            );
        } else {
            assert!(blocked.is_empty(), "{source}\n{text}\n{blocked:?}");
        }
    }
    let primaries = diags
        .iter()
        .filter_map(|diag| {
            let diag = diag.to_complete(&db);
            let label = diag
                .sub_diagnostics
                .iter()
                .find(|label| label.is_primary())?;
            let span = label.span.as_ref().filter(|span| span.file == file)?;
            Some((diag.error_code.to_string(), span.range.into()))
        })
        .collect();
    Report {
        text,
        source: source.to_owned(),
        primaries,
    }
}

fn primary_lines(
    report: &Report,
    code: &str,
    source_line: &str,
    token: &str,
) -> std::collections::BTreeSet<usize> {
    report
        .primaries
        .iter()
        .filter_map(|(id, range)| {
            if id != code || !report.source[range.clone()].starts_with(token) {
                return None;
            }
            let start = report.source[..range.start]
                .rfind('\n')
                .map_or(0, |index| index + 1);
            (report.source[start..].lines().next()?.trim() == source_line).then_some(start)
        })
        .collect()
}

fn assert_primary(report: &Report, code: &str, source_line: &str, token: &str) {
    assert!(
        !primary_lines(report, code, source_line, token).is_empty(),
        "missing {code} at {token} in {source_line}\n{report}"
    );
}

#[test]
fn owned_and_reusable_callbacks_keep_parameter_modes() {
    let diags = check_source(
        r#"
use core::functional::{Fn, FnMut}

fn once<F: ?Droppable + FnOnce(u256) -> u256>(_ f: own F, _ input: u256) -> u256 uses F::E {
    f(input)
}

fn twice<F: ?Droppable + Fn(u256) -> u256>(_ f: F, _ input: u256) -> u256 uses F::E {
    f(input) + f(input)
}

fn twice_mut<F: ?Droppable + FnMut(u256) -> u256>(_ f: mut F, _ input: u256) -> u256 uses F::E {
    f(input) + f(input)
}

fn identity(_ input: u256) -> u256 { input }

pub fn callback_modes(_ input: u256) -> u256 {
    let constant = 7
    var f = |value: u256| value + constant
    twice(f, input) + twice_mut(mut f, input) + once(f, input) + once(identity, input)
}

pub fn generic_capture<T: ?Droppable>(_ payload: own T) -> T {
    let f = || payload
    f()
}
"#,
    );
    assert!(diags.is_empty(), "expected no diagnostics, got:\n{diags}");
}

#[test]
fn moving_a_disposable_capture_still_requires_an_owned_call() {
    for (generics, ty) in [
        ("", "Parcel"),
        ("<T: Droppable>", "T"),
        ("<T: ?Droppable>", "T"),
    ] {
        let check = |out: &str, body: &str| {
            check_source(&format!(
                r#"
pub struct Parcel {{ id: u256 }}

pub fn exercise{generics}(_ payload: own {ty}) -> {out} {{
    let f = || payload
    {body}
}}
"#
            ))
        };
        let once = check(ty, "f()");
        assert!(once.is_empty(), "one call, {generics} {ty}:\n{once}");
        let twice = check(&format!("({ty}, {ty})"), "(f(), f())");
        assert!(
            twice.contains("cannot use a value after it was moved"),
            "expected a move diagnostic at reuse, {generics} {ty}:\n{twice}"
        );
    }
}

#[test]
fn reading_a_disposable_capture_allows_repeated_calls() {
    let diags = check_source(
        r#"
pub struct Parcel { id: u256 }

fn inspect(_ payload: Parcel) -> u256 { payload.id }

pub fn exercise(_ payload: own Parcel) -> u256 {
    let f = || inspect(payload)
    f() + f()
}
"#,
    );
    assert!(diags.is_empty(), "{diags}");
}

#[test]
fn only_the_parts_taken_by_value_require_an_owned_call() {
    let diags = check_source(
        r#"
use core::functional::Fn

struct Parcel { id: u256 }
struct Packet { left: Parcel, right: Parcel }

fn twice<F: Fn() -> u256>(_ f: F) -> u256 uses F::E { f() + f() }
fn once<F: FnOnce() -> Parcel>(_ f: own F) -> Parcel uses F::E { f() }
fn send(_ p: own Parcel) -> Parcel { p }
fn inspect(_ p: Parcel) -> u256 { p.id }

fn projected(_ packet: own Packet) -> Parcel {
    once(|| send(packet.right))
}

fn destructured(_ packet: own Packet) -> Parcel {
    let f = || {
        let Packet { left, right: _ } = packet
        left
    }
    f()
}

fn reading(_ packet: own Packet) -> u256 {
    twice(|| inspect(packet.left) + packet.right.id)
}

fn reading_part(_ packet: own Packet) -> u256 {
    twice(|| {
        let Parcel { id } = packet.left
        id
    })
}

fn nested(_ parcel: own Parcel) -> u256 {
    let outer = || twice(|| inspect(parcel))
    outer()
}

fn may_skip(_ parcel: own Parcel) {
    let unused = || parcel
}

fn copyable<T: Copy>(_ input: own T) -> (T, T) {
    let f = || input
    (f(), f())
}
"#,
    );
    assert!(diags.is_empty(), "{diags}");
}

#[test]
fn a_nested_closure_takes_the_environment_even_when_it_only_reads() {
    let diags = check_source(
        r#"
struct Parcel { id: u256 }
fn repeat(_ parcel: own Parcel) -> u256 {
    let outer = || {
        let inner = || parcel.id
        inner()
    }
    outer() + outer()
}
"#,
    );
    assert!(
        diags.contains("cannot use a value after it was moved"),
        "{diags}"
    );
    assert!(diags.contains("outer() + outer()"), "{diags}");
}

#[test]
fn a_once_only_callback_cannot_be_copied() {
    let diags = check_source(
        r#"
pub carry struct Ticket { id: u256 }

fn settle(_ ticket: own Ticket) -> u256 {
    let Ticket { id } = ticket
    id
}

fn require_copy<F: Copy>(_ f: F) {}

pub fn try_copy(_ ticket: own Ticket) -> u256 {
    let f = || settle(ticket)
    require_copy(f)
    f()
}
"#,
    );
    assert!(
        diags.contains("trait bound") && diags.contains("Copy"),
        "expected unsatisfied Copy bound, got:\n{diags}"
    );
}

#[test]
fn an_owned_callback_must_be_accounted_for_when_skipped() {
    let diags = check_source(
        r#"
pub fn maybe_call<F: ?Droppable + FnOnce() -> u256>(_ f: own F, _ run: bool) -> u256 uses F::E {
    if run {
        f()
    } else {
        0
    }
}
"#,
    );
    assert!(
        diags.contains("error[16-0020]")
            && diags.contains("`f` of type `F` may be unconsumed on some paths"),
        "expected an ownership diagnostic for the skipped callback, got:\n{diags}"
    );
}

#[test]
fn a_closure_parameter_keeps_its_own_fields_after_a_capture() {
    let diags = check_source(
        r#"
carry struct Ticket {}
carry struct Pack { first: Ticket, second: Ticket }

fn finish(_ ticket: own Ticket) {
    let Ticket {} = ticket
}

fn unpack(_ input: own Pack, _ captured: own Ticket) {
    let claim = |pack: own Pack| {
        let Pack { second, .. } = pack
        finish(second)
        finish(captured)
    }
    claim(input)
}
"#,
    );
    assert!(
        diags.contains("error[16-0020]") && diags.contains("`pack`.first of type `Ticket`"),
        "{diags}"
    );
}

#[test]
fn dynamic_shell_opening_cannot_settle_an_element_twice() {
    let diags = check_source(
        r#"
carry struct Ticket {}

fn settle(_ items: own [Ticket; 2], _ i: usize) {
    let Ticket {} = items[i]
    let Ticket {} = items[0]
    let Ticket {} = items[1]
}
"#,
    );
    assert!(
        diags.contains("cannot move out of an element at a dynamic index"),
        "{diags}"
    );
}

#[test]
fn opening_an_indexed_shell_requires_a_definite_element() {
    for source in [
        r#"
carry struct Ticket { id: u256 }
carry struct Pack { ticket: Ticket }
struct Slot { pack: Pack }

fn settle(_ items: own [Slot; 2], _ i: usize) -> u256 {
    let Pack { ticket: Ticket { id: first } } = items[0].pack
    let Pack { ticket: Ticket { id: second } } = items[1].pack
    first + second
}
"#,
        r#"
carry struct Ticket { id: u256 }

fn settle(_ initial: own [Ticket; 2], _ i: usize) -> u256 {
    var items = initial
    let Ticket { id: first } = items[0]
    items[0] = Ticket { id: first }
    let Ticket { id: replaced } = items[0]
    let Ticket { id: second } = items[1]
    replaced + second
}
"#,
        r#"
carry struct Ticket {}

fn settle(_ input: own [Ticket; 2], _ i: usize) {
    let finish = || {
        let items = input
        let Ticket {} = items[0]
        let Ticket {} = items[1]
    }
    finish()
}
"#,
    ] {
        let diags = check_source(source);
        assert!(diags.is_empty(), "{source}\n{diags}");

        let dynamic = source.replacen("items[0]", "items[i]", 1);
        let diags = check_source(&dynamic);
        assert!(
            diags.contains("cannot move out of an element at a dynamic index"),
            "{dynamic}\n{diags}"
        );
    }
}

#[test]
fn opening_a_nested_shell_requires_opening_its_carrying_parent() {
    let diags = check_source(
        r#"
carry struct Ticket {}
carry struct Pack { ticket: Ticket }

fn settle(_ pack: own Pack) {
    let Ticket {} = pack.ticket
}
"#,
    );
    assert!(
        diags.contains("cannot move a field out of carrying type `Pack` before opening it"),
        "{diags}"
    );
}

#[test]
fn an_owned_field_keeps_its_path_across_product_inputs_and_captures() {
    let check = |function: &str| {
        check_source(&format!(
            r#"
carry struct Ticket {{ id: usize }}
struct Pack {{ first: Ticket, second: Ticket }}

fn redeem(_ ticket: own Ticket) -> usize {{
    let Ticket {{ id }} = ticket
    id
}}

{function}
"#
        ))
    };

    for (source, field) in [
        (
            r#"fn unpack(_ (a, b): (own usize, own usize), _ pack: own Pack) -> usize {
                let Pack { second, .. } = pack
                redeem(second) + a + b
            }"#,
            "`pack`.first",
        ),
        (
            r#"fn unpack(_ remaining: own Pack, _ ticket: own Ticket) -> usize {
                let claim = || redeem(ticket) + redeem(remaining.first)
                claim()
            }"#,
            "`remaining`.second",
        ),
    ] {
        let diags = check(source);
        assert!(
            diags.contains("error[16-0020]")
                && diags.contains(&format!("{field} of type `Ticket`")),
            "{diags}"
        );
    }
}

#[test]
fn unconsumed_captures_keep_their_source_names() {
    let check = |body: &str| {
        check_source(&format!(
            r#"
carry struct Ticket {{ id: usize }}

fn redeem(_ ticket: own Ticket) -> usize {{
    let Ticket {{ id }} = ticket
    id
}}

fn inspect(_ ticket: Ticket) -> usize {{ ticket.id }}

fn balance(_ first: own Ticket) -> usize {{
    let second = Ticket {{ id: 7 }}
    let claim = || {body}
    claim()
}}
"#
        ))
    };

    let ok = check("redeem(first) + redeem(second)");
    assert!(ok.is_empty(), "{ok}");
    for (body, name) in [
        ("redeem(first) + inspect(second)", "second"),
        ("inspect(second) + redeem(first)", "second"),
        ("inspect(first) + redeem(second)", "first"),
        ("inspect(first) + inspect(second)", "first"),
    ] {
        let diags = check(body);
        assert!(
            diags.contains("error[16-0020]")
                && diags.contains(&format!("`{name}` of type `Ticket`"))
                && diags.contains("value originates here"),
            "{body}\n{diags}"
        );
    }
}

#[test]
fn owned_closure_reuse_blames_the_second_call() {
    for (decls, params, setup, capture, ty) in [
        (
            r#"use core::ops::Add
impl Add for Parcel {
    type Output = u256
    fn add(own self, _ other: own Parcel) -> u256 { self.id + other.id }
}"#,
            "_ p: own Parcel, _ q: own Parcel",
            "",
            "p + q",
            "u256",
        ),
        ("", "_ p: own Parcel", "", "({ p }).id", "u256"),
        ("", "_ a: own [Parcel; 1]", "", "({ a })[0]", "Parcel"),
        (
            "use core::abi::DynString",
            "",
            r#"let s = "hi""#,
            "s",
            "DynString",
        ),
        (
            "use core::abi::DynString",
            "",
            r#"let s = "abcdefghijklmnopqrstuvwxyz0123456789""#,
            "s",
            "DynString",
        ),
        (
            "",
            "_ p: own Parcel",
            "",
            "{\n        p\n        1\n    }",
            "u256",
        ),
    ] {
        let source = format!(
            r#"
struct Parcel {{ id: u256 }}
{decls}

pub fn exercise({params}) -> ({ty}, {ty}) {{
    {setup}
    let take = || {capture}
    (take(), take())
}}
"#
        );
        let diags = check_source(&source);
        assert!(
            diags.contains("error[16-0002]: move conflict in `fn exercise`")
                && diags.contains("cannot use a value after it was moved")
                && diags.contains("(take(), take())")
                && !diags.contains("cannot move out of a closure's captures"),
            "{source}\n{diags}"
        );
    }
}

#[test]
fn callable_bounds_keep_the_capture_move_as_a_secondary_label() {
    for (bound, parameter_mode, argument_mode) in [("Fn", "", ""), ("FnMut", "mut ", "mut ")] {
        let diags = check_source(&format!(
            r#"
use core::functional::{{Fn, FnMut}}

struct Parcel {{ id: u256 }}

fn require<F: {bound}() -> u256>(_ f: {parameter_mode}F) {{}}

fn exercise(_ p: own Parcel) {{
    var take = || ({{ p }}).id
    require({argument_mode}take)
}}
"#
        ));
        assert!(
            diags.contains("trait bound")
                && diags.contains(&format!("doesn't implement `{bound}() -> u256`"))
                && diags
                    .contains("moving a captured value here makes this closure callable only once")
                && diags.contains("var take = || ({ p }).id"),
            "{bound}:\n{diags}"
        );
    }
}

#[test]
fn reusable_call_methods_blame_a_late_inferred_capture_move() {
    for (bound, binding, method) in [("Fn", "let", "call"), ("FnMut", "var", "call_mut")] {
        let diags = check_source(&format!(
            r#"
use core::abi::DynString
use core::functional::{bound}

fn exercise() -> DynString {{
    let text = "hi"
    {binding} take = || text
    take.{method}()
}}
"#
        ));
        assert!(
            diags.contains("trait bound")
                && diags.contains(&format!("doesn't implement `{bound}()"))
                && diags
                    .contains("moving a captured value here makes this closure callable only once")
                && diags.contains(&format!("{binding} take = || text"))
                && diags.contains(&format!("take.{method}()")),
            "{method}:\n{diags}"
        );
    }
}

#[test]
fn owned_string_closures_find_callable_extensions() {
    for extension_import in ["", "use helpers::Inspect"] {
        for annotation in ["", ": DynString"] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce
{CALL_METHOD_EXTENSIONS}
{extension_import}

fn with_view() -> DynString {{
    let text{annotation} = "hi"
    let read = || text
    let n: u256 = read.call(7)
    read.call_once()
}}

fn with_mut() -> DynString {{
    let text{annotation} = "hi"
    var read = || text
    let n: u256 = read.call_mut(7)
    read.call_once()
}}
"#
            );
            let diags = check_source(&source);
            assert!(diags.is_empty(), "{source}\n{diags}");
        }
    }
}

const CALL_METHOD_EXTENSIONS: &str = r#"
mod helpers {
    pub trait Inspect {
        fn call(self, _ n: u256) -> u256
        fn call_mut(mut self, _ n: u256) -> u256
    }

    impl<T> Inspect for T {
        fn call(self, _ n: u256) -> u256 { n }
        fn call_mut(mut self, _ n: u256) -> u256 { n }
    }
}
"#;

#[test]
fn reusable_string_closures_find_intrinsic_call_methods() {
    for extension_import in ["", "use helpers::Inspect"] {
        for annotation in ["", ": String<2>"] {
            let source = format!(
                r#"
use core::functional::{{Fn, FnMut}}
{CALL_METHOD_EXTENSIONS}
{extension_import}

fn with_view() -> (String<2>, String<2>) {{
    let text{annotation} = "hi"
    let read = || text
    (read.call(), read.call())
}}

fn with_mut() -> (String<2>, String<2>) {{
    let text{annotation} = "hi"
    var read = || text
    (read.call_mut(), read.call_mut())
}}
"#
            );
            let diags = check_source(&source);
            assert!(diags.is_empty(), "{source}\n{diags}");
        }
    }
}

#[test]
fn reusable_string_closures_keep_intrinsic_call_arity() {
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        let source = format!(
            r#"
use core::functional::{{Fn, FnMut, FnOnce}}
{CALL_METHOD_EXTENSIONS}

fn exercise() -> String<2> {{
    let text = "hi"
    {binding} read = || text
    let n: u256 = read.{method}(7)
    read.call_once()
}}
"#
        );
        let diags = check_source(&source);
        assert!(
            diags.contains("argument number mismatch")
                && diags.contains(&format!("read.{method}(7)")),
            "{source}\n{diags}"
        );
    }
}

#[test]
fn pending_closure_method_results_can_be_projected_or_called() {
    for extension_import in ["", "use helpers::Inspect"] {
        for (param, argument, value) in [(", _ n: u256", "7", "n"), ("", "", "7")] {
            let mut source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce

mod helpers {{
    pub trait Inspect {{
        fn call(self{param}) -> (u256, u256)
        fn call_mut(mut self{param}) -> (u256, u256)
    }}

    impl<T> Inspect for T {{
        fn call(self{param}) -> (u256, u256) {{ ({value}, {value}) }}
        fn call_mut(mut self{param}) -> (u256, u256) {{ ({value}, {value}) }}
    }}
}}
{extension_import}

trait Bar {{
    fn bar(self) -> u256
}}

impl Bar for (u256, u256) {{
    fn bar(self) -> u256 {{ self.0 }}
}}
"#
            );
            for (binding, method) in [("let", "call"), ("var", "call_mut")] {
                for (name, member) in [("field", ".0"), ("chain", ".bar()")] {
                    for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
                        source.push_str(&format!(
                            r#"
fn {method}_{name}_{label}() -> DynString {{
    let text{annotation} = "hi"
    {binding} read = || text
    let n: u256 = read.{method}({argument}){member}
    read.call_once()
}}
"#
                        ));
                    }
                }
            }
            let diags = check_source(&source);
            if argument.is_empty() {
                // Both zero-argument providers fit. Only the four inferred
                // projections lack a common result at the point of use.
                assert_eq!(diags.matches("error[").count(), 4, "{source}\n{diags}");
                for method in ["call", "call_mut"] {
                    assert!(
                        diags.contains("type must be known")
                            && diags.contains(&format!("read.{method}().0"))
                            && diags.contains(&format!("read.{method}().bar()")),
                        "{source}\n{diags}"
                    );
                }
            } else {
                assert!(diags.is_empty(), "{source}\n{diags}");
            }
        }
    }
}

#[test]
fn ordinary_method_projections_need_a_shared_result() {
    for (result, value) in [("(u256, u256)", "(7, 13)"), ("u256", "7")] {
        let source = format!(
            r#"
use core::abi::DynString

trait Inline {{
    fn m(self) -> (u256, u256)
}}
trait Dynamic {{
    fn m(self) -> {result}
}}
impl<const N: usize> Inline for String<N> {{
    fn m(self) -> (u256, u256) {{ (7, 13) }}
}}
impl Dynamic for DynString {{
    fn m(self) -> {result} {{ {value} }}
}}

fn inferred() -> u256 {{
    let text = "hi"
    text.m().0
}}

fn annotated() -> u256 {{
    let text: String<2> = "hi"
    text.m().0
}}
"#
        );
        let diags = check_source(&source);
        if result == "u256" {
            // A field projection cannot provide the missing receiver type when
            // the viable overloads return different types.
            assert!(
                diags.contains("type must be known")
                    && diags.matches("error[").count() == 1
                    && diags.contains("text.m().0"),
                "{source}\n{diags}"
            );
        } else {
            assert!(diags.is_empty(), "{source}\n{diags}");
        }
    }
}

const CALLBACK_METHODS: &str = r#"
use core::abi::DynString
use core::functional::FnOnce

mod helpers {
    use core::functional::Fn

    pub struct Item { pub id: u256 }

    pub trait Inspect {
        fn call<F: Fn(Item) -> u256>(self, _ callback: F) -> u256
        fn call_mut<F: Fn(Item) -> u256>(mut self, _ callback: F) -> u256
    }

    impl<T> Inspect for T {
        fn call<F: Fn(Item) -> u256>(self, _ callback: F) -> u256 { 0 }
        fn call_mut<F: Fn(Item) -> u256>(mut self, _ callback: F) -> u256 { 0 }
    }
}
use helpers::Item
"#;

#[test]
fn pending_closure_methods_keep_callback_context() {
    for extension_import in ["", "use helpers::Inspect"] {
        let mut source = format!("{CALLBACK_METHODS}\n{extension_import}\n");
        for (binding, method) in [("let", "call"), ("var", "call_mut")] {
            for (label, capture) in [("annotated", ": DynString"), ("inferred", "")] {
                for (name, item) in [("plain", ""), ("typed", ": Item")] {
                    source.push_str(&format!(
                        r#"
fn {method}_{label}_{name}() -> DynString {{
    let text{capture} = "hi"
    {binding} read = || text
    let offset: u256 = 5
    let n: u256 = read.{method}(|item{item}| item.id + offset)
    read.call_once()
}}
"#
                    ));
                }
            }
        }
        let diags = check_source(&source);
        assert!(diags.is_empty(), "{source}\n{diags}");
    }
}

#[test]
fn pending_closure_methods_keep_literal_context() {
    for extension_import in ["", "use helpers::Inspect"] {
        let mut source = format!(
            r#"
use core::abi::DynString
use core::functional::FnOnce

mod helpers {{
    pub trait Inspect {{
        fn call(self, _ text: [u8; 2]) -> u256
        fn call_mut(mut self, _ text: [u8; 2]) -> u256
    }}

    impl<T> Inspect for T {{
        fn call(self, _ text: [u8; 2]) -> u256 {{ text[0] as u256 }}
        fn call_mut(mut self, _ text: [u8; 2]) -> u256 {{ text[0] as u256 }}
    }}
}}
{extension_import}
"#
        );
        for (binding, method) in [("let", "call"), ("var", "call_mut")] {
            for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
                source.push_str(&format!(
                    r#"
fn {method}_{label}() -> DynString {{
    let text{annotation} = "hi"
    {binding} read = || text
    let n: u256 = read.{method}("ab")
    read.call_once()
}}

fn {method}_{label}_nested() -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}("ab")
        read.call_once()
    }}
    outer()
}}
"#
                ));
            }
        }
        let diags = check_source(&source);
        assert!(diags.is_empty(), "{source}\n{diags}");
    }
}

#[test]
fn deferred_nested_closure_methods_keep_their_effects() {
    let diags = check_source(
        r#"
use core::abi::DynString
use core::functional::FnOnce

struct Counter { count: u256 }

fn bump() uses (counter: mut Counter) {
    counter.count += 1
}

trait Measure<Input> {
    fn call(self, _ input: Input) -> u256 uses (Counter)
}

impl<T, const N: usize> Measure<String<N>> for T {
    fn call(self, _ input: String<N>) -> u256 uses (Counter) { 2 }
}

impl<T> Measure<DynString> for T {
    fn call(self, _ input: DynString) -> u256 uses (Counter) { 3 }
}

fn exercise() -> DynString {
    let nested = || {
        bump()
        let capture = "hi"
        let read = || capture
        let ignored: u256 = read.call("ab")
        read.call_once()
    }
    var counter = Counter { count: 0 }
    with (Counter = mut counter) {
        nested()
    }
}
"#,
    );
    assert!(diags.is_empty(), "{diags}");
}

#[test]
fn delayed_callbacks_keep_captures_through_completed_closures() {
    let mut source = CALLBACK_METHODS.to_string();
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
            source.push_str(&format!(
                r#"
fn {method}_{label}(_ offset: u256) -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| item.id + offset)
        read.call_once()
    }}
    outer()
}}

fn {method}_{label}_through_two(_ offset: u256) -> DynString {{
    let outer = || {{
        let inner = || {{
            let text{annotation} = "hi"
            {binding} read = || text
            {{
                let step: u256 = 1
                let n: u256 = read.{method}(|item| item.id + offset + step)
                let offset = false
            }}
            read.call_once()
        }}
        inner()
    }}
    outer()
}}
"#
            ));
        }
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn resumed_callbacks_keep_ancestors_open_for_new_deferred_arguments() {
    let mut source = CALLBACK_METHODS.to_string();
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
            // The outer result constrains the first receiver. The long inner
            // literal defaults to DynString only at body-wide resolution,
            // after the first callback has finished checking.
            source.push_str(&format!(
                r#"
fn {method}_{label}(_ offset: u256) -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let first: u256 = read.{method}(|item| {{
            let inner_text{annotation} = "abcdefghijklmnopqrstuvwxyz0123456789"
            {binding} inner_read = || inner_text
            let second: u256 = inner_read.{method}(|nested| nested.id + offset)
            let saved = inner_read.call_once()
            item.id + second
        }})
        read.call_once()
    }}
    outer()
}}
"#
            ));
        }
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn delayed_callbacks_keep_non_copy_captures_owned() {
    for annotation in ["", ": DynString"] {
        let mut source = format!("{CALLBACK_METHODS}\nstruct Parcel {{ id: u256 }}\n");
        for (binding, method) in [("let", "call"), ("var", "call_mut")] {
            source.push_str(&format!(
                r#"
fn exercise_{method}(_ parcel: own Parcel) -> (DynString, DynString) {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| item.id + parcel.id)
        read.call_once()
    }}
    (outer(), outer())
}}
"#
            ));
        }
        let diags = check_source(&source);
        assert_eq!(diags.matches("error[").count(), 2, "{source}\n{diags}");
        for method in ["call", "call_mut"] {
            assert!(
                diags.contains(&format!(
                    "error[16-0002]: move conflict in `fn exercise_{method}`"
                )),
                "{source}\n{diags}"
            );
        }
        assert_eq!(
            diags
                .matches("cannot use a value after it was moved")
                .count(),
            2,
            "{source}\n{diags}"
        );
        assert_eq!(
            diags.matches("(outer(), outer())").count(),
            2,
            "{source}\n{diags}"
        );
    }
}

#[test]
fn delayed_callbacks_do_not_capture_shadowed_bindings_or_field_names() {
    let mut source = format!("{CALLBACK_METHODS}\nstruct Parcel {{ id: u256 }}\n");
    for (name, parcel, callback) in [
        ("parameter", "parcel", "|parcel| parcel.id"),
        (
            "let_pattern",
            "parcel",
            r#"|item| {
            let (parcel, _) = (item.id, item.id)
            parcel
        }"#,
        ),
        (
            "match_pattern",
            "parcel",
            r#"|item| match item.id {
            parcel => parcel,
        }"#,
        ),
        (
            "for_pattern",
            "parcel",
            r#"|item| {
            var total: u256 = 0
            for parcel in [item.id] {
                total += parcel
            }
            total
        }"#,
        ),
        (
            "nested_parameter",
            "parcel",
            r#"|item| {
            let project = |parcel: u256| parcel
            project(item.id)
        }"#,
        ),
        (
            "field",
            "id",
            r#"|item| {
            let rebuilt = Item { id: item.id }
            rebuilt.id
        }"#,
        ),
    ] {
        source.push_str(&format!(
            r#"
fn {name}(_ {parcel}: own Parcel) -> (DynString, Parcel) {{
    let outer = || {{
        let text = "hi"
        let read = || text
        let n: u256 = read.call({callback})
        read.call_once()
    }}
    (outer(), {parcel})
}}
"#
        ));
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn delayed_callbacks_capture_local_type_construction_operands() {
    let mut source = format!(
        r#"{CALLBACK_METHODS}
struct Box<T> {{ value: T }}
struct Buffer<const N: usize> {{ data: [u8; N] }}
fn take_type(_ value: Type) {{}}
"#
    );
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
            for (form, parameters, statement) in [
                ("application", "_ t: Type", "let result: Type = Box<t>"),
                (
                    "array",
                    "_ length: usize",
                    "let result: Type = [u8; length]",
                ),
                (
                    "const_argument",
                    "_ length: usize",
                    "let result: Type = Buffer<length>",
                ),
                (
                    "nested_array",
                    "_ n: usize, _ m: usize",
                    "let result: Type = [[u8; n]; m]",
                ),
                (
                    "call_argument",
                    "_ length: usize",
                    "take_type([u8; length])",
                ),
            ] {
                source.push_str(&format!(
                    r#"
fn {method}_{label}_{form}({parameters}) -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| {{
            {statement}
            item.id
        }})
        read.call_once()
    }}
    outer()
}}
"#
                ));
            }
        }
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn delayed_callbacks_keep_type_expectations_from_siblings() {
    let mut source = format!(
        r#"{CALLBACK_METHODS}
use core::functional::Fn

fn require_reusable<F: Fn() -> DynString + Copy + Droppable>(_ f: F) {{}}
"#
    );
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
            for (form, parameters, statement) in [
                ("array", "_ length: usize", "let types = [t, [u8; length]]"),
                (
                    "annotated_array",
                    "_ length: usize",
                    "let types: [Type; 2] = [t, [u8; length]]",
                ),
                (
                    "match",
                    "_ length: usize, _ flag: bool",
                    "let ty = match flag { true => t, false => [u8; length] }",
                ),
            ] {
                source.push_str(&format!(
                    r#"
fn {method}_{label}_{form}({parameters}) -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| {{
            let t: Type = u8
            {statement}
            item.id
        }})
        read.call_once()
    }}
    require_reusable(outer)
    outer()
}}
"#
                ));
            }
            source.push_str(&format!(
                r#"
fn {method}_{label}_through_two(_ length: usize) -> DynString {{
    let grandparent = || {{
        let outer = || {{
            let text{annotation} = "hi"
            {binding} read = || text
            let n: u256 = read.{method}(|item| {{
                let t: Type = u8
                let types = [t, [u8; length]]
                item.id
            }})
            read.call_once()
        }}
        outer()
    }}
    require_reusable(grandparent)
    grandparent()
}}

fn {method}_{label}_two_calls(_ a: usize, _ b: usize) -> (DynString, DynString) {{
    let outer = || {{
        let first{annotation} = "a"
        let second{annotation} = "b"
        {binding} left = || first
        {binding} right = || second
        let x: u256 = left.{method}(|item| {{
            let types: Type = [u8; a]
            item.id
        }})
        let y: u256 = right.{method}(|item| {{
            let types: Type = [u8; b]
            item.id
        }})
        (left.call_once(), right.call_once())
    }}
    outer()
}}
"#
            ));
        }
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn delayed_non_copy_captures_prevent_reuse_and_copy_across_closures() {
    for annotation in [": DynString", ""] {
        for (binding, method) in [("let", "call"), ("var", "call_mut")] {
            let source = format!(
                r#"{CALLBACK_METHODS}
use core::functional::Fn

struct Parcel {{ id: u256 }}
fn require_fn<F: Fn() -> DynString>(_ f: F) {{}}
fn require_copy<F: Copy>(_ f: F) {{}}

fn exercise(_ parcel: own Parcel) -> (DynString, DynString) {{
    let grandparent = || {{
        let outer = || {{
            let text{annotation} = "hi"
            {binding} read = || text
            let n: u256 = read.{method}(|item| item.id + parcel.id)
            read.call_once()
        }}
        outer()
    }}
    (grandparent(), grandparent())
}}

fn bounds(_ parcel: own Parcel) -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| item.id + parcel.id)
        read.call_once()
    }}
    require_fn(outer)
    require_copy(outer)
    outer()
}}
"#
            );
            let diags = check_source(&source);
            assert_eq!(diags.matches("error[").count(), 3, "{source}\n{diags}");
            for detail in [
                "error[16-0002]: move conflict in `fn exercise`",
                "cannot use a value after it was moved",
                "(grandparent(), grandparent())",
                "require_fn(outer)",
                "require_copy(outer)",
                "doesn't implement `Fn() -> DynString`",
                "doesn't implement `Copy`",
                "moving a captured value here makes this closure callable only once",
            ] {
                assert!(diags.contains(detail), "{source}\n{diags}");
            }
            assert_eq!(
                diags.matches("trait bound is not satisfied").count(),
                2,
                "{source}\n{diags}"
            );
        }
    }
}

#[test]
fn delayed_callbacks_preserve_a_carried_capture_in_disposal_bounds() {
    for annotation in [": DynString", ""] {
        for (binding, method) in [("let", "call"), ("var", "call_mut")] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce

mod helpers {{
    use core::functional::FnOnce

    pub struct Item {{ pub id: u256 }}

    pub trait Inspect {{
        fn call<F: ?Droppable + FnOnce(Item) -> u256>(self, _ callback: own F) -> u256 uses F::E
        fn call_mut<F: ?Droppable + FnOnce(Item) -> u256>(mut self, _ callback: own F) -> u256 uses F::E
    }}

    impl<T> Inspect for T {{
        fn call<F: ?Droppable + FnOnce(Item) -> u256>(self, _ callback: own F) -> u256 uses F::E {{
            callback(Item {{ id: 0 }})
        }}
        fn call_mut<F: ?Droppable + FnOnce(Item) -> u256>(mut self, _ callback: own F) -> u256 uses F::E {{
            callback(Item {{ id: 0 }})
        }}
    }}
}}

carry struct Ticket {{ id: u256 }}
fn redeem(_ ticket: own Ticket) -> u256 {{
    let Ticket {{ id }} = ticket
    id
}}
fn require_drop<F: Droppable>(_ f: F) {{}}

fn exercise(_ ticket: own Ticket) -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| item.id + redeem(ticket))
        read.call_once()
    }}
    require_drop(outer)
    outer()
}}
"#
            );
            let diags = check_source(&source);
            assert_eq!(diags.matches("error[").count(), 1, "{source}\n{diags}");
            assert!(
                diags.contains("trait bound")
                    && diags.contains("doesn't implement `Droppable`")
                    && diags.contains("require_drop(outer)"),
                "{source}\n{diags}"
            );
        }
    }
}

#[test]
fn delayed_callbacks_keep_type_constructor_operands_in_their_own_scopes() {
    let mut source = format!(
        r#"{CALLBACK_METHODS}
struct Box<T> {{ value: T }}
struct Parcel {{ id: u256 }}
const LENGTH: usize = 2
"#
    );
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        source.push_str(&format!(
            r#"
fn {method}_shadowed(_ t: own Parcel, _ length: own Parcel) -> (DynString, Parcel, Parcel) {{
    let outer = || {{
        let text = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| {{
            let t: Type = u8
            let length: usize = 2
            let boxed: Type = Box<t>
            let repeated: Type = [u8; length]
            item.id
        }})
        read.call_once()
    }}
    (outer(), t, length)
}}

fn {method}_static_length() -> DynString {{
    let outer = || {{
        let text = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| {{
            let simple: Type = [u8; LENGTH]
            let compound: Type = [u8; LENGTH + 1]
            item.id
        }})
        read.call_once()
    }}
    outer()
}}
"#
        ));
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn delayed_callbacks_use_block_constants_for_repeat_lengths() {
    let mut source = format!("{CALLBACK_METHODS}\nstruct Parcel {{ id: u256 }}\n");
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
            source.push_str(&format!(
                r#"
fn {method}_{label}(_ LENGTH: own Parcel) -> (DynString, Parcel) {{
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| {{
            const LENGTH: usize = 2
            let value: [u8; 2] = [0; LENGTH]
            let type_value: Type = [u8; LENGTH]
            item.id
        }})
        read.call_once()
    }}
    (outer(), LENGTH)
}}
"#
            ));
        }
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

const REPEAT_LENGTHS: &str = r#"
            let result: [u8; 2] = [0; LENGTH]
            let result = [0; LENGTH]
            take_arr(result)
            let result: [Type; 2] = [u8; LENGTH]
            take_arr([0; LENGTH])
"#;

#[test]
fn delayed_callback_value_repeats_do_not_capture_local_names() {
    let mut source = format!(
        r#"{CALLBACK_METHODS}
struct Parcel {{ id: u256 }}
const LENGTH: usize = 2
fn take_arr(_ value: [u8; 2]) {{}}
"#
    );
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
            source.push_str(&format!(
                r#"
fn {method}_{label}(_ p: own Parcel) -> (DynString, Parcel) {{
    let pass = |LENGTH: own Parcel| {{
        let outer = || {{
            let text{annotation} = "hi"
            {binding} read = || text
            let n: u256 = read.{method}(|item| {{
                {REPEAT_LENGTHS}
                item.id
            }})
            read.call_once()
        }}
        (outer(), LENGTH)
    }}
    pass(p)
}}
"#
            ));
        }
    }
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn delayed_callbacks_keep_a_constant_pattern_distinct_from_a_binding() {
    let mut source = format!(
        r#"{CALLBACK_METHODS}
struct Parcel {{ id: u256 }}
const LENGTH: usize = 2
fn take_arr(_ value: [u8; 2]) {{}}
"#
    );
    for (binding, method) in [("let", "call"), ("var", "call_mut")] {
        for (label, annotation) in [("annotated", ": DynString"), ("inferred", "")] {
            source.push_str(&format!(
                r#"
fn {method}_{label}(_ p: own Parcel) -> (DynString, Parcel) {{
    let LENGTH: Parcel = p
    let outer = || {{
        let text{annotation} = "hi"
        {binding} read = || text
        let n: u256 = read.{method}(|item| {{
            {REPEAT_LENGTHS}
            item.id
        }})
        read.call_once()
    }}
    (outer(), LENGTH)
}}
"#
            ));
        }
    }
    let diags = check_source(&source);
    assert_eq!(diags.matches("error[").count(), 8, "{source}\n{diags}");
    assert_eq!(
        diags.matches("error[8-0000]: type mismatch").count(),
        8,
        "{source}\n{diags}"
    );
    for site in ["let LENGTH: Parcel = p", "(outer(), LENGTH)"] {
        assert_eq!(diags.matches(site).count(), 4, "{source}\n{diags}");
    }
    assert!(!diags.contains("move conflict"), "{source}\n{diags}");
}

#[test]
fn a_non_copy_element_cannot_be_moved_at_a_dynamic_index() {
    for (function, site) in [
        (
            r#"
pub fn exercise(_ items: own [Parcel; 2], _ i: usize) {
    let take = || {
        var values = items
        consume(values[i])
    }
    take()
}
"#,
            "consume(values[i])",
        ),
        (
            r#"
pub fn exercise(_ items: own [Parcel; 2], _ i: usize) -> Parcel {
    let take = || items[i]
    take()
}
"#,
            "let take = || items[i]",
        ),
        (
            r#"
pub fn exercise(_ items: own [Parcel; 2], _ i: usize) -> Parcel {
    items[i]
}
"#,
            "    items[i]",
        ),
    ] {
        let diags = check_source(&format!(
            r#"
struct Parcel {{ id: u256 }}

fn consume(_ item: own Parcel) {{}}

{function}
"#
        ));
        assert!(
            diags.contains("error[16-0002]")
                && diags.contains("cannot move out of an element at a dynamic index")
                && diags.contains(site),
            "{function}\n{diags}"
        );
    }
}

#[test]
fn an_uncalled_closure_cannot_discard_a_captured_ticket() {
    let diags = check_source(
        r#"
carry struct Ticket { id: u256 }

fn redeem(_ ticket: own Ticket) -> u256 {
    let Ticket { id } = ticket
    id
}

fn skip(_ ticket: own Ticket) {
    let uncalled = || redeem(ticket)
}
"#,
    );
    assert!(
        diags.contains("error[16-0020]")
            && diags.contains(
                "`uncalled` of type `|| -> u256` must be consumed before this exit or overwrite"
            )
            && diags.contains("let uncalled = || redeem(ticket)"),
        "{diags}"
    );
}

#[test]
fn an_explicit_closure_return_cannot_discard_a_sibling_ticket() {
    let diags = check_source(
        r#"
carry struct Ticket { id: u256 }
struct Pack { first: Ticket, second: Ticket }

fn redeem(_ ticket: own Ticket) -> u256 {
    let Ticket { id } = ticket
    id
}

fn claim(_ pack: own Pack) -> u256 {
    let take = || {
        return redeem(pack.first)
    }
    take()
}
"#,
    );
    assert!(
        diags.contains("error[16-0020]")
            && diags.contains("`pack`.second of type `Ticket`")
            && diags.contains("return redeem(pack.first)"),
        "{diags}"
    );
}

#[test]
fn intact_owner_dynamic_field_write_needs_an_initialized_parent() {
    let source = r#"
carry struct Ticket { id: u256 }
fn update(_ input: own [Ticket; 2], _ i: usize) -> [Ticket; 2] {
    var items = input
    let first = items[0]
    items[i].id = 1
    items[0] = first
    items
}
"#;
    let diags = check_source(source);
    assert!(
        diags.contains("cannot assign to part of a moved value"),
        "{diags}"
    );
    let diags = check_source(&source.replace("items[i]", "items[1]"));
    assert!(diags.is_empty(), "{diags}");
}

#[test]
fn a_generated_transfer_preserves_the_closure_and_reply_obligations() {
    let source = |body| {
        format!(
            r#"
carry struct PendingReply {{ slot: u256 }}
mod forwarding = quote {{
    pub fn relay<T: ?Droppable>(_ value: own T) -> T {{ value }}
}}
fn handle(_ reply: own PendingReply) {{
    let send = || forwarding::relay(reply)
    {body}
}}
"#
        )
    };
    let transfer = "let PendingReply { slot: _ } = send()";
    let report = check_source(&source(transfer));
    assert!(report.is_empty(), "{report}");
    let loss = check_source(&source("let _ = send()"));
    assert!(
        loss.contains("must be consumed") && loss.contains("PendingReply"),
        "{loss}"
    );
    let reuse = check_source(&source(&format!("{transfer}\n    {transfer}")));
    assert!(reuse.contains("moved") && reuse.contains("send"), "{reuse}");
}

#[test]
fn deferred_dispatch_keeps_the_generic_argument_scope() {
    for method in ["call", "call_mut"] {
        for (param, arg) in [("", ""), (", _ n: u256", "input")] {
            for annotation in [": DynString", ""] {
                let source = format!(
                    r#"
use core::abi::DynString
use core::functional::FnOnce
trait Number {{ fn number() -> u256 }}
impl Number for u16 {{ fn number() -> u256 {{ 16 }} }}
trait Inspect {{
    fn {method}<U: Number>(self{param}) -> u256
}}
impl<T> Inspect for T {{
    fn {method}<U: Number>(self{param}) -> u256 {{ U::number() }}
}}
fn exercise(_ input: u256) -> (u256, DynString) {{
    let text{annotation} = "hi"
    let read = || text
    let n: u256 = {{
        type Pick = u16
        read.{method}<Pick>({arg})
    }}
    (n, read.call_once())
}}
"#
                );
                let report = check_source(&source);
                assert!(report.is_empty(), "{source}\n{report}");
            }
        }
    }
}

#[test]
fn deferred_dispatch_keeps_the_block_import() {
    for annotation in [": DynString", ""] {
        let other = CALL_METHOD_EXTENSIONS.replace("helpers", "other");
        let source = format!(
            r#"
use core::abi::DynString
use core::functional::FnOnce
{CALL_METHOD_EXTENSIONS}
{other}
fn exercise(_ input: u256) -> DynString {{
    let text{annotation} = "hi"
    var read = || text
    {{
        use helpers::Inspect
        let a: u256 = read.call(input)
        let b: u256 = read.call_mut(input)
    }}
    read.call_once()
}}
"#
        );
        let report = check_source(&source);
        assert!(report.is_empty(), "{source}\n{report}");
    }
}

#[test]
fn deferred_dispatch_contributes_to_the_enclosing_effects() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce
struct Counter {{ count: u256 }}
trait Inspect {{
    fn {method}(self, _ n: u256) -> u256 uses (Counter)
}}
impl<T> Inspect for T {{
    fn {method}(self, _ n: u256) -> u256 uses (Counter) {{ n }}
}}
fn exercise() -> DynString {{
    let outer = || {{
        let text{annotation} = "hi"
        let read = || text
        let n: u256 = read.{method}(7)
        read.call_once()
    }}
    var counter = Counter {{ count: 0 }}
    with (Counter = mut counter) {{
        outer()
    }}
}}
"#
            );
            let report = check_source(&source);
            assert!(report.is_empty(), "{source}\n{report}");
            let missing = source.replace("with (Counter = mut counter)", "");
            let report = check_source(&missing);
            assert!(
                report.contains("missing effect")
                    && report.contains("Counter")
                    && report.contains("outer()")
                    && !report.contains("8-0151"),
                "{missing}\n{report}"
            );
        }
    }
}

#[test]
fn deferred_dispatch_forwards_effects_through_callable_rows() {
    for annotation in [": DynString", ""] {
        let source = format!(
            r#"
use core::abi::DynString
use core::functional::FnOnce
struct Counter {{ count: u256 }}
fn touch() uses (counter: mut Counter) {{ counter.count += 1 }}
fn invoke<F: FnOnce() -> DynString>(_ f: own F) -> DynString uses F::E {{ f() }}

trait Inspect {{
    fn call(self) uses (Counter)
}}
impl<T> Inspect for T {{
    fn call(self) uses (Counter) {{}}
}}

fn direct() -> DynString uses (counter: mut Counter) {{
    let outer = || {{
        let text{annotation} = "hi"
        let read = || {{
            touch()
            text
        }}
        read()
    }}
    outer()
}}

struct Wrapped<F> {{ f: F }}
trait Run {{
    uses E
    fn run(own self) -> DynString uses E
}}
impl<F: FnOnce() -> DynString> Run for Wrapped<F> {{
    uses E = F::E
    fn run(own self) -> DynString uses E {{ invoke(self.f) }}
}}

fn through_bound() -> DynString uses (counter: mut Counter) {{
    let outer = || {{
        let text{annotation} = "hi"
        let read = || text
        read.call()
        read.call_once()
    }}
    let relay = || invoke(outer)
    let wrapped = Wrapped {{ f: relay }}
    let caller = || wrapped.run()
    caller()
}}
"#
        );
        let report = check_source(&source);
        assert!(report.is_empty(), "{source}\n{report}");
    }
}

#[test]
fn late_overload_waits_for_a_callback_without_reopening_the_caller() {
    for effect in ["", "touch()"] {
        let source = format!(
            r#"
use core::functional::FnOnce
struct Counter {{ count: u256 }}
fn touch() uses (counter: mut Counter) {{ counter.count += 1 }}

struct W<T> {{ v: T }}
trait Apply {{
    fn apply<F: FnOnce() -> u256>(self, _ f: own F) -> u256 uses F::E
}}
impl Apply for W<u256> {{
    fn apply<F: FnOnce() -> u256>(self, _ f: own F) -> u256 uses F::E {{ f() }}
}}
impl Apply for W<u8> {{
    fn apply<F: FnOnce() -> u256>(self, _ f: own F) -> u256 uses F::E {{ f() }}
}}

fn exercise() -> u256 {{
    let f = || {{
        {effect}
        let text = "hi"
        let read = || text
        let saved = read()
        let result: u256 = 7
        result
    }}
    let x = 5
    let g = || W {{ v: x }}.apply(f)
    let y: u256 = x
    g()
}}
"#
        );
        let report = check_source(&source);
        if effect.is_empty() {
            assert!(report.is_empty(), "{source}\n{report}");
        } else {
            assert!(
                report.contains("8-0151")
                    && report.contains("Counter")
                    && report.contains(".apply(f)"),
                "{source}\n{report}"
            );
        }
    }
}

#[test]
fn contextual_type_arguments_keep_their_local_binding() {
    for annotation in [": DynString", ""] {
        for outer in ["", "let local: u256 = 1"] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce
trait Inspect {{
    fn call(self, _ value: Type) -> u256
    fn call_mut(mut self, _ value: Type) -> u256
}}
impl<T> Inspect for T {{
    fn call(self, _ value: Type) -> u256 {{ 7 }}
    fn call_mut(mut self, _ value: Type) -> u256 {{ 7 }}
}}
fn exercise() -> (u256, u256, DynString) {{
    let text{annotation} = "hi"
    var read = || text
    {outer}
    let pair: (u256, u256) = {{
        let local: Type = u16
        (read.call(local), read.call_mut(local))
    }}
    (pair.0, pair.1, read.call_once())
}}
"#
            );
            let report = check_source(&source);
            assert!(report.is_empty(), "{source}\n{report}");
        }
    }
}

#[test]
fn contextual_type_arguments_keep_the_parameter_hint() {
    for annotation in [": DynString", ""] {
        let source = format!(
            r#"
use core::abi::DynString
use core::functional::FnOnce
struct Box<T> {{ item: T }}
trait Inspect {{
    fn call(self, _ value: Type) -> u256
    fn call_mut(mut self, _ value: Type) -> u256
}}
impl<T> Inspect for T {{
    fn call(self, _ value: Type) -> u256 {{ 7 }}
    fn call_mut(mut self, _ value: Type) -> u256 {{ 7 }}
}}
fn exercise() -> DynString {{
    let text{annotation} = "hi"
    var read = || text
    {{
        let length: usize = 2
        let t: Type = u16
        let a: u256 = read.call([u8; length])
        let b: u256 = read.call_mut(Box<t>)
    }}
    read.call_once()
}}
"#
        );
        let report = check_source(&source);
        assert!(report.is_empty(), "{source}\n{report}");
    }
}

#[test]
fn contextual_type_arguments_keep_bindings_through_ordinary_overload_resolution() {
    let report = check_source(
        r#"
struct W<T> { v: T }
trait Inspect {
    fn inspect(self, _ t: Type) -> u256
}
impl Inspect for W<u8> {
    fn inspect(self, _ t: Type) -> u256 { 8 }
}
impl Inspect for W<u256> {
    fn inspect(self, _ t: Type) -> u256 { 256 }
}
fn exercise() -> u256 {
    let x = 5
    let local: u256 = 0
    let n = {
        let local: Type = u16
        W { v: x }.inspect(local)
    }
    let y: u256 = x
    n
}
"#,
    );
    assert!(report.is_empty(), "{report}");
}

fn check_argument_control(method: &str, annotation: &str, body: &str) -> Report {
    check_result(&format!(
        r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}
fn exercise(_ stop: bool) {{
    let outer = || -> DynString {{
        let text{annotation} = "hi"
        var read = || text
        {body}
        read.call_once()
    }}
    let _ = outer()
}}
"#,
        body = body.replace("METHOD", method)
    ))
}

#[test]
fn delayed_blocks_return_from_their_own_closure() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            let block = r#"
        let n: u256 = read.METHOD({
            if stop {
                let early: DynString = "bye"
                return early
            }
            7
        })
"#;
            let report = check_argument_control(method, annotation, block);
            assert!(report.text.is_empty(), "{method}{annotation}\n{report}");
            let report = check_argument_control(
                method,
                annotation,
                &block.replace("return early", "return"),
            );
            assert!(
                report.text.matches("error[").count() == 1
                    && report.text.contains("error[8-0013]")
                    && report
                        .text
                        .contains("expected `DynString`, but `()` is returned")
                    && !report.text.contains("try adding")
                    && !report.text.contains("this function expects"),
                "{method}{annotation}\n{report}"
            );
            assert_primary(&report, "8-0013", "return", "return");
        }
    }
}

#[test]
fn delayed_blocks_keep_the_lexical_loop_and_its_only_break() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            let block = r#"
        loop {
            let n: u256 = read.METHOD({
                loop { break }
                if stop { break }
                if !stop { continue }
                7
            })
        }
"#;
            let report = check_argument_control(method, annotation, block);
            assert!(report.text.is_empty(), "{method}{annotation}\n{report}");
            let tail = format!("let invalid: u256 = {{ {block} }}");
            let report = check_argument_control(method, annotation, &tail);
            assert!(
                report.text.matches("error[").count() == 1
                    && report.text.contains("error[8-0000]: type mismatch"),
                "{method}{annotation}\n{report}"
            );
            let bad = r#"
        let n: u256 = read.METHOD({
            if stop { break }
            if !stop { continue }
            7
        })
        loop {
            let m: u256 = read.METHOD({
                let callback = || { break }
                7
            })
            break
        }
"#;
            let report = check_argument_control(method, annotation, bad);
            assert!(
                report.text.matches("error[").count() == 3
                    && report.text.matches("error[8-0019]").count() == 3,
                "{method}{annotation}\n{report}"
            );
            assert_primary(&report, "8-0019", "if stop { break }", "break");
            assert_primary(&report, "8-0019", "if !stop { continue }", "continue");
            assert_primary(&report, "8-0019", "let callback = || { break }", "break");
        }
    }
}

#[test]
fn delayed_blocks_try_the_closure_result() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}
fn exercise(_ input: Option<u256>) {{
    let outer = || -> Option<DynString> {{
        let text{annotation} = "hi"
        var read = || text
        let n: u256 = read.{method}({{
            let value = input?
            value
        }})
        Option::Some(read.call_once())
    }}
    let _ = outer()
}}
"#
            );
            let report = check_result(&source);
            assert!(report.text.is_empty(), "{source}\n{report}");
        }
    }
}

#[test]
fn delayed_blocks_cannot_propagate_an_error_to_the_parent_function() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}
fn exercise(_ input: Result<bool, u256>) -> Result<bool, u256> {{
    let outer = || -> Result<u8, DynString> {{
        let text{annotation} = "hi"
        var read = || text
        let n: u256 = read.{method}({{
            let value = input?
            value
        }})
        Result::Ok(read.call_once())
    }}
    let _ = outer()
    Result::Ok(0)
}}
"#
            );
            let report = check_result(&source);
            assert!(
                report.text.matches("error[").count() == 1
                    && report.text.contains("error[8-0104]")
                    && report.text.contains("`Result<u8, DynString>` cannot carry"),
                "{source}\n{report}"
            );
            assert_primary(&report, "8-0104", "let value = input?", "input?");
        }
    }
}

#[test]
fn delayed_blocks_in_a_projection_return_owned_values_from_nested_closures() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}
fn project(_ input: mut u256, _ stop: bool) -> ref u256 {{
    let outer = || -> DynString {{
        let text{annotation} = "hi"
        var read = || text
        let n: u256 = read.{method}({{
            if stop {{
                let early: DynString = "bye"
                return early
            }}
            7
        }})
        read.call_once()
    }}
    let _ = outer()
    input
}}
"#
            );
            let report = check_result(&source);
            assert!(report.text.is_empty(), "{source}\n{report}");
            let report = check_result(&source.replace("return early", "yield early"));
            assert_eq!(
                report.text.matches("error[").count(),
                1,
                "{source}\n{report}"
            );
            assert_primary(&report, "8-0100", "yield early", "yield");
        }
    }
}

fn check_delayed_validation(argument: &str, annotation: &str) -> Report {
    let mut source = format!(
        r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}
"#
    );
    for method in ["call", "call_mut"] {
        let body = format!(
            r#"
        let text{annotation} = "hi"
        var read = || text
        let input: u256 = 7
        let n: u256 = read.{method}({argument})
        (n, read.call_once())
"#
        );
        source.push_str(&format!(
            r#"
fn direct_{method}() -> (u256, DynString) {{
    {body}
}}
fn nested_{method}() -> (u256, DynString) {{
    let outer = || -> (u256, DynString) {{
        {body}
    }}
    outer()
}}
"#
        ));
    }
    check_result(&source)
}

#[test]
fn deferred_validation_accepts_consumed_accesses() {
    for annotation in [": DynString", ""] {
        let report = check_delayed_validation("ref input", annotation);
        assert!(report.text.is_empty(), "{annotation}\n{report}");
    }
}

#[test]
fn deferred_validation_reports_marked_owned_components() {
    for annotation in [": DynString", ""] {
        let report = check_delayed_validation(
            "{\n            let (ref a, mut b) = (5, 6)\n            a + b\n        }",
            annotation,
        );
        let line = "let (ref a, mut b) = (5, 6)";
        let refs = primary_lines(&report, "8-0120", line, "ref a");
        assert_eq!(refs.len(), 4, "{annotation}\n{report}");
        assert_eq!(
            refs,
            primary_lines(&report, "8-0120", line, "mut b"),
            "{annotation}\n{report}"
        );
        assert_eq!(
            report.text.matches("error[").count(),
            8,
            "{annotation}\n{report}"
        );
    }
}

#[test]
fn deferred_validation_reports_misplaced_initializer_markers() {
    for annotation in [": DynString", ""] {
        let report = check_delayed_validation(
            "{\n            var pair = (input, input)\n            let (a, b) = mut pair\n            a + b\n        }",
            annotation,
        );
        assert_eq!(
            primary_lines(&report, "8-0124", "let (a, b) = mut pair", "mut").len(),
            4,
            "{annotation}\n{report}"
        );
        assert_eq!(
            report.text.matches("error[").count(),
            4,
            "{annotation}\n{report}"
        );
    }
}

fn check_result_projection(
    method: &str,
    annotation: &str,
    nested: bool,
    output: &str,
    result: &str,
    binding: &str,
) -> Report {
    let receiver = if method == "call" { "self" } else { "mut self" };
    let body = format!(
        r#"
    let text{annotation} = "hi"
    var read = || text
    var input: u256 = 7
    {binding}
    (total, read.call_once())
"#
    );
    let body = if nested {
        format!(
            r#"
    let outer = || -> (u256, DynString) {{
        {body}
    }}
    outer()
"#
        )
    } else {
        body
    };
    check_result(&format!(
        r#"
use core::abi::DynString
use core::functional::FnOnce

trait Inspect {{
    fn {method}({receiver}, _ n: mut u256) -> {output}
}}

impl<T> Inspect for T {{
    fn {method}({receiver}, _ n: mut u256) -> {output} {{ {result} }}
}}

fn exercise() -> (u256, DynString) {{
    {body}
}}
"#
    ))
}

#[test]
fn result_projection_preserves_mixed_tuple_accesses() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            for nested in [false, true] {
                let call = format!("read.{method}(mut input)");
                for binding in [
                    format!("let (a, ref b) = {call}\n    let total = a + b"),
                    format!("let total = match {call} {{\n        (a, ref b) => a + b\n    }}"),
                ] {
                    let report = check_result_projection(
                        method,
                        annotation,
                        nested,
                        "(u256, ref u256)",
                        "(n, ref n)",
                        &binding,
                    );
                    assert!(
                        report.text.is_empty(),
                        "{method} {annotation:?} nested={nested}\n{binding}\n{report}"
                    );
                }
            }
        }
    }
}

#[test]
fn result_projection_requires_an_explicit_mutable_binding() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            for nested in [false, true] {
                let line = format!("let value = read.{method}(mut input)");
                let report = check_result_projection(
                    method,
                    annotation,
                    nested,
                    "mut u256",
                    "n",
                    &format!("{line}\n    value += 1\n    let total = value"),
                );
                assert_primary(&report, "8-0129", &line, "value");

                let report = check_result_projection(
                    method,
                    annotation,
                    nested,
                    "mut u256",
                    "n",
                    &format!(
                        "let value = mut read.{method}(mut input)\n    value += 1\n    let total = value"
                    ),
                );
                assert!(
                    report.text.is_empty(),
                    "{method} {annotation:?} nested={nested}\n{report}"
                );
            }
        }
    }
}

#[test]
fn exit_contract_inferred_closure_results_carry_try_failures() {
    for (input_ty, result_ty, constructor, mismatched) in [
        ("Option<u256>", "Option<DynString>", "Option::Some", false),
        (
            "Result<u8, u256>",
            "Result<u8, DynString>",
            "Result::Ok",
            false,
        ),
        (
            "Result<bool, u256>",
            "Result<u8, DynString>",
            "Result::Ok",
            true,
        ),
    ] {
        for method in ["call", "call_mut"] {
            for annotation in [": DynString", ""] {
                let source = format!(
                    r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}

fn exercise(_ input: {input_ty}) {{
    let outer = || {{
        let text{annotation} = "hi"
        var read = || text
        let n: u256 = read.{method}({{
            let value = input?
            value
        }})
        let result: {result_ty} = {constructor}(read.call_once())
        result
    }}
    let _ = outer()
}}
"#
                );
                let report = check_result(&source);
                if mismatched {
                    assert_eq!(
                        report.text.matches("error[").count(),
                        1,
                        "{source}\n{report}"
                    );
                    assert_primary(&report, "8-0104", "let value = input?", "input?");
                    assert!(
                        report.text.contains("`Result<u8, DynString>` cannot carry"),
                        "{source}\n{report}"
                    );
                } else {
                    assert!(report.text.is_empty(), "{source}\n{report}");
                }
            }
        }
    }
}

#[test]
fn exit_contract_standalone_non_sum_try_blocks_lowering() {
    let check = |source: &str| {
        let report = check_admission(source, Some(("exercise", "input?")));
        assert_eq!(
            report.text.matches("error[").count(),
            1,
            "{source}\n{report}"
        );
        assert_primary(&report, "8-0103", "input?", "input");
    };
    check(
        r#"
fn exercise(_ input: u256) -> Option<u256> {
    input?
    Option::Some(input)
}
"#,
    );
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            check(&format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}

fn exercise(_ input: u256) -> Option<DynString> {{
    let text{annotation} = "hi"
    var read = || text
    let n: u256 = read.{method}({{
        input?
        7
    }})
    Option::Some(read.call_once())
}}
"#
            ));
        }
    }
}

#[test]
fn exit_contract_copy_warning_preserves_return_validation() {
    let cell = r#"
struct Cell { word: u256 }
impl Cell {
    fn get_mut(mut self) -> mut u256 { mut self.word }
}
"#;
    let check = |source: &str, valid: bool| {
        let report = if valid {
            check_admission(source, None)
        } else {
            let returned = &source[source.find("return {").unwrap()..source.rfind("\n}").unwrap()];
            check_admission(source, Some(("exercise", returned.trim())))
        };
        assert_eq!(
            report.text.matches("error[").count(),
            usize::from(!valid),
            "{source}\n{report}"
        );
        assert_eq!(
            report.text.matches("warning[").count(),
            1,
            "{source}\n{report}"
        );
        assert_primary(&report, "8-0121", "var copied = cell.get_mut()", "copied");
        if !valid {
            assert_primary(&report, "8-0013", "return {", "return");
        }
    };
    for (valid, value) in [(true, "copied"), (false, "false")] {
        check(
            &format!(
                r#"
{cell}
fn exercise(_ cell: mut Cell) -> u256 {{
    return {{
        var copied = cell.get_mut()
        {value}
    }}
}}
"#
            ),
            valid,
        );
    }
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            for (valid, value) in [(true, "n"), (false, "false")] {
                check(
                    &format!(
                        r#"
use core::abi::DynString
use core::functional::FnOnce
use helpers::Inspect
{CALL_METHOD_EXTENSIONS}
{cell}

fn exercise(_ cell: mut Cell) -> (u256, DynString) {{
    let text{annotation} = "hi"
    var read = || text
    return {{
        let n: u256 = read.{method}({{
            var copied = cell.get_mut()
            copied
        }})
        ({value}, read.call_once())
    }}
}}
"#
                    ),
                    valid,
                );
            }
        }
    }
}

#[test]
fn result_projection_can_compete_with_an_owned_result_of_the_same_arity() {
    for method in ["call", "call_mut"] {
        for annotation in [": DynString", ""] {
            let source = format!(
                r#"
use core::abi::DynString
use core::functional::FnOnce

mod helpers {{
    pub trait Inspect {{
        fn {method}(self, _ n: u256) -> (u256, ref u256)
    }}

    impl<T> Inspect for T {{
        fn {method}(self, _ n: u256) -> (u256, ref u256) {{ (n, ref n) }}
    }}
}}

fn exercise(_ input: u256) -> (u256, DynString) {{
    let text{annotation} = "hi"
    var read = |x: u256| text
    let (a, ref b) = read.{method}(input)
    (a + b, read.call_once(input))
}}
"#
            );
            let report = check_source(&source);
            assert!(report.is_empty(), "{source}\n{report}");
        }
    }
}

#[test]
fn carrier_contract_try_reads_a_projected_sum() {
    let source = r#"
fn inspect(_ input: Option<u256>) -> ref Option<u256> {
    ref input
}

fn exercise(_ input: Option<u256>) -> Option<u256> {
    let value = inspect(input)?
    Option::Some(value)
}
"#;
    let report = check_admission(source, None);
    assert!(report.text.is_empty(), "{source}\n{report}");
}

#[test]
fn carrier_contract_try_grants_the_projected_payload() {
    let source = r#"
fn inspect(_ input: ref u256) -> Option<ref u256> {
    Option::Some(ref input)
}

fn exercise(_ input: ref u256) -> Option<ref u256> {
    let value = ref inspect(ref input)?
    Option::Some(ref value)
}
"#;
    let report = check_admission(source, None);
    assert!(report.text.is_empty(), "{source}\n{report}");
}

#[test]
fn carrier_contract_try_rejects_a_whole_access_result() {
    let source = r#"
fn exercise(_ input: Option<u256>) -> ref Option<u256> {
    let value = input?
    Option::Some(value)
}
"#;
    let report = check_admission(source, Some(("exercise", "input?")));
    assert_primary(&report, "8-0104", "let value = input?", "input?");
}

#[test]
fn carrier_contract_result_try_checks_error_payloads_directionally() {
    for (input_error, result_error, valid) in [
        ("!", "u8", true),
        ("u8", "!", false),
        ("Option<u8>", "Option<!>", false),
    ] {
        let source = format!(
            r#"
fn exercise(_ input: own Result<{input_error}, u256>) -> Result<{result_error}, u256> {{
    let value = input?
    Result::Ok(value)
}}
"#
        );
        let report = check_admission(&source, (!valid).then_some(("exercise", "input?")));
        if valid {
            assert!(report.text.is_empty(), "{source}\n{report}");
        } else {
            assert_primary(&report, "8-0104", "let value = input?", "input?");
        }
    }
}

#[test]
fn carrier_contract_inferred_closure_try_rejects_an_inhabited_error_into_never() {
    let source = r#"
fn exercise(_ input: own Result<u8, u256>) {
    let callback = || {
        let value = input?
        let result: Result<!, u256> = Result::Ok(value)
        result
    }
    let _ = callback()
}
"#;
    let report = check_admission(source, Some(("exercise", "input?")));
    assert_primary(&report, "8-0104", "let value = input?", "input?");
}

#[test]
fn carrier_contract_projection_exits_require_valid_grants() {
    for (result, exit, line) in [
        ("mut u256", "PLACE", "cell.word"),
        ("mut u256", "return PLACE", "return cell.word"),
        ("mut u256", "yield PLACE", "yield cell.word"),
        (
            "(u256, mut u256)",
            "if choose {\n        (1, PLACE)\n    } else {\n        (2, mut cell.other)\n    }",
            "(1, cell.word)",
        ),
        (
            "Option<mut u256>",
            "yield Option::Some(PLACE)",
            "yield Option::Some(cell.word)",
        ),
    ] {
        for (place, rejected) in [("cell.word", Some("cell.word")), ("mut cell.word", None)] {
            let exit = exit.replace("PLACE", place);
            let condition = if exit.starts_with("if") {
                ", _ choose: bool"
            } else {
                ""
            };
            let source = format!(
                r#"
struct Cell {{ word: u256, other: u256 }}

fn exercise(_ cell: mut Cell{condition}) -> {result} {{
    {exit}
}}
"#
            );
            let report = check_admission(&source, rejected.map(|expr| ("exercise", expr)));
            if let Some(expr) = rejected {
                assert_primary(&report, "8-0099", line, expr);
            } else {
                assert!(report.text.is_empty(), "{source}\n{report}");
            }
        }
    }
}

fn projected_effect_source(outer_mode: &str, method_mode: &str, early_read: &str) -> String {
    format!(
        r#"
struct Log {{ n: u256 }}
struct W<T> {{ v: T }}

trait Note {{
    fn note(self) -> ref u256 uses (log: {method_mode}Log)
}}

impl Note for W<u256> {{
    fn note(self) -> ref u256 uses (log: {method_mode}Log) {{ ref log.n }}
}}

impl Note for W<u8> {{
    fn note(self) -> ref u256 uses (log: {method_mode}Log) {{ ref log.n }}
}}

fn read_log() -> u256 uses (log: Log) {{ log.n }}

fn exercise() uses (log: {outer_mode}Log) {{
    let x = 5
    let g = || {{
        {early_read}
        let r = ref W {{ v: x }}.note()
    }}
    let y: u256 = x
    g()
}}
"#
    )
}

#[test]
fn projected_effect_cannot_extend_a_finished_closure_row() {
    let source = projected_effect_source("", "", "");
    let report = check_result(&source);
    assert_primary(
        &report,
        "8-0151",
        "let r = ref W { v: x }.note()",
        "W { v: x }.note()",
    );
    assert!(report.text.contains("`note` needs `Log`"), "{report}");
}

#[test]
fn projected_effect_cannot_upgrade_a_finished_closure_row() {
    let source = projected_effect_source("mut ", "mut ", "let before = read_log()");
    let report = check_result(&source);
    assert_primary(
        &report,
        "8-0151",
        "let r = ref W { v: x }.note()",
        "W { v: x }.note()",
    );
    assert!(report.text.contains("`note` needs `mut Log`"), "{report}");
}

#[test]
fn projected_effect_can_read_an_existing_closure_effect() {
    let source = projected_effect_source("", "", "let before = read_log()");
    let diags = check_source(&source);
    assert!(diags.is_empty(), "{source}\n{diags}");
}

#[test]
fn pending_effects_do_not_depend_on_an_unrelated_call() {
    let source = r#"
struct Log { n: u256 }
struct W<T> { v: T }
trait Act {
    uses E
    fn read(self) -> u256 uses E
}
impl Act for W<u8> {
    uses E = (log: Log)
    fn read(self) -> u256 uses E { log.n }
}
impl Act for W<u256> {
    uses E = ()
    fn read(self) -> u256 uses E { 0 }
}
fn invoke<T: Act>(_ w: T) -> u256 uses T::E { w.read() }
fn run() -> u256 uses (log: Log) {
    let f = || {
        let n = 5
        let w = W { v: n }
        let v = invoke(w)
        OTHER
        let choose: u8 = n
        v
    }
    f()
}
"#;
    for other in [
        "",
        "let text = \"hi\"\n        let get = || text\n        let got: String<2> = get()",
        "let text: String<2> = \"hi\"\n        let get = || text\n        let got: String<2> = get()",
    ] {
        let source = source.replace("OTHER", other);
        for source in [source.replace("let n =", "let n: u8 ="), source] {
            let valid = check_admission(&source, None);
            assert!(valid.text.is_empty(), "{source}\n{valid}");
            let absent = source.replace("fn run() -> u256 uses (log: Log)", "fn run() -> u256");
            let report = check_result(&absent);
            assert_primary(&report, "8-0036", "f()", "f()");
            assert!(!report.text.contains("error[16-0004]"), "{report}");
            let pure = absent
                .replace("let choose: u8", "let choose: u256")
                .replace("let n: u8", "let n: u256");
            let valid = check_admission(&pure, None);
            assert!(valid.text.is_empty(), "{pure}\n{valid}");
        }
    }
}

#[test]
fn unresolved_calls_are_rejected_before_lowering() {
    let source = r#"
struct W<T> { v: T }
trait Act { fn read(self) -> u256 }
impl Act for W<u8> { fn read(self) -> u256 { 0 } }
impl Act for W<u256> { fn read(self) -> u256 { 1 } }
fn run() -> u256 {
    let f = || W { v: 5 }.read()
    f()
}
"#;
    let report = check_admission(source, Some(("run", "W { v: 5 }.read()")));
    assert!(report.text.contains("error[8-0026]"), "{report}");
    assert!(!report.text.contains("error[16-0004]"), "{report}");
    for ty in ["u8", "u256"] {
        let source = source
            .replace("    let f", &format!("    let n: {ty} = 5\n    let f"))
            .replace("v: 5", "v: n");
        let report = check_admission(&source, None);
        assert!(report.text.is_empty(), "{source}\n{report}");
    }
}

#[test]
fn result_projection_chain_preserves_grants_and_receiver_exclusivity() {
    for annotation in [": DynString", ""] {
        for method in ["call", "call_mut"] {
            let mut chain = String::new();
            for index in 1..=6 {
                let base = if index == 1 {
                    "input".to_owned()
                } else {
                    format!("p{}", index - 1)
                };
                chain.push_str(&format!(
                    "let p{index} = mut read.{method}(mut {base})\n    "
                ));
            }
            chain.push_str("p6 += 1\n    let total = p6");
            let report = check_result_projection(method, annotation, true, "mut u256", "n", &chain);
            if method == "call" {
                assert!(report.text.is_empty(), "{chain}\n{report}");
            } else {
                // The first grant still holds the method's mutable receiver.
                assert_primary(
                    &report,
                    "16-0001",
                    "let p2 = mut read.call_mut(mut p1)",
                    "read",
                );
                assert_eq!(report.text.matches("error[").count(), 1, "{report}");
            }
        }
    }
}

#[test]
fn capture_use_distinguishes_projected_reads_from_whole_moves() {
    let cast = r#"
struct W { x: u256 }
fn twice(_ w: own W) -> u256 {
    let f = || w as u256
    f() + f()
}
"#;
    let provider = r#"
struct Store { n: u256 }
fn read() -> u256 uses (s: Store) { s.n }
fn twice(_ store: own Store) -> u256 {
    let f = || with (Store = store) { read() }
    f() + f()
}
"#;
    let iterate = r#"
struct Item { n: u256 }
fn twice(_ xs: own [Item; 2]) -> u256 {
    let f = || {
        var total: u256 = 0
        for ref x in xs { total += x.n }
        total
    }
    f() + f()
}
"#;
    for source in [
        cast.to_owned(),
        cast.replace("w as u256", "w.x"),
        provider.to_owned(),
        provider.replace(
            "|| with (Store = store) { read() }",
            "|| {\n        let x = ref store\n        with (Store = x) { read() }\n    }",
        ),
        iterate.to_owned(),
        iterate.replace(
            "for ref x in xs",
            "let held = ref xs\n        for ref x in held",
        ),
    ] {
        let report = check_admission(&source, None);
        assert!(report.text.is_empty(), "{source}\n{report}");
    }
    for source in [
        cast.replace("w as u256", "w as W")
            .replace("f() + f()", "f().x + f().x"),
        provider.replace("= store)", "= { store })"),
        iterate.replace("in xs", "in { xs }"),
    ] {
        let report = check_source(&source);
        assert!(
            report.contains("error[16-0002]") && !report.contains("error[16-0004]"),
            "{source}\n{report}"
        );
    }
}

#[test]
fn deferred_signature_rejects_a_selected_method_with_an_incompatible_result() {
    let source = r#"
struct W<T> { v: T }
trait Read {
    type Out
    fn read(self) -> Self::Out
}
impl Read for W<u8> {
    type Out = u8
    fn read(self) -> u8 { self.v }
}
impl Read for W<u256> {
    type Out = u256
    fn read(self) -> u256 { self.v }
}
fn exercise() {
    let x = 5
    let bad: bool = W { v: x }.read()
    let chosen: u8 = x
}
"#;
    let report = check_admission(source, Some(("exercise", "W { v: x }.read()")));
    assert_primary(
        &report,
        "8-0000",
        "let bad: bool = W { v: x }.read()",
        "W { v: x }.read()",
    );
    assert_eq!(report.text.matches("error[").count(), 1, "{report}");
    let report = check_admission(&source.replace("bad: bool", "bad: u8"), None);
    assert!(report.text.is_empty(), "{report}");
}

#[test]
fn deferred_signature_checks_operand_effects_at_selection() {
    for (params, call) in [
        ("mut self", "unsafe { w_at(0, x) }.mark()"),
        (
            "self, _ arg: mut SolArray<u256>",
            "W { v: x }.mark(unsafe { SolArray<u256>::at(0) })",
        ),
        (
            "self, _ (part, mut arg): (ref u256, mut SolArray<u256>)",
            "W { v: x }.mark((ref word, unsafe { SolArray<u256>::at(0) }))",
        ),
    ] {
        let declaration = params.replace("(part, mut arg)", "parts");
        for (result, bind, body) in [(" -> ref u256", "let r = ref ", "7"), ("", "", "")] {
            let line = format!("{bind}{call}");
            let source = format!(
                r#"
use std::evm::{{RawStorage, SolArray, StorPtr}}
struct W<T> {{ v: T }}
trait Mark {{ fn mark({declaration}){result} }}
impl Mark for W<u256> {{ fn mark({params}){result} {{ {body} }} }}
impl Mark for W<u8> {{ fn mark({params}){result} {{ {body} }} }}
#[raw_place]
unsafe fn w_at<T>(_ slot: u256, _ x: T) -> mut? W<T> uses (storage: mut? RawStorage) {{
    unsafe {{ mut? *(slot as StorPtr<W<T>>) }}
}}
fn exercise() uses (storage: mut RawStorage) {{
    let x = 5
    let g = || {{
        let word: u256 = 1
        {line}
    }}
    let y: u256 = x
    g()
}}
"#
            );
            let report = check_result(&source);
            assert_primary(
                &report,
                "8-0151",
                &line,
                if params == "mut self" {
                    "w_at("
                } else {
                    "SolArray"
                },
            );
            assert_eq!(
                report.text.matches("error[").count(),
                1,
                "{source}\n{report}"
            );
            let early = source.replace(
                "    }\n    let y: u256 = x",
                "        let y: u256 = x\n    }",
            );
            let report = check_admission(&early, None);
            assert!(report.text.is_empty(), "{early}\n{report}");
        }
    }
}

#[test]
fn projected_failure_transfer_preserves_the_source_error() {
    for exit in [
        "yield self.checked(ok)\n        self.v += 1",
        "return self.checked(ok)",
        "self.checked(ok)",
        "yield if ok { self.checked(ok) } else { Result::Ok(mut self.v) }",
    ] {
        for (from, to, accepts) in [
            ("u256", "!", false),
            ("!", "u256", true),
            ("u256", "u256", true),
        ] {
            let error = if from == "!" {
                ""
            } else {
                "if !ok { return Result::Err(7) }"
            };
            let source = format!(
                r#"
struct Cell {{ v: u256 }}
impl Cell {{
    fn checked(mut self, _ ok: bool) -> Result<{from}, mut u256> {{
        {error}
        yield Result::Ok(mut self.v)
    }}

    fn forwarded(mut self, _ ok: bool) -> Result<{to}, mut u256> {{
        {exit}
    }}
}}
"#
            );
            let call = "self.checked(ok)";
            let report = check_admission(&source, (!accepts).then_some(("forwarded", call)));
            if accepts {
                assert!(report.text.is_empty(), "{source}\n{report}");
            } else {
                assert_primary(&report, "8-0099", exit.lines().next().unwrap(), call);
                assert_eq!(
                    report.text.matches("error[").count(),
                    1,
                    "{source}\n{report}"
                );
            }
        }
    }
}

#[test]
fn projected_failure_transfer_preserves_enclosing_variants_and_product_parts() {
    for (shape, value) in [
        ("(u256, Result<E, mut u256>)", "(3, Result::Ok(mut self.v))"),
        (
            "Option<Result<E, mut u256>>",
            "Option::Some(Result::Ok(mut self.v))",
        ),
        (
            "Result<u8, Result<E, mut u256>>",
            "Result::Ok(Result::Ok(mut self.v))",
        ),
    ] {
        for (from, to, valid) in [
            ("!", "u256", true),
            ("u256", "!", false),
            ("Option<u8>", "Option<!>", false),
        ] {
            let source = format!(
                r#"
struct Cell {{ v: u256 }}
impl Cell {{
    fn checked(mut self) -> {} {{ {value} }}
    fn forwarded(mut self) -> {} {{
        self.checked()
    }}
}}
"#,
                shape.replace("E", from),
                shape.replace("E", to)
            );
            let report =
                check_admission(&source, (!valid).then_some(("forwarded", "self.checked()")));
            if valid {
                assert!(report.text.is_empty(), "{source}\n{report}");
            } else {
                assert_primary(&report, "8-0099", "self.checked()", "self.checked()");
            }
        }
    }
}
