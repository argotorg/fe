use fe_hir::analysis::initialize_analysis_pass;
use fe_hir::analysis::semantic::SemanticAccessAnalysisPass;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};

fn check_source(source: &str) -> String {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("owned_callable.fe".into(), source);
    let (top_mod, _) = db.top_mod(file);
    let mut pass_manager = initialize_analysis_pass();
    pass_manager.add_module_pass("SemanticAccess", Box::new(SemanticAccessAnalysisPass));
    let diags = pass_manager.run_on_module(&db, top_mod);
    format_diagnostics(&db, &diags)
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
