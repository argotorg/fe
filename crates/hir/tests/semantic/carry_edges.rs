use fe_hir::analysis::initialize_analysis_pass;
use fe_hir::analysis::semantic::SemanticAccessAnalysisPass;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};

fn check(source: &str) -> String {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("carry_edges.fe".into(), source);
    let (top_mod, _) = db.top_mod(file);
    let mut passes = initialize_analysis_pass();
    passes.add_module_pass("SemanticAccess", Box::new(SemanticAccessAnalysisPass));
    let diagnostics = passes.run_on_module(&db, top_mod);
    format_diagnostics(&db, &diagnostics)
}

fn accepts(source: &str) {
    let diagnostics = check(source);
    assert!(diagnostics.is_empty(), "{diagnostics}");
}

fn rejects(source: &str, message: &str) {
    let diagnostics = check(source);
    assert!(diagnostics.contains(message), "{diagnostics}");
}

const TICKET: &str = r#"
pub carry struct Ticket {}
pub fn issue() -> Ticket { Ticket {} }
pub fn finish(_ ticket: own Ticket) {
    let Ticket {} = ticket
}
"#;

#[test]
fn a_live_exit_reports_its_selecting_condition() {
    let source = r#"pub carry struct Token { id: u256 }
fn take(_ value: own Token) -> u256 {
    let Token { id } = value
    id
}
fn finish(_ t: own Token, _ left: bool, _ right: bool) -> u256 {
    if left {
        if right { return take(t) }
    } else {
        return take(t)
    }
    0
}"#;
    for (then_arm, expected) in [
        ("{ return take(t) }", "false"),
        ("{} else { return take(t) }", "true"),
        // Both arms reach the same successor, only one has moved the token.
        ("{ let _ = take(t) }", "false"),
    ] {
        let diagnostics = check(&source.replace("{ return take(t) }", then_arm));
        assert!(diagnostics.contains("carry_edges.fe:8:12"), "{diagnostics}");
        assert!(
            diagnostics.contains(&format!("when this condition is {expected}")),
            "{diagnostics}"
        );
    }

    // An explicit exit has a more precise location of its own.
    let early = source
        .replace("return take(t)", "return 0")
        .replace("    0\n}", "    take(t)\n}");
    let diagnostics = check(&early);
    assert!(diagnostics.contains("return 0"), "{diagnostics}");
    assert!(
        !diagnostics.contains("when this condition"),
        "{diagnostics}"
    );
}

#[test]
fn opening_an_empty_shell_is_a_real_consumption() {
    accepts(TICKET);
    rejects(
        &format!("{TICKET}\nfn leak(_ ticket: own Ticket) {{ let _ = ticket }}"),
        "must be consumed",
    );
}

#[test]
fn an_opening_cannot_discard_an_unbound_carried_field() {
    let source = format!(
        r#"{TICKET}
carry struct Pack {{ first: Ticket, second: Ticket }}
fn unpack(_ pack: own Pack) {{
    let Pack {{ first, second }} = pack
    finish(first)
    finish(second)
}}
"#
    );
    accepts(&source);
    rejects(
        &source
            .replace("first, second", "first, ..")
            .replace("    finish(second)\n", ""),
        ".second of type `Ticket` must be consumed",
    );
}

#[test]
fn selecting_a_tag_does_not_open_a_carried_enum() {
    let source = r#"
carry enum Ticket { First, Second }
fn settle(_ ticket: own Ticket) {
    match ticket {
        Ticket::First => ()
        Ticket::Second => ()
    }
}
"#;
    accepts(source);
    rejects(
        &source.replace("Ticket::Second =>", "_ =>"),
        "of type `Ticket`",
    );
    accepts(&source.replace(
        "Ticket::First => ()\n        Ticket::Second => ()",
        "Ticket::First | Ticket::Second => ()",
    ));
}

#[test]
fn each_enum_arm_accounts_for_its_own_payload() {
    let source = format!(
        r#"{TICKET}
enum Pair {{ Left(Ticket), Right(Ticket), Empty }}
fn settle(_ pair: own Pair) {{
    match pair {{
        Pair::Left(x) => finish(x)
        Pair::Right(y) => finish(y)
        Pair::Empty => ()
    }}
}}
"#
    );
    accepts(&source);
    rejects(
        &source.replace("Pair::Right(y) => finish(y)", "Pair::Right(_) => ()"),
        "must be consumed",
    );
}

#[test]
fn a_field_move_does_not_open_its_carrying_parent() {
    rejects(
        &format!(
            r#"{TICKET}
carry struct Pack {{ item: Ticket }}
fn settle(_ pack: own Pack) {{
    finish(pack.item)
}}
"#
        ),
        "before opening it with an owning pattern",
    );
}

#[test]
fn outside_module_patterns_cannot_open_a_public_carrying_type() {
    rejects(
        r#"
mod issuer {
    pub carry struct Ticket {}
}
fn settle(_ ticket: own issuer::Ticket) {
    let issuer::Ticket {} = ticket
}
"#,
        "can only be opened in its defining module",
    );
}

#[test]
fn a_live_incoming_path_must_have_a_destination() {
    rejects(
        &format!(
            r#"{TICKET}
fn settle(_ ticket: own Ticket, _ ok: bool) {{
    if ok {{ finish(ticket) }}
}}
"#
        ),
        "may be unconsumed",
    );
}

#[test]
fn overwriting_a_carried_element_loses_the_old_value() {
    rejects(
        &format!(
            r#"{TICKET}
fn overwrite(_ tickets: mut [Ticket; 2], _ index: usize) {{
    tickets[index] = issue()
}}
"#
        ),
        "must be consumed",
    );
}

#[test]
fn discarded_temporary_precedes_divergence() {
    accepts(&format!(
        "{TICKET}\nfn abort(_ ticket: own Ticket) -> ! {{ core::panic() }}"
    ));
    rejects(
        &format!("{TICKET}\nfn abort() -> ! {{ issue()\n core::panic() }}"),
        "must be consumed",
    );
}

#[test]
fn nested_enum_tests_belong_to_the_original_owner() {
    let source = format!(
        r#"{TICKET}
enum Remaining {{ First((u256, Ticket)), Second((u256, Ticket)) }}
fn settle(_ result: own Result<Remaining, u256>) {{
    match result {{
        Result::Ok(_) => (),
        Result::Err(Remaining::First((_, t))) => finish(t),
        Result::Err(Remaining::Second((_, t))) => finish(t),
    }}
}}
"#
    );
    accepts(&source);
    rejects(
        &source.replace("Second((_, t))) => finish(t)", "Second(_)) => ()"),
        "must be consumed",
    );
    let through_call = source
        .replace(
            "fn settle(",
            "fn pass<T>(_ x: own T) -> T { x }\nfn settle(",
        )
        .replace("match result {", "match pass(result) {");
    accepts(&through_call);
    rejects(
        &through_call.replace("First((_, t))) => finish(t)", "First(_)) => ()"),
        "must be consumed",
    );
    // Once each selected branch gives up its own part, a joining exit
    // must not revive the other variant's payload.
    accepts(&source.replace(
        "Result::Err(Remaining::First((_, t))) => finish(t)",
        "Result::Err(Remaining::First(_)) => core::panic()",
    ));
}

#[test]
fn a_compile_time_field_preserves_the_carry_obligation() {
    let source = r#"
carry struct Ticket { ty: Type }
fn issue() -> Ticket { Ticket { ty: u8 } }
fn redeem(_ ticket: own Ticket) -> Type {
    let Ticket { ty } = ticket
    ty
}
"#;
    accepts(&format!("{source}\nfn run() -> Type {{ redeem(issue()) }}"));
    rejects(
        &format!("{source}\nfn run() {{ let ticket = issue() }}"),
        "must be consumed",
    );
}
