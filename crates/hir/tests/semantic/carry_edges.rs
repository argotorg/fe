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

const CAST_ISSUER: &str = r#"
mod issuer {
    pub carry struct Ticket(pub u256)
    pub struct Wrapper(pub Ticket)
    pub struct Plain(pub u256)
    impl Copy for Plain {}
}
"#;

#[test]
fn identity_casts_move_whole_carried_wrappers() {
    for ty in ["issuer::Ticket", "issuer::Wrapper"] {
        accepts(&format!(
            "{CAST_ISSUER}\nfn relay(_ x: own {ty}) -> {ty} {{ x as {ty} }}"
        ));
        rejects(
            &format!(
                r#"{CAST_ISSUER}
fn duplicate(_ x: own {ty}) -> ({ty}, {ty}) {{
    let y = x as {ty}
    (x, y)
}}
"#
            ),
            "cannot use a value after it was moved",
        );
    }
}

#[test]
fn identity_casts_move_closure_captures() {
    let source = r#"
fn relay(_ x: own issuer::Ticket) -> issuer::Ticket {
    let cast = || (x as issuer::Ticket) as issuer::Ticket
    cast()
}
"#;
    accepts(&format!("{CAST_ISSUER}{source}"));
    rejects(
        &format!(
            "{CAST_ISSUER}{}",
            source
                .replace("-> issuer::Ticket", "-> (issuer::Ticket, issuer::Ticket)")
                .replace("    cast()", "    (cast(), cast())")
        ),
        "cannot use a value after it was moved",
    );
}

#[test]
fn identity_casts_follow_ordinary_borrow_and_copy_rules() {
    rejects(
        &format!(
            "{CAST_ISSUER}\nfn take(_ x: ref issuer::Ticket) -> issuer::Ticket {{ x as issuer::Ticket }}"
        ),
        "cannot move out of a place reached through",
    );
    accepts(&format!(
        r#"{CAST_ISSUER}
fn read(_ x: ref issuer::Ticket) -> u256 {{ x as u256 }}

fn duplicate(_ x: ref issuer::Plain) -> (issuer::Plain, issuer::Plain) {{
    let y = x as issuer::Plain
    (x, y)
}}
"#
    ));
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

const OPENED_OWNER: &str = "cannot use a carrying value whole after it has been opened";
const OPEN_MUT_ACCESS: &str = "while a `mut` access of it is open";

#[test]
fn intact_owner_dynamic_index_cannot_borrow_an_opened_shell() {
    let source = r#"
carry struct Ticket { id: u256 }
fn read(_ ticket: ref Ticket) -> u256 { ticket.id }
fn bump(_ ticket: mut Ticket) { ticket.id = ticket.id + 1 }
fn exercise(_ input: own [Ticket; 2], _ i: usize) {
    var items = input
    let Ticket { id: _ } = items[0]
    ACCESS
    let Ticket { id: _ } = items[1]
}
"#;
    for access in ["let _ = read(ref items[INDEX])", "bump(mut items[INDEX])"] {
        rejects(
            &source.replace("ACCESS", &access.replace("INDEX", "i")),
            OPENED_OWNER,
        );
        rejects(
            &source.replace("ACCESS", &access.replace("INDEX", "0")),
            OPENED_OWNER,
        );
        accepts(&source.replace("ACCESS", &access.replace("INDEX", "1")));
    }
}

#[test]
fn intact_owner_dynamic_replace_cannot_recover_an_opened_shell() {
    rejects(
        r#"
use core::mem::replace
carry struct Ticket { id: u256 }

fn recover(_ input: own [Ticket; 2], _ i: usize, _ fresh: own Ticket) -> Ticket {
    var items = input
    let Ticket { id: _ } = items[0]
    let Ticket { id: _ } = items[1]
    replace(mut items[i], fresh)
}
"#,
        OPENED_OWNER,
    );
    accepts(
        r#"
use core::mem::replace
carry struct Ticket { id: u256 }

fn exchange(_ input: own [Ticket; 2], _ fresh: own Ticket) -> Ticket {
    var items = input
    let Ticket { id: _ } = items[0]
    items[0] = Ticket { id: 7 }
    let old = replace(mut items[0], fresh)
    let Ticket { id: _ } = items[0]
    let Ticket { id: _ } = items[1]
    old
}
"#,
    );
}

#[test]
fn intact_owner_dynamic_path_distinguishes_enclosing_records_and_surviving_fields() {
    let source = r#"
carry struct Ticket { id: u256 }
struct Record { ticket: Ticket, serial: u256 }
fn read(_ record: ref Record) -> u256 { record.serial }
fn exercise(_ input: own [Record; 2], _ i: usize) -> u256 {
    let Ticket { id: _ } = input[0].ticket
    let value = ACCESS
    let Ticket { id: _ } = input[1].ticket
    value
}
"#;
    rejects(
        &source.replace("ACCESS", "read(ref input[i])"),
        OPENED_OWNER,
    );
    accepts(&source.replace("ACCESS", "read(ref input[1])"));
    accepts(&source.replace("ACCESS", "input[i].serial"));
    accepts(&source.replace("ACCESS", "input[i].ticket.id"));
}

#[test]
fn intact_owner_dynamic_access_checks_the_owner_captured_by_a_closure() {
    let source = r#"
carry struct Ticket { id: u256 }
fn read(_ ticket: ref Ticket) -> u256 { ticket.id }
fn exercise(_ input: own [Ticket; 2], _ i: usize) -> u256 {
    let inspect = || {
        var items = input
        let Ticket { id: _ } = items[0]
        RESTORE
        let value = read(ref items[i])
        let Ticket { id: _ } = items[1]
        FINISH
        value
    }
    inspect()
}
"#;
    rejects(
        &source.replace("RESTORE", "").replace("FINISH", ""),
        OPENED_OWNER,
    );
    accepts(
        &source
            .replace("RESTORE", "items[0] = Ticket { id: 7 }")
            .replace("FINISH", "let Ticket { id: _ } = items[0]"),
    );
}

#[test]
fn intact_owner_empty_and_word_carry_shells_respect_live_mut_accesses() {
    let source = r#"
use core::mem::replace
carry struct Ticket { FIELDS }

fn recover(_ original: own Ticket, _ fresh: own Ticket) -> Ticket {
    var ticket = original
    let held = mut ticket
    let Ticket { PATTERN } = ticket
    replace(mut held, fresh)
}
"#;
    for (fields, pattern) in [("", ""), ("id: u256", "id: _")] {
        let source = source.replace("FIELDS", fields).replace("PATTERN", pattern);
        rejects(&source, OPEN_MUT_ACCESS);
        accepts(&source.replace(
            &format!("    let Ticket {{ {pattern} }} = ticket\n    replace(mut held, fresh)"),
            &format!(
                "    let old = replace(mut held, fresh)\n    let Ticket {{ {pattern} }} = ticket\n    old"
            ),
        ));
    }

    accepts(
        r#"
use core::mem::replace
struct Empty {}

fn exchange(_ original: own Empty, _ fresh: own Empty) -> Empty {
    var empty = original
    let held = mut empty
    empty = Empty {}
    replace(mut held, fresh)
}
"#,
    );
}

#[test]
fn intact_owner_zero_sized_aggregate_borrow_protects_nested_shell() {
    let source = r#"
use core::mem::replace
carry struct Ticket {}
struct Parcel { item: Ticket }

fn recover(_ original: own Parcel, _ fresh: own Parcel) -> Parcel {
    var parcel = original
    let held = mut parcel
    let Ticket {} = parcel.item
    replace(mut held, fresh)
}
"#;
    rejects(source, OPEN_MUT_ACCESS);
    accepts(&source.replace(
        "    let Ticket {} = parcel.item\n    replace(mut held, fresh)",
        "    let old = replace(mut held, fresh)\n    let Ticket {} = parcel.item\n    old",
    ));
}

const SLOT: &str = r#"
carry struct Ticket { id: u256 }
enum Slot { Empty, Full(Ticket) }
"#;

const SLOT_OVERWRITE: &str = r#"
fn overwrite(_ input: own [Slot; 2], _ i: usize, _ j: usize) -> [Slot; 2] {
    var slots = input
    match slots[i] {
        Slot::Empty => { slots[j] = Slot::Empty }
        Slot::Full(_) => ()
    }
    slots
}
"#;

const LOST_OWNER: &str = "must be consumed before this exit or overwrite";

#[test]
fn variant_fact_overwrite_requires_the_observed_index() {
    rejects(&format!("{SLOT}{SLOT_OVERWRITE}"), LOST_OWNER);

    let stable = SLOT_OVERWRITE.replace("slots[i]", "slots[0]");
    accepts(&format!("{SLOT}{}", stable.replace("slots[j]", "slots[0]")));
    rejects(
        &format!("{SLOT}{}", stable.replace("slots[j]", "slots[1]")),
        LOST_OWNER,
    );
}

#[test]
fn variant_fact_does_not_follow_a_reassigned_index() {
    let source = SLOT_OVERWRITE
        .replace(
            "    match slots[i]",
            "    var index = i\n    match slots[index]",
        )
        .replace(
            "slots[j] = Slot::Empty",
            "index = j\n            slots[index] = Slot::Empty",
        );
    rejects(&format!("{SLOT}{source}"), LOST_OWNER);
}

#[test]
fn variant_fact_overwrite_requires_identity_inside_nested_arrays() {
    let source = SLOT_OVERWRITE
        .replace("[Slot; 2]", "[[Slot; 2]; 2]")
        .replace("slots[i]", "slots[0][i]")
        .replace("slots[j]", "slots[0][j]");
    rejects(&format!("{SLOT}{source}"), LOST_OWNER);
    accepts(&format!(
        "{SLOT}{}",
        source
            .replace("slots[0][i]", "slots[0][0]")
            .replace("slots[0][j]", "slots[0][0]")
    ));
}

#[test]
fn variant_fact_checks_dynamic_overwrite_in_a_closure_capture() {
    let source = format!(
        r#"{SLOT}
fn overwrite(_ input: own [Slot; 2], _ i: usize, _ j: usize) -> [Slot; 2] {{
    let update = || {{
        var slots = input
        match slots[i] {{
            Slot::Empty => {{ slots[j] = Slot::Empty }}
            Slot::Full(_) => ()
        }}
        slots
    }}
    update()
}}
"#
    );
    rejects(&source, LOST_OWNER);
    accepts(&source.replace("slots[j] = Slot::Empty", "()"));
}

#[test]
fn variant_fact_dynamic_replace_transfers_the_displaced_value() {
    accepts(&format!(
        r#"
use core::mem::replace
{SLOT}
fn exchange(_ input: own [Slot; 2], _ i: usize, _ j: usize) -> ([Slot; 2], Slot) {{
    var slots = input
    let displaced = match slots[i] {{
        Slot::Empty => replace(mut slots[j], Slot::Empty)
        Slot::Full(_) => Slot::Empty
    }}
    (slots, displaced)
}}
"#
    ));
}

const PAYLOAD_SLOT: &str = r#"
carry struct Ticket { id: u256 }
enum Slot { Free(u256), Held(Ticket) }
fn bump(_ number: mut u256) { number = 7 }
"#;

#[test]
fn variant_fact_payload_updates_preserve_the_enclosing_tag() {
    let source = format!(
        r#"{PAYLOAD_SLOT}
fn update(_ input: own Slot) {{
    var slot = input
    match slot {{
        Slot::Free(mut number) => {{ UPDATE }}
        Slot::Held(_) => core::panic()
    }}
}}
"#
    );
    for update in ["()", "number = 7", "bump(mut number)"] {
        accepts(&source.replace("UPDATE", update));
    }
}

#[test]
fn variant_fact_nested_payload_updates_preserve_both_tags() {
    let source = format!(
        r#"{PAYLOAD_SLOT}
enum Outer {{ Wrapped(Slot), Direct(Ticket) }}

fn update(_ input: own Outer) {{
    var value = input
    match value {{
        Outer::Wrapped(Slot::Free(mut number)) => {{ UPDATE }}
        _ => core::panic()
    }}
}}
"#
    );
    for update in ["number = 7", "bump(mut number)"] {
        accepts(&source.replace("UPDATE", update));
    }
}

#[test]
fn variant_fact_whole_enum_call_can_invalidate_the_tag() {
    let source = format!(
        r#"
use core::mem::replace
{PAYLOAD_SLOT}
fn install(_ slot: mut Slot) {{
    match replace(mut slot, Slot::Held(Ticket {{ id: 7 }})) {{
        Slot::Free(_) => ()
        Slot::Held(old) => {{ let Ticket {{ id: _ }} = old }}
    }}
}}

fn update(_ input: own Slot) {{
    var slot = input
    match slot {{
        Slot::Free(_) => {{ install(mut slot) }}
        Slot::Held(_) => core::panic()
    }}
    FINISH
}}
"#
    );
    rejects(&source.replace("FINISH", ""), LOST_OWNER);
    accepts(&source.replace(
        "FINISH",
        r#"match slot {
        Slot::Free(_) => ()
        Slot::Held(ticket) => { let Ticket { id: _ } = ticket }
    }"#,
    ));
}

const ALIAS_INSTALL: &str = r#"
fn install(_ input: own Slot, _ fresh: own Ticket) -> Slot {
    var slot = input
    OBSERVE
        Slot::Empty => {
            INSTALL
        }
        Slot::Full(_) => core::panic()
    }
    slot
}
"#;

#[test]
fn variant_alias_match_and_overwrite_agree_in_both_directions() {
    for observation in ["match slot {", "let held = mut slot\n    match held {"] {
        for install in [
            "slot = Slot::Full(fresh)",
            "let dest = mut slot\n            dest = Slot::Full(fresh)",
            "let dest = mut slot\n            let again = mut dest\n            again = Slot::Full(fresh)",
        ] {
            accepts(&format!(
                "{SLOT}{}",
                ALIAS_INSTALL
                    .replace("OBSERVE", observation)
                    .replace("INSTALL", install)
            ));
        }
    }
}

#[test]
fn variant_alias_preserves_the_tag_of_a_nested_field() {
    let source = format!(
        r#"{SLOT}
struct Parcel {{ slot: Slot, serial: u256 }}
fn install(_ input: own Parcel, _ fresh: own Ticket) -> Parcel {{
    var parcel = input
    match parcel.slot {{
        Slot::Empty => {{
            INSTALL
        }}
        Slot::Full(_) => core::panic()
    }}
    parcel
}}
"#
    );
    accepts(&source.replace("INSTALL", "parcel.slot = Slot::Full(fresh)"));
    accepts(&source.replace(
        "INSTALL",
        "let held = mut parcel.slot\n            held = Slot::Full(fresh)",
    ));
}

#[test]
fn variant_alias_store_of_empty_allows_disposal_of_the_owner() {
    let source = format!(
        r#"{SLOT}
fn take(_ input: own Slot) -> Slot {{
    var slot = input
    BORROW
    let old: Slot = PLACE
    PLACE = Slot::Empty
    old
}}
"#
    );
    for (borrow, place) in [("", "slot"), ("let held = mut slot", "held")] {
        accepts(&source.replace("BORROW", borrow).replace("PLACE", place));
    }
}

#[test]
fn variant_alias_cannot_overwrite_a_live_payload() {
    let source = ALIAS_INSTALL
        .replace("OBSERVE", "match slot {")
        .replace("Slot::Empty =>", "Slot::Full(_) =>")
        .replace(
            "Slot::Full(_) => core::panic()",
            "Slot::Empty => core::panic()",
        );
    for install in [
        "slot = Slot::Full(fresh)",
        "let held = mut slot\n            held = Slot::Full(fresh)",
    ] {
        rejects(
            &format!("{SLOT}{}", source.replace("INSTALL", install)),
            LOST_OWNER,
        );
    }
}

#[test]
fn variant_alias_cannot_use_a_tag_observed_before_whole_enum_mutation() {
    let source = format!(
        r#"
use core::mem::replace
{SLOT}

fn fill(_ slot: mut Slot) {{
    match replace(mut slot, Slot::Full(Ticket {{ id: 7 }})) {{
        Slot::Empty => ()
        Slot::Full(old) => {{ let Ticket {{ id: _ }} = old }}
    }}
}}

{ALIAS_INSTALL}
"#
    )
    .replace("OBSERVE", "match slot {");
    for (target, install) in [
        ("slot", "slot = Slot::Full(fresh)"),
        ("held", "held = Slot::Full(fresh)"),
    ] {
        let borrow = if target == "held" {
            "let held = mut slot\n            "
        } else {
            ""
        };
        rejects(
            &source.replace(
                "INSTALL",
                &format!("{borrow}fill(mut {target})\n            {install}"),
            ),
            LOST_OWNER,
        );
    }
}

#[test]
fn variant_alias_preserves_the_tag_of_a_closure_capture() {
    let source = format!(
        r#"{SLOT}
fn install(_ input: own Slot, _ fresh: own Ticket) -> Slot {{
    let install = || {{
        var slot = input
        match slot {{
            Slot::Empty => {{
                INSTALL
            }}
            Slot::Full(_) => core::panic()
        }}
        slot
    }}
    install()
}}
"#
    );
    accepts(&source.replace("INSTALL", "slot = Slot::Full(fresh)"));
    accepts(&source.replace(
        "INSTALL",
        "let held = mut slot\n                held = Slot::Full(fresh)",
    ));
}

const STABLE_REBORROW_INSTALL: &str = r#"
fn install(_ input: own [Slot; 2], _ i: usize, _ j: usize, _ fresh: own Ticket) -> [Slot; 2] {
    var slots = input
    var index = i
    let held = mut slots[index]
    match held {
        Slot::Empty => {
            index = j
            UPDATE
        }
        Slot::Full(_) => core::panic()
    }
    slots
}
"#;

#[test]
fn stable_reborrow_keeps_a_dynamic_selection_across_index_reassignment() {
    for update in [
        "held = Slot::Full(fresh)",
        "let again = mut held\n            again = Slot::Full(fresh)",
    ] {
        accepts(&format!(
            "{SLOT}{}",
            STABLE_REBORROW_INSTALL.replace("UPDATE", update)
        ));
    }
    rejects(
        &format!(
            "{SLOT}{}",
            STABLE_REBORROW_INSTALL.replace(
                "UPDATE",
                "let other = mut slots[index]\n            other = Slot::Full(fresh)"
            )
        ),
        LOST_OWNER,
    );
}

#[test]
fn stable_reborrow_preserves_a_match_fact_for_a_nested_field() {
    let source = format!(
        r#"{SLOT}
struct Parcel {{ slot: Slot, serial: u256 }}

fn install(_ input: own [Parcel; 2], _ i: usize, _ fresh: own Ticket) -> [Parcel; 2] {{
    var parcels = input
    let held = mut parcels[i]
    match held.slot {{
        Slot::Empty => {{
            UPDATE
        }}
        Slot::Full(_) => core::panic()
    }}
    parcels
}}
"#
    );
    accepts(&source.replace("UPDATE", "held.slot = Slot::Full(fresh)"));
    accepts(&source.replace(
        "UPDATE",
        "let again = mut held.slot\n            again = Slot::Full(fresh)",
    ));
}

#[test]
fn stable_reborrow_preserves_a_store_fact() {
    let source = format!(
        r#"{SLOT}
fn install(_ input: own [Slot; 2], _ i: usize, _ fresh: own Ticket) -> ([Slot; 2], Slot) {{
    var slots = input
    let held = mut slots[i]
    let old: Slot = held
    held = Slot::Empty
    UPDATE
    (slots, old)
}}
"#
    );
    accepts(&source.replace("UPDATE", "held = Slot::Full(fresh)"));
    accepts(&source.replace(
        "UPDATE",
        "let again = mut held\n    again = Slot::Full(fresh)",
    ));
}

#[test]
fn stable_reborrow_preserves_a_match_fact_in_an_owned_closure() {
    let source = format!(
        r#"{SLOT}
fn install(_ input: own [Slot; 2], _ i: usize, _ fresh: own Ticket) -> [Slot; 2] {{
    let update = || {{
        var slots = input
        let held = mut slots[i]
        match held {{
            Slot::Empty => {{
                UPDATE
            }}
            Slot::Full(_) => core::panic()
        }}
        slots
    }}
    update()
}}
"#
    );
    accepts(&source.replace("UPDATE", "held = Slot::Full(fresh)"));
    accepts(&source.replace(
        "UPDATE",
        "let again = mut held\n                again = Slot::Full(fresh)",
    ));
}

#[test]
fn stable_reborrow_preserves_a_match_fact_from_a_projection_grant() {
    let source = format!(
        r#"{SLOT}
struct Parcel {{ slot: Slot }}

fn project(_ parcel: mut Parcel) -> mut Slot {{
    yield mut parcel.slot
}}

fn install(_ parcel: mut Parcel, _ fresh: own Ticket) {{
    let held = mut project(mut parcel)
    match held {{
        Slot::Empty => {{
            UPDATE
        }}
        Slot::Full(_) => core::panic()
    }}
}}
"#
    );
    accepts(&source.replace("UPDATE", "held = Slot::Full(fresh)"));
    accepts(&source.replace(
        "UPDATE",
        "let again = mut held\n            again = Slot::Full(fresh)",
    ));
}

#[test]
fn stable_reborrow_preserves_a_match_fact_from_a_mut_parameter() {
    let source = format!(
        r#"{SLOT}
fn install(_ held: mut Slot, _ fresh: own Ticket) {{
    match held {{
        Slot::Empty => {{
            UPDATE
        }}
        Slot::Full(_) => core::panic()
    }}
}}
"#
    );
    accepts(&source.replace("UPDATE", "held = Slot::Full(fresh)"));
    accepts(&source.replace(
        "UPDATE",
        "let again = mut held\n            again = Slot::Full(fresh)",
    ));
}

#[test]
fn stable_reborrow_does_not_keep_a_tag_across_whole_enum_replacement() {
    let source = format!(
        r#"
use core::mem::replace
{SLOT}

fn fill(_ slot: mut Slot) {{
    match replace(mut slot, Slot::Full(Ticket {{ id: 7 }})) {{
        Slot::Empty => ()
        Slot::Full(old) => {{ let Ticket {{ id: _ }} = old }}
    }}
}}

{STABLE_REBORROW_INSTALL}
"#
    );
    for update in [
        "fill(mut held)\n            held = Slot::Full(fresh)",
        "let again = mut held\n            fill(mut again)\n            again = Slot::Full(fresh)",
    ] {
        rejects(&source.replace("UPDATE", update), LOST_OWNER);
    }
}

#[test]
fn stable_reborrow_move_must_be_restored_by_the_access_that_made_it() {
    let source = format!(
        r#"{SLOT}
fn take(_ input: own [Slot; 2], _ i: usize) -> ([Slot; 2], Slot) {{
    var slots = input
    let held = mut slots[i]
    BORROW
    let old: Slot = PLACE
    RESTORE
    (slots, old)
}}
"#
    );
    for (borrow, place) in [("", "held"), ("let again = mut held", "again")] {
        let source = source.replace("BORROW", borrow).replace("PLACE", place);
        accepts(&source.replace("RESTORE", &format!("{place} = Slot::Empty")));
        rejects(
            &source.replace("RESTORE", ""),
            "this access ends while its referent is moved out",
        );
    }
}

#[test]
fn stable_reborrow_large_zero_sized_array_reports_the_first_remaining_ticket() {
    let source = r#"
carry struct Ticket {}

fn incomplete(_ tickets: own [Ticket; 1000000]) {
    let Ticket {} = tickets[0]
}
"#;
    rejects(
        source,
        "[1] of type `Ticket` must be consumed before this exit or overwrite",
    );
    accepts(&source.replace("1000000", "1"));
}

#[test]
fn residual_payload_names_the_enclosing_variants() {
    rejects(
        r#"
carry struct Ticket {}
enum Inner { Other(Ticket), Ready { code: u256, pending: Ticket } }
enum Outer { Other(Ticket), Wrapped(Inner) }
fn settle(_ item: own Outer) {
    match item {
        Outer::Other(t) => { let Ticket {} = t }
        Outer::Wrapped(Inner::Other(t)) => { let Ticket {} = t }
        Outer::Wrapped(Inner::Ready { code: _, pending: _ }) => ()
    }
}
"#,
        "`item`.Wrapped.0.Ready.pending",
    );
}

#[test]
fn variant_owner_try_tracks_the_payload_on_each_exit() {
    let relay = r#"
carry struct Ticket {}
fn relay(_ x: own Option<Ticket>) -> Option<Ticket> {
    var slot = x
    let t = slot?
    Option::Some(t)
}
"#;
    for source in [relay.to_owned(), relay.replace("var slot", "let slot")] {
        accepts(&source);
        accepts(
            &source
                .replace("Option<Ticket>", "Result<Ticket, Ticket>")
                .replace("Option::Some", "Result::Ok"),
        );
        rejects(
            &source.replace("Option::Some(t)", "Option::None"),
            "error[16-0020]",
        );
    }
}

#[test]
fn variant_owner_shared_match_tracks_the_original_slot() {
    for (view, subject) in [
        ("", "slot"),
        ("let held = ref slot", "held"),
        ("let held = ref slot\n    let again = ref held", "again"),
    ] {
        let source = format!(
            r#"
carry struct Ticket {{}}
enum Slot {{ Empty, Full(Ticket) }}
fn settle(_ slot: own Slot) {{
    {view}
    match {subject} {{ Slot::Empty => (), Slot::Full(_) => core::panic() }}
}}
"#
        );
        accepts(&source);
        rejects(&source.replace("core::panic()", "()"), "error[16-0020]");
    }
}

#[test]
fn variant_owner_reborrow_observes_the_slot_until_replacement() {
    let source = r#"
carry struct Ticket {}
enum Slot { Empty, Full(Ticket) }
fn refill(_ input: own Slot, _ fresh: own Ticket) -> Slot {
    var slot = input
    let held = ref slot
    let again = ref held
    match again {
        Slot::Empty => (),
        Slot::Full(_) => core::panic()
    }
    slot = Slot::Full(fresh)
    slot
}
"#;
    accepts(source);
    rejects(
        &source.replace(" -> Slot", "").replace("    slot\n", ""),
        "error[16-0020]",
    );
}
