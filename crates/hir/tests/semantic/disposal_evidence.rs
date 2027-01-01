use std::fmt::Write;

use fe_hir::analysis::initialize_analysis_pass;
use fe_hir::analysis::semantic::SemanticAccessAnalysisPass;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};

fn check(source: &str) -> String {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("disposal_evidence.fe".into(), source);
    let (top_mod, _) = db.top_mod(file);
    let mut passes = initialize_analysis_pass();
    passes.add_module_pass("SemanticAccess", Box::new(SemanticAccessAnalysisPass));
    format_diagnostics(&db, &passes.run_on_module(&db, top_mod))
}

fn accepts(source: &str) {
    let diagnostics = check(source);
    assert!(diagnostics.is_empty(), "{source}\n{diagnostics}");
}

fn rejects(source: &str, expected: &[&str]) {
    let diagnostics = check(source);
    for message in expected {
        assert!(
            diagnostics.contains(message),
            "expected {message:?}\n{source}\n{diagnostics}"
        );
    }
}

fn rejects_loss(source: &str, detail: &str) {
    rejects(
        source,
        &[
            "value requiring explicit consumption discarded in `fn discard`",
            "must be consumed",
            detail,
        ],
    );
}

const TICKET: &str = "pub carry struct Ticket {}";

#[test]
fn an_applied_family_needs_evidence_about_the_application() {
    rejects_loss("fn discard<F: * -> *>(_ value: own F<u32>) {}", "F<u32>");
    rejects_loss(
        "fn discard<F: * -> *, T: Droppable>(_ value: own F<T>) {}",
        "F<T>",
    );
    accepts("fn discard<F: * -> *, T>(_ value: own F<T>) where F<T>: Droppable {}");
}

#[test]
fn known_families_with_the_same_argument_can_have_different_owned_fields() {
    let source = r#"
mod families {
    pub carry struct Ticket {}
    pub struct Plain<T> { value: T }
    pub struct Guard<T> { value: T, ticket: Ticket }
}
type Apply<F: * -> *, T> = F<T>
"#;
    accepts(&format!(
        "{source}\nfn discard(_ value: own Apply<families::Plain, u32>) {{}}"
    ));
    rejects_loss(
        &format!("{source}\nfn discard(_ value: own Apply<families::Guard, u32>) {{}}"),
        "Guard<u32>",
    );
}

#[test]
fn projections_inside_records_use_the_actual_environment() {
    let source = r#"
trait Producer { type Out }
struct Packet<P: Producer> { payload: P::Out }
struct Words {}
impl Producer for Words { type Out = u32 }
"#;
    accepts(&format!(
        "{source}\nfn discard(_ value: own Packet<Words>) {{}}"
    ));
    rejects_loss(
        &format!("{source}\nfn discard<P: Producer>(_ value: own Packet<P>) {{}}"),
        "Packet<P>",
    );
    accepts(&format!(
        "{source}\nfn discard<P: Producer>(_ value: own Packet<P>) where P::Out: Droppable {{}}"
    ));
}

#[test]
fn a_partial_move_exposes_the_live_private_field() {
    let source = r#"
mod issuer {
    pub carry struct Ticket {}
    pub struct Inner { pub first: Ticket, secret: Ticket }
    pub struct Outer { pub inner: Inner }

    pub fn release(_ inner: own Inner) -> (Ticket, Ticket) {
        let Inner { first, secret } = inner
        (first, secret)
    }
}
"#;
    accepts(&format!(
        "{source}\nfn relay(_ value: own issuer::Outer) -> (issuer::Ticket, issuer::Ticket) {{ issuer::release(value.inner) }}"
    ));
    rejects_loss(
        &format!(
            "{source}\nfn discard(_ value: own issuer::Outer) -> issuer::Ticket {{ value.inner.first }}"
        ),
        ".inner.secret of type `Ticket`",
    );
}

#[test]
fn an_intact_tuple_or_result_includes_every_owned_component() {
    for ty in ["(u32, Ticket)", "Result<u32, Ticket>"] {
        rejects_loss(
            &format!("{TICKET}\nfn discard(_ value: own {ty}) {{}}"),
            "Ticket",
        );
    }
    accepts("fn discard(_ value: own (u32, Result<u32, bool>)) {}");
}

#[test]
fn array_extent_and_element_permission_are_separate() {
    accepts(&format!(
        "{TICKET}\nfn discard(_ value: own [Ticket; 0]) {{}}"
    ));
    rejects_loss(
        &format!("{TICKET}\nfn discard(_ value: own [Ticket; 2]) -> Ticket {{ value[0] }}"),
        "[1] of type `Ticket`",
    );
    rejects_loss(
        &format!("{TICKET}\nfn discard<const N: usize>(_ value: own [Ticket; N]) {{}}"),
        "Ticket",
    );
    accepts("fn discard<T: Droppable, const N: usize>(_ value: own [T; N]) {}");
}

#[test]
fn a_regular_indirect_type_still_checks_its_owned_side_field() {
    let source = r#"
struct Node<T> { next: *Node<T>, item: T }
"#;
    accepts(&format!(
        "{source}\nfn discard(_ value: own Node<u32>) {{}}"
    ));
    rejects_loss(
        &format!("{TICKET}\n{source}\nfn discard(_ value: own Node<Ticket>) {{}}"),
        "Node<Ticket>",
    );
}

#[test]
fn a_finite_chain_can_have_more_than_thirty_two_owned_components_in_depth() {
    let mut source = "fn discard(_ value: own Layer0) {}\n".to_owned();
    for index in 0..40 {
        writeln!(source, "struct Layer{index} {{ item: Layer{} }}", index + 1).unwrap();
    }
    accepts(&format!("{source}\nstruct Layer40 {{ item: u32 }}"));
    rejects_loss(
        &format!("{TICKET}\n{source}\nstruct Layer40 {{ item: Ticket }}"),
        "Layer0",
    );
}

#[test]
fn increasing_type_work_is_distinct_from_a_failed_disposal_proof() {
    // Each substitution doubles the number of leaves in the next argument.
    // All the leaves are disposable. The solver can still run out of work.
    let chain = |count| {
        let mut source = String::new();
        for i in 0..count {
            writeln!(
                source,
                "struct Layer{i}<T> {{ item: Layer{}<(T, T)> }}",
                i + 1
            )
            .unwrap();
        }
        writeln!(source, "struct Layer{count}<T> {{ item: T }}").unwrap();
        source.push_str("fn discard(_ value: own Layer0<u8>) {}");
        source
    };
    accepts(&chain(8));
    rejects(
        &chain(14),
        &[
            "error[16-0020]",
            "Layer0<u8>",
            "the trait solver reached its type depth limit",
        ],
    );
}

#[test]
fn a_candidate_copy_or_drop_impl_does_not_prove_permission_for_guard() {
    let guard = r#"
use core::ops::Drop
carry struct Ticket {}
fn finish(_ ticket: own Ticket) { let Ticket {} = ticket }
struct Guard { ticket: Ticket }
"#;
    accepts(&format!(
        "{guard}\nfn finish_guard(_ guard: own Guard) {{ finish(guard.ticket) }}"
    ));
    rejects(
        &format!("{guard}\nimpl Copy for Guard {{}}"),
        &["`Guard` doesn't implement `Droppable`"],
    );
    rejects(
        &format!("{guard}\nimpl Drop for Guard {{ fn drop(own self) {{ finish(self.ticket) }} }}"),
        &["`Guard` doesn't implement `Droppable`"],
    );
}

#[test]
fn invalid_copy_and_drop_impls_cannot_satisfy_calls_at_concrete_types() {
    // Both concrete types are droppable. The impls must establish that
    // premise at their declarations, before substituting u32 for T.
    let source = r#"
#![default_bounds()]
use core::ops::Drop
struct Wrapper<T> { value: T }
impl<T> Drop for Wrapper<T> { fn drop(own self) {} }
struct Pair<T> { value: T }
impl<T> Copy for Pair<T> {}
const fn copies<T: Copy>() -> bool { true }
const fn drops<T: Drop>() -> bool { true }
static_assert(!drops<Wrapper<u32>>())
static_assert(!copies<Pair<u32>>())
"#;
    let diagnostics = check(source);
    for message in [
        "`Wrapper<T>` doesn't implement `Droppable`",
        "`Pair<T>` doesn't implement `Droppable`",
        "`Wrapper<u32>` doesn't implement `Drop`",
        "`Pair<u32>` doesn't implement `Copy`",
    ] {
        assert!(diagnostics.contains(message), "{diagnostics}");
    }
    assert!(
        !diagnostics.contains("static assertion failed"),
        "{diagnostics}"
    );

    // Copy may narrow its domain. A hook may not require more than
    // the wrapper itself, even when the caller's u32 meets that bound.
    let conditional = source
        .replace("impl<T> Copy", "impl<T: Copy> Copy")
        .replace("impl<T> Drop", "impl<T: Droppable> Drop")
        .replace("!copies", "copies");
    let diagnostics = check(&conditional);
    assert!(
        diagnostics.contains("has bounds `Wrapper<T>` does not declare"),
        "{diagnostics}"
    );
    assert!(
        diagnostics.contains("`Wrapper<u32>` doesn't implement `Drop`"),
        "{diagnostics}"
    );
    assert!(
        !diagnostics.contains("static assertion failed"),
        "{diagnostics}"
    );
    accepts(
        &conditional
            .replace("struct Wrapper<T>", "struct Wrapper<T: Droppable>")
            .replace("!drops", "drops"),
    );
}

#[test]
fn a_const_expression_can_have_two_proofs_of_one_disposal_bound() {
    accepts(
        r#"
#![default_bounds()]
use core::ops::Drop
struct Buffer<const N: usize> { n: usize }
impl<const N: usize> Drop for Buffer<N> {
    fn drop(own self) { assert!(self.n <= N) }
}
struct Frame<const CAP: usize> { buf: Buffer<{ CAP + 32 }> }
fn release<const CAP: usize>(_ frame: own Frame<CAP>) {}
"#,
    );
}

#[test]
fn declared_copy_and_drop_bounds_supply_permission_to_generic_code() {
    accepts(
        r#"
use core::ops::Drop

struct Wrapper<T: Drop> { value: T }
impl<T: Drop> Drop for Wrapper<T> { fn drop(own self) {} }
fn discard_drop<T: Drop>(_ value: own Wrapper<T>) {}

struct CopyWrapper<T: Copy> { value: T }
impl<T: Copy> Copy for CopyWrapper<T> {}
fn discard_copy<T: Copy>(_ value: own CopyWrapper<T>) {}
"#,
    );
}

#[test]
fn a_derived_marker_impl_is_subject_to_the_same_compiler_check() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, empty}
use core::reflect::Reflect

pub trait Ordinary {}
pub struct Deriver {}
impl Derive<trait Ordinary> for Deriver {
    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) { empty<Item>() }
}
pub struct Plain {}
impl Ordinary for Plain with (Deriver)
"#;
    accepts(source);
    rejects(
        &source
            .replace("pub trait Ordinary {}\n", "")
            .replace("Ordinary", "Droppable"),
        &["`Droppable` is implemented by the compiler and cannot be implemented"],
    );
}

#[test]
fn forget_requires_permission_for_the_payload_of_an_intact_option() {
    let source = r#"
use core::mem::forget

struct Guard<T> { value: T }

fn discard(_ value: own Option<Guard<u32>>) {
    forget(value)
}
"#;
    accepts(source);
    rejects(
        &format!(
            "{TICKET}\n{}",
            source.replace("Guard<u32>", "Guard<Ticket>")
        ),
        &[
            "trait bound is not satisfied",
            "`Option<Guard<Ticket>>` doesn't implement `Droppable`",
        ],
    );
}

#[test]
fn neither_a_manual_marker_nor_an_invalid_hook_supplies_disposal() {
    rejects(
        &format!("{TICKET}\nimpl Droppable for Ticket {{}}\nfn discard(_ value: own Ticket) {{}}"),
        &[
            "implemented by the compiler",
            "value requiring explicit consumption discarded in `fn discard`",
        ],
    );
}

#[test]
fn state_and_zero_initialization_cannot_create_tickets() {
    let state = r#"
use std::evm::{SolArray, StorageMap, TSlot}
use core::marker::Clearable

carry struct Ticket { id: u256 }
struct Envelope { request: Option<Ticket> }

msg Calls {
    #[selector = 1]
    Get -> u256,
}

pub contract State {
    mut count: VALUE,

    recv Calls {
        Get -> u256 { 0 }
    }
}
"#;
    accepts(&state.replace("VALUE", "StorageMap<u256, u256>"));
    for field in [
        "Ticket",
        "Envelope",
        "StorageMap<u256, Ticket>",
        "SolArray<Envelope>",
        "TSlot<Ticket>",
    ] {
        rejects(
            &state.replace("VALUE", field),
            &["doesn't implement `Droppable`"],
        );
    }
    let clear = state.replace("VALUE", "u256")
        + "\nfn clearable<T: Clearable>() {}\nfn use_it() { clearable<Envelope>() }";
    rejects(&clear, &["doesn't implement `Clearable`"]);
}

#[test]
fn compile_time_values_still_require_settlement() {
    let source = r#"
carry struct Ticket { id: u256 }
pub const fn work() -> u256 {
    let t = Ticket { id: 7 }
    let Ticket { id } = t
    id
}
static_assert(work() == 7)
"#;
    accepts(source);
    rejects(
        &source.replace("let Ticket { id } = t\n    id", "7"),
        &[
            "value requiring explicit consumption discarded in `fn work`",
            "of type `Ticket` must be consumed",
        ],
    );
}

#[test]
fn interrupted_marker_proofs_cannot_establish_declaration_requirements() {
    let mut layers = String::new();
    for i in 0..14 {
        writeln!(
            layers,
            "struct Layer{i}<T> {{ item: Layer{}<(T, T)> }}",
            i + 1
        )
        .unwrap();
    }
    layers.push_str("struct Layer14<T> { item: T }\n");
    for declaration in [
        "trait Source { type Out: Droppable = Layer0<u8> }",
        "trait Finished {}\nimpl<T: Droppable> Finished for T {}\ntrait Source { type Out: Finished = Layer0<u8> }",
        "trait Source { type Out: Droppable }\nstruct Producer {}\nimpl Source for Producer { type Out = Layer0<u8> }",
        "struct Needs<T: Droppable> { item: T }\nstruct Container { item: Needs<Layer0<u8>> }",
    ] {
        rejects(
            &format!("{layers}{declaration}"),
            &[
                "could not prove trait bound",
                "the trait solver reached its type depth limit",
            ],
        );
    }
}
