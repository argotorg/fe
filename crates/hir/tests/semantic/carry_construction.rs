use fe_hir::analysis::initialize_analysis_pass;
use fe_hir::analysis::semantic::SemanticAccessAnalysisPass;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};

fn check(source: &str) -> String {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("carry_construction.fe".into(), source);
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

fn rejects_construction(source: &str) {
    let diagnostics = check(source);
    assert!(
        diagnostics.contains("can only be constructed in its defining module"),
        "{diagnostics}"
    );
}

const ISSUER: &str = r#"
mod issuer {
    pub carry struct Empty {}
    pub carry struct Tuple(pub u256)
    pub carry struct Record { pub value: u256 }
    pub carry enum Case {
        Empty,
        Tuple(u256),
        Record { pub value: u256 },
    }

    pub fn empty() -> Empty { Empty {} }
    pub fn tuple() -> Tuple {
        let make = Tuple
        make(1)
    }
    pub fn record() -> Record { Record { value: 1 } }
    pub fn unit_case() -> Case { Case::Empty }
    pub fn tuple_case() -> Case {
        let make = Case::Tuple
        make(1)
    }
    pub fn record_case() -> Case { Case::Record { value: 1 } }

    pub struct Plain(pub u256)
    pub enum PlainCase { Empty, Tuple(u256), Record { pub value: u256 } }
}
"#;

#[test]
fn defining_module_constructors_and_public_factories_are_allowed() {
    accepts(&format!(
        "{ISSUER}\n{}",
        r#"
fn empty() -> issuer::Empty { issuer::empty() }
fn tuple() -> issuer::Tuple { issuer::tuple() }
fn record() -> issuer::Record { issuer::record() }
fn unit_case() -> issuer::Case { issuer::unit_case() }
fn tuple_case() -> issuer::Case { issuer::tuple_case() }
fn record_case() -> issuer::Case { issuer::record_case() }
fn plain() -> issuer::Plain {
    let make = issuer::Plain
    make(1)
}
fn plain_unit() -> issuer::PlainCase { issuer::PlainCase::Empty }
fn plain_tuple() -> issuer::PlainCase { issuer::PlainCase::Tuple(1) }
fn plain_record() -> issuer::PlainCase { issuer::PlainCase::Record { value: 1 } }
"#
    ));
}

#[test]
fn public_carry_constructors_require_the_defining_module() {
    for (ty, expr) in [
        ("Empty", "issuer::Empty {}"),
        ("Tuple", "issuer::Tuple(1)"),
        ("Record", "issuer::Record { value: 1 }"),
        ("Case", "issuer::Case::Empty"),
        ("Case", "issuer::Case::Tuple(1)"),
        ("Case", "issuer::Case::Record { value: 1 }"),
    ] {
        rejects_construction(&format!("{ISSUER}\nfn make() -> issuer::{ty} {{ {expr} }}"));
    }
}

#[test]
fn imported_carry_constructors_require_the_defining_module() {
    rejects_construction(&format!(
        "{ISSUER}\nuse issuer::Tuple\nfn make() -> Tuple {{ Tuple(1) }}"
    ));
    rejects_construction(&format!(
        "{ISSUER}\nuse issuer::Case::Empty\nfn make() -> issuer::Case {{ Empty }}"
    ));
}

#[test]
fn carry_constructor_values_require_the_defining_module() {
    for constructor in ["issuer::Tuple", "issuer::Case::Tuple"] {
        rejects_construction(&format!(
            "{ISSUER}\nfn take_constructor() {{ let make = {constructor} }}"
        ));
    }
}

#[test]
fn a_child_module_does_not_share_the_defining_modules_authority() {
    rejects_construction(
        r#"
mod issuer {
    pub carry struct Ticket {}

    mod child {
        fn construct() -> super::Ticket { super::Ticket {} }
    }
}
"#,
    );
}

const GENERATOR: &str = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect

pub struct TicketGen {}

impl Generate for TicketGen {
    uses E = ()
    fn generate() -> Code<Item> uses (Reflect) {
        quote {
            pub carry struct Ticket {}
            pub fn issue() -> Ticket { Ticket {} }
        }
    }
}

pub mod generated with (TicketGen)
"#;

#[test]
fn generated_carry_constructors_use_the_generated_definition_module() {
    accepts(&format!(
        "{GENERATOR}\nfn relay() -> generated::Ticket {{ generated::issue() }}"
    ));
    rejects_construction(&format!(
        "{GENERATOR}\nfn construct() -> generated::Ticket {{ generated::Ticket {{}} }}"
    ));
}

const CAST_ISSUER: &str = r#"
mod issuer {
    pub carry struct Ticket(pub u256)
    pub struct Wrapper(pub Ticket)
    pub struct Plain(pub u256)
    pub fn issue(_ value: u256) -> Ticket { value as Ticket }
}
"#;

#[test]
fn transparent_casts_wrap_carry_structs_only_in_the_defining_module() {
    accepts(&format!(
        "{CAST_ISSUER}\n{}",
        r#"
fn issue(_ value: u256) -> issuer::Ticket { issuer::issue(value) }
fn plain(_ value: u256) -> issuer::Plain { value as issuer::Plain }
"#
    ));
    for (ty, expr) in [
        ("Ticket", "value as issuer::Ticket"),
        ("Ticket", "1 as issuer::Ticket"),
        ("Wrapper", "value as issuer::Wrapper"),
    ] {
        rejects_construction(&format!(
            "{CAST_ISSUER}\nfn wrap(_ value: u256) -> issuer::{ty} {{ {expr} }}"
        ));
    }
}

const CONST_ISSUER: &str = r#"
mod issuer {
    pub carry enum Ticket { Start, End }
    pub struct Carrier<const T: Ticket> {}
    pub type Direct = Carrier<Ticket::Start>
    pub type Braced = Carrier<{ Ticket::Start }>

    pub enum Plain { Start }
    pub struct PlainCarrier<const T: Plain> {}
}
"#;

#[test]
fn unit_enum_const_arguments_require_the_defining_module() {
    accepts(&format!(
        "{CONST_ISSUER}\n{}",
        r#"
type Direct = issuer::Direct
type Braced = issuer::Braced
type Plain = issuer::PlainCarrier<issuer::Plain::Start>
"#
    ));
    for arg in ["issuer::Ticket::Start", "{ issuer::Ticket::Start }"] {
        rejects_construction(&format!(
            "{CONST_ISSUER}\ntype Forged = issuer::Carrier<{arg}>"
        ));
    }
    rejects_construction(&format!(
        "{CONST_ISSUER}\nuse issuer::Ticket::Start\ntype Forged = issuer::Carrier<Start>"
    ));
}
