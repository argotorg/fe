use common::InputDb;
use fe_driver::{DriverDataBase, generation::prepare_file};
use hir::analysis::{
    semantic::{EvalOutcome, GenericSubst, SemConstScalar, SemConstValue, eval_body_owner_const},
    ty::ty_check::BodyOwner,
};
use url::Url;

fn input(source: &str) -> (DriverDataBase, common::file::File) {
    let mut db = DriverDataBase::default();
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap(),
        Some(source.into()),
    );
    (db, file)
}

fn prepare(source: &str) -> Result<DriverDataBase, String> {
    let (db, file) = input(source);
    let result = prepare_file(&db, file)
        .map_err(|e| e.cause)?
        .ok_or_else(|| {
            let diagnostics = db.run_on_top_mod(db.top_mod(file)).format_diags(&db);
            format!("expected generation output database\n{diagnostics}")
        })?;
    assert!(db.generation_inputs().functions(&db).is_empty());
    assert_eq!(file.text(&db).as_str(), source);
    Ok(result)
}

fn prepare_err(source: &str) -> String {
    match prepare(source) {
        Ok(_) => panic!("expected prepare_file to fail, but it succeeded"),
        Err(err) => err,
    }
}

fn prepared_diagnostics(source: &str) -> String {
    let output = prepare(source).expect("the error is in written code");
    output_diagnostics(&output)
}

fn output_diagnostics(output: &DriverDataBase) -> String {
    let url = Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap();
    let file = output.workspace().get(output, &url).unwrap();
    output
        .run_on_top_mod(output.top_mod(file))
        .format_diags(output)
}

fn eval_const_fn_u256(db: &DriverDataBase, fn_name: &str) -> String {
    try_eval_const_fn_u256(db, fn_name).unwrap_or_else(|outcome| {
        panic!("expected Ready for `{fn_name}`, got {outcome}");
    })
}

/// The integer a const function evaluates to, or its unfinished outcome.
fn try_eval_const_fn_u256(db: &DriverDataBase, fn_name: &str) -> Result<String, String> {
    let url = Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap();
    let file = db.workspace().get(db, &url).unwrap();
    let module = db.top_mod(file);
    let function = module
        .all_funcs(db)
        .iter()
        .copied()
        .find(|f| {
            f.name(db)
                .to_opt()
                .is_some_and(|name| name.data(db) == fn_name)
        })
        .unwrap_or_else(|| panic!("missing function `{fn_name}`"));
    let owner = BodyOwner::Func(function, None);
    let outcome = eval_body_owner_const(
        db,
        owner,
        GenericSubst::for_body_owner(db, owner, Vec::new()),
    );
    let EvalOutcome::Ready(value) = outcome else {
        return Err(format!("{outcome:?}"));
    };
    let SemConstValue::Scalar {
        value: SemConstScalar::Int { value },
        ..
    } = value.value(db)
    else {
        panic!("expected Int scalar for `{fn_name}`");
    };
    Ok(value.to_string())
}

#[test]
fn derive_on_demand_in_with_block_for_struct_and_enum() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item, field_count, variant_count}

trait Score {
    const fn score() -> u256
}

trait ItemScore {
    const fn item_score(self) -> u256
}

pub struct Pair {
    pub a: u256,
    pub b: u256,
}

pub enum Choice {
    One,
    Two,
    Three,
}

struct FieldCountScore {}
impl Derive<trait Score> for FieldCountScore {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = field_count(record) as u256
        quote {
            const fn score() -> u256 { 20 + ${n} }
        }
    }
}
impl Derive<trait ItemScore> for FieldCountScore {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = field_count(record) as u256
        quote {
            const fn item_score(self) -> u256 { 30 + ${n} }
        }
    }
}

struct VariantCountScore {}
impl Derive<trait Score> for VariantCountScore {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = variant_count(record) as u256
        quote {
            const fn score() -> u256 { 40 + ${n} }
        }
    }
}

const fn check_type_and_method_calls() -> u256 {
    let p = Pair { a: 1, b: 2 }
    let a = with (FieldCountScore) {
        Pair::score() + p.item_score()
    }
    let b = with (VariantCountScore) {
        Choice::score()
    }
    a + b
}

const fn Helper<T: Score + ItemScore>(_ x: T) -> u256 {
    T::score() + x.item_score()
}

const fn check_generic_bound_delivery() -> u256 {
    let p = Pair { a: 1, b: 2 }
    with (FieldCountScore) {
        Helper(p)
    }
}
"#;
    let output = prepare(source).expect("scoped on-demand derive should succeed");
    // Pair has 2 fields -> score() = 22, item_score() = 32; Choice has 3 variants -> score() = 43.
    // Total = 22 + 32 + 43 = 97.
    assert_eq!(
        eval_const_fn_u256(&output, "check_type_and_method_calls"),
        "97"
    );
    // Helper(p) -> 22 + 32 = 54.
    assert_eq!(
        eval_const_fn_u256(&output, "check_generic_bound_delivery"),
        "54"
    );

    // Each opening retains its selected behavior, and prepared output cannot
    // be submitted as a new authored generation input.
    let url = Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap();
    let output_file = output.workspace().get(&output, &url).unwrap();
    let second_pass_err = prepare_file(&output, output_file)
        .err()
        .expect("second generation pass on output DB must be refused");
    assert!(
        second_pass_err.cause.contains("authored input view"),
        "{}",
        second_pass_err.cause
    );
}

#[test]
fn derive_on_demand_outside_block_and_unparameterized_callee_do_not_leak() {
    let outside_block = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct Pair {
    pub a: u256,
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> u256 { 42 }
        }
    }
}

const fn inside() -> u256 {
    with (Provider) {
        Pair::score()
    }
}

const fn outside() -> u256 {
    Pair::score()
}
"#;

    let callee_body = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct Pair {
    pub a: u256,
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> u256 { 42 }
        }
    }
}

const fn unparameterized_callee() -> u256 {
    Pair::score()
}

const fn caller() -> u256 {
    with (Provider) {
        let a = Pair::score()
        a + unparameterized_callee()
    }
}
"#;
    for source in [outside_block, callee_body] {
        let output = prepare(source).expect("the error is in written code");
        let url = Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap();
        let file = output.workspace().get(&output, &url).unwrap();
        let diagnostics = output
            .run_on_top_mod(output.top_mod(file))
            .format_diags(&output);
        assert!(
            diagnostics.contains("no method named `score` found for struct `Pair`"),
            "{diagnostics}"
        );
    }
}

#[test]
fn closer_wins_over_ordinary_impl_and_nested_with_frames() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item, field_count}

trait Score {
    const fn score(self) -> u256
}

pub struct Pair {
    pub a: u256,
    pub b: u256,
}

impl Score for Pair {
    const fn score(self) -> u256 { 10 }
}

impl Score for Pair as NamedScore {
    const fn score(self) -> u256 { 90 }
}

struct ProviderA {}
impl Derive<trait Score> for ProviderA {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = field_count(record) as u256
        quote {
            const fn score(self) -> u256 { 20 + ${n} }
        }
    }
}

struct ProviderB {}
impl Derive<trait Score> for ProviderB {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = field_count(record) as u256
        quote {
            const fn score(self) -> u256 { 100 + ${n} }
        }
    }
}

const fn ordinary_then_scoped_then_restored() -> u256 {
    let p = Pair { a: 1, b: 2 }
    let before = p.score()
    let during = with (ProviderA) {
        p.score()
    }
    let after = p.score()
    before * 10000 + during * 100 + after
}

const fn nested_named_and_providers() -> u256 {
    let p = Pair { a: 1, b: 2 }
    let a = with (NamedScore) {
        let outer_named = p.score()
        let inner_prov = with (ProviderA) {
            p.score()
        }
        let restored_named = p.score()
        outer_named + inner_prov + restored_named
    }
    let b = with (ProviderA) {
        let outer_prov = p.score()
        let inner_named = with (NamedScore) {
            p.score()
        }
        let inner_prov_b = with (ProviderB) {
            p.score()
        }
        let restored_prov = p.score()
        outer_prov + inner_named + inner_prov_b + restored_prov
    }
    a * 1000 + b
}
"#;
    let output = prepare(source).expect("closer-wins scoped derive should succeed");
    // before = 10; during = 22; after = 10 -> 102210
    assert_eq!(
        eval_const_fn_u256(&output, "ordinary_then_scoped_then_restored"),
        "102210"
    );
    // a = 90 + 22 + 90 = 202
    // b = 22 + 90 + 102 + 22 = 236
    // a * 1000 + b = 202236
    assert_eq!(
        eval_const_fn_u256(&output, "nested_named_and_providers"),
        "202236"
    );
}

#[test]
fn same_header_ambiguity_and_foreign_trait_refuse_before_provider_ctfe() {
    let provider_and_named = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct Pair {}

impl Score for Pair as NamedScore {
    const fn score() -> u256 { 90 }
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote {
            const fn score() -> u256 { ${fault} }
        }
    }
}

const fn conflict() -> u256 {
    with (Provider, NamedScore) {
        Pair::score()
    }
}
"#;
    let rendered = prepare_err(provider_and_named);
    assert!(
        rendered
            .contains("one `with` header gives a derive provider and a choice for the same trait")
            && !rendered.contains("division by zero"),
        "{rendered}"
    );

    let two_providers = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct Pair {}

struct ProviderA {}
impl Derive<trait Score> for ProviderA {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote { const fn score() -> u256 { ${fault} } }
    }
}

struct ProviderB {}
impl Derive<trait Score> for ProviderB {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn score() -> u256 { 2 } }
    }
}

const fn conflict() -> u256 {
    with (ProviderA, ProviderB) {
        Pair::score()
    }
}
"#;
    for source in [
        two_providers.to_owned(),
        two_providers.replace("ProviderA, ProviderB", "ProviderB, ProviderA"),
    ] {
        let rendered2 = prepare_err(&source);
        assert!(
            rendered2.contains("one `with` header gives two derive providers for the same trait")
                && !rendered2.contains("division by zero"),
            "{rendered2}"
        );
    }

    let protected_scoped = r#"
use core::default::Default
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub struct Pair {}

struct Provider {}
impl Derive<trait Default> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let _ = 1 / zero
        quote {
            fn default() -> Self { Pair {} }
        }
    }
}

fn forbidden() -> Pair {
    with (Provider) {
        Pair::default()
    }
}
"#;
    let rendered3 = prepare_err(protected_scoped);
    assert!(
        rendered3.contains("a scoped derive supports traits of the same package; for a trait of another package, write a header")
            && !rendered3.contains("division by zero"),
        "{rendered3}"
    );
}

#[test]
fn preflight_admission_refuses_false_provider_and_ill_formed_nominals_before_ctfe() {
    let false_provider_cond = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct Pair {}

struct BadProvider {}
impl Derive<trait Score> for BadProvider where false {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote {
            const fn score() -> u256 { ${fault} }
        }
    }
}

const fn run() -> u256 {
    with (BadProvider) {
        Pair::score()
    }
}
"#;
    let err = prepare_err(false_provider_cond);
    assert!(
        err.contains("provider application not admitted")
            && err.contains("const where predicate failed")
            && !err.contains("division by zero"),
        "{err}"
    );

    let ill_formed_provider_nominal = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct Pair {}

struct BadProvider where false {}
impl Derive<trait Score> for BadProvider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote {
            const fn score() -> u256 { ${fault} }
        }
    }
}

const fn run() -> u256 {
    with (BadProvider) {
        Pair::score()
    }
}
"#;
    let err2 = prepare_err(ill_formed_provider_nominal);
    assert!(
        err2.contains("const where predicate failed")
            && err2.contains("BadProvider")
            && !err2.contains("division by zero"),
        "{err2}"
    );

    let ill_formed_target_nominal = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct BadTarget where false {}

struct FaultingProvider {}
impl Derive<trait Score> for FaultingProvider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote {
            const fn score() -> u256 { ${fault} }
        }
    }
}

const fn run() -> u256 {
    with (FaultingProvider) {
        BadTarget::score()
    }
}
"#;
    let err3 = prepare_err(ill_formed_target_nominal);
    assert!(
        err3.contains("const where predicate failed")
            && err3.contains("BadTarget")
            && !err3.contains("division by zero"),
        "{err3}"
    );

    let generic_target = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

struct FaultingProvider {}
impl Derive<trait Score> for FaultingProvider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote {
            const fn score() -> u256 { ${fault} }
        }
    }
}

const fn generic_caller<T>(_ x: T) -> u256 {
    with (FaultingProvider) {
        T::score()
    }
}
"#;
    let err4 = prepare_err(generic_target);
    assert!(
        err4.contains("scoped derive requires a concrete authored record")
            && !err4.contains("division by zero"),
        "{err4}"
    );
}

#[test]
fn written_types_refuse_provider_choices_while_ordinary_layout_stays_valid() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> usize
}

pub struct Pair {}

impl Score for Pair {
    const fn score() -> usize { 2 }
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> usize { 4 }
        }
    }
}

const fn array_len_under_provider() -> usize {
    with (Provider) {
        let xs: [u256; Pair::score()] = [0; 2]
        Pair::score()
    }
}
"#;
    let err = prepared_diagnostics(source);
    assert!(
        err.contains("8-0138") && err.contains("this written type reads a chosen implementation"),
        "{err}"
    );
    let ordinary = source.replace("with (Provider) {", "{");
    let (db, file) = input(&ordinary);
    assert!(prepare_file(&db, file).unwrap().is_none());
    let diagnostics = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !diagnostics.has_errors(&db),
        "ordinary layout must remain valid"
    );
    assert_eq!(eval_const_fn_u256(&db, "array_len_under_provider"), "2");
}

#[test]
fn non_derivable_targets_under_with_provider_refuse_instead_of_falling_back() {
    let primitive_method = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score(self) -> u256
}

impl Score for u256 {
    const fn score(self) -> u256 { 10 }
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote {
            const fn score(self) -> u256 { ${fault} }
        }
    }
}

const fn run() -> u256 {
    let x: u256 = 5
    with (Provider) {
        x.score()
    }
}
"#;
    let err1 = prepare_err(primitive_method);
    assert!(
        err1.contains("scoped derive requires a concrete authored record")
            && !err1.contains("division by zero"),
        "{err1}"
    );

    let primitive_bound_call = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score(self) -> u256
}

impl Score for u256 {
    const fn score(self) -> u256 { 10 }
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score(self) -> u256 { 42 }
        }
    }
}

const fn score_of<T: Score>(_ x: T) -> u256 {
    x.score()
}

const fn run() -> u256 {
    let x: u256 = 5
    with (Provider) {
        score_of(x)
    }
}
"#;
    let err2 = prepare_err(primitive_bound_call);
    assert!(
        err2.contains("scoped derive requires a concrete authored record"),
        "{err2}"
    );

    let generic_bound_fallback = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score(self) -> u256
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score(self) -> u256 { 42 }
        }
    }
}

const fn generic_caller<T: Score>(_ x: T) -> u256 {
    with (Provider) {
        x.score()
    }
}
"#;
    let err4 = prepare_err(generic_bound_fallback);
    assert!(
        err4.contains("scoped derive requires a concrete authored record"),
        "{err4}"
    );
}

#[test]
fn unmaterialized_scoped_derive_demand_fails_closed() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score(self) -> u256
}

pub struct Pair {
    pub a: u256,
}

impl Score for Pair {
    const fn score(self) -> u256 { 10 }
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score(self) -> u256 { 42 }
        }
    }
}

const fn run() -> u256 {
    let p = Pair { a: 1 }
    with (Provider) {
        p.score()
    }
}
"#;
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///unmaterialized_scoped_derive.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_owned()));
    let top_mod = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| func.name(&db).to_opt().map(|id| id.data(&db).as_str()) == Some("run"))
        .expect("expected `run` function");
    let (diags, typed) = hir::analysis::ty::ty_check::check_func_body(&db, func);
    assert!(
        typed
            .generation_demands()
            .iter()
            .any(|request| request.demand.is_ok()),
        "raw checking must preserve the actual preparation request"
    );
    assert!(
        diags.iter().any(|diag| matches!(
            diag,
            hir::analysis::ty::diagnostics::FuncBodyDiag::Body(
                hir::analysis::ty::diagnostics::BodyDiag::CompileTimePhase { message, .. }
            ) if message.contains("prepared generated implementation")
        )),
        "expected unfulfilled scoped derive diagnostic when checking without prepare_file, got: {diags:#?}"
    );

    let pass2_generated_demand = r#"
use core::derive::{Derive, DeriveInherent}
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> u256
}

pub struct Seed {}

pub struct LateTarget {}

impl Score for LateTarget {
    const fn score() -> u256 { 10 }
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> u256 { 42 }
        }
    }
}

struct GenFn {}
impl DeriveInherent for GenFn {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn late_caller() -> u256 {
                with (Provider) {
                    LateTarget::score()
                }
            }
        }
    }
}

pub struct Trigger {
    pub seed: Seed,
}
impl Trigger with (GenFn)
"#;
    let err = prepare_err(pass2_generated_demand);
    assert!(
        err.contains("generated output admission failed")
            && err.contains("generated openings need a portable generated-owner identity"),
        "{err}"
    );
}

#[test]
fn scoped_derive_demands_in_contract_and_assoc_const_bodies_are_materialized() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item, field_count}

trait Score {
    const fn score() -> u256
}

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = field_count(record) as u256
        quote {
            const fn score() -> u256 { 100 + ${n} }
        }
    }
}

pub struct InImplConst {
    pub a: u256,
}

pub struct InImplTraitConst {
    pub a: u256,
    pub b: u256,
}

pub struct InContractRecv {
    pub a: u256,
    pub b: u256,
    pub c: u256,
}

pub struct Holder {}

impl Holder {
    const C: u256 = with (Provider) {
        InImplConst::score()
    }
}

trait HasConst {
    const TC: u256
}

impl HasConst for Holder {
    const TC: u256 = with (Provider) {
        InImplTraitConst::score()
    }
}

msg AppMsg {
    #[selector = 0x01]
    Ping -> u256,
}

pub contract App {
    recv AppMsg {
        Ping -> u256 {
            with (Provider) {
                InContractRecv::score()
            }
        }
    }
}

const fn total() -> u256 {
    Holder::C + <Holder as HasConst>::TC
}
"#;
    let output = prepare(source).expect("contract and assoc-const scoped derive should succeed");
    let url = Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap();
    let file = output.workspace().get(&output, &url).unwrap();
    let top_mod = output.top_mod(file);
    use hir::span::LazySpan;
    let contract_target = top_mod
        .all_structs(&output)
        .iter()
        .copied()
        .find(|record| {
            record
                .name(&output)
                .to_opt()
                .is_some_and(|name| name.data(&output) == "InContractRecv")
        })
        .expect("the authored contract target exists");
    let target_range = contract_target.span().resolve(&output).unwrap().range;
    assert!(
        output
            .generation_inputs()
            .requests(&output)
            .iter()
            .any(
                |request| request.scoped_impl.as_ref().is_some_and(|scoped| scoped
                    .demand
                    .target
                    .target_file
                    == url
                    && scoped.demand.target.target_range == target_range)
            ),
        "contract receive preparation must retain its exact target declaration"
    );

    assert_eq!(eval_const_fn_u256(&output, "total"), "203");
}

#[test]
fn scoped_derive_selection_name_avoids_module_delimiter_collision() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item, field_count}

pub trait Score {
    const fn score() -> u256
}

pub struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = field_count(record) as u256
        quote {
            const fn score() -> u256 { 10 + ${n} }
        }
    }
}

pub struct a_Pair {
    pub x: u256,
}

mod a {
    pub struct Pair {
        pub x: u256,
        pub y: u256,
    }
}

const fn check_both() -> u256 {
    with (Provider) {
        a_Pair::score() * 100 + a::Pair::score()
    }
}
"#;
    let output = prepare(source).expect("distinct module paths should not collide");
    assert_eq!(eval_const_fn_u256(&output, "check_both"), "1112");
}

/// Scoped requests over instances of a generic record were refused ("scoped
/// derive cannot yet preserve concrete generic target arguments") until frozen
/// demands carried the target's arguments. Each instance is now its own
/// implementation, and a field-type splice is that instance's field type.
#[test]
fn scoped_derive_preserves_private_producer_helper_and_generic_target_arguments() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Value { const fn value() -> u256 }
struct Pair {}
mod author {
    use super::Value
    use core::derive::Derive
    use core::meta::{Code, Item, Record}
    const fn helper() -> u256 { 7 }
    pub struct Provider {}
    impl Derive<trait Value> for Provider {
        const fn derive(_ record: Record) -> Code<Item> {
            quote { const fn value() -> u256 { helper() } }
        }
    }
}
const fn helper() -> u256 { 99 }
const fn observe() -> u256 {
    with (author::Provider) { Pair::value() }
}
"#;
    let output = prepare(source).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "observe"), "7");
    let both = source
        .replace("struct Pair {}", "struct Box<T> { value: T }")
        .replace(
            "Pair::value()",
            "<Box<u8> as Value>::value() * 100 + <Box<u256> as Value>::value()",
        );
    let output = prepare(&both).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "observe"), "707");

    // The instance's field type reaches the generated body: 255 + 1 fits
    // `u256` but overflows `u8`. (A literal's range is not checked against a
    // narrower type, so the arithmetic is the discriminator.)
    let typed = both
        .replace(
            "    use core::meta::{Code, Item, Record}\n    const fn helper",
            "    use core::meta::{Code, Item, Record, field, field_type}\n    const fn helper",
        )
        .replace(
            "            quote { const fn value() -> u256 { helper() } }",
            "            let ty = field_type(field(record, 0))\n            quote { const fn value() -> u256 { let v: ${ty} = 255\n                let w = v + 1\n                w as u256 + helper() } }",
        );
    assert_ne!(typed, both);
    let wide = typed.replace("<Box<u8> as Value>::value() * 100 + ", "");
    let output = prepare(&wide).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "observe"), "263");
    let narrow = typed.replace(" + <Box<u256> as Value>::value()", "");
    let output = prepare(&narrow).unwrap();
    let outcome = try_eval_const_fn_u256(&output, "observe");
    assert!(
        outcome.is_err(),
        "`Box<u8>` must overflow at 255 + 1, got {outcome:?}"
    );
}

/// A scoped provider may be a generic type applied to arguments. Which
/// application a `with` block names is decided where the block is written:
/// the request is identified by the binding, so two applications of one
/// generic provider in one function stay two implementations, also when they
/// are named through aliases.
#[test]
fn scoped_derive_admits_generic_provider_applications() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Value { const fn value() -> u256 }
struct Pair {}
struct Provider<T> {}
impl Derive<trait Value> for Provider<u8> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn value() -> u256 { 1 } }
    }
}
impl Derive<trait Value> for Provider<u256> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn value() -> u256 { 2 } }
    }
}
type P8 = Provider<u8>
type P256 = Provider<u256>
const fn observe() -> u256 {
    with (P8) { Pair::value() } * 100 + with (P256) { Pair::value() }
}
const fn spelled() -> u256 {
    with (Provider<u256>) { Pair::value() } * 100 + with (Provider<u8>) { Pair::value() }
}
struct Scaled<const K: u256> {}
impl<const K: u256> Derive<trait Value> for Scaled<K> {
    const fn derive(_ record: Record) -> Code<Item> {
        let k = K
        quote { const fn value() -> u256 { ${k} } }
    }
}
const fn scaled() -> u256 {
    with (Scaled<10>) { Pair::value() } * 100 + with (Scaled<20>) { Pair::value() }
}
"#;
    let output = prepare(source).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "observe"), "102");
    assert_eq!(eval_const_fn_u256(&output, "spelled"), "201");
    assert_eq!(eval_const_fn_u256(&output, "scaled"), "1020");
}

#[test]
fn quoted_members_do_not_capture_provider_impl_parameters() {
    let prelude = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Value { const fn value() -> u256 }
struct Pair {}
"#;
    let constants = r#"struct Provider<const K: u256> {}
impl<const K: u256> Derive<trait Value> for Provider<K> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn value() -> u256 { K } }
    }
}
"#;
    let types = r#"struct Provider<T> {}
impl<T> Derive<trait Value> for Provider<T> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn value() -> u256 {
                let _: Option<T> = Option::None
                7
            }
        }
    }
}
"#;
    for (provider, arg, parameter) in [(constants, "7", "K"), (types, "u8", "T")] {
        for request in [
            format!("impl Value for Pair with (Provider<{arg}>)"),
            format!("const fn result() -> u256 {{ with (Provider<{arg}>) {{ Pair::value() }} }}"),
        ] {
            let source = format!("{prelude}{provider}{request}");
            let (db, file) = input(&source);
            let diagnostics = match prepare_file(&db, file) {
                Err(error) => error.cause,
                Ok(Some(output)) => output
                    .run_on_top_mod(output.top_mod(file))
                    .format_diags(&output),
                Ok(None) => panic!("expected generation in {request}"),
            };
            assert!(
                diagnostics.contains(&format!("`{parameter}`"))
                    && (diagnostics.contains("undefined") || diagnostics.contains("is not found")),
                "{request}: {diagnostics}"
            );
        }
    }

    let shadowed = format!(
        "{prelude}\nconst K: u256 = 1\n{constants}\nimpl Value for Pair with (Provider<7>)\nconst fn result() -> u256 {{ Pair::value() }}\n"
    );
    let output = prepare(&shadowed).unwrap();
    assert!(output_diagnostics(&output).is_empty());
    assert_eq!(eval_const_fn_u256(&output, "result"), "1");

    let scoped = format!(
        "{prelude}\nconst K: u256 = 1\n{constants}\nconst fn result() -> u256 {{ with (Provider<7>) {{ Pair::value() }} }}\n"
    );
    let output = prepare(&scoped).unwrap();
    assert!(output_diagnostics(&output).is_empty());
    assert_eq!(eval_const_fn_u256(&output, "result"), "1");
}

#[test]
fn scoped_provider_supplies_prerequisite_of_a_named_implementation() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Item, Record, field_count}

trait Arity { const fn arity() -> usize }
trait Report { const fn report() -> usize }
struct Pair { a: u256, b: u256 }
struct Box<T> { value: T }

struct CountFields {}
impl Derive<trait Arity> for CountFields {
    const fn derive(_ record: Record) -> Code<Item> {
        let fields = field_count(record)
        quote { const fn arity() -> usize { ${fields} } }
    }
}
impl<T: Arity> Report for Box<T> as Fancy {
    const fn report() -> usize { T::arity() + 1 }
}

const fn nested() -> usize {
    with (CountFields) { with (Fancy) { <Box<Pair> as Report>::report() } }
}
const fn listed() -> usize {
    with (CountFields, Fancy) { <Box<Pair> as Report>::report() }
}
"#;
    let output = prepare(source).unwrap();
    assert!(output_diagnostics(&output).is_empty());
    for function in ["nested", "listed"] {
        assert_eq!(eval_const_fn_u256(&output, function), "3");
    }
}

#[test]
fn scoped_derive_refuses_associated_effect_rows_before_running_the_provider() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}

trait WithRow {
    uses Row
    const fn value() -> u256
}
struct Pair {}
struct Provider {}
impl Derive<trait WithRow> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault: u256 = 1 / zero
        quote { const fn value() -> u256 { ${fault} } }
    }
}
const fn result() -> u256 { with (Provider) { Pair::value() } }
"#;
    let cause = prepare_err(source);
    assert!(cause.contains("without associated outputs"), "{cause}");
    assert!(!cause.contains("division by zero"), "{cause}");
}

/// A type-generic provider applied to a concrete argument, and a constant
/// generic provider applied through an alias.
#[test]
fn scoped_derive_admits_applications_through_type_and_constant_arguments() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Report { const fn weight() -> u256 }
struct Pair {}
struct Weighted<T> {}
impl<T> Derive<trait Report> for Weighted<T> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn weight() -> u256 { 7 } }
    }
}
struct Scaled<const K: u256> {}
impl<const K: u256> Derive<trait Report> for Scaled<K> {
    const fn derive(_ record: Record) -> Code<Item> {
        let k = K
        quote { const fn weight() -> u256 { ${k} } }
    }
}
type Ten = Scaled<10>
const fn concrete() -> u256 { with (Weighted<u8>) { Pair::weight() } }
const fn aliased() -> u256 { with (Ten) { Pair::weight() } }
"#;
    let output = prepare(source).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "concrete"), "7");
    assert_eq!(eval_const_fn_u256(&output, "aliased"), "10");
}

/// The provider application and the target's arguments are independent
/// parts of one request: each instance of a generic record gets the output of
/// the application named for it, and the provider sees that instance.
#[test]
fn scoped_derive_combines_generic_provider_and_generic_target() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Item, Record, field, field_type}
trait Value { const fn value() -> u256 }
struct Box<T> { value: T }
struct Scaled<const K: u256> {}
impl<const K: u256> Derive<trait Value> for Scaled<K> {
    const fn derive(_ record: Record) -> Code<Item> {
        let k = K
        let ty = field_type(field(record, 0))
        quote { const fn value() -> u256 { let v: ${ty} = 255
            v as u256 + ${k} } }
    }
}
const fn observe() -> u256 {
    with (Scaled<10>) { <Box<u8> as Value>::value() } * 1000
        + with (Scaled<20>) { <Box<u256> as Value>::value() }
}
"#;
    let output = prepare(source).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "observe"), "265275");
}

/// A generic provider keeps the private helpers of the module that wrote it.
#[test]
fn scoped_generic_provider_keeps_its_producer_helpers() {
    let source = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Value { const fn value() -> u256 }
struct Pair {}
mod author {
    use super::Value
    use core::derive::Derive
    use core::meta::{Code, Item, Record}
    const fn helper() -> u256 { 7 }
    pub struct Scaled<const K: u256> {}
    impl<const K: u256> Derive<trait Value> for Scaled<K> {
        const fn derive(_ record: Record) -> Code<Item> {
            let k = K * helper()
            quote { const fn value() -> u256 { ${k} + helper() } }
        }
    }
}
const fn helper() -> u256 { 99 }
const fn observe() -> u256 {
    with (author::Scaled<3>) { Pair::value() }
}
"#;
    let output = prepare(source).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "observe"), "28");
}

/// An application that has no provider implementation, or whose bound fails,
/// is refused where it is written, as an explicit header is.
#[test]
fn scoped_derive_refuses_unadmitted_generic_provider_applications() {
    let header = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Value { const fn value() -> u256 }
struct Pair {}
struct Provider<T> {}
impl Derive<trait Value> for Provider<u8> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn value() -> u256 { 1 } }
    }
}
"#;
    // `Provider<u16>` has no `Derive` implementation, so the block is not a
    // provider opening at all and ordinary checking refuses it.
    let missing =
        format!("{header}const fn run() -> u256 {{ with (Provider<u16>) {{ Pair::value() }} }}\n");
    let (db, file) = input(&missing);
    assert!(
        db.run_on_top_mod(db.top_mod(file)).has_errors(&db),
        "an unadmitted application must be refused"
    );

    let bounded = r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Value { const fn value() -> u256 }
trait Wide {}
impl Wide for u256 {}
struct Pair {}
struct Provider<T> {}
impl<T: Wide> Derive<trait Value> for Provider<T> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn value() -> u256 { 1 } }
    }
}
const fn good() -> u256 { with (Provider<u256>) { Pair::value() } }
"#;
    let output = prepare(bounded).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "good"), "1");
    let bad = prepare_err(&format!(
        "{bounded}const fn bad() -> u256 {{ with (Provider<u8>) {{ Pair::value() }} }}\n"
    ));
    assert!(
        bad.contains("Provider<u8>") && bad.contains("Derive<trait Value>"),
        "{bad}"
    );
}

/// A provider application that names a type parameter of the enclosing
/// function is not ground; it is refused with the provider's own message and
/// is not mistaken for an application of the parameter's instances.
#[test]
fn scoped_derive_refuses_generic_provider_over_an_enclosing_parameter() {
    let cause = prepare_err(
        r#"use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Value { const fn value() -> u256 }
struct Pair {}
struct Provider<T> {}
impl<T> Derive<trait Value> for Provider<T> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn value() -> u256 { 1 } }
    }
}
fn run<T>() -> u256 { with (Provider<T>) { Pair::value() } }
"#,
    );
    assert!(cause.contains("concrete provider type"), "{cause}");
}

#[test]
fn ordinary_named_choice_does_not_require_generation() {
    let (db, file) = input(
        r#"
trait Score { const fn score() -> u256 }
struct Pair {}
impl Score for Pair as Named { const fn score() -> u256 { 7 } }
const fn run() -> u256 { with (Named) { Pair::score() } }
"#,
    );
    assert!(prepare_file(&db, file).unwrap().is_none());
}

const RULE: &str = "what generation produces in its own package is not visible to it";

#[test]
fn provider_cannot_open_another_providers_implementation() {
    let cause = prepare_err(
        r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
trait Seed { const fn seed() -> u256 }
struct Pair {}
struct Token {}
struct A {}
struct B {}
impl Derive<trait Score> for A {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = helper()
        quote { const fn score() -> u256 { ${n} } }
    }
}
const fn helper() -> u256 { with (B) { Token::seed() } }
impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> u256 { 42 } }
    }
}
const fn run() -> u256 { with (A) { Pair::score() } }
"#,
    );
    assert!(cause.contains(RULE), "{cause}");
}

#[test]
fn provider_cannot_read_a_constant_that_opens_an_implementation() {
    let cause = prepare_err(
        r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
trait Seed { const fn seed() -> u256 }
struct Pair {}
struct Token {}
struct A {}
struct B {}
impl Derive<trait Score> for A {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = SEEDED
        quote { const fn score() -> u256 { ${n} } }
    }
}
const SEEDED: u256 = with (B) { Token::seed() }
impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> u256 { 42 } }
    }
}
const fn run() -> u256 { with (A) { Pair::score() } }
"#,
    );
    assert!(cause.contains(RULE), "{cause}");
}

#[test]
fn providers_share_a_value_through_an_ordinary_helper() {
    let output = prepare(
        r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
trait Seed { const fn seed() -> u256 }
struct Pair {}
struct Token {}
struct A {}
struct B {}
const fn shared() -> u256 { 42 }
impl Derive<trait Score> for A {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = shared()
        quote { const fn score() -> u256 { ${n} } }
    }
}
impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = shared()
        quote { const fn seed() -> u256 { ${n} } }
    }
}
const fn run() -> u256 { with (A) { Pair::score() } + with (B) { Token::seed() } }
"#,
    )
    .expect("providers that share an authored helper prepare in one round");
    assert_eq!(eval_const_fn_u256(&output, "run"), "84");
}

#[test]
fn self_opening_provider_is_refused_before_it_executes() {
    let cause = prepare_err(
        r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
struct Pair {}
struct A {}
impl Derive<trait Score> for A {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = with (A) { Pair::score() }
        let zero: u256 = 0
        let fault = 1 / zero
        quote { const fn score() -> u256 { ${n} + ${fault} } }
    }
}
const fn run() -> u256 { with (A) { Pair::score() } }
"#,
    );
    assert!(cause.contains(RULE), "{cause}");
    assert!(!cause.contains("division by zero"), "{cause}");
}

#[test]
fn dependent_provider_is_refused_before_it_executes() {
    let cause = prepare_err(
        r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
trait Value { const fn value() -> u256 }
struct Pair {}
struct Out {}
struct A {}
struct B {}
impl Derive<trait Score> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn score() -> u256 { missing_generated_value } }
    }
}
impl Derive<trait Value> for A {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = with (B) { Pair::score() }
        let zero: u256 = 0
        let fault = 1 / zero
        quote { const fn value() -> u256 { ${n} + ${fault} } }
    }
}
const fn run() -> u256 { with (A) { Out::value() } }
"#,
    );
    assert!(cause.contains(RULE), "{cause}");
    assert!(!cause.contains("division by zero"), "{cause}");
}

#[test]
fn record_literals_in_with_are_effect_values_and_only_type_paths_open_providers() {
    // `Provider` implements `Derive<trait Score>` and is also an effect type.
    // `Pair` implements `Score` itself; `Bare` does not.
    let prelude = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
struct Pair {}
impl Score for Pair { const fn score() -> u256 { 100 } }
struct Bare {}
struct Provider { n: u256 }
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn score() -> u256 { 42 } }
    }
}
fn needs_eff() -> u256 uses (e: Provider) { e.n }
fn wants_score<T: Score>(_ x: T) {}
"#;
    // A record literal is an ordinary value supplying an effect, with or
    // without fields. It opens no provider, so the written implementation
    // answers the goal and no generation takes place.
    let literal = format!(
        "{prelude}const fn run() -> u256 {{ with (Provider {{ n: 7 }}) {{ Pair::score() }} }}\n\
         fn effect() -> u256 {{ with (Provider {{ n: 42 }}) {{ needs_eff() }} }}\n"
    );
    let (db, file) = input(&literal);
    assert!(prepare_file(&db, file).unwrap().is_none());
    let diagnostics = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !diagnostics.has_errors(&db),
        "{}",
        diagnostics.format_diags(&db)
    );
    assert_eq!(eval_const_fn_u256(&db, "run"), "100");

    // A goal that only the provider could satisfy stays unsatisfied inside
    // `with (Provider { .. })`, with the ordinary diagnostic and no
    // generation.
    let unsatisfied = format!(
        "{prelude}fn run() {{ with (Provider {{ n: 7 }}) {{ wants_score(Bare {{}}) }} }}\n"
    );
    let (db, file) = input(&unsatisfied);
    assert!(prepare_file(&db, file).unwrap().is_none());
    let diagnostics = db.run_on_top_mod(db.top_mod(file)).format_diags(&db);
    assert!(diagnostics.contains("trait bound"), "{diagnostics}");
    assert!(!diagnostics.contains("provider"), "{diagnostics}");

    // The type path names the provider: the same goal is answered by it.
    let opened =
        format!("{prelude}const fn run() -> u256 {{ with (Provider) {{ Bare::score() }} }}\n");
    let output = prepare(&opened).unwrap();
    assert_eq!(output_diagnostics(&output), "");
    assert_eq!(eval_const_fn_u256(&output, "run"), "42");

    // A local binding named like the type still shadows it.
    let shadowed = format!(
        "{prelude}const fn local(_ Provider: ()) -> u256 {{ with (Provider) {{ Pair::score() }} }}\n\
         const fn run() -> u256 {{ local(()) }}\n"
    );
    let (db, file) = input(&shadowed);
    assert!(prepare_file(&db, file).unwrap().is_none());
    assert_eq!(eval_const_fn_u256(&db, "run"), "100");
}

#[test]
fn scoped_generation_in_static_assert_uses_its_checked_body_owner() {
    let output = prepare(
        r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
struct Pair {}
impl Score for Pair { const fn score() -> u256 { 100 } }
struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn score() -> u256 { 42 } }
    }
}
static_assert(with (Provider) { Pair::score() == 42 })
"#,
    )
    .expect("static assertions must rebind the same checked opening as preparation");
    assert!(
        output
            .generation_inputs()
            .requests(&output)
            .iter()
            .any(|request| request.scoped_impl.is_some())
    );
}

#[test]
fn provider_condition_cannot_wait_for_a_generated_implementation() {
    let source = r#"use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> usize }
trait Seed { const fn seed() -> usize }
pub struct Pair {}
pub struct Token {}
struct B {}
impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> usize { 42 } }
    }
}
struct A {}
impl Derive<trait Score> for A where { with (B) { Token::seed() == 42 } } {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: usize = 0
        let fault = 1 / zero
        quote { const fn score() -> usize { ${fault} } }
    }
}
const fn run() -> usize { with (A) { Pair::score() } }
"#;
    let error = prepare_err(source);
    assert!(
        error.contains("decides whether the provider applies") && error.contains(RULE),
        "{error}"
    );
    assert!(!error.contains("division by zero"), "{error}");
    let false_condition = source.replace("Token::seed() == 42", "Token::seed() == 41");
    let error = prepare_err(&false_condition);
    assert!(
        error.contains("decides whether the provider applies") && error.contains(RULE),
        "{error}"
    );
    assert!(!error.contains("division by zero"), "{error}");
}

#[test]
fn provider_condition_prepares_prerequisites_of_the_helpers_it_calls() {
    // The generated prerequisite is opened inside helpers that the provider's
    // condition calls. A provider runs against authored text only, so its
    // condition cannot wait for the prerequisite: the program is refused with
    // the rule whatever the order of the declarations, with the use declared
    // before or after its helpers, and whether the condition holds or not.
    let template = r#"use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> usize }
trait Seed { const fn seed() -> usize }
pub struct Pair {}
pub struct Token {}
struct B {}
impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> usize { 42 } }
    }
}
struct A {}
impl Derive<trait Score> for A where { condition() } {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn score() -> usize { 42 } }
    }
}
const fn run() -> usize { with (A) { Pair::score() } }
const fn condition() -> bool { inner() }
const fn inner() -> bool { with (B) { Token::seed() == 42 } }
"#;
    let run = "const fn run() -> usize { with (A) { Pair::score() } }\n";
    let helpers = "const fn condition() -> bool { inner() }\nconst fn inner() -> bool { with (B) { Token::seed() == 42 } }\n";
    for source in [
        template.to_owned(),
        template
            .replace(run, "")
            .replace(helpers, &format!("{helpers}{run}")),
        // The condition is the target type's rather than the provider's.
        template
            .replace(
                "pub struct Pair {}",
                "pub struct Pair where { condition() } {}",
            )
            .replace("for A where { condition() }", "for A"),
    ] {
        let error = prepare_err(&source);
        assert!(
            error.contains("decides whether the provider applies") && error.contains(RULE),
            "{error}"
        );
        let false_condition = source.replace("Token::seed() == 42", "Token::seed() == 41");
        let error = prepare_err(&false_condition);
        assert!(
            error.contains("decides whether the provider applies") && error.contains(RULE),
            "{error}"
        );
    }
}

#[test]
fn scoped_provider_type_respects_lexical_value_shadowing() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
pub struct Pair {}
impl Score for Pair { const fn score() -> u256 { 100 } }
struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ r: Record) -> Code<Item> {
        quote { const fn score() -> u256 { 42 } }
    }
}
const fn local(_ Provider: ()) -> u256 { let Provider = ()
    with (Provider) { Pair::score() }
}
const fn run() -> u256 { local(()) }
const fn parameter(_ Provider: ()) -> u256 { with (Provider) { Pair::score() } }
const fn parameter_run() -> u256 { parameter(()) }
"#;
    let (db, file) = input(source);
    assert!(prepare_file(&db, file).unwrap().is_none());
    assert_eq!(eval_const_fn_u256(&db, "run"), "100");
    assert_eq!(eval_const_fn_u256(&db, "parameter_run"), "100");
    // A bare name matching an existing struct is a constructor pattern, not
    // a new binding. The parameter supplies a lawful value binding so the
    // nested let can exercise local rebinding of the same provider spelling.
    let source = source
        .replace(
            "const fn local(_ Provider: ())",
            "const fn local(_ unused: ())",
        )
        .replace("let Provider = ()", "let other = ()");
    let output = prepare(&source).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "run"), "42");
}

#[test]
fn scoped_provider_alias_requires_its_own_visibility() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
pub struct Pair {}
mod author {
    use super::Score
    use core::derive::Derive
    use core::meta::{Record, Code, Item}
    pub struct Provider {}
    type Alias = Provider
    impl Derive<trait Score> for Provider {
        const fn derive(_ r: Record) -> Code<Item> {
            quote { const fn score() -> u256 { 42 } }
        }
    }
}
const fn run() -> u256 { with (author::Alias) { Pair::score() } }
"#;
    let error = prepare_err(source);
    assert!(error.contains("provider path is not visible"), "{error}");
    let output = prepare(&source.replace("type Alias", "pub type Alias")).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "run"), "42");
}

#[test]
fn scoped_external_target_is_refused_before_provider_execution() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ r: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote { const fn score() -> u256 { ${fault} } }
    }
}
const fn run() -> u256 { with (Provider) { core::iter::Identity<u256>::score() } }
"#;
    let error = prepare_err(source);
    assert!(
        error.contains("target declared in the requesting ingot"),
        "{error}"
    );
    assert!(!error.contains("division by zero"), "{error}");
}

#[test]
fn ordinary_choice_in_an_ingot_does_not_trigger_standalone_generation_restriction() {
    let mut db = DriverDataBase::default();
    db.workspace().touch(
        &mut db,
        Url::parse("file:///tmp/ordinary-choice-ingot/fe.toml").unwrap(),
        Some("[ingot]\nname = \"ordinary-choice\"\nversion = \"0.1.0\"\n".into()),
    );
    let file = db.workspace().touch(
        &mut db,
        Url::parse("file:///tmp/ordinary-choice-ingot/src/lib.fe").unwrap(),
        Some(
            r#"
trait Score { const fn score() -> u256 }
struct Pair {}
impl Score for Pair as Named { const fn score() -> u256 { 7 } }
const fn run() -> u256 { with (Named) { Pair::score() } }
"#
            .into(),
        ),
    );
    assert_eq!(
        file.containing_ingot(&db).unwrap().kind(&db),
        common::ingot::IngotKind::Local
    );
    assert!(prepare_file(&db, file).unwrap().is_none());
    assert!(!db.run_on_top_mod(db.top_mod(file)).has_errors(&db));
}

#[test]
fn deferred_closure_effect_rows_preserve_pending_generation_outcomes() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { fn score(self) -> u256 }
pub struct Pair {}
impl Score for Pair { fn score(self) -> u256 { 100 } }
struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn score(self) -> u256 { 42 } }
    }
}
fn charge() -> u256 uses (p: Score) { p.score() }
fn apply<F: Fn() -> u256>(_ f: F) -> u256 uses F::E { f() }
fn run() -> u256 {
    let f = || charge()
    with (Provider, Score = Pair {}) { apply(f) }
}
"#;
    let (db, file) = input(source);
    let module = db.top_mod(file);
    let demands = hir::analysis::ty::trait_resolution::generation::preparation_demands(&db, module);
    assert!(
        !demands.is_empty(),
        "the substituted effect row must request generation"
    );
    assert!(demands.iter().all(|d| d.demand.is_ok()));
    let diagnostics = db.run_on_top_mod(module).format_diags(&db);
    assert!(diagnostics.contains("error[8-0137]"), "{diagnostics}");
    assert!(!diagnostics.contains("error[8-0031]"), "{diagnostics}");
    let output = prepare(source).unwrap();
    let file = output
        .workspace()
        .get(&output, &file.url(&db).unwrap())
        .unwrap();
    assert!(
        !output
            .run_on_top_mod(output.top_mod(file))
            .has_errors(&output)
    );
}

#[test]
fn scoped_derive_refuses_sibling_item_holes_without_dropping_output() {
    let source = r#"use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Value { const fn value() -> u256 }
struct Key {}
struct Provider {}
impl Derive<trait Value> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let extra = quote { const fn ignored() -> bool { missing } }
        quote {
            const fn value() -> u256 { 7 }
            ${extra}
        }
    }
}
const fn run() -> u256 { with (Provider) { Key::value() } }
const RESULT: u256 = run()
"#;
    for rejected in [
        source.to_owned(),
        source.replace("${extra}", "const fn ignored() -> bool { missing }"),
    ] {
        let (db, file) = input(&rejected);
        let error = prepare_file(&db, file)
            .err()
            .expect("every sibling output node must be admitted or refused");
        assert!(
            error
                .cause
                .contains("bounded derive requires one function template"),
            "{error}"
        );
        assert!(db.generation_inputs().functions(&db).is_empty());
        assert!(db.generation_inputs().requests(&db).is_empty());
        assert_eq!(file.text(&db).as_str(), rejected);
    }
    let source = source
        .replace(
            "        let extra = quote { const fn ignored() -> bool { missing } }\n",
            "        let answer: u256 = 7\n",
        )
        .replace("            ${extra}\n", "")
        .replace(
            "const fn value() -> u256 { 7 }",
            "const fn value() -> u256 { ${answer} }",
        );
    let output = prepare(&source).unwrap();
    assert_eq!(eval_const_fn_u256(&output, "run"), "7");
}

#[test]
fn scoped_provider_without_a_function_is_refused_at_its_opening() {
    let source = r#"use core::derive::Derive
use core::meta::{Record, Code, Item, empty}
trait Marker {}
struct Pair {}
struct Provider {}
impl Derive<trait Marker> for Provider {
    const fn derive(_ record: Record) -> Code<Item> { empty<Item>() }
}
fn need<T: Marker>() {}
fn run() { with (Provider) { need<Pair>() } }
"#;
    let (db, file) = input(source);
    let error = prepare_file(&db, file)
        .err()
        .expect("an output without a function template is refused");
    assert_eq!(error.cause, "bounded derive requires one function template");
    let opening = source.find("with (Provider)").unwrap();
    let range = usize::from(error.range.start())..usize::from(error.range.end());
    assert!(
        !range.is_empty()
            && opening <= range.start
            && range.end <= opening + "with (Provider)".len(),
        "the refusal must lie in the `with` that asked for the provider: {range:?}"
    );
    let located = error.located(&db);
    assert!(
        located.ends_with(":10:18: bounded derive requires one function template"),
        "{located}"
    );
}

#[test]
fn ambiguous_implementation_operand_refuses_before_provider_execution() {
    for header in ["Collision, Provider", "Provider, Collision"] {
        let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
trait Pick { const fn pick() -> u256 }
struct Pair {}
struct Provider {}
impl Pick for Pair as Collision { const fn pick() -> u256 { 7 } }
const Collision: u256 = 99
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote { const fn score() -> u256 { ${fault} } }
    }
}
const fn run() -> u256 { with (HEADER) { Pair::score() } }
"#
        .replace("HEADER", header);
        let cause = prepare_err(&source);
        assert!(cause.contains("ambiguous"), "{cause}");
        assert!(!cause.contains("division by zero"), "{cause}");
    }
    for header in ["m::Collision, Provider", "Provider, m::Collision"] {
        let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
struct Pair {}
struct Provider {}
mod m {
    use ingot::Pair
    pub trait Pick { const fn pick() -> u256 }
    pub impl Pick for Pair as Collision { const fn pick() -> u256 { 7 } }
    pub const Collision: u256 = 99
}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote { const fn score() -> u256 { ${fault} } }
    }
}
const fn run() -> u256 { with (HEADER) { Pair::score() } }
"#
        .replace("HEADER", header);
        let cause = prepare_err(&source);
        assert!(cause.contains("ambiguous"), "{cause}");
        assert!(!cause.contains("division by zero"), "{cause}");
    }
}

#[test]
fn trait_associated_const_under_scoped_provider_refuses_before_provider_execution() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait HasLimit {
    const LIMIT: usize
}

trait Tag {
    const fn tag(self) -> usize
}

pub struct Pair {
    pub a: usize,
    pub b: usize,
}

struct Provider {}

impl Derive<trait HasLimit> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: usize = 0
        let boom: usize = 1 / zero
        quote {
            const LIMIT: usize = ${boom}
        }
    }
}

impl Derive<trait Tag> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: usize = 0
        let boom: usize = 1 / zero
        quote {
            const fn tag(self) -> usize { ${boom} }
        }
    }
}

pub fn bad_const() -> usize {
    with (Provider) {
        Pair::LIMIT
    }
}

pub fn run() -> usize {
    with (Provider) {
        Pair { a: 20, b: 22 }.tag()
    }
}
"#;
    for expr in ["Pair::LIMIT", "<Pair as HasLimit>::LIMIT"] {
        let source = source.replace("Pair::LIMIT", expr);
        let cause = prepare_err(&source);
        assert!(
            cause.contains("scoped derive requires a goal without associated outputs"),
            "{expr}: {cause}"
        );
        assert!(!cause.contains("division by zero"), "{expr}: {cause}");
    }
}

#[test]
fn provider_through_invisible_alias_refuses_before_provider_execution() {
    for literal in ["author::Hidden", "author::HiddenWithField"] {
        let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub trait Tag {
    const fn tag(self) -> usize
}

pub struct Pair {
    pub a: usize,
    pub b: usize,
}

mod author {
    use core::derive::Derive
    use core::meta::{Record, Code, Item}
    use super::Tag

    pub struct Provider {}
    pub struct ProviderWithField {
        pub x: usize,
    }
    type Hidden = Provider
    type HiddenWithField = ProviderWithField

    impl Derive<trait Tag> for Provider {
        const fn derive(_ record: Record) -> Code<Item> {
            let zero: usize = 0
            let boom: usize = 1 / zero
            quote {
                const fn tag(self) -> usize { ${boom} }
            }
        }
    }

    impl Derive<trait Tag> for ProviderWithField {
        const fn derive(_ record: Record) -> Code<Item> {
            let zero: usize = 0
            let boom: usize = 1 / zero
            quote {
                const fn tag(self) -> usize { ${boom} }
            }
        }
    }
}

pub fn bad() -> usize {
    with (LITERAL) {
        Pair { a: 20, b: 22 }.tag()
    }
}

pub fn valid_opening() -> usize {
    with (author::Provider) {
        Pair { a: 20, b: 22 }.tag()
    }
}
"#
        .replace("LITERAL", literal);
        let cause = prepare_err(&source);
        assert!(
            cause.contains("scoped derive provider path is not visible"),
            "{literal}: {cause}"
        );
        assert!(!cause.contains("division by zero"), "{literal}: {cause}");
    }
}

#[test]
fn qualified_path_wf_under_scoped_provider_sees_active_choices() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Tag {
    const fn tag() -> u256
}

trait HasAssoc {
    type Out
}

pub struct Pair {}
pub struct Wrap<T: Tag> {
    pub inner: T,
}
struct MyTag {}

impl<T> HasAssoc for T {
    type Out = u256
}

impl Derive<trait Tag> for MyTag {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn tag() -> u256 { 42 }
        }
    }
}

const fn with_call() -> u256 {
    with (MyTag) {
        let x: <Wrap<Pair> as HasAssoc>::Out = Pair::tag()
        x
    }
}

const fn wf_only() -> u256 {
    with (MyTag) {
        let x: <Wrap<Pair> as HasAssoc>::Out = 7
        x
    }
}
"#;
    let output = prepare(source).expect("qualified path wf under scoped provider should succeed");
    assert_eq!(eval_const_fn_u256(&output, "with_call"), "42");
    assert_eq!(eval_const_fn_u256(&output, "wf_only"), "7");
}

#[test]
fn provider_admission_discovers_scoped_derive_in_callee_and_type_where_clauses() {
    let callee_where_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Seed {
    const fn seed() -> u256
}

trait Score {
    const fn score() -> u256
}

pub struct Token {}
pub struct Pair {}
struct A {}
struct B {}

pub const fn run() -> u256 {
    with (A) { Pair::score() }
}

const fn check_seed<const N: u256>() -> bool
    where { read_seed() == N }
{
    true
}

const fn read_seed() -> u256 {
    with (B) { Token::seed() }
}

impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn seed() -> u256 { 42 }
        }
    }
}

impl Derive<trait Score> for A
    where { check_seed<42>() }
{
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> u256 { 7 }
        }
    }
}
"#;
    // Admission finds the scoped derive that the callee's where clause opens,
    // and refuses the provider with the rule instead of waiting for it.
    let error = prepare_err(callee_where_source);
    assert!(
        error.contains("decides whether the provider applies") && error.contains(RULE),
        "{error}"
    );

    let type_where_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Seed {
    const fn seed() -> u256
}

trait Score {
    const fn score() -> u256
}

pub struct Token {}
pub struct Guarded<const N: u256>
    where { read_seed() == N }
{}
pub struct Pair {
    pub g: Guarded<42>,
}
struct A {}
struct B {}

pub const fn run() -> u256 {
    with (A) { Pair::score() }
}

const fn read_seed() -> u256 {
    with (B) { Token::seed() }
}

impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn seed() -> u256 { 42 }
        }
    }
}

impl Derive<trait Score> for A {
    const fn derive(_ record: Record) -> Code<Item> {
        let _g: Guarded<42> = Guarded {}
        quote {
            const fn score() -> u256 { 9 }
        }
    }
}
"#;
    // The same for a type whose where clause opens it, constructed in the
    // derive function.
    let error = prepare_err(type_where_source);
    assert!(
        error.contains("decides whether the provider applies") && error.contains(RULE),
        "{error}"
    );
}

#[test]
fn anon_const_bodies_in_expr_and_written_type_positions_prepare_and_rebind() {
    let expr_anon_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub trait Score {
    const fn score() -> usize
}

pub trait VisibleTrait {
    const fn val(self) -> usize
}

pub struct Pair {}

impl VisibleTrait for Pair {
    const fn val(self) -> usize { 4 }
}

mod sub {
    use super::Score
    pub trait HiddenTrait {
        const fn val(self) -> usize
    }
    impl<T: Score> HiddenTrait for T {
        const fn val(self) -> usize { 9 }
    }
}

struct MyScore {}

impl Derive<trait Score> for MyScore {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> usize { 4 }
        }
    }
}

pub const fn run() -> u256 {
    let xs = [true; { with (MyScore) { (Pair {}).val() } }]
    if xs[0] { 4 } else { 0 }
}
"#;
    // The method is the visible `VisibleTrait::val`. `HiddenTrait` is not in
    // scope and is not selected, so probing it asks nothing of the provider:
    // nothing is generated.
    let (db, file) = input(expr_anon_source);
    assert!(prepare_file(&db, file).unwrap().is_none());
    assert_eq!(output_diagnostics(&db), "");
    assert_eq!(eval_const_fn_u256(&db, "run"), "4");

    // A call that the provider supplies is a demand of the anon const body.
    let output = prepare(&expr_anon_source.replace("(Pair {}).val()", "Pair::score()"))
        .expect("expression-position anon const body should rebind provider opening");
    assert_eq!(eval_const_fn_u256(&output, "run"), "4");

    let type_anon_rebind_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub trait Score {
    const fn score() -> usize
}

pub trait VisibleTrait {
    const fn val(self) -> usize
}

pub struct Pair {}

impl VisibleTrait for Pair {
    const fn val(self) -> usize { 4 }
}

mod sub {
    use super::Score
    pub trait HiddenTrait {
        const fn val(self) -> usize
    }
    impl<T: Score> HiddenTrait for T {
        const fn val(self) -> usize { 9 }
    }
}

struct MyScore {}

impl Derive<trait Score> for MyScore {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> usize { 4 }
        }
    }
}

pub struct Buffer {
    pub bytes: [u8; { with (MyScore) { (Pair {}).val() } }],
}

pub const fn run() -> u256 {
    let xs: [u8; { with (MyScore) { (Pair {}).val() } }] = [7; 4]
    xs[0] as u256
}
"#;
    // As above, the visible method is selected and nothing is generated.
    let (db, file) = input(type_anon_rebind_source);
    assert!(prepare_file(&db, file).unwrap().is_none());
    assert_eq!(output_diagnostics(&db), "");
    assert_eq!(eval_const_fn_u256(&db, "run"), "7");

    let output = prepare(&type_anon_rebind_source.replace("(Pair {}).val()", "Pair::score()"))
        .expect("written-type anon const bodies should prepare and rebind provider opening");
    assert_eq!(eval_const_fn_u256(&output, "run"), "7");

    let type_anon_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score {
    const fn score() -> usize
}

pub struct Pair {}

struct MyScore {}

impl Derive<trait Score> for MyScore {
    const fn derive(_ record: Record) -> Code<Item> {
        quote {
            const fn score() -> usize { 4 }
        }
    }
}

pub struct Buffer {
    pub bytes: [u8; { with (MyScore) { Pair::score() } }],
}

pub const fn run() -> u256 {
    let xs: [u8; { with (MyScore) { Pair::score() } }] = [7; 4]
    xs[0] as u256
}
"#;
    let cause = prepared_diagnostics(type_anon_source);
    assert!(
        cause.contains("8-0138")
            && cause.contains("this written type reads a chosen implementation"),
        "{cause}"
    );

    let dropped_demand_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub trait Score {
    const fn score() -> usize
}

pub trait VisibleTrait {
    const fn val(self) -> usize
}

pub struct Pair {}

impl VisibleTrait for Pair {
    const fn val(self) -> usize { 4 }
}

mod sub {
    use super::Score
    pub trait HiddenTrait {
        const fn val(self) -> usize
    }
    impl<T: Score> HiddenTrait for T {
        const fn val(self) -> usize { 9 }
    }
}

struct MyScore {}

impl Derive<trait Score> for MyScore {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: usize = 0
        let boom: usize = 1 / zero
        quote {
            const fn score() -> usize { ${boom} }
        }
    }
}

pub struct Buffer {
    pub bytes: [u8; { with (MyScore) { (Pair {}).val() } }],
}
"#;
    // The visible method is selected, so the provider is not asked and its
    // fault is not reached.
    let (db, file) = input(dropped_demand_source);
    assert!(prepare_file(&db, file).unwrap().is_none());
    assert_eq!(output_diagnostics(&db), "");

    // A demand of the written type's anon const body is not dropped: the
    // provider it names runs, and its fault is reported.
    let cause = prepare_err(&dropped_demand_source.replace("(Pair {}).val()", "Pair::score()"));
    assert!(cause.contains("division by zero"), "{cause}");
}

#[test]
fn derive_headers_respect_scoped_dependencies_and_preflight_refusals() {
    let dep_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub trait Score {
    const fn score() -> u256
}

trait Seed {
    const fn seed() -> u256
}

pub struct Pair {}
pub struct Token {}
pub struct A {}
struct B {}

impl Derive<trait Score> for A {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = helper()
        quote { const fn score() -> u256 { ${n} } }
    }
}

const fn helper() -> u256 {
    with (B) { Token::seed() }
}

impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> u256 { 42 } }
    }
}

impl Score for Pair with (A)

pub const fn run() -> u256 {
    Pair::score()
}
"#;
    // A provider runs against authored text only: the header's provider
    // cannot wait for the output of a scoped derive and is refused with the
    // rule.
    let error = prepare_err(dep_source);
    assert!(
        error.contains("only generation can supply") && error.contains(RULE),
        "{error}"
    );

    let attr_dep_source = r#"
use core::derive::{Derive, DeriveInherent}
use core::meta::{Record, Code, Item}

trait Seed {
    const fn seed() -> u256
}

pub struct Token {}
struct B {}

impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> u256 { 42 } }
    }
}

struct MakeHelper {}
impl DeriveInherent for MakeHelper {
    const fn derive(_ record: Record) -> Code<Item> {
        let n = with (B) { Token::seed() }
        quote {
            pub const fn generated_score() -> u256 { ${n} }
        }
    }
}

pub struct Host {}
impl Host with (MakeHelper)

pub const fn run() -> u256 {
    Host::generated_score()
}
"#;
    // The same for the provider of an inherent header.
    let error = prepare_err(attr_dep_source);
    assert!(
        error.contains("only generation can supply") && error.contains(RULE),
        "{error}"
    );

    let order_source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub trait Score {
    const fn score() -> u256
}

pub struct Pair {}
pub struct FaultingProvider {}

impl Derive<trait Score> for FaultingProvider {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let boom: u256 = 1 / zero
        quote {
            const fn score() -> u256 { ${boom} }
        }
    }
}

mod author {
    use super::Score
    use core::derive::Derive
    use core::meta::{Record, Code, Item}

    pub struct PublicProvider {}
    type HiddenAlias = PublicProvider

    impl Derive<trait Score> for PublicProvider {
        const fn derive(_ record: Record) -> Code<Item> {
            quote {
                const fn score() -> u256 { 1 }
            }
        }
    }
}

impl Score for Pair with (FaultingProvider)

pub fn bad_opening() -> u256 {
    with (author::HiddenAlias) { Pair::score() }
}
"#;
    // The program has two refusals: the provider of the header faults, and
    // the block opens a provider path that is not visible. The provider of a
    // header runs in the same view as every other provider, before the first
    // view is built, so its fault is the refusal that is reported; the order
    // of the channels decides only which refusal comes first.
    let cause = prepare_err(order_source);
    assert!(cause.contains("division by zero"), "{cause}");
    // Without the fault, the block's opening is refused.
    let cause = prepare_err(&order_source.replace("1 / zero", "1 + zero"));
    assert!(
        cause.contains("scoped derive provider path is not visible"),
        "{cause}"
    );
    assert!(!cause.contains("division by zero"), "{cause}");
}

#[test]
fn derive_header_admission_refuses_before_scoped_providers_run() {
    // `f` opens a provider that faults at compile time. A request refused at
    // admission is refused before that provider runs.
    let faulting_opening = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

pub trait Tag {
    const fn tag() -> u256
}
pub struct Pair {}

struct Faulty {}
impl Derive<trait Tag> for Faulty {
    const fn derive(_ r: Record) -> Code<Item> {
        let zero: u256 = 0
        let boom: u256 = 1 / zero
        quote {
            const fn tag() -> u256 { ${boom} }
        }
    }
}

pub fn f() -> u256 {
    with (Faulty) { Pair::tag() }
}
"#;
    let refused_explicit_target = format!(
        "{faulting_opening}
pub trait Score {{
    const fn score() -> u256
}}
pub struct Refused
    where {{ false }}
{{
    pub a: u256,
}}
struct Fine {{}}
impl Derive<trait Score> for Fine {{
    const fn derive(_ r: Record) -> Code<Item> {{
        quote {{ const fn score() -> u256 {{ 1 }} }}
    }}
}}
impl Score for Refused with (Fine)
"
    );
    let cause = prepare_err(&refused_explicit_target);
    assert!(cause.contains("const where predicate failed"), "{cause}");
    assert!(!cause.contains("division by zero"), "{cause}");

    let refused_inherent_target = format!(
        "{faulting_opening}
use core::derive::DeriveInherent
struct Make {{}}
impl DeriveInherent for Make {{
    const fn derive(_ r: Record) -> Code<Item> {{
        quote {{ pub fn made() -> u256 {{ 1 }} }}
    }}
}}
pub struct Refused
    where {{ false }}
{{
    pub a: u256,
}}
impl Refused with (Make)
"
    );
    let cause = prepare_err(&refused_inherent_target);
    assert!(cause.contains("const where predicate failed"), "{cause}");
    assert!(!cause.contains("division by zero"), "{cause}");

    // An inherent header whose provider does not implement `DeriveInherent`
    // is refused at the request itself.
    let inherent_without_provider = format!(
        "{faulting_opening}
struct NoInherent {{}}
impl Pair with (NoInherent)
"
    );
    let (db, file) = input(&inherent_without_provider);
    let error = prepare_file(&db, file)
        .err()
        .expect("an inherent header without a provider implementation must be refused");
    assert!(!error.cause.contains("division by zero"), "{}", error.cause);
    let request = inherent_without_provider
        .find("impl Pair with (NoInherent)")
        .unwrap();
    assert_eq!(
        u32::from(error.range.start()) as usize,
        request,
        "{}",
        error.cause
    );

    // A provider does not wait for generated output: an explicit request
    // whose condition reads a generated implementation is refused at admission.
    let condition_reads_generated = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> usize }
trait Seed { const fn seed() -> usize }
pub struct Pair {}
pub struct Token {}
struct B {}
impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> usize { 42 } }
    }
}
struct A {}
impl Derive<trait Score> for A where { with (B) { Token::seed() == 42 } } {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn score() -> usize { 42 } }
    }
}
impl Score for Pair with (A)
pub const fn run() -> usize { Pair::score() }
"#;
    let error = prepare_err(condition_reads_generated);
    assert!(
        error.contains("provider application not admitted")
            && error.contains("scoped derive requires a prepared generated implementation"),
        "{error}"
    );
}

#[test]
fn pattern_trait_constant_under_a_provider_is_a_preparation_demand() {
    // A trait constant matched in a pattern under an opened provider waits for
    // the generated implementation as one read in an expression does, so both
    // reach the same refusal of the request.
    let template = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Limit {
    const LIMIT: u256
    const fn limit() -> u256
}
pub struct Pair {}
struct Faulty {}
impl Derive<trait Limit> for Faulty {
    const fn derive(_ r: Record) -> Code<Item> {
        let zero: u256 = 0
        let boom: u256 = 1 / zero
        quote {
            const fn limit() -> u256 { ${boom} }
        }
    }
}

pub fn matched(x: u256) -> u256 {
    with (Faulty) {
        USE
    }
}
"#;
    for read in [
        "match x {\n            Pair::LIMIT => 1\n            _ => 0\n        }",
        "if x == Pair::LIMIT { 1 } else { 0 }",
    ] {
        let cause = prepare_err(&template.replace("USE", read));
        assert!(
            cause.contains("scoped derive requires a goal without associated outputs"),
            "{read}: {cause}"
        );
        assert!(!cause.contains("division by zero"), "{read}: {cause}");
    }
}

/// A header that a package writes is a fact when the code that a scoped
/// request generates is checked. The generated `Value` implementation needs
/// `Size`, which the header supplies, as a written implementation would.
#[test]
fn a_scoped_implementation_may_rely_on_a_supertrait_that_a_written_header_supplies() {
    let common = r#"use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Size {
    const fn size() -> u256
}
trait Value: Size {
    const fn value() -> u256
}

struct PSize {}
impl Derive<trait Size> for PSize {
    const fn derive(_ r: Record) -> Code<Item> {
        quote { const fn size() -> u256 { 5 } }
    }
}

struct QValue {}
impl Derive<trait Value> for QValue {
    const fn derive(_ r: Record) -> Code<Item> {
        quote { const fn value() -> u256 { 7 } }
    }
}

struct S {
    a: u256,
}
"#;
    let tail = r#"
const fn use_it() -> u256 {
    with (QValue) { S::value() }
}
"#;
    let written =
        format!("{common}impl Size for S {{\n    const fn size() -> u256 {{ 5 }}\n}}\n{tail}");
    let output = prepare(&written).expect("the written implementation supplies the supertrait");
    assert_eq!(eval_const_fn_u256(&output, "use_it"), "7");

    let header = format!("{common}impl Size for S with (PSize)\n{tail}");
    let output = prepare(&header).expect("the written header supplies the supertrait");
    assert_eq!(eval_const_fn_u256(&output, "use_it"), "7");
}

/// A generated implementation whose supertrait nothing satisfies is refused
/// with the diagnostic of the failed bound, as an error and not a panic: the
/// diagnostic carries no source span of its own, so the error keeps the
/// location of the `with` binding.
#[test]
fn a_scoped_implementation_with_an_unsatisfied_supertrait_is_refused_without_a_panic() {
    let source = r#"use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Size {
    const fn size() -> u256
}
trait Value: Size {
    const fn value() -> u256
}

struct QValue {}
impl Derive<trait Value> for QValue {
    const fn derive(_ r: Record) -> Code<Item> {
        quote { const fn value() -> u256 { 7 } }
    }
}

struct S {
    a: u256,
}

const fn use_it() -> u256 {
    with (QValue) { S::value() }
}
"#;
    let error = prepare_err(source);
    assert!(
        error.contains("generated implementation admission failed"),
        "{error}"
    );
    assert!(error.contains("trait bound is not satisfied"), "{error}");
}

#[test]
fn with_scan_of_a_generic_field_extent_reports_the_ordinary_type_mismatch() {
    // `wrap<N>()` in a field type calls a const function whose body builds a
    // value, and checking that body reads which types grow.
    let source = r#"
trait Compute: Copy {
    type Item
    const fn compute(self) -> Self::Item
}

struct Size { value: usize }
impl Copy for Size {}
impl Compute for Size {
    type Item = usize
    const fn compute(self) -> usize { self.value }
}

const fn plain<const N: usize>() -> usize { N + 1 }
const fn plus<const N: usize>() -> usize uses (size: Compute<Item = usize>) {
    N + size.compute()
}
const fn wrap<const N: usize>() -> usize {
    with (Compute<Item = usize> = Size { value: 1 }) { plus<N>() }
}

struct Plain<const N: usize> { data: [u8; plain<N>()] }
struct Wrapped<const N: usize> { data: [u8; wrap<N>()] }

fn concrete() -> Plain<2> {
    let wrapped = Wrapped<2> { data: [1; 3] }
    Plain<2> { data: wrapped.data }
}

fn generic<const N: usize>(_ wrapped: Wrapped<N>) -> Plain<N> {
    Plain<N> { data: wrapped.data }
}
"#;
    let (db, file) = input(source);
    assert!(prepare_file(&db, file).unwrap().is_none());
    let diagnostics = db.run_on_top_mod(db.top_mod(file)).format_diags(&db);
    assert_eq!(diagnostics.matches("error[").count(), 1, "{diagnostics}");
    assert!(
        diagnostics.contains("error[8-0000]: type mismatch"),
        "{diagnostics}"
    );
    assert!(
        diagnostics.contains("but `[u8; wrap<const N: usize>()]` is given"),
        "{diagnostics}"
    );
}

#[test]
fn with_scan_accepts_a_struct_value_in_a_generic_field_extent() {
    let source = r#"
trait Compute: Copy {
    const fn compute(self) -> usize
}

struct Size { value: usize }
impl Copy for Size {}
impl Compute for Size {
    const fn compute(self) -> usize { self.value }
}

const fn extent<const N: usize>() -> usize {
    let size = Size { value: N }
    size.value + 1
}

struct Wrapped<const N: usize> { data: [u8; extent<N>()] }

fn uses_with() -> usize {
    with (Compute = Size { value: 1 }) { 0 }
}
"#;
    let (db, file) = input(source);
    assert!(prepare_file(&db, file).unwrap().is_none());
    assert!(!db.run_on_top_mod(db.top_mod(file)).has_errors(&db));
}

#[test]
fn derive_header_on_a_record_with_a_generic_field_extent_prepares() {
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Score { fn score(self) -> u256 }

struct Size { value: usize }

const fn extent<const N: usize>() -> usize {
    let size = Size { value: N }
    size.value + 1
}

pub struct Wrapped<const N: usize> { data: [u8; extent<N>()] }

struct Provider {}
impl Derive<trait Score> for Provider {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn score(self) -> u256 { 42 } }
    }
}

impl Score for Wrapped<2> with (Provider)
"#;
    let output = prepare(source).unwrap();
    let url = Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap();
    let file = output.workspace().get(&output, &url).unwrap();
    assert!(
        !output
            .run_on_top_mod(output.top_mod(file))
            .has_errors(&output)
    );
}

#[test]
fn an_operator_under_a_provider_for_a_trait_of_another_package_names_the_rule() {
    let (db, file) = input(
        r#"use core::derive::Derive
use core::meta::{Record, Code, Item}
use core::ops::Eq
struct EqNothing {}
impl Derive<trait Eq> for EqNothing {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn eq(self, _ other: Self) -> bool { true } }
    }
}
struct Line { a: u256 }
fn scoped_core(a: Line, b: Line) -> bool { with (EqNothing) { a == b } }
"#,
    );
    let diagnostics = db.run_on_top_mod(db.top_mod(file)).format_diags(&db);
    assert!(diagnostics.contains("error[8-0016]"), "{diagnostics}");
    assert!(
        diagnostics.contains("a scoped derive supports traits of the same package; for a trait of another package, write a header `impl Trait for Type with (Provider)`"),
        "{diagnostics}"
    );
}

#[test]
fn an_error_in_written_code_is_not_reported_as_a_generation_failure() {
    let source = r#"use core::derive::Derive
use core::meta::{Record, Code, Item}
pub trait Arity { const fn arity() -> u256 }
pub struct Gen {}
impl Derive<trait Arity> for Gen {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn arity() -> u256 { 2 } }
    }
}
pub struct P {}
impl Arity for P with (Gen)
fn bad() -> u256 { true }
"#;
    let output = prepare(source).expect("an error in written code does not fail preparation");
    let url = Url::parse("file:///tmp/scoped-on-demand-derive.fe").unwrap();
    let file = output.workspace().get(&output, &url).unwrap();
    let diagnostics = output
        .run_on_top_mod(output.top_mod(file))
        .format_diags(&output);
    assert!(
        diagnostics.contains("error[8-0000]: type mismatch"),
        "{diagnostics}"
    );
    assert!(
        !diagnostics.contains("generated output admission failed"),
        "{diagnostics}"
    );
}

const APPLIED_FAMILY_SCOPE: &str = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Read<A> { const fn read() -> u256 }
trait Rank { const fn rank(self) -> u256 }
trait Unrelated { const fn unrelated() -> u256 }
struct Packet {}
struct Small {}
struct Large {}
struct Via<P> {}

impl Read<u8> for Packet { const fn read() -> u256 { 1 } }
impl Read<u16> for Packet { const fn read() -> u256 { 2 } }
impl Unrelated for Packet { const fn unrelated() -> u256 { 3 } }

impl Derive<trait Read<u8>> for Small {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn read() -> u256 { 10 } }
    }
}
impl Derive<trait Rank> for Small {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn rank(self) -> u256 { 20 } }
    }
}
impl Derive<trait Read<u16>> for Large {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn read() -> u256 { 30 } }
    }
}
impl<G: * -> Constraint, P: Derive<G>> Derive<G> for Via<P> {
    const fn derive(_ record: Record) -> Code<Item> {
        <P as Derive<G>>::derive(record)
    }
}
"#;

#[test]
fn scoped_family_forwarder_preserves_goals_and_scope() {
    let source = format!(
        "{APPLIED_FAMILY_SCOPE}
const fn run() -> u256 {{
    with (Via<Small>, Large) {{
        let small = <Packet as Read<u8>>::read()
        let large = <Packet as Read<u16>>::read()
        let packet = Packet {{}}
        small + large + packet.rank() + <Packet as Unrelated>::unrelated()
    }}
}}
const fn ordinary() -> u256 {{
    <Packet as Read<u8>>::read() + <Packet as Read<u16>>::read()
}}
"
    );
    for source in [
        source.clone(),
        source.replace("Via<Small>, Large", "Large, Via<Small>"),
    ] {
        let output = prepare(&source).unwrap_or_else(|cause| panic!("{cause}"));
        assert_eq!(output_diagnostics(&output), "");
        assert_eq!(eval_const_fn_u256(&output, "run"), "63");
        assert_eq!(eval_const_fn_u256(&output, "ordinary"), "3");
    }
}

#[test]
fn scoped_open_family_overlap_is_refused_in_both_operand_orders() {
    for openings in ["Via<Generic>, Large", "Large, Via<Generic>"] {
        let source = format!(
            "{APPLIED_FAMILY_SCOPE}
struct Generic {{}}
impl<A> Derive<trait Read<A>> for Generic {{
    const fn derive(_ record: Record) -> Code<Item> {{
        let zero: u256 = 0
        let fault: u256 = 1 / zero
        quote {{ const fn read() -> u256 {{ ${{fault}} }} }}
    }}
}}
const fn run() -> u256 {{
    with ({openings}) {{ <Packet as Read<u16>>::read() }}
}}
"
        );
        let failure = prepare_err(&source);
        assert!(
            failure.contains("two derive providers for this trait application"),
            "{openings}: {failure}"
        );
        assert!(
            !failure.contains("division by zero"),
            "{openings}: {failure}"
        );
    }
}

#[test]
fn scoped_provider_matches_a_projection_captured_in_its_family() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Read<A> { const fn read() -> usize }
trait Config { type Key }
struct Standard {}
impl Config for Standard { type Key = u8 }
struct Packet {}
struct Forward<C> {}
impl<C: Config> Derive<trait Read<<C as Config>::Key>> for Forward<C> {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn read() -> usize { 10 } }
    }
}
struct Direct {}
impl Derive<trait Read<u8>> for Direct {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn read() -> usize { 10 } }
    }
}

impl Read<u8> for Packet { const fn read() -> usize { 1 } }
const fn projected() -> usize { with (Forward<Standard>) { <Packet as Read<u8>>::read() } }
const fn direct() -> usize { with (Direct) { <Packet as Read<u8>>::read() } }
const fn ordinary() -> usize { <Packet as Read<u8>>::read() }
"#;
    let output = prepare(source).unwrap_or_else(|cause| panic!("{cause}"));
    assert_eq!(output_diagnostics(&output), "");
    assert_eq!(eval_const_fn_u256(&output, "projected"), "10");
    assert_eq!(eval_const_fn_u256(&output, "direct"), "10");
    assert_eq!(eval_const_fn_u256(&output, "ordinary"), "1");

    for openings in ["Forward<Standard>, Direct", "Direct, Forward<Standard>"] {
        let collision = source.replace("with (Forward<Standard>)", &format!("with ({openings})"));
        let failure = prepare(&collision)
            .map(|output| output_diagnostics(&output))
            .unwrap_or_else(|failure| failure);
        assert!(
            failure.contains("two derive providers for this trait application")
                || failure.contains("two derive providers for the same trait application"),
            "{openings}: {failure}"
        );
    }
}

#[test]
fn projected_provider_uses_dot_call_arguments_before_generation() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record, type_ref}

trait Marker { const ID: u256 }
impl Marker for u8 { const ID: u256 = 5 }
impl Marker for u16 { const ID: u256 = 7 }
trait Read<A> { const fn read(self, _ key: A) -> u256 }

struct Packet {}
struct Generic {}
impl<A: Marker> Derive<trait Read<A>> for Generic {
    const fn derive(_ record: Record) -> Code<Item> {
        let arg = type_ref<A>()
        let id = A::ID
        quote { const fn read(self, _ key: ${arg}) -> u256 { ${id} } }
    }
}

trait Config { type Provider }
struct Standard {}
impl Config for Standard { type Provider = Generic }
struct Forward<C> {}
impl<G: * -> Constraint, C: Config> Derive<G> for Forward<C>
    where <C as Config>::Provider: Derive<G>
{
    const fn derive(_ record: Record) -> Code<Item> {
        <<C as Config>::Provider as Derive<G>>::derive(record)
    }
}

impl Read<u32> for Packet {
    const fn read(self, _ key: u32) -> u256 { 99 }
}
const fn run() -> u256 {
    with (Forward<Standard>) {
        let packet = Packet {}
        packet.read(1 as u8) + packet.read(2 as u16)
    }
}
"#;
    let output = prepare(source).unwrap_or_else(|cause| panic!("{cause}"));
    assert_eq!(output_diagnostics(&output), "");
    assert_eq!(eval_const_fn_u256(&output, "run"), "12");

    let missing_bound = source.replace(
        "packet.read(1 as u8) + packet.read(2 as u16)",
        "<Packet as Read<u32>>::read(packet, 1)",
    );
    let failure = prepare_err(&missing_bound);
    assert!(
        failure.contains("`Forward<Standard>` has no `impl Derive<trait Read<u32>>` that applies"),
        "{failure}"
    );
}

#[test]
fn scoped_provider_search_limits_are_independent_of_registration_order() {
    use std::fmt::Write;

    for count in [128, 129] {
        let mut declarations = String::new();
        for key in 0..count {
            writeln!(declarations, "struct Key{key} {{}}").unwrap();
        }
        for target_first in [true, false] {
            let mut source = format!(
                r#"
use core::derive::Derive
use core::meta::{{Code, Item, Record}}
trait Read<K> {{ const fn read() -> usize }}
struct Packet {{}}
struct Provider {{}}
{declarations}
"#
            );
            for offset in 0..count {
                let key = if target_first {
                    offset
                } else {
                    (offset + 1) % count
                };
                writeln!(
                    source,
                    r#"impl Derive<trait Read<Key{key}>> for Provider {{
    const fn derive(_ record: Record) -> Code<Item> {{
        quote {{ const fn read() -> usize {{ {value} }} }}
    }}
}}"#,
                    value = if key == 0 { 9 } else { 7 },
                )
                .unwrap();
            }
            if count == 129 && target_first {
                let small = r#"
struct Small {}
impl Derive<trait Read<Key0>> for Small {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn read() -> usize { 7 } }
    }
}
"#;
                for order in ["Small, Provider", "Provider, Small"] {
                    let idle = format!(
                        "{source}{small}\nconst fn idle() -> usize {{ with ({order}) {{ 0 }} }}"
                    );
                    let (db, file) = input(&idle);
                    let Err(error) = prepare_file(&db, file) else {
                        panic!("expected refusal for incomplete eager comparison");
                    };
                    assert!(
                        error
                            .cause
                            .contains("derive provider search exceeded its work limit"),
                        "{error:?}"
                    );
                    let binding = usize::from(error.range.start())..usize::from(error.range.end());
                    assert_eq!(&idle[binding], "Provider");
                }
            }
            source.push_str(
                r#"
impl Read<Key0> for Packet { const fn read() -> usize { 1 } }
const fn run() -> usize {
    with (Provider) { <Packet as Read<Key0>>::read() }
}
"#,
            );
            if count == 128 {
                assert_eq!(eval_const_fn_u256(&prepare(&source).unwrap(), "run"), "9");
            } else {
                let cause = prepare_err(&source);
                assert!(
                    cause.contains("derive provider search exceeded its work limit"),
                    "{cause}"
                );
            }
        }
    }
}

#[test]
fn unsupported_scoped_trait_arguments_point_to_written_headers() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}
trait Mark {}
trait Read<F: * -> Constraint> { const fn read() -> usize }
struct Packet {}
struct Recipe {}
impl Derive<trait Read<trait Mark>> for Recipe {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn read() -> usize { 9 } }
    }
}
impl Read<trait Mark> for Packet { const fn read() -> usize { 1 } }
const fn run() -> usize {
    with (Recipe) { <Packet as Read<trait Mark>>::read() }
}
"#;
    let cause = prepare_err(source);
    assert!(
        cause.contains("scoped derive cannot preserve trait argument")
            && cause.contains("Use a written implementation header."),
        "{cause}"
    );
    let written = source
        .replace(
            "impl Read<trait Mark> for Packet { const fn read() -> usize { 1 } }",
            "impl Read<trait Mark> for Packet with (Recipe)",
        )
        .replace(
            "with (Recipe) { <Packet as Read<trait Mark>>::read() }",
            "<Packet as Read<trait Mark>>::read()",
        );
    assert_eq!(eval_const_fn_u256(&prepare(&written).unwrap(), "run"), "9");
}

#[test]
fn runtime_effect_with_projection_is_not_a_provider() {
    let source = r#"
trait Assoc { type Item }
struct RuntimeEffect<T> { val: u256 }
struct W {}
impl Assoc for W { type Item = u8 }

fn broken<T: Assoc>() {
    with (RuntimeEffect<T::Item> { val: 1 }) {}
}

fn caller() { broken<W>() }
"#;
    // No generation is involved, so preparation produces no output database.
    let (db, file) = input(source);
    assert!(prepare_file(&db, file).unwrap().is_none());
    let diagnostics = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !diagnostics.has_errors(&db),
        "{}",
        diagnostics.format_diags(&db)
    );

    // A `Derive` implementation whose receiver can match the type path makes
    // it a provider whose offers cannot be determined: it is refused where it
    // is written, not accepted as a value. The record literal of the same type
    // stays an ordinary value.
    let provider = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item, empty}

trait Assoc { type Item }
trait Tr {}
struct Wrap<X> {}
impl<X> Derive<trait Tr> for Wrap<X> {
    const fn derive(_ record: Record) -> Code<Item> { empty<Item>() }
}
struct W {}
impl Assoc for W { type Item = u8 }

fn broken<T: Assoc>() {
    with (Wrap<T::Item>) {}
}

fn caller() { broken<W>() }
"#;
    let cause = prepare_err(provider);
    assert!(
        cause.contains("derive could not determine the type of a provider"),
        "{cause}"
    );
    let value = provider.replace("with (Wrap<T::Item>) {}", "with (Wrap<T::Item> {}) {}");
    let (db, file) = input(&value);
    assert!(prepare_file(&db, file).unwrap().is_none());
    let diagnostics = db.run_on_top_mod(db.top_mod(file));
    assert!(
        !diagnostics.has_errors(&db),
        "{}",
        diagnostics.format_diags(&db)
    );
}

#[test]
fn declared_bound_answers_before_a_blanket_impl_needs_a_provider() {
    let prelude = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Tag { fn tag(self) -> u256 }
trait Need { fn need(self) -> u256 }
impl<U: Tag> Need for U { fn need(self) -> u256 { self.tag() } }
struct ProviderForTag {}
impl Derive<trait Tag> for ProviderForTag {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn tag(self) -> u256 { 1 } }
    }
}
fn helper<T: Need>(x: T) -> u256 { x.need() }
"#;
    // The call's goal is the caller's declared bound, so the provider that
    // could supply the blanket implementation's prerequisite is not asked.
    for body in [
        "fn use_need<T: Need>(x: T) -> u256 { with (ProviderForTag) { helper(x) } }",
        "fn use_need<T: Need>(x: T) -> u256 { with (ProviderForTag) { x.need() } }",
    ] {
        let source = format!("{prelude}{body}\n");
        let (db, file) = input(&source);
        let db = prepare_file(&db, file)
            .expect("the program is not refused")
            .unwrap_or(db);
        assert_eq!(output_diagnostics(&db), "", "{body}");
    }

    // The dictionary the caller received is the one used.
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Tag { const fn tag(self) -> u256 }
trait Need { const fn need(self) -> u256 }
impl<U: Tag> Need for U { const fn need(self) -> u256 { self.tag() } }
struct ProviderForTag {}
impl Derive<trait Tag> for ProviderForTag {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn tag(self) -> u256 { 1 } }
    }
}
struct R {}
impl Tag for R { const fn tag(self) -> u256 { 9 } }
const fn helper<T: Need>(x: T) -> u256 { x.need() }
const fn use_need<T: Need>(_ x: T) -> u256 { with (ProviderForTag) { helper(x) } }
const fn run() -> u256 { use_need(R {}) }
"#;
    let (db, file) = input(source);
    let db = prepare_file(&db, file)
        .expect("the program is not refused")
        .unwrap_or(db);
    assert_eq!(output_diagnostics(&db), "");
    assert_eq!(eval_const_fn_u256(&db, "run"), "9");
}

#[test]
fn unresolved_receiver_inside_with_reports_annotation_needed() {
    let header = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Foo { fn val(self) -> u256 }
trait Bar { fn bar(self) -> u256 }
struct P {}
impl Derive<trait Bar> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn bar(self) -> u256 { 2 } }
    }
}
struct G<T> { t: T }
impl<T> Foo for G<T> { fn val(self) -> u256 { 3 } }
"#;
    // The receiver's element type is never settled, so the call is reported
    // for its annotation; preparation must not select an implementation for
    // the unsettled use.
    for body in [
        "fn f() -> u256 {\n    let g = G { t: 1 }\n    with (P) { g.val() }\n}\n",
        // The same body without a `with` block is the control.
        "fn f() -> u256 {\n    let g = G { t: 1 }\n    g.val()\n}\n",
    ] {
        let source = format!("{header}{body}");
        let (db, file) = input(&source);
        let db = match prepare_file(&db, file) {
            Ok(Some(output)) => output,
            _ => db,
        };
        let diagnostics = output_diagnostics(&db);
        assert!(diagnostics.contains("8-0031"), "{body}\n{diagnostics}");
    }

    // The offered trait of the block also has a method of that name.
    let offered = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Foo { fn val(self) -> u256 }
impl Foo for u256 { fn val(self) -> u256 { 1 } }
trait Bar { fn val(self) -> u256 }
struct P {}
impl Derive<trait Bar> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn val(self) -> u256 { 2 } }
    }
}
struct G<T> { t: T }
impl<T> Foo for G<T> { fn val(self) -> u256 { 3 } }
fn f() -> u256 {
    let g = G { t: 1 }
    with (P) { g.val() }
}
"#;
    let (db, file) = input(offered);
    let db = match prepare_file(&db, file) {
        Ok(Some(output)) => output,
        _ => db,
    };
    let diagnostics = output_diagnostics(&db);
    assert!(diagnostics.contains("8-0031"), "{diagnostics}");
}

#[test]
fn with_operand_with_two_meanings_is_ambiguous() {
    let diagnostics_of = |source: &str| {
        let (db, file) = input(source);
        let db = match prepare_file(&db, file) {
            Ok(Some(output)) => output,
            _ => db,
        };
        output_diagnostics(&db)
    };
    let prelude = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Tr { fn op(self) -> u256 }
struct R { a: u256 }
struct P {}
impl Derive<trait Tr> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn op(self) -> u256 { 1 } }
    }
}
"#;
    // A provider type and a named implementation of one name.
    let named = format!(
        "{prelude}impl Tr for R {{ fn op(self) -> u256 {{ 5 }} }}\nimpl Tr for R as P {{ fn op(self) -> u256 {{ 6 }} }}\nfn f() -> u256 {{ with (P) {{ R {{ a: 0 }}.op() }} }}\n"
    );
    let found = diagnostics_of(&named);
    assert!(
        found.contains("ambiguous") && found.contains('P'),
        "{found}"
    );

    // A provider type and a value of one name.
    let value = format!(
        "{prelude}struct Eff {{ v: u256 }}\nconst P: Eff = Eff {{ v: 9 }}\nfn use_eff() -> u256 uses (e: Eff) {{ e.v }}\nfn f() -> u256 {{ with (P) {{ use_eff() }} }}\n"
    );
    let found = diagnostics_of(&value);
    assert!(
        found.contains("ambiguous") && found.contains('P'),
        "{found}"
    );

    // Control: a provider type alone still opens.
    let control = format!(
        "{prelude}impl Tr for R {{ fn op(self) -> u256 {{ 5 }} }}\nfn f() -> u256 {{ with (P) {{ R {{ a: 0 }}.op() }} }}\n"
    );
    assert_eq!(diagnostics_of(&control), "");

    // A private type written as an argument of the provider's path is
    // refused as it is in a signature, for a path and for a literal.
    let argument = |operand: &str| {
        format!(
            r#"
use core::derive::Derive
use core::meta::{{Record, Code, Item}}

trait Tr {{ fn op(self) -> u256 }}
mod m {{
    use core::derive::Derive
    use core::meta::{{Record, Code, Item}}
    struct Secret {{}}
    pub struct PubProvider<T> {{}}
    impl<T> Derive<trait super::Tr> for PubProvider<T> {{
        const fn derive(_ record: Record) -> Code<Item> {{
            quote {{ fn op(self) -> u256 {{ 1 }} }}
        }}
    }}
}}
struct R {{}}
fn f() -> u256 {{
    with ({operand}) {{ R {{}}.op() }}
}}
"#
        )
    };
    for operand in ["m::PubProvider<m::Secret>", "m::PubProvider<m::Secret> {}"] {
        let found = diagnostics_of(&argument(operand));
        assert!(found.contains("2-0003"), "{operand}\n{found}");
    }
}

// A derive provider is named by its type path; a value expression is always an
// effect value, even when its type implements `Derive`.
const PROVIDER_OPERAND_PRELUDE: &str = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Tr { fn op(self) -> u256 }
struct R { a: u256 }
struct P {}
impl Derive<trait Tr> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn op(self) -> u256 { 1 } }
    }
}
fn takes() -> u256 uses (e: P) { 1 }
"#;

#[test]
fn with_operand_names_a_provider_by_its_type_path() {
    let source = format!(
        "{PROVIDER_OPERAND_PRELUDE}fn f() -> u256 {{ with (P) {{ R {{ a: 0 }}.op() }} }}\n"
    );
    assert_eq!(prepared_diagnostics(&source), "");
}

/// A provider and the header that uses it are in a framed module. The frame is
/// read while the header's members are generated, so building the frame must not
/// wait on that generation.
const GENERATED_IN_FRAMED_MODULE: &str = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item as MetaItem}
pub struct Item {}
pub trait Price { fn price(self) -> u256 }
impl Price for Item { fn price(self) -> u256 { 100 } }
pub impl Price for Item as W { fn price(self) -> u256 { 70 } }
pub trait Total { fn total(self) -> u256 }
pub mod m {
    use super::*
    with (W, OPERAND)
    pub struct Plain {}
    impl Derive<trait Total> for Plain {
        const fn derive(_ record: Record) -> Code<MetaItem> {
            quote { fn total(self) -> u256 { Item {}.price() } }
        }
    }
    pub struct A {}
    HEADER
}
"#;

fn framed_module_diagnostics(operand: &str, header: &str) -> String {
    let source = GENERATED_IN_FRAMED_MODULE
        .replace("OPERAND", operand)
        .replace("HEADER", header);
    let (db, file) = input(&source);
    let db = match prepare_file(&db, file) {
        Ok(Some(output)) => output,
        _ => db,
    };
    output_diagnostics(&db)
}

/// The operand `Nope` names nothing: it is refused, and the header beside it
/// is generated.
#[test]
fn an_unknown_operand_beside_a_derive_header_in_the_same_module_is_refused() {
    let found = framed_module_diagnostics("Nope", "impl Total for A with (Plain)");
    assert!(found.contains("8-0012"), "{found}");
    assert_eq!(found.matches("error[").count(), 1, "{found}");
}

/// The operand names the header, an implementation that a provider generates:
/// the frame names it without waiting for the generation.
#[test]
fn an_operand_naming_a_derive_header_of_the_same_module_ends_without_a_cycle() {
    assert_eq!(
        framed_module_diagnostics("Gen", "impl Total for A as Gen with (Plain)"),
        ""
    );
}

/// `P {}` is an effect value: it offers no implementation of `Tr`, it is
/// accepted where an effect `P` is asked for, and nothing provides it where
/// none is given.
#[test]
#[ignore = "the literal route of check_with is removed on the metaprogramming layer (#2053); this base still has it"]
fn with_operand_literal_of_a_provider_type_is_an_effect_value() {
    let diagnostics_of = |body: &str| {
        let source = format!("{PROVIDER_OPERAND_PRELUDE}fn f() -> u256 {{ {body} }}\n");
        let (db, file) = input(&source);
        let db = match prepare_file(&db, file) {
            Ok(Some(output)) => output,
            _ => db,
        };
        output_diagnostics(&db)
    };
    assert_ne!(diagnostics_of("with (P {}) { R { a: 0 }.op() }"), "");
    assert_eq!(diagnostics_of("with (P {}) { takes() }"), "");
    assert_ne!(diagnostics_of("takes()"), "");
}

#[test]
fn open_provider_does_not_claim_traits_with_outputs() {
    let evaluated = |source: &str| {
        let (db, file) = input(source);
        let db = prepare_file(&db, file)
            .expect("the program is not refused")
            .unwrap_or(db);
        assert_eq!(output_diagnostics(&db), "");
        db
    };

    // An associated constant is found through the ordinary implementation,
    // not offered by the open provider.
    let constant = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait HasX { const X: u256 }
impl HasX for u256 { const X: u256 = 5 }
trait Other { const X: u256 }

struct OpenP {}
impl<P: * -> Constraint> Derive<P> for OpenP {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn nothing(self) {} }
    }
}
const fn f() -> u256 {
    with (OpenP) { u256::X }
}
"#;
    assert_eq!(eval_const_fn_u256(&evaluated(constant), "f"), "5");

    // A bound with an associated constant uses its ordinary implementation,
    // while a trait of the package without outputs is still generated.
    let bound = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait HasX { const X: u256 }
impl HasX for u256 { const X: u256 = 5 }
trait Tr { const fn op(self) -> u256 }
struct R {}
struct OpenP {}
impl<P: * -> Constraint> Derive<P> for OpenP {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn op(self) -> u256 { 1 } }
    }
}
const fn need_x<T: HasX>() -> u256 { T::X }
const fn f() -> u256 {
    with (OpenP) { need_x<u256>() }
}
const fn g() -> u256 {
    with (OpenP) { R {}.op() }
}
"#;
    let db = evaluated(bound);
    assert_eq!(eval_const_fn_u256(&db, "f"), "5");
    assert_eq!(eval_const_fn_u256(&db, "g"), "1");
}

#[test]
fn unselected_offered_probes_do_not_become_demands() {
    // The diagnostics of a program, or the cause when preparation refuses it.
    let outcome = |source: &str| {
        let (db, file) = input(source);
        match prepare_file(&db, file) {
            Err(error) => format!("refused: {}", error.cause),
            Ok(Some(output)) => output_diagnostics(&output),
            Ok(None) => output_diagnostics(&db),
        }
    };
    let prelude = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Foo { fn val(self) -> u256 }
impl Foo for u256 { fn val(self) -> u256 { 1 } }
trait Bar { fn val(self) -> u256 }
struct P {}
impl Derive<trait Bar> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn val(self) -> u256 { 2 } }
    }
}
"#;

    // A primitive receiver that the provider cannot serve: the written method
    // applies, and the provider's trait is not probed into a demand.
    let primitive = format!(
        "{prelude}fn f() -> u256 {{\n    let x: u256 = 5\n    with (P) {{ x.val() }}\n}}\n"
    );
    assert_eq!(outcome(&primitive), "");

    // The same through a declared bound on a type parameter.
    let parameter =
        format!("{prelude}fn g<T: Foo>(x: T) -> u256 {{\n    with (P) {{ x.val() }}\n}}\n");
    assert_eq!(outcome(&parameter), "");

    // A receiver whose private field only the admission of a generated
    // implementation would refuse: both methods apply, and no provider runs.
    let foreign = format!(
        "{prelude}mod m {{\n    pub struct S {{ x: u256 }}\n    pub fn mk() -> S {{ S {{ x: 1 }} }}\n}}\nimpl Foo for m::S {{ fn val(self) -> u256 {{ 4 }} }}\nfn f() -> u256 {{\n    with (P) {{ m::mk().val() }}\n}}\n"
    );
    let found = outcome(&foreign);
    assert!(
        found.contains("8-0026") && !found.contains("refused:"),
        "{found}"
    );

    // A receiver whose supertrait bound of the offered trait fails.
    let unsatisfied = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Marker {}
trait Foo { fn val(self) -> u256 }
trait Bar: Marker { fn val(self) -> u256 }
struct S { a: u256 }
impl Foo for S { fn val(self) -> u256 { 1 } }
struct P {}
impl Derive<trait Bar> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn val(self) -> u256 { 2 } }
    }
}
fn f() -> u256 {
    let s = S { a: 1 }
    with (P) { s.val() }
}
"#;
    let found = outcome(unsatisfied);
    assert!(
        found.contains("8-0026") && !found.contains("generated implementation admission failed"),
        "{found}"
    );

    // An authored record can receive `Bar` from the provider, so both methods
    // are candidates and the ambiguity stays.
    let generic = format!(
        "{prelude}struct G<T> {{ t: T }}\nimpl<T> Foo for G<T> {{ fn val(self) -> u256 {{ 3 }} }}\nfn f() -> u256 {{\n    let g = G<u8> {{ t: 1 }}\n    with (P) {{ g.val() }}\n}}\n"
    );
    let found = outcome(&generic);
    assert!(
        found.contains("8-0026") && !found.contains("refused:"),
        "{found}"
    );

    // The written method is the one that runs.
    let evaluated = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Foo { const fn val(self) -> u256 }
impl Foo for u256 { const fn val(self) -> u256 { 1 } }
trait Bar { const fn val(self) -> u256 }
struct P {}
impl Derive<trait Bar> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn val(self) -> u256 { 2 } }
    }
}
const fn f() -> u256 {
    let x: u256 = 5
    with (P) { x.val() }
}
"#;
    let (db, file) = input(evaluated);
    let db = prepare_file(&db, file)
        .expect("the program is not refused")
        .unwrap_or(db);
    assert_eq!(output_diagnostics(&db), "");
    assert_eq!(eval_const_fn_u256(&db, "f"), "1");
}

#[test]
fn effect_literal_with_unnormalized_projection_is_not_a_derive_provider() {
    // No `Derive` implementation exists, so each operand is an ordinary
    // effect value whose type mentions an associated type: a literal, and a
    // value bound under its key.
    let literal = r#"
trait Assoc {
    type Item
}
struct EmptyEffect<T> {}
fn needs_eff<T: Assoc>() uses (e: EmptyEffect<T::Item>) {}

fn caller<T: Assoc>() {
    with (EmptyEffect<T::Item> {}) { needs_eff<T>() }
}
"#;
    let keyed = r#"
trait Assoc {
    type Item
}
struct EmptyEffect<T> {}
fn needs_eff<T: Assoc>() uses (e: EmptyEffect<T::Item>) {}

fn caller<T: Assoc>(v: EmptyEffect<T::Item>) {
    with (EmptyEffect<T::Item> = v) { needs_eff<T>() }
}
"#;
    for (name, source) in [("literal", literal), ("keyed value", keyed)] {
        // No generation is involved, so preparation produces no output database.
        let (db, file) = input(source);
        assert!(
            prepare_file(&db, file).unwrap().is_none(),
            "{name}: expected no generation"
        );
        let diagnostics = db.run_on_top_mod(db.top_mod(file));
        assert!(
            !diagnostics.has_errors(&db),
            "{name}: {}",
            diagnostics.format_diags(&db)
        );
    }

    // An effect key is compared after it is normalized under the assumptions
    // of the body, whichever way it is written; what stays unreduced is as
    // rigid as a parameter.
    let prelude = r#"
trait Assoc {
    type Item
}
struct W {}
impl Assoc for W { type Item = u8 }
struct EmptyEffect<T> { n: u256 }
fn needs_eff_u8() -> u256 uses (e: EmptyEffect<u8>) { e.n }
fn needs_eff_item<T: Assoc>() -> u256 uses (e: EmptyEffect<T::Item>) { e.n }
"#;
    // The diagnostics of a program that needs no generation, and its codes.
    let check = |source: &str| {
        let source = format!("{prelude}{source}");
        let (db, file) = input(&source);
        assert!(prepare_file(&db, file).unwrap().is_none());
        let text = {
            let diagnostics = db.run_on_top_mod(db.top_mod(file));
            if diagnostics.has_errors(&db) {
                diagnostics.format_diags(&db)
            } else {
                String::new()
            }
        };
        (db, text)
    };
    let codes = |text: &str| {
        let mut codes: Vec<_> = text
            .lines()
            .filter_map(|line| line.strip_prefix("error[")?.split(']').next())
            .map(str::to_owned)
            .collect();
        codes.sort();
        codes
    };

    // (a) The bound makes `T::Item` the key `u8`. No other provider is in
    // scope, so the bound value is the one the callee reads.
    let (_, text) = check(
        r#"
fn f<T: Assoc<Item = u8>>(v: EmptyEffect<T::Item>) -> u256 {
    with (EmptyEffect<T::Item> = v) { needs_eff_u8() }
}
"#,
    );
    assert_eq!(text, "", "(a)");

    // (b) The reverse: a key written `u8` serves a requirement `T::Item`.
    let (_, text) = check(
        r#"
fn g<T: Assoc<Item = u8>>(v: EmptyEffect<u8>) -> u256 {
    with (EmptyEffect<u8> = v) { needs_eff_item<T>() }
}
"#,
    );
    assert_eq!(text, "", "(b)");

    // (c) Two bindings of one key behave alike in both spellings.
    let (_, plain) = check(
        r#"
fn two(a: EmptyEffect<u8>, b: EmptyEffect<u8>) -> u256 {
    with (EmptyEffect<u8> = a, EmptyEffect<u8> = b) { needs_eff_u8() }
}
"#,
    );
    let (_, projected) = check(
        r#"
fn two<T: Assoc<Item = u8>>(a: EmptyEffect<T::Item>, b: EmptyEffect<u8>) -> u256 {
    with (EmptyEffect<T::Item> = a, EmptyEffect<u8> = b) { needs_eff_u8() }
}
"#,
    );
    assert_eq!(codes(&plain), codes(&projected), "(c) {plain}\n{projected}");

    // (d) Without the equality bound the key is not known to be `u8`.
    let (_, text) = check(
        r#"
fn h<T: Assoc>(v: EmptyEffect<T::Item>) -> u256 {
    with (EmptyEffect<T::Item> = v) { needs_eff_u8() }
}
"#,
    );
    assert!(
        text.contains("missing effect `EmptyEffect<u8>`"),
        "(d) {text}"
    );
}

const CHAINED_SIBLINGS: &str = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Tr { fn op(self) -> u256 }
trait Seed { const fn seed() -> u256 }
struct A { a: u256 }
struct B { a: u256 }
struct Slow {}
impl Derive<trait Tr> for Slow {
    const fn derive(_ record: Record) -> Code<Item> {
        var i: u256 = 0
        while true { i += 1 }
        quote { fn op(self) -> u256 { 1 } }
    }
}
struct Other {}
impl Derive<trait Seed> for Other {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> u256 { 3 } }
    }
}
const fn helper() -> u256 { with (Other) { B::seed() } }
struct Chain {}
impl Derive<trait Tr> for Chain {
    const fn derive(_ record: Record) -> Code<Item> {
        let x: u256 = helper()
        quote { fn op(self) -> u256 { 2 } }
    }
}
BODY
"#;

#[test]
fn chained_provider_refusal_precedes_earlier_sibling_provider() {
    // The batch of one round holds a provider that never ends and a provider
    // that opens another provider. The refusal comes before either runs,
    // whichever block is written first, and whether the requests are scoped
    // blocks or written headers.
    let bodies = [
        "fn f() -> u256 { with (Slow) { A { a: 0 }.op() } + with (Chain) { B { a: 0 }.op() } }",
        "fn f() -> u256 { with (Chain) { B { a: 0 }.op() } + with (Slow) { A { a: 0 }.op() } }",
        "impl Tr for A with (Slow)\nimpl Tr for B with (Chain)",
        "impl Tr for B with (Chain)\nimpl Tr for A with (Slow)",
    ];
    for body in bodies {
        let cause = prepare_err(&CHAINED_SIBLINGS.replace("BODY", body));
        assert!(cause.contains(RULE), "{body}: {cause}");
        assert!(!cause.contains("step limit"), "{body}: {cause}");
    }
}

#[test]
fn generated_method_chosen_by_its_arguments_keeps_its_pending_request() {
    // `Foo::m` is written and does not take the `u16` argument. `Bar::m` comes
    // from a header and applies to `W<Rec>` only when `Rec: Need`, which the
    // provider of the block supplies. The call runs `Bar::m`, so the request
    // for `Need` is a demand of the body.
    let source = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}

trait Need { const fn need() -> u256 }
struct Rec {}
struct Gate {}
impl Derive<trait Need> for Gate {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn need() -> u256 { 0 } }
    }
}

trait Foo { const fn m(self, _ a: u8) -> u256 }
trait Bar { const fn m(self, _ a: u16) -> u256 }
struct W<T> { t: T }
impl<T> Foo for W<T> { const fn m(self, _ a: u8) -> u256 { 1 } }
struct BarP {}
impl Derive<trait Bar> for BarP {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn m(self, _ a: u16) -> u256 { 2 } }
    }
}
impl<T: Need> Bar for W<T> with (BarP)

const fn run() -> u256 {
    let w = W<Rec> { t: Rec {} }
    let a: u16 = 1
    with (Gate) { w.m(a) }
}
"#;
    let output = prepare(source).unwrap_or_else(|cause| panic!("{cause}"));
    assert_eq!(output_diagnostics(&output), "");
    assert_eq!(eval_const_fn_u256(&output, "run"), "2");
}

#[test]
fn deferred_codec_goal_in_a_root_function_is_served_by_its_scoped_provider() {
    // The element type of the array is generic in `write`, so the codec proof
    // is deferred until the call `write<u8>`. The goal needs `Elem<u8, Arg>:
    // SolPacked`, which needs `Arg: Gate`, answered by the provider of the
    // block inside `write`.
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}
use std::evm::{SolArray, SolPacked}

trait Gate {
    fn code(_ value: u8) -> u8
}

pub struct Arg { value: u8 }
impl Gate for Arg {
    fn code(_ value: u8) -> u8 { value }
}

struct ProvideGate {}
impl Derive<trait Gate> for ProvideGate {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { fn code(_ value: u8) -> u8 { value ^ 1 } }
    }
}

pub struct Elem<K, T> { pub value: u8 }
impl<T: Gate> SolPacked for Elem<u8, T> {
    const BITS: u256 = 8
    fn from_packed(_ word: u256) -> Self {
        Elem { value: T::code(word.downcast_truncate()) }
    }
    fn to_packed(own self) -> u256 { T::code(self.value) as u256 }
}

pub fn write<K>(array: mut SolArray<Elem<K, Arg>>) {
    with (ProvideGate) { array[0] = Elem { value: 7 } }
}

pub fn root(array: mut SolArray<Elem<u8, Arg>>) {
    write<u8>(array: mut array)
}
"#;
    let output = prepare(source).unwrap_or_else(|cause| panic!("{cause}"));
    assert_eq!(output_diagnostics(&output), "");
}

#[test]
fn forwarded_provider_condition_is_refused_before_any_provider_runs() {
    // The condition of `Gated` opens another provider, which a condition may
    // not do. `Via<Gated>` forwards to it, so the program is refused as well,
    // and `derive` does not run in either case.
    let template = r#"
use core::derive::Derive
use core::meta::{Record, Code, Item}
trait Score { const fn score() -> u256 }
trait Seed { const fn seed() -> u256 }
struct Pair {}
struct B {}
impl Derive<trait Seed> for B {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn seed() -> u256 { 42 } }
    }
}
struct Gated {}
impl Derive<trait Score> for Gated where { with (B) { Pair::seed() == 42 } } {
    const fn derive(_ record: Record) -> Code<Item> {
        let zero: u256 = 0
        let fault = 1 / zero
        quote { const fn score() -> u256 { ${fault} } }
    }
}
struct Via<P> {}
impl<G: * -> Constraint, P: Derive<G>> Derive<G> for Via<P> {
    const fn derive(_ record: Record) -> Code<Item> {
        <P as Derive<G>>::derive(record)
    }
}
const fn run() -> u256 { with (OPENING) { Pair::score() } }
"#;
    for opening in ["Gated", "Via<Gated>"] {
        let cause = prepare_err(&template.replace("OPENING", opening));
        assert!(
            cause.contains("prepared generated implementation")
                || (cause.contains("decides whether the provider applies") && cause.contains(RULE)),
            "{opening}: {cause}"
        );
        assert!(!cause.contains("division by zero"), "{opening}: {cause}");
    }
}

/// A provider offers the family it names when the goal omits a defaulted
/// parameter: the method of an offered trait is looked up at that family, not
/// at holes that nothing in the call fixes.
#[test]
fn scoped_lookup_uses_the_unique_offered_family() {
    let sources = [
        (
            "const default",
            r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Sized2<const N: usize = 3> { const fn n(self) -> usize }
struct P {}
impl Derive<trait Sized2> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn n(self) -> usize { 3 } }
    }
}
struct R { a: u256 }
const fn run() -> usize {
    with (P) { R { a: 0 }.n() }
}
"#,
            "3",
        ),
        (
            "type default",
            r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Sized2<T = u8> { const fn n(self) -> usize }
struct P {}
impl Derive<trait Sized2> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn n(self) -> usize { 3 } }
    }
}
struct R { a: u256 }
const fn run() -> usize {
    with (P) { R { a: 0 }.n() }
}
"#,
            "3",
        ),
        (
            "path call",
            r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Scale<T = u8> { const fn scale() -> usize }
struct Pair { a: u256 }
struct P {}
impl Derive<trait Scale> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn scale() -> usize { 5 } }
    }
}
const fn run() -> usize {
    with (P) { Pair::scale() }
}
"#,
            "5",
        ),
        (
            "two closed families keep the type of the use",
            r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Conv<T> { const fn conv(self) -> T }
struct R { a: u256 }
struct P {}
impl Derive<trait Conv<u8>> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn conv(self) -> u8 { 1 } }
    }
}
impl Derive<trait Conv<u16>> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn conv(self) -> u16 { 2 } }
    }
}
const fn run() -> u16 {
    let x: u8 = with (P) { R { a: 0 }.conv() }
    x as u16
}
"#,
            "1",
        ),
    ];
    for (name, source, expected) in sources {
        let output = prepare(source).unwrap_or_else(|cause| panic!("{name}: {cause}"));
        assert_eq!(output_diagnostics(&output), "", "{name}");
        assert_eq!(eval_const_fn_u256(&output, "run"), expected, "{name}");
    }
}

/// The omitted default and the written default are one family, so two
/// providers that offer them overlap, whether or not the block uses the trait.
#[test]
fn scoped_providers_that_spell_one_family_two_ways_overlap() {
    let source = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Fixed<const N: usize = 4> { const fn fixed() -> usize }
struct Target {}
struct Omitted {}
struct Written {}
impl Derive<trait Fixed> for Omitted {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn fixed() -> usize { 1 } }
    }
}
impl Derive<trait Fixed<4>> for Written {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn fixed() -> usize { 2 } }
    }
}
impl Fixed for Target { const fn fixed() -> usize { 0 } }
const fn idle() -> usize {
    with (OPENINGS) { 0 }
}
"#;
    for openings in ["Omitted, Written", "Written, Omitted"] {
        let failure = prepare_err(&source.replace("OPENINGS", openings));
        assert!(
            failure.contains("two derive providers for the same trait application"),
            "{openings}: {failure}"
        );
    }
    // The same program that uses the trait stays refused, and one provider
    // alone is used.
    let used = source.replace("{ 0 }\n}", "{ <Target as Fixed>::fixed() }\n}");
    let used = used.replace("const fn idle()", "const fn run()");
    for openings in ["Omitted, Written", "Written, Omitted"] {
        let failure = prepare_err(&used.replace("OPENINGS", openings));
        assert!(
            failure.contains("two derive providers for"),
            "{openings}: {failure}"
        );
    }
    let output =
        prepare(&used.replace("OPENINGS", "Omitted")).unwrap_or_else(|cause| panic!("{cause}"));
    assert_eq!(eval_const_fn_u256(&output, "run"), "1");
}

const FORWARDING_HEAD: &str = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Read<A> { const fn read() -> u256 }
struct Packet {}
struct Small {}
struct Large {}
struct Generic {}
struct Direct {}
struct Via2<P, Q> {}

impl Read<u8> for Packet { const fn read() -> u256 { 1 } }
impl Read<u16> for Packet { const fn read() -> u256 { 2 } }

impl Derive<trait Read<u8>> for Small {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 10 } } }
}
impl Derive<trait Read<u16>> for Large {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 30 } } }
}
impl<A> Derive<trait Read<A>> for Generic {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 50 } } }
}
impl Derive<trait Read<u8>> for Direct {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 70 } } }
}
impl<G: * -> Constraint, P: Derive<G>, Q: Derive<G>> Derive<G> for Via2<P, Q> {
    const fn derive(_ record: Record) -> Code<Item> {
        <P as Derive<G>>::derive(record)
    }
}
"#;

/// A forwarding provider with an open restrictor still offers the closed
/// family of its other operand, so an idle header that overlaps through it is
/// refused as it is with closed restrictors.
#[test]
fn forwarding_provider_with_an_open_restrictor_keeps_its_closed_offer() {
    for openings in [
        "Via2<Small, Generic>, Direct",
        "Direct, Via2<Small, Generic>",
    ] {
        let source =
            format!("{FORWARDING_HEAD}\nconst fn idle() -> u256 {{ with ({openings}) {{ 0 }} }}\n");
        let failure = prepare_err(&source);
        assert!(
            failure.contains("two derive providers for the same trait application"),
            "{openings}: {failure}"
        );
    }
    // The families that do not overlap are accepted and evaluate.
    let source = format!(
        "{FORWARDING_HEAD}
const fn run() -> u256 {{
    with (Via2<Small, Generic>, Large) {{
        <Packet as Read<u8>>::read() + <Packet as Read<u16>>::read()
    }}
}}
"
    );
    let output = prepare(&source).unwrap_or_else(|cause| panic!("{cause}"));
    assert_eq!(output_diagnostics(&output), "");
    assert_eq!(eval_const_fn_u256(&output, "run"), "40");
}

/// The work limit counts the provider's implementations once per search, not
/// once per family of the goal.
#[test]
fn provider_work_limit_is_independent_of_the_families_of_the_goal() {
    use std::fmt::Write;

    let mut source = String::from(
        "use core::derive::Derive
use core::meta::{Record, Code, Item}
struct P {}
struct S {}
trait Big<A = u8, B = u16> { const fn big() -> usize }
impl Derive<trait Big> for P {
    const fn derive(_ record: Record) -> Code<Item> {
        quote { const fn big() -> usize { 42 } }
    }
}
",
    );
    for index in 1..=100 {
        write!(
            source,
            "trait T{index} {{ const fn f{index}() -> usize }}
impl Derive<trait T{index}> for P {{
    const fn derive(_ record: Record) -> Code<Item> {{
        quote {{ const fn f{index}() -> usize {{ {index} }} }}
    }}
}}
"
        )
        .unwrap();
    }
    source.push_str("const fn run() -> usize { with (P) { <S as Big>::big() } }\n");
    let output = prepare(&source).unwrap_or_else(|cause| panic!("{cause}"));
    assert_eq!(output_diagnostics(&output), "");
    assert_eq!(eval_const_fn_u256(&output, "run"), "42");
}

/// Providers for the forwarding tests: `Fwd`, `Via`, `Both` and `F8` bound
/// another provider on their own family, `Fix` and `Cross` on another one.
const FORWARDING_FAMILIES: &str = r#"
use core::derive::Derive
use core::meta::{Code, Item, Record}

trait Read<A> { const fn read() -> u256 }
trait Write<A> { const fn write() -> u256 }
struct Packet {}
struct Plain {}
struct Small {}
struct Large {}
struct Generic {}
struct Direct {}
struct LargeW {}
struct Fwd<P> {}
struct Via<P> {}
struct Fix<P> {}
struct Cross<P> {}
struct Both<P, Q> {}
struct F8<P> {}

impl Read<u8> for Packet { const fn read() -> u256 { 1 } }
impl Read<u16> for Packet { const fn read() -> u256 { 2 } }
impl Write<u16> for Packet { const fn write() -> u256 { 3 } }

impl Derive<trait Read<u8>> for Small {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 10 } } }
}
impl Derive<trait Read<u16>> for Large {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 30 } } }
}
impl<A> Derive<trait Read<A>> for Generic {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 50 } } }
}
impl Derive<trait Read<u8>> for Direct {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn read() -> u256 { 70 } } }
}
impl Derive<trait Write<u16>> for LargeW {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn write() -> u256 { 90 } } }
}
impl<K, P: Derive<trait Read<K>>> Derive<trait Read<K>> for Fwd<P> {
    const fn derive(_ record: Record) -> Code<Item> { <P as Derive<trait Read<K>>>::derive(record) }
}
impl<G: * -> Constraint, P: Derive<G>> Derive<G> for Via<P> {
    const fn derive(_ record: Record) -> Code<Item> { <P as Derive<G>>::derive(record) }
}
impl<K, P: Derive<trait Read<u8>>> Derive<trait Read<K>> for Fix<P> {
    const fn derive(_ record: Record) -> Code<Item> { <P as Derive<trait Read<u8>>>::derive(record) }
}
impl<K, P: Derive<trait Read<K>>> Derive<trait Write<K>> for Cross<P> {
    const fn derive(_ record: Record) -> Code<Item> { quote { const fn write() -> u256 { 11 } } }
}
impl<K, P: Derive<trait Read<K>>, Q: Derive<trait Read<K>>> Derive<trait Read<K>> for Both<P, Q> {
    const fn derive(_ record: Record) -> Code<Item> { <P as Derive<trait Read<K>>>::derive(record) }
}
impl<P: Derive<trait Read<u8>>> Derive<trait Read<u8>> for F8<P> {
    const fn derive(_ record: Record) -> Code<Item> { <P as Derive<trait Read<u8>>>::derive(record) }
}
"#;

/// The database to evaluate in: the prepared output when some provider answers a
/// goal, and the source itself when every goal falls to ordinary lookup and no
/// generation is needed.
fn prepare_or_unchanged(source: &str) -> Result<DriverDataBase, String> {
    let (db, file) = input(source);
    match prepare_file(&db, file).map_err(|e| e.cause)? {
        Some(output) => Ok(output),
        None => Ok(db),
    }
}

fn forwarding_source(openings: &str, goals: &str) -> String {
    let goals = goals.replace("U8", "<Packet as Read<u8>>::read()");
    let goals = goals.replace("U16", "<Packet as Read<u16>>::read()");
    format!(
        "{FORWARDING_FAMILIES}
const fn run() -> u256 {{
    with ({openings}) {{ {goals} }}
}}
"
    )
}

#[test]
fn scoped_parameterized_forwarder_restricts_by_its_bound() {
    for (openings, goals, expected) in [
        ("Fwd<Small>, Large", "U8 + U16", "40"),
        ("Large, Fwd<Small>", "U8 + U16", "40"),
        ("Fwd<Fwd<Small>>, Large", "U8 + U16", "40"),
        ("Fwd<Large>, Fwd<Small>", "U8 + U16", "40"),
        ("Via<Fwd<Small>>, Large", "U8 + U16", "40"),
        ("Both<Small, Direct>, Large", "U8 + U16", "40"),
        ("F8<Large>, Direct", "U8", "70"),
        // A forwarder whose bound cannot serve the goal does not claim it, so
        // the goal falls to the written implementation, as for `Via<Small>`.
        ("Fwd<Small>", "U16", "2"),
        ("F8<Large>", "U8", "1"),
    ] {
        let source = forwarding_source(openings, goals);
        let output =
            prepare_or_unchanged(&source).unwrap_or_else(|cause| panic!("{openings}: {cause}"));
        assert_eq!(output_diagnostics(&output), "", "{openings}");
        assert_eq!(eval_const_fn_u256(&output, "run"), expected, "{openings}");
    }
}

#[test]
fn scoped_parameterized_forwarder_overlap_stays_refused() {
    for (openings, goals) in [
        ("Fwd<Small>, Direct", "U8"),
        ("Direct, Fwd<Small>", "U8"),
        ("Fwd<Generic>, Large", "U16"),
        ("Large, Fwd<Generic>", "U16"),
        ("Fwd<Fwd<Small>>, Direct", "U8"),
        ("Fix<Small>, Large", "U16"),
    ] {
        let failure = prepare_err(&forwarding_source(openings, goals));
        assert!(
            failure.contains("two derive providers"),
            "{openings}: {failure}"
        );
    }
}

/// A bound on another family does not narrow a provider (the limit of the
/// same-family rule): both refusals below are conservative.
#[test]
fn scoped_forwarder_bound_on_another_family_does_not_narrow() {
    let failure = prepare_err(&forwarding_source(
        "Cross<Small>, LargeW",
        "<Packet as Write<u16>>::write()",
    ));
    assert!(failure.contains("two derive providers"), "{failure}");
    let failure = prepare_err(&forwarding_source("Fix<Large>", "U8"));
    assert!(
        failure.contains("has no `impl Derive<trait Read<u8>>` that applies"),
        "{failure}"
    );
}

/// A provider whose bounds leave it nothing to offer is still a provider: it
/// answers no goal, and every goal falls to ordinary lookup. This includes a
/// forwarder over a type without a `Derive` implementation.
#[test]
fn scoped_provider_with_nothing_to_offer_answers_no_goal() {
    for (openings, goals, expected) in [
        ("Via<Plain>", "U8", "1"),
        ("Via<Plain>, Direct", "U8", "70"),
        ("Both<Small, Large>", "U8", "1"),
        ("Fwd<Plain>", "U8", "1"),
        ("F8<Large>, Large", "U8 + U16", "31"),
    ] {
        let source = forwarding_source(openings, goals);
        let output =
            prepare_or_unchanged(&source).unwrap_or_else(|cause| panic!("{openings}: {cause}"));
        assert_eq!(output_diagnostics(&output), "", "{openings}");
        assert_eq!(eval_const_fn_u256(&output, "run"), expected, "{openings}");
    }
}

/// A type with no `Derive` implementation is not a provider: `Plain` in a
/// `with` list is an ordinary operand, and a struct type path is not a value.
#[test]
fn scoped_operand_without_derive_implementation_is_a_value() {
    let source = forwarding_source("Plain", "U8");
    let failure = match prepare(&source) {
        Ok(output) => output_diagnostics(&output),
        Err(cause) => cause.to_string(),
    };
    assert!(failure.contains("expected unit variant"), "{failure}");
}
