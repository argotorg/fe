use cranelift_entity::EntityRef;
use fe_hir::{
    analysis::{
        initialize_analysis_pass,
        semantic::{
            BinaryOp, SBlockId, SExpr, SLocalId, SStmtKind, STerminatorKind, SemConstScalar,
            SemConstValue, SemanticInstance, SemanticVerifyError, access::check_semantic_accesses,
            identity_semantic_instance_key, normalized::normalize_semantic_body,
            semantic_may_return, verify_semantic_body,
        },
        ty::{
            diagnostics::{BodyDiag, FuncBodyDiag},
            ty_check::{BodyOwner, check_contract_recv_arm_body, check_func_body},
        },
    },
    hir_def::{ItemKind, expr::CompBinOp},
    test_db::HirAnalysisTestDb,
};

fn find_func<'db>(
    db: &'db HirAnalysisTestDb,
    top_mod: fe_hir::hir_def::TopLevelMod<'db>,
    func_name: &str,
) -> fe_hir::hir_def::Func<'db> {
    top_mod
        .all_items(db)
        .iter()
        .find_map(|item| match item {
            ItemKind::Func(func)
                if func
                    .name(db)
                    .to_opt()
                    .is_some_and(|name| name.data(db) == func_name) =>
            {
                Some(*func)
            }
            _ => None,
        })
        .unwrap_or_else(|| panic!("missing function `{func_name}`"))
}

fn first_assignment_ty<'db>(
    db: &'db HirAnalysisTestDb,
    body: &fe_hir::analysis::semantic::SemanticBody<'db>,
    pred: impl Fn(&SExpr<'db>) -> bool,
) -> String {
    body.blocks
        .iter()
        .flat_map(|block| block.stmts.iter())
        .find_map(|stmt| match &stmt.kind {
            SStmtKind::Assign { dst, expr } if pred(expr) => {
                Some(body.locals[dst.index()].ty.pretty_print(db).to_string())
            }
            _ => None,
        })
        .expect("missing matching assignment")
}
#[test]
fn nested_wrapper_optional_projection_match_keeps_access_payload_type() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "pattern_lowering.fe".into(),
        r#"
msg Msg {
    #[selector = 1]
    Take -> u256,
}

struct Cell {
    value: u256,
}

impl Cell {
    fn try_get(mut self) -> Option<mut u256> {
        Option::Some(mut self.value)
    }
}

struct Wrapper {
    inner: Cell,
}

pub contract C {
    mut wrapped: Wrapper,

    recv Msg {
        Take -> u256 uses (mut wrapped) {
            match wrapped.inner.try_get() {
                Option::Some(value) => value
                Option::None => 0
            }
        }
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let contract = top_mod
        .all_contracts(&db)
        .iter()
        .copied()
        .find(|contract| {
            contract
                .name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "C")
        })
        .expect("missing contract");
    let (diags, _) = check_contract_recv_arm_body(&db, contract, 0, 0).clone();
    assert!(diags.is_empty(), "{diags:?}");

    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(
            &db,
            BodyOwner::ContractRecvArm {
                contract,
                recv_idx: 0,
                arm_idx: 0,
            },
        ),
    );
    let body = instance.body(&db);

    assert_eq!(
        first_assignment_ty(&db, body, |expr| matches!(expr, SExpr::InspectPlace { .. })),
        "Option<mut u256>"
    );
}
#[test]
fn empty_enum_match_lowers_to_unreachable() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "pattern_lowering.fe".into(),
        r#"
enum Empty {}

fn eliminate(value: Empty) -> u8 {
    match value {}
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = find_func(&db, top_mod, "eliminate");
    let (diags, _) = check_func_body(&db, func).clone();
    assert!(diags.is_empty(), "{diags:?}");

    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
    );
    let body = instance.body(&db);

    assert!(
        body.blocks
            .iter()
            .any(|block| matches!(block.terminator.kind, STerminatorKind::Unreachable))
    );
}

#[test]
fn uninhabited_coercion_and_dead_projections_normalize_cleanly() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "uninhabited_lowering.fe".into(),
        r#"
use core::result::Result

enum Empty {}
struct Mixed {
    a: u256,
    b: !,
}

fn coerce_never(x: !) -> u256 {
    x
}

fn coerce_never_let(x: !) -> u256 {
    let y: u256 = x
    y
}

fn dead_proj(m: Mixed) -> u256 {
    m.a
}

fn dead_variant_proj(r: Result<Mixed, u256>) -> u256 {
    match r {
        Result::Ok(v) => v
        Result::Err(m) => m.a
    }
}

fn take_pair(_ a: mut u256, _ b: mut u256) {}

fn bad_borrow_in_dead_code(mut m: Mixed) {
    let r1 = mut m.a
    let r2 = mut m.a
    take_pair(r1, r2)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    for (name, expected_may_return) in [
        ("coerce_never", false),
        ("coerce_never_let", false),
        ("dead_proj", false),
        ("dead_variant_proj", true),
    ] {
        let func = find_func(&db, top_mod, name);
        let (diags, _) = check_func_body(&db, func).clone();
        assert!(diags.is_empty(), "{name}: {diags:?}");

        let instance = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
        );
        normalize_semantic_body(&db, instance)
            .unwrap_or_else(|err| panic!("{name} failed normalization: {err:?}"));
        assert_eq!(
            semantic_may_return(&db, instance),
            expected_may_return,
            "{name} may_return mismatch"
        );
    }

    // Borrow checking must still catch aliasing bugs inside functions taking `Mixed`
    // (`Mixed` is uninhabited, NOT zero-sized in HIR).
    let bad = find_func(&db, top_mod, "bad_borrow_in_dead_code");
    let bad_instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(bad, None)),
    );
    let access_result = check_semantic_accesses(&db, bad_instance);
    assert!(
        access_result.is_err(),
        "expected borrow conflict in `bad_borrow_in_dead_code`, got Ok"
    );
}

// A `!` expression in a context expecting another type is lowered as the `!`
// it is, whatever its form.
#[test]
fn never_coercions_normalize_in_every_expression_form() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "never_coercions.fe".into(),
        r#"
use core::result::Result

struct Mixed {
    a: u256,
    b: !,
}

fn never() -> ! {
    loop {}
}

fn binding(x: !) -> u256 {
    x
}

fn binding_ref(r: ref !) -> u256 {
    r
}

fn call() -> u256 {
    never()
}

fn field(m: Mixed) -> u256 {
    m.b
}

fn pointer_field(p: *Mixed) -> u256 {
    unsafe { (*p).b }
}

fn deref(p: *!) -> u256 {
    unsafe { *p }
}

fn index(p: *[!; 2], i: usize) -> u256 {
    unsafe { (*p)[i] }
}

fn located_by_call(p: *Mixed) -> u256 {
    unsafe { (*id(p)).b }
}

fn id(p: *Mixed) -> *Mixed {
    p
}

fn try_never(r: own Result<u256, !>) -> Result<u256, u256> {
    let v: u256 = r?
    Result::Ok(v)
}

fn try_never_error(r: own Result<!, u256>) -> Result<u256, u256> {
    let v: u256 = r?
    Result::Ok(v)
}

fn operand(p: *!) -> u256 {
    1 + unsafe { *p }
}

fn closure_capture(x: own !) -> u256 {
    let f = || -> u256 { x }
    f()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    for (name, expected_may_return) in [
        ("binding", false),
        ("binding_ref", false),
        ("call", false),
        ("field", false),
        ("pointer_field", false),
        ("deref", false),
        ("index", false),
        ("located_by_call", false),
        ("try_never", true),
        ("try_never_error", true),
        ("operand", false),
        ("closure_capture", false),
    ] {
        let func = find_func(&db, top_mod, name);
        let (diags, _) = check_func_body(&db, func).clone();
        assert!(diags.is_empty(), "{name}: {diags:?}");

        let instance = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
        );
        normalize_semantic_body(&db, instance)
            .unwrap_or_else(|err| panic!("{name} failed normalization: {err:?}"));
        check_semantic_accesses(&db, instance)
            .unwrap_or_else(|err| panic!("{name} failed access checking: {err:?}"));
        assert_eq!(
            semantic_may_return(&db, instance),
            expected_may_return,
            "{name} may_return mismatch"
        );
    }
}

// A condition that ends its block leaves the branches after it dead; they
// are not lowered, so nothing in them uses a value no path defines.
#[test]
fn conditions_that_end_their_block_normalize() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "dead_branches.fe".into(),
        r#"
struct D {
    x: u256,
}

impl core::ops::Drop for D {
    fn drop(own self) {}
}

struct HasNever {
    a: u256,
    n: !,
}

fn mk() -> D {
    D { x: 1 }
}

fn never() -> ! {
    loop {}
}

fn returning_condition(_ x: u256) -> u256 {
    if { return 5 } {
        1
    } else {
        2
    }
}

fn never_condition(_ x: !) -> u256 {
    if x {
        1
    } else {
        2
    }
}

fn never_place_condition(_ p: *HasNever) -> u256 {
    if unsafe { (*p).n } {
        1
    } else {
        2
    }
}

fn chain_diverging_call() {
    if let _c = mk() && never() {}
}

fn chain_returning() {
    if let _c = mk() && { return } {}
}

fn chain_never_binding(_ x: own !) {
    if let _c = mk() && x {}
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    for (name, expected_may_return) in [
        ("returning_condition", true),
        ("never_condition", false),
        ("never_place_condition", false),
        ("chain_diverging_call", false),
        ("chain_returning", true),
        ("chain_never_binding", false),
    ] {
        let func = find_func(&db, top_mod, name);
        let (diags, _) = check_func_body(&db, func).clone();
        assert!(diags.is_empty(), "{name}: {diags:?}");

        let instance = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
        );
        normalize_semantic_body(&db, instance)
            .unwrap_or_else(|err| panic!("{name} failed normalization: {err:?}"));
        check_semantic_accesses(&db, instance)
            .unwrap_or_else(|err| panic!("{name} failed access checking: {err:?}"));
        assert_eq!(
            semantic_may_return(&db, instance),
            expected_may_return,
            "{name} may_return mismatch"
        );
    }
}

fn semantic_body<'db>(
    db: &'db HirAnalysisTestDb,
    top_mod: fe_hir::hir_def::TopLevelMod<'db>,
    name: &str,
) -> &'db fe_hir::analysis::semantic::SemanticBody<'db> {
    let func = find_func(db, top_mod, name);
    let (diags, _) = check_func_body(db, func).clone();
    assert!(diags.is_empty(), "{name}: {diags:?}");
    let instance = SemanticInstance::new(
        db,
        identity_semantic_instance_key(db, BodyOwner::Func(func, None)),
    );
    instance.body(db)
}

/// The integer keys of each `SwitchInt` in `body`, as decimal strings, in case order.
fn switch_int_keys<'db>(
    db: &'db HirAnalysisTestDb,
    body: &fe_hir::analysis::semantic::SemanticBody<'db>,
) -> Vec<Vec<String>> {
    body.blocks
        .iter()
        .filter_map(|block| match &block.terminator.kind {
            STerminatorKind::SwitchInt { cases, .. } => Some(
                cases
                    .iter()
                    .map(|(key, _)| match key.value(db) {
                        SemConstValue::Scalar {
                            value: SemConstScalar::Int { value },
                            ..
                        } => value.to_string(),
                        other => panic!("integer switch key is not an integer: {other:?}"),
                    })
                    .collect(),
            ),
            _ => None,
        })
        .collect()
}

fn count_terminators<'db>(
    body: &fe_hir::analysis::semantic::SemanticBody<'db>,
    pred: impl Fn(&STerminatorKind<'db>) -> bool,
) -> usize {
    body.blocks
        .iter()
        .filter(|block| pred(&block.terminator.kind))
        .count()
}

/// A branch whose condition is `==` of a value against a constant: the shape
/// the lowering used to emit for each integer key.
fn literal_eq_branches(body: &fe_hir::analysis::semantic::SemanticBody<'_>) -> usize {
    body.blocks
        .iter()
        .filter(|block| {
            let STerminatorKind::Branch { cond, .. } = &block.terminator.kind else {
                return false;
            };
            block.stmts.iter().any(|stmt| {
                matches!(
                    &stmt.kind,
                    SStmtKind::Assign {
                        dst,
                        expr: SExpr::Binary {
                            op: BinaryOp::Comp(CompBinOp::Eq),
                            ..
                        },
                    } if *dst == cond.value
                )
            })
        })
        .count()
}

#[test]
fn integer_match_lowers_to_one_switch() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "integer_switch.fe".into(),
        r#"
const NEG: i8 = -3
fn dense(_ x: u256) -> u256 { match x { 0 => 1, 1 => 2, 2 => 3, _ => 0 } }
fn flag(_ b: bool) -> u256 { match b { true => 1, false => 0 } }
enum E { A, B }
fn tag(_ e: E) -> u256 { match e { E::A => 1, E::B => 2 } }
fn pair(_ x: u8, _ y: bool) -> u256 { match (x, y) { (1, true) => 1, (1, false) => 2, (2, _) => 3, _ => 0 } }
fn test_one(_ x: u8) -> bool { if let 7 = x { true } else { false } }
fn ref_signed(_ x: ref i8) -> u256 { match x { NEG => 1, 0 => 2, _ => 0 } }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let is_switch = |kind: &STerminatorKind<'_>| matches!(kind, STerminatorKind::SwitchInt { .. });
    let is_branch = |kind: &STerminatorKind<'_>| matches!(kind, STerminatorKind::Branch { .. });
    let is_enum = |kind: &STerminatorKind<'_>| matches!(kind, STerminatorKind::MatchEnum { .. });

    let dense = semantic_body(&db, top_mod, "dense");
    assert_eq!(switch_int_keys(&db, dense), [["0", "1", "2"]]);
    assert_eq!(literal_eq_branches(dense), 0);

    let flag = semantic_body(&db, top_mod, "flag");
    assert_eq!(count_terminators(flag, is_switch), 0);
    assert_eq!(count_terminators(flag, is_branch), 1);

    let tag = semantic_body(&db, top_mod, "tag");
    assert_eq!(count_terminators(tag, is_enum), 1);
    assert_eq!(count_terminators(tag, is_switch), 0);

    let pair = semantic_body(&db, top_mod, "pair");
    assert_eq!(switch_int_keys(&db, pair), [["1", "2"]]);
    assert_eq!(count_terminators(pair, is_branch), 1);
    // The only equality test left is the one on the `bool` component.
    assert_eq!(literal_eq_branches(pair), 1);

    let test_one = semantic_body(&db, top_mod, "test_one");
    assert_eq!(switch_int_keys(&db, test_one), [["7"]]);
    assert_eq!(literal_eq_branches(test_one), 0);

    let ref_signed = semantic_body(&db, top_mod, "ref_signed");
    assert_eq!(switch_int_keys(&db, ref_signed), [["-3", "0"]]);
    assert_eq!(literal_eq_branches(ref_signed), 0);
    let ref_signed_func = find_func(&db, top_mod, "ref_signed");
    let ref_signed_instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(ref_signed_func, None)),
    );
    normalize_semantic_body(&db, ref_signed_instance)
        .unwrap_or_else(|err| panic!("ref_signed failed normalization: {err:?}"));
}

#[test]
fn out_of_range_integer_literal_patterns_diagnose_without_panicking() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "out_of_range_int_patterns.fe".into(),
        r#"
const NEG128: i8 = -128

pub fn dup_u8(_ x: u8) -> u256 {
    match x {
        0 => 1
        256 => 2
        _ => 0
    }
}

pub fn dup_i8(_ x: i8) -> u256 {
    match x {
        NEG128 => 1
        128 => 2
        _ => 0
    }
}

pub fn dup_tuple(_ x: u8, _ y: u8) -> u256 {
    match (x, y) {
        (0, 1) => 1
        (256, 1) => 2
        _ => 0
    }
}

pub fn dup_or(_ x: u8) -> u256 {
    match x {
        0 | 256 => 1
        _ => 0
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    for name in ["dup_u8", "dup_i8", "dup_tuple", "dup_or"] {
        let func = find_func(&db, top_mod, name);
        let (diags, _) = check_func_body(&db, func).clone();
        assert!(
            diags.iter().any(|diag| matches!(
                diag,
                FuncBodyDiag::Body(BodyDiag::IntLiteralOutOfRange { .. })
            )),
            "expected BodyDiag::IntLiteralOutOfRange diagnostic for `{name}`, got {diags:?}"
        );
    }

    let mut passes = initialize_analysis_pass();
    let pass_diags = passes.run_on_module(&db, top_mod);
    let codes: Vec<String> = pass_diags
        .iter()
        .map(|diag| diag.to_complete(&db).error_code.to_string())
        .collect();
    assert_eq!(
        codes,
        vec!["8-0074", "8-0074", "8-0074", "8-0074"],
        "expected 4 IntLiteralOutOfRange (`8-0074`) diagnostics across full analysis passes, got {codes:?}"
    );
}

#[test]
fn semantic_switch_int_verifier_rejects_malformed_terminators() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_switch_verify.fe".into(),
        r#"
fn dense(_ x: u8) -> u256 {
    match x {
        0 => 1
        1 => 2
        _ => 0
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let valid = semantic_body(&db, top_mod, "dense");
    verify_semantic_body(valid).expect("valid SwitchInt body verifies");

    let mut missing_local = valid.clone();
    let invalid_local = SLocalId::new(missing_local.locals.len());
    for block in &mut missing_local.blocks {
        if let STerminatorKind::SwitchInt { value, .. } = &mut block.terminator.kind {
            value.value = invalid_local;
        }
    }
    assert_eq!(
        verify_semantic_body(&missing_local),
        Err(SemanticVerifyError::MissingSemanticLocal(invalid_local))
    );

    let mut duplicate_key = valid.clone();
    for block in &mut duplicate_key.blocks {
        if let STerminatorKind::SwitchInt { cases, .. } = &mut block.terminator.kind {
            cases[1].0 = cases[0].0;
        }
    }
    assert_eq!(
        verify_semantic_body(&duplicate_key),
        Err(SemanticVerifyError::DuplicateSemanticSwitchKey)
    );

    let invalid_block = SBlockId::new(valid.blocks.len());
    let mut missing_case_block = valid.clone();
    for block in &mut missing_case_block.blocks {
        if let STerminatorKind::SwitchInt { cases, .. } = &mut block.terminator.kind {
            cases[0].1 = invalid_block;
        }
    }
    assert_eq!(
        verify_semantic_body(&missing_case_block),
        Err(SemanticVerifyError::MissingSemanticBlock(invalid_block))
    );

    let mut missing_default_block = valid.clone();
    for block in &mut missing_default_block.blocks {
        if let STerminatorKind::SwitchInt { default, .. } = &mut block.terminator.kind {
            *default = invalid_block;
        }
    }
    assert_eq!(
        verify_semantic_body(&missing_default_block),
        Err(SemanticVerifyError::MissingSemanticBlock(invalid_block))
    );
}
