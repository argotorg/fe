use fe_hir::test_db::HirAnalysisTestDb;
use fe_hir::{
    analysis::{
        semantic::{
            NExpr, NStatementKind, SExpr, SStmtKind, SemanticCodeRegionRef,
            SemanticCodeRegionTarget, SemanticInstance, identity_semantic_instance_key,
            normalize_semantic_body,
        },
        ty::ty_check::{BodyOwner, check_func_body},
    },
    hir_def::{InlineAttrErrorKind, ManualContractRootAttr, Partial, Stmt},
};

#[test]
fn expr_valued_inline_attr_stays_invalid() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "inline_attr_expr_value.fe".into(),
        r#"#[inline = 1 + 2]
fn bad() {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let funcs = top_mod.all_funcs(&db);
    let [func] = funcs.as_slice() else {
        panic!("expected exactly one function");
    };

    assert_eq!(func.inline_hint(&db), None);
    assert_eq!(
        func.inline_attr_error(&db),
        Some(InlineAttrErrorKind::InvalidForm)
    );
}

#[test]
fn empty_inline_attr_parens_stay_invalid() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "inline_attr_empty_parens.fe".into(),
        r#"#[inline()]
fn bad() {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let funcs = top_mod.all_funcs(&db);
    let [func] = funcs.as_slice() else {
        panic!("expected exactly one function");
    };

    assert_eq!(func.inline_hint(&db), None);
    assert_eq!(
        func.inline_attr_error(&db),
        Some(InlineAttrErrorKind::InvalidForm)
    );
}

#[test]
fn only_a_bare_cold_attr_marks_a_function_cold() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "cold_attr.fe".into(),
        r#"#[cold]
fn cold() {}

#[cold(always)]
fn malformed() {}

fn plain() {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let mut cold: Vec<_> = top_mod
        .all_funcs(&db)
        .iter()
        .map(|func| {
            let name = func.name(&db).to_opt().expect("function should be named");
            (name.data(&db).to_string(), func.is_cold(&db))
        })
        .collect();
    cold.sort();
    assert_eq!(
        cold,
        [
            ("cold".to_string(), true),
            ("malformed".to_string(), false),
            ("plain".to_string(), false),
        ]
    );
}

#[test]
fn expr_valued_loop_unroll_attr_does_not_apply_hint() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "loop_unroll_expr_value.fe".into(),
        r#"fn bad(xs: [u256; 1]) {
    #[unroll = 1 + 2]
    for x in xs {}
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let funcs = top_mod.all_funcs(&db);
    let [func] = funcs.as_slice() else {
        panic!("expected exactly one function");
    };
    let body = func.body(&db).expect("expected function body");

    let unroll_hint = body.stmts(&db).iter().find_map(|(_, stmt)| match stmt {
        Partial::Present(Stmt::For(.., hint)) => Some(*hint),
        Partial::Present(_) | Partial::Absent => None,
    });

    assert_eq!(unroll_hint, Some(None));
}

#[test]
fn empty_loop_unroll_attr_parens_do_not_apply_hint() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "loop_unroll_empty_parens.fe".into(),
        r#"fn bad(xs: [u256; 1]) {
    #[unroll()]
    for x in xs {}
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let funcs = top_mod.all_funcs(&db);
    let [func] = funcs.as_slice() else {
        panic!("expected exactly one function");
    };
    let body = func.body(&db).expect("expected function body");

    let unroll_hint = body.stmts(&db).iter().find_map(|(_, stmt)| match stmt {
        Partial::Present(Stmt::For(.., hint)) => Some(*hint),
        Partial::Present(_) | Partial::Absent => None,
    });

    assert_eq!(unroll_hint, Some(None));
}

#[test]
fn unroll_never_attr_prevents_unrolling() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "loop_unroll_never.fe".into(),
        r#"fn bad(xs: [u256; 1]) {
    #[unroll(never)]
    for x in xs {}
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let funcs = top_mod.all_funcs(&db);
    let [func] = funcs.as_slice() else {
        panic!("expected exactly one function");
    };
    let body = func.body(&db).expect("expected function body");

    let unroll_hint = body.stmts(&db).iter().find_map(|(_, stmt)| match stmt {
        Partial::Present(Stmt::For(.., hint)) => Some(*hint),
        Partial::Present(_) | Partial::Absent => None,
    });

    assert_eq!(unroll_hint, Some(Some(false)));
}

#[test]
fn empty_payable_attr_parens_do_not_mark_init_payable() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "payable_init_empty_parens.fe".into(),
        r#"contract C {
    #[payable()]
    init() {}
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let contracts = top_mod.all_contracts(&db);
    let [contract] = contracts.as_slice() else {
        panic!("expected exactly one contract");
    };
    let init = contract.init(&db).expect("expected contract init");

    assert!(!init.is_payable(&db));
}

#[test]
fn invalid_payable_init_attr_does_not_mark_init_payable() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "payable_init_invalid.fe".into(),
        r#"contract C {
    #[payable = 1]
    init() {}
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let contracts = top_mod.all_contracts(&db);
    let [contract] = contracts.as_slice() else {
        panic!("expected exactly one contract");
    };
    let init = contract.init(&db).expect("expected contract init");

    assert!(!init.is_payable(&db));
}

#[test]
fn malformed_payable_does_not_mask_valid_init_payable_attr() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "payable_init_mixed_validity.fe".into(),
        r#"contract C {
    #[payable(foo)]
    #[payable]
    init() {}
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let contracts = top_mod.all_contracts(&db);
    let [contract] = contracts.as_slice() else {
        panic!("expected exactly one contract");
    };
    let init = contract.init(&db).expect("expected contract init");

    assert!(init.is_payable(&db));
}

#[test]
fn invalid_payable_recv_arm_attr_does_not_mark_arm_payable() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "payable_recv_arm_invalid.fe".into(),
        r#"use std::abi::sol

msg M {
    #[selector = sol("ping()")]
    Ping,
}

contract C {
    recv M {
        #[payable(foo)]
        Ping {} {}
    }
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let contracts = top_mod.all_contracts(&db);
    let [contract] = contracts.as_slice() else {
        panic!("expected exactly one contract");
    };
    let arm = contract
        .recv_arm(&db, 0, 0)
        .expect("expected one recv arm at 0:0");

    assert!(!arm.is_payable(&db));
}

#[test]
fn manual_contract_root_attr_parses_valid_forms() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "manual_contract_root_attr.fe".into(),
        r#"use std::evm::Evm

#[contract_init(Coin)]
fn init() uses (evm: mut Evm) {}

#[contract_runtime(Coin)]
fn runtime() uses (evm: mut Evm) {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let funcs = top_mod.all_funcs(&db);
    let init = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "init")
        })
        .expect("missing init");
    let runtime = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "runtime")
        })
        .expect("missing runtime");

    assert_eq!(
        init.manual_contract_root_attr(&db),
        Some(ManualContractRootAttr::Init {
            contract_name: fe_hir::hir_def::StringId::new(&db, "Coin".to_string()),
        })
    );
    assert_eq!(
        runtime.manual_contract_root_attr(&db),
        Some(ManualContractRootAttr::Runtime {
            contract_name: fe_hir::hir_def::StringId::new(&db, "Coin".to_string()),
        })
    );
}

#[test]
fn code_region_intrinsics_lower_to_semantic_code_region_exprs() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "manual_contract_code_region.fe".into(),
        r#"use std::evm::Evm

#[contract_init(Coin)]
fn init() uses (evm: mut Evm) {
    let len = evm.code_region_len(runtime)
    let off = evm.code_region_offset(runtime)
}

#[contract_runtime(Coin)]
fn runtime() uses (evm: mut Evm) {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let funcs = top_mod.all_funcs(&db);
    let init = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "init")
        })
        .expect("missing init");
    let runtime = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "runtime")
        })
        .expect("missing runtime");

    let (diags, typed_body) = check_func_body(&db, init);
    assert!(diags.is_empty(), "{diags:#?}");
    let body = init.body(&db).expect("missing init body");
    let refs = body
        .exprs(&db)
        .keys()
        .filter_map(|expr| typed_body.code_region_ref(&db, expr))
        .collect::<Vec<_>>();
    assert_eq!(refs.len(), 2);
    assert!(refs.iter().all(|region| matches!(
        region,
        SemanticCodeRegionRef::ManualContractRoot { func } if *func == runtime
    )));

    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(init, None)),
    );
    let body = instance.body(&db);
    let exprs = body
        .blocks
        .iter()
        .flat_map(|block| block.stmts.iter())
        .filter_map(|stmt| match &stmt.kind {
            SStmtKind::Assign { expr, .. } => Some(expr),
            SStmtKind::Store { .. }
            | SStmtKind::End { .. }
            | SStmtKind::OpenCarry { .. }
            | SStmtKind::Drop { .. } => None,
        })
        .collect::<Vec<_>>();
    assert!(exprs.iter().any(|expr| matches!(
        expr,
        SExpr::CodeRegionLen {
            target: SemanticCodeRegionTarget::Resolved(
                SemanticCodeRegionRef::ManualContractRoot { func },
            ),
        }
            if *func == runtime
    )));
    assert!(exprs.iter().any(|expr| matches!(
        expr,
        SExpr::CodeRegionOffset {
            target: SemanticCodeRegionTarget::Resolved(
                SemanticCodeRegionRef::ManualContractRoot { func },
            ),
        }
            if *func == runtime
    )));
}

#[test]
fn direct_code_region_intrinsics_record_semantic_refs() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "manual_contract_code_region_direct.fe".into(),
        r#"use std::evm::Evm
use std::evm::intrinsic::{code_region_len, code_region_offset}

#[contract_init(Coin)]
fn init() uses (evm: mut Evm) {
    let len = code_region_len(runtime)
    let off = code_region_offset(runtime)
}

#[contract_runtime(Coin)]
fn runtime() uses (evm: mut Evm) {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let funcs = top_mod.all_funcs(&db);
    let init = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "init")
        })
        .expect("missing init");
    let runtime = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "runtime")
        })
        .expect("missing runtime");

    let (diags, typed_body) = check_func_body(&db, init);
    assert!(diags.is_empty(), "{diags:#?}");
    let body = init.body(&db).expect("missing init body");
    let refs = body
        .exprs(&db)
        .keys()
        .filter_map(|expr| typed_body.code_region_ref(&db, expr))
        .collect::<Vec<_>>();
    assert_eq!(refs.len(), 2);
    assert!(refs.iter().all(|region| matches!(
        region,
        SemanticCodeRegionRef::ManualContractRoot { func } if *func == runtime
    )));
}

#[test]
fn create_contract_generic_forwarding_preserves_manual_root_refs() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "manual_contract_create_contract_forwarding.fe".into(),
        r#"use std::evm::Evm

#[contract_init(Coin)]
fn init() uses (evm: mut Evm) {
    evm.create_contract(runtime)
}

#[contract_runtime(Coin)]
fn runtime() uses (evm: mut Evm) {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let funcs = top_mod.all_funcs(&db);
    let init = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "init")
        })
        .expect("missing init");
    let runtime = funcs
        .iter()
        .copied()
        .find(|func| {
            func.name(&db)
                .to_opt()
                .is_some_and(|name| name.data(&db) == "runtime")
        })
        .expect("missing runtime");

    let (diags, typed_body) = check_func_body(&db, init);
    assert!(diags.is_empty(), "{diags:#?}");
    let body = init.body(&db).expect("missing init body");
    assert!(body.exprs(&db).keys().any(|expr| matches!(
        typed_body.expr_code_region_ref(&db, expr),
        Some(SemanticCodeRegionRef::ManualContractRoot { func }) if func == runtime
    )));

    let init_instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(init, None)),
    );
    let mut pending = vec![init_instance];
    let mut seen = Vec::new();
    let mut saw_len = false;
    let mut saw_offset = false;
    while let Some(instance) = pending.pop() {
        let key = instance.key(&db);
        if seen.contains(&key) {
            continue;
        }
        seen.push(key);
        let body = instance.body(&db);
        for expr in body
            .blocks
            .iter()
            .flat_map(|block| block.stmts.iter())
            .filter_map(|stmt| match &stmt.kind {
                SStmtKind::Assign { expr, .. } => Some(expr),
                SStmtKind::Store { .. }
                | SStmtKind::End { .. }
                | SStmtKind::OpenCarry { .. }
                | SStmtKind::Drop { .. } => None,
            })
        {
            saw_len |= matches!(
                expr,
                SExpr::CodeRegionLen {
                    target: SemanticCodeRegionTarget::Resolved(
                        SemanticCodeRegionRef::ManualContractRoot { func },
                    ),
                }
                    if *func == runtime
            );
            saw_offset |= matches!(
                expr,
                SExpr::CodeRegionOffset {
                    target: SemanticCodeRegionTarget::Resolved(
                        SemanticCodeRegionRef::ManualContractRoot { func },
                    ),
                }
                    if *func == runtime
            );
        }
        pending.extend(
            instance
                .callees(&db)
                .iter()
                .map(|callee| SemanticInstance::new(&db, callee.key)),
        );
    }
    assert!(saw_len);
    assert!(saw_offset);
}

#[test]
fn array_repeat_lowering_preserves_repeat_expr_through_normalization() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "array_repeat_lowering_keeps_repeat_expr_until_normalization.fe".into(),
        r#"fn repeat(x: u256) -> [u256; 4] {
    return [x; 4]
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let [func] = top_mod.all_funcs(&db).as_slice() else {
        panic!("expected exactly one function");
    };
    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    let body = instance.body(&db);
    body.blocks
        .iter()
        .flat_map(|block| block.stmts.iter())
        .find_map(|stmt| match &stmt.kind {
            SStmtKind::Assign {
                expr: SExpr::ArrayRepeat { ty, .. },
                ..
            } if ty.is_array(&db) => Some(()),
            SStmtKind::Assign { .. }
            | SStmtKind::Store { .. }
            | SStmtKind::End { .. }
            | SStmtKind::OpenCarry { .. }
            | SStmtKind::Drop { .. } => None,
        })
        .expect("expected array repeat in raw semantic lowering");

    let normalized = normalize_semantic_body(&db, instance).expect("normalized body");
    let normalized_array_len = normalized
        .body
        .blocks
        .iter()
        .flat_map(|block| block.statements.iter())
        .find_map(|stmt| match &stmt.kind {
            NStatementKind::Define {
                expr: NExpr::ArrayRepeat { ty, .. },
                ..
            } if ty.is_array(&db) => ty.array_len(&db),
            NStatementKind::Define { .. }
            | NStatementKind::Store { .. }
            | NStatementKind::End { .. }
            | NStatementKind::OpenCarry { .. }
            | NStatementKind::Drop { .. }
            | NStatementKind::CheckIndex { .. } => None,
        })
        .expect("expected concrete array repeat to remain structural after normalization");
    assert_eq!(normalized_array_len, 4);
}

#[test]
fn generic_array_repeat_with_symbolic_len_normalizes_as_repeat() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "generic_array_repeat_with_symbolic_len_normalizes_as_repeat.fe".into(),
        r#"fn repeat<const N: usize>() {
    let _x: [u256; N] = [0; N]
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let [func] = top_mod.all_funcs(&db).as_slice() else {
        panic!("expected exactly one function");
    };
    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    let body = instance.body(&db);
    body.blocks
        .iter()
        .flat_map(|block| block.stmts.iter())
        .find_map(|stmt| match &stmt.kind {
            SStmtKind::Assign {
                expr: SExpr::ArrayRepeat { ty, .. },
                ..
            } if ty.is_array(&db) && ty.array_len(&db).is_none() => Some(()),
            SStmtKind::Assign { .. }
            | SStmtKind::Store { .. }
            | SStmtKind::End { .. }
            | SStmtKind::OpenCarry { .. }
            | SStmtKind::Drop { .. } => None,
        })
        .expect("expected symbolic array repeat in raw semantic lowering");

    let normalized = normalize_semantic_body(&db, instance).expect("normalized body");
    normalized
        .body
        .blocks
        .iter()
        .flat_map(|block| block.statements.iter())
        .find_map(|stmt| match &stmt.kind {
            NStatementKind::Define {
                expr: NExpr::ArrayRepeat { ty, .. },
                ..
            } if ty.is_array(&db) && ty.array_len(&db).is_none() => Some(()),
            NStatementKind::Define { .. }
            | NStatementKind::Store { .. }
            | NStatementKind::End { .. }
            | NStatementKind::OpenCarry { .. }
            | NStatementKind::Drop { .. }
            | NStatementKind::CheckIndex { .. } => None,
        })
        .expect("expected symbolic array repeat to stay unexpanded after normalization");
}

#[test]
fn mut_self_aug_assign_receivers_lower_as_borrow_calls() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "mut_self_aug_assign_receivers_lower_as_borrow_calls.fe".into(),
        r#"
use core::ops::SubAssign

pub struct Scan {
    index: usize,
}

impl SubAssign<usize> for Scan {
    fn sub_assign(mut self, _ other: own usize) {
        self.index = self.index - other
    }
}

pub struct Tower {
    counts: [u256; 24],
}

impl Tower {
    pub fn add(mut self) -> u256 {
        var scan = Scan { index: 24 }
        while scan.index != 0 {
            scan -= 1
            if self.counts[scan.index] != 0 {
                return self.counts[scan.index]
            }
        }
        0
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let add = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "add"))
        .expect("expected add method");
    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(add, None)),
    );
    let body = instance.body(&db);

    let borrow_dsts = body
        .blocks
        .iter()
        .flat_map(|block| block.stmts.iter())
        .filter_map(|stmt| match &stmt.kind {
            SStmtKind::Assign {
                dst,
                expr:
                    SExpr::Borrow {
                        kind: fe_hir::analysis::ty::ty_def::BorrowKind::Mut,
                        ..
                    },
            } => Some(*dst),
            SStmtKind::Assign { .. }
            | SStmtKind::Store { .. }
            | SStmtKind::End { .. }
            | SStmtKind::OpenCarry { .. }
            | SStmtKind::Drop { .. } => None,
        })
        .collect::<std::collections::HashSet<_>>();

    assert!(
        body.blocks
            .iter()
            .flat_map(|block| block.stmts.iter())
            .any(|stmt| {
                matches!(
                    &stmt.kind,
                    SStmtKind::Assign {
                        expr: SExpr::Call { args, .. },
                        ..
                    } if args
                        .first()
                        .is_some_and(|receiver| borrow_dsts.contains(&receiver.value))
                )
            }),
        "augmented assignment receiver should lower through a synthesized mutable borrow:\n{body:#?}"
    );
}

#[test]
fn manual_contract_root_attr_errors_report_attr_misuse() {
    use fe_hir::analysis::analysis_pass::{AttrMisusePass, ModuleAnalysisPass};

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "manual_contract_root_attr_errors.fe".into(),
        r#"#[contract_runtime(123)]
fn invalid_form() {}

#[contract_init(Dup)]
#[contract_runtime(Dup)]
fn duplicate() {}

#[contract_runtime(Wrong)]
fn wrong_target(_ x: u256) {}

#[contract_runtime(NonUnit)]
fn non_unit_return() -> u256 {
    42
}

#[contract_runtime(UnitOk)]
fn explicit_unit_return() -> () {}

#[contract_init(Accidental)]
struct Accidental {}

#[unsafe(contract_runtime(Wrapped))]
fn wrapped_unsafe() {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    for &func in top_mod.all_funcs(&db) {
        let is_valid = func.is_manual_contract_root(&db);
        let name = func.name(&db).to_opt().unwrap().data(&db);
        assert_eq!(
            is_valid,
            name == "explicit_unit_return",
            "unexpected root validity for `{name}`"
        );
    }

    let diags: Vec<_> = AttrMisusePass {}
        .run_on_module(&db, top_mod)
        .into_iter()
        .map(|d| d.to_complete(&db))
        .collect();
    let summary: Vec<_> = diags
        .iter()
        .map(|d| (d.error_code.to_string(), d.message.clone()))
        .collect();
    assert_eq!(diags.len(), 6, "unexpected diagnostics: {summary:#?}");
    assert!(
        summary
            .iter()
            .any(|(code, msg)| code.ends_with("-0002") && msg.contains("invalid_form")),
        "missing invalid-form diagnostic: {summary:#?}"
    );
    assert!(
        summary
            .iter()
            .any(|(code, msg)| code.ends_with("-0003") && msg.contains("duplicate")),
        "missing duplicate diagnostic: {summary:#?}"
    );
    assert!(
        summary
            .iter()
            .any(|(code, msg)| code.ends_with("-0001") && msg.contains("wrong_target")),
        "missing wrong-target diagnostic: {summary:#?}"
    );
    assert!(
        summary
            .iter()
            .any(|(code, msg)| code.ends_with("-0001") && msg.contains("non_unit_return")),
        "missing non-unit return diagnostic: {summary:#?}"
    );
    assert!(
        summary
            .iter()
            .any(|(code, msg)| code.ends_with("-0001") && msg.contains("Accidental")),
        "missing struct wrong-target diagnostic: {summary:#?}"
    );
    assert_eq!(
        summary
            .iter()
            .filter(|(code, msg)| code.ends_with("-0002") && msg.contains("contract_runtime"))
            .count(),
        2,
        "expected exactly one invalid-form diagnostic for invalid_form and one for wrapped_unsafe: {summary:#?}"
    );
}

#[test]
fn invalid_create_contract_targets_report_diagnostic_without_panic() {
    use fe_hir::analysis::{
        analysis_pass::ModuleAnalysisPass, semantic::access::SemanticAccessAnalysisPass,
    };

    let cases = [
        (
            "plain_fn",
            r#"use std::evm::Evm
fn plain() uses (evm: mut Evm) {
    evm.return_unit()
}
#[contract_init(Example)]
fn install() uses (evm: mut Evm) {
    evm.create_contract(plain)
}"#,
        ),
        (
            "bad_attr_runtime",
            r#"use std::evm::Evm
#[contract_runtime(123)]
fn bad_runtime() uses (evm: mut Evm) {
    evm.return_unit()
}
#[contract_init(Example)]
fn install() uses (evm: mut Evm) {
    evm.create_contract(bad_runtime)
}"#,
        ),
        (
            "non_fn_value",
            r#"use std::evm::Evm
#[contract_init(Example)]
fn install() uses (evm: mut Evm) {
    evm.create_contract(42 as u256)
}"#,
        ),
        (
            "direct_intrinsic_plain_fn",
            r#"use std::evm::intrinsic::code_region_len
fn plain() {}
#[contract_init(Example)]
fn install() {
    let _n = code_region_len(plain)
}"#,
        ),
        (
            "method_intrinsic_plain_fn",
            r#"use std::evm::Evm
fn plain() {}
#[contract_init(Example)]
fn install() uses (evm: mut Evm) {
    let _n = evm.code_region_len(plain)
}"#,
        ),
        (
            "method_intrinsic_non_fn",
            r#"use std::evm::Evm
#[contract_init(Example)]
fn install() uses (evm: mut Evm) {
    let _n = evm.code_region_len(42 as u256)
}"#,
        ),
        (
            "method_intrinsic_non_unit_runtime",
            r#"use std::evm::Evm
#[contract_runtime(Example)]
fn non_unit_runtime() -> u256 {
    42
}
#[contract_init(Example)]
fn install() uses (evm: mut Evm) {
    let _n = evm.code_region_len(non_unit_runtime)
}"#,
        ),
    ];

    for (name, source) in cases {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(format!("invalid_create_{name}.fe").into(), source);
        let (top_mod, _) = db.top_mod(file);
        let diags: Vec<_> = SemanticAccessAnalysisPass
            .run_on_module(&db, top_mod)
            .into_iter()
            .map(|d| d.to_complete(&db))
            .collect();
        let summary: Vec<_> = diags
            .iter()
            .map(|d| (d.error_code.to_string(), d.message.clone()))
            .collect();
        assert!(
            diags.iter().any(|d| d.error_code.to_string() == "16-0010"),
            "case `{name}` expected 16-0010, got: {summary:#?}"
        );
    }
}

#[test]
fn unsafe_export_and_marker_attr_rules() {
    use fe_hir::analysis::analysis_pass::{AttrMisusePass, ModuleAnalysisPass};

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "unsafe_export_and_marker_attr_rules.fe".into(),
        r#"#[unsafe(export)]
pub fn valid_export() -> u256 {
    1
}

#[export]
pub fn bare_export() -> u256 {
    1
}

#[unsafe(cold)]
fn unsafe_cold() {}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    for &func in top_mod.all_funcs(&db) {
        let name = func.name(&db).to_opt().unwrap().data(&db);
        match name.as_str() {
            "valid_export" => assert!(func.is_exported(&db), "valid_export should be exported"),
            "bare_export" => assert!(!func.is_exported(&db), "bare_export must not be exported"),
            "unsafe_cold" => assert!(!func.is_cold(&db), "unsafe_cold must not be marked cold"),
            other => panic!("unexpected func `{other}`"),
        }
    }

    let diags: Vec<_> = AttrMisusePass {}
        .run_on_module(&db, top_mod)
        .into_iter()
        .map(|d| d.to_complete(&db))
        .collect();
    let summary: Vec<_> = diags
        .iter()
        .map(|d| (d.error_code.to_string(), d.message.clone()))
        .collect();
    assert!(
        !summary.iter().any(|(_, msg)| msg.contains("valid_export")),
        "valid_export should have zero AttrMisuse diagnostics: {summary:#?}"
    );
    assert_eq!(
        summary
            .iter()
            .filter(|(code, msg)| code.ends_with("-0002") && msg.contains("bare_export"))
            .count(),
        1,
        "expected exactly one -0002 diagnostic for bare_export: {summary:#?}"
    );
}

#[test]
fn manual_contract_root_attrs_rejected_on_event_error_fields_and_recv_once() {
    use fe_hir::analysis::analysis_pass::{AttrMisusePass, ModuleAnalysisPass};

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "manual_contract_root_attrs_members.fe".into(),
        r#"#[event]
struct Transfer {
    #[contract_init(Example)]
    amount: u256,
    #[contract_runtime(Example)]
    sender: u256,
}

#[error]
struct Failed {
    #[contract_init(Example)]
    code: u256,
    #[contract_runtime(Example)]
    reason: u256,
}

msg M {
    #[selector = sol("ping()")]
    Ping,
}

contract C1 {
    #[contract_init(Example)]
    recv M {
        Ping {} {}
    }
}

contract C2 {
    #[contract_runtime(Example)]
    recv M {
        Ping {} {}
    }
}"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let diags: Vec<_> = AttrMisusePass {}
        .run_on_module(&db, top_mod)
        .into_iter()
        .map(|d| d.to_complete(&db))
        .collect();
    let summary: Vec<_> = diags
        .iter()
        .map(|d| (d.error_code.to_string(), d.message.clone()))
        .collect();
    assert_eq!(
        diags.len(),
        6,
        "expected 4 field diagnostics + 2 recv diagnostics without duplicates: {summary:#?}"
    );
    assert!(
        summary.iter().all(|(code, _)| code.ends_with("-0001")),
        "expected only -0001 diagnostics (no duplicate -0004): {summary:#?}"
    );
    for expected in [
        "event field `amount`",
        "event field `sender`",
        "error field `code`",
        "error field `reason`",
    ] {
        assert!(
            summary.iter().any(|(_, msg)| msg.contains(expected)),
            "missing diagnostic for {expected}: {summary:#?}"
        );
    }
    assert_eq!(
        summary
            .iter()
            .filter(|(_, msg)| msg.contains("recv block"))
            .count(),
        2,
        "expected exactly 2 recv block diagnostics: {summary:#?}"
    );
}
