use std::collections::VecDeque;

use cranelift_entity::EntityRef;
use fe_hir::diagnosable::Diagnosable;
use fe_hir::test_db::{HirAnalysisTestDb, find_func};
use fe_hir::{
    analysis::{
        semantic::{
            BinaryOp, CtfeError, EvalFailure, EvalOutcome, GenericSubst, SConst, SExpr, SStmtKind,
            SemConstId, SemConstScalar, SemConstValue, SemanticInstance,
            canonicalize_semantic_consts, eval_body_owner_const, eval_body_owner_const_with_args,
            identity_semantic_instance_key, reify_runtime_const_for_ty,
        },
        ty::{
            const_ty::ConstTyData,
            diagnostics::{BodyDiag, FuncBodyDiag, TyDiagCollection, TyLowerDiag},
            ty_check::{BodyOwner, check_func_body},
            ty_def::TyData,
        },
    },
    hir_def::{ItemKind, Partial},
};
use num_traits::ToPrimitive;

/// Reads a fixture from `test_files/semantic_ctfe`, returning its real path
/// (so the file gets a real `file:` URL) and its text.
fn semantic_ctfe_fixture(name: &str) -> (camino::Utf8PathBuf, String) {
    let path = camino::Utf8PathBuf::from(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/test_files/semantic_ctfe"
    ))
    .join(name);
    let text = std::fs::read_to_string(&path).expect("fixture should be readable");
    (path, text)
}

/// Each fixture's `answer` borrows one of its own frame locals, possibly
/// through a call, and evaluates to 42.
#[dir_test::dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/semantic_ctfe/frame_local_borrows",
    glob: "*.fe"
)]
fn semantic_ctfe_evaluates_frame_local_borrows(fixture: dir_test::Fixture<&str>) {
    use fe_hir::analysis::ty::provider::AddressSpace;
    use fe_hir::projection::Projection;

    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(fixture.path().into(), fixture.content());
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
    let func = find_func(&db, top_mod, "answer");
    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
    );
    let borrows_frame_local = instance
        .body(&db)
        .blocks
        .iter()
        .flat_map(|block| &block.stmts)
        .any(|stmt| {
            matches!(
                &stmt.kind,
                SStmtKind::Assign {
                    expr: SExpr::Borrow {
                        provider: Some(AddressSpace::Memory),
                        place,
                        ..
                    },
                    ..
                } if !place.path.iter().any(|projection| matches!(projection, Projection::Deref))
            )
        });
    assert!(borrows_frame_local, "`answer` must borrow a frame local");
    let value = match eval_body_owner_const(
        &db,
        BodyOwner::Func(func, None),
        GenericSubst::for_body_owner(&db, BodyOwner::Func(func, None), vec![]),
    ) {
        EvalOutcome::Ready(value) => value,
        outcome => panic!("{outcome:?}"),
    };
    assert_eq!(value.pretty_print(&db), "42");
}

#[test]
fn semantic_ctfe_keeps_a_projection_frame_for_its_session() {
    let mut db = HirAnalysisTestDb::default();
    let (path, text) = semantic_ctfe_fixture("session_owned_yield.fe");
    let file = db.new_stand_alone(path, &text);
    let (top_mod, _) = db.top_mod(file);
    let func = find_func(&db, top_mod, "use_counter");
    let value = match eval_body_owner_const(
        &db,
        BodyOwner::Func(func, None),
        GenericSubst::for_body_owner(&db, BodyOwner::Func(func, None), vec![]),
    ) {
        EvalOutcome::Ready(value) => value,
        outcome => panic!("{outcome:?}"),
    };
    assert_eq!(value.pretty_print(&db), "42");
}

/// Borrowing or reading one element of an interned constant must not copy
/// the others, or a loop over a large constant takes quadratic time within
/// its step budget. The evaluation runs on a worker thread under a deadline
/// that linear projection meets with a wide margin and copying misses.
#[test]
fn semantic_ctfe_projects_interned_constants_in_linear_time() {
    let (path, text) = semantic_ctfe_fixture("interned_projection_scaling.fe");
    let (sender, receiver) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(path, &text);
        let (top_mod, _) = db.top_mod(file);
        let func = find_func(&db, top_mod, "answer");
        let result = match eval_body_owner_const(
            &db,
            BodyOwner::Func(func, None),
            GenericSubst::for_body_owner(&db, BodyOwner::Func(func, None), vec![]),
        ) {
            EvalOutcome::Ready(value) => Ok(value.pretty_print(&db)),
            outcome => Err(format!("{outcome:?}")),
        };
        sender.send(result).expect("test thread is waiting");
    });
    match receiver.recv_timeout(std::time::Duration::from_secs(60)) {
        Ok(result) => assert_eq!(result.as_deref(), Ok("20000")),
        Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {
            panic!("projecting an interned constant did not finish within 60 seconds")
        }
        Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => {
            panic!("projecting an interned constant panicked")
        }
    }
}

#[test]
fn semantic_ctfe_preserves_const_and_anonymous_result_modes() {
    let mut db = HirAnalysisTestDb::default();
    let (path, text) = semantic_ctfe_fixture("const_borrow_result_modes.fe");
    let file = db.new_stand_alone(path, &text);
    let (top_mod, _) = db.top_mod(file);
    let constants = top_mod
        .all_items(&db)
        .iter()
        .copied()
        .filter_map(|item| match item {
            ItemKind::Const(const_) => Some(const_),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(constants.len(), 2);
    for const_ in constants {
        let expected = const_.ty(&db);
        for owner in [
            BodyOwner::Const(const_),
            BodyOwner::AnonConstBody {
                body: const_.body(&db).to_opt().unwrap(),
                expected,
            },
        ] {
            let result =
                eval_body_owner_const(&db, owner, GenericSubst::for_body_owner(&db, owner, vec![]));
            if expected.as_capability(&db).is_some() {
                assert!(
                    matches!(
                        result,
                        EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::InvalidBorrow { .. }))
                    ),
                    "{result:?}"
                );
            } else {
                assert_eq!(result.into_ready().unwrap().pretty_print(&db), "42");
            }
        }
    }
}

#[test]
fn semantic_const_operands_keep_formal_evidence_distinct() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_const_evidence.fe".into(),
        "fn echo<const N: usize>() -> usize { N }",
    );
    let (module, _) = db.top_mod(file);
    db.assert_no_diags(module);
    let func = module.all_funcs(&db)[0];
    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
    );
    assert!(
        instance
            .body(&db)
            .blocks
            .iter()
            .flat_map(|block| &block.stmts)
            .any(|stmt| matches!(
                &stmt.kind,
                SStmtKind::Assign {
                    expr: SExpr::Const(SConst::Evidence(_)),
                    ..
                }
            ))
    );
}

#[test]
fn semantic_ctfe_defers_effectful_calls_like_pure_calls() {
    use fe_hir::analysis::ty::{
        const_ty::ConstTyId,
        ty_def::{PrimTy, TyBase, TyData, TyId},
    };

    // A call whose input is still generic blocks the whole evaluation, which
    // is replayed after specialization. A call with a provider behaves the
    // same way and runs with that provider once the input is known.
    for fixture in ["symbolic_effectful_call.fe", "symbolic_pure_call.fe"] {
        let mut db = HirAnalysisTestDb::default();
        let (path, text) = semantic_ctfe_fixture(fixture);
        let file = db.new_stand_alone(path, &text);
        let (top_mod, _) = db.top_mod(file);
        db.assert_no_diags(top_mod);
        let owner = BodyOwner::Func(find_func(&db, top_mod, "symbolic"), None);
        let generic =
            eval_body_owner_const(&db, owner, GenericSubst::for_body_owner(&db, owner, vec![]));
        assert!(
            matches!(generic, EvalOutcome::Blocked(_)),
            "{fixture}: {generic:?}"
        );
        let two = TyId::new(
            &db,
            TyData::ConstTy(ConstTyId::integer(
                &db,
                TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize))),
                2.into(),
            )),
        );
        let value = match eval_body_owner_const(
            &db,
            owner,
            GenericSubst::for_body_owner(&db, owner, vec![two]),
        ) {
            EvalOutcome::Ready(value) => value,
            outcome => panic!("{fixture}: {outcome:?}"),
        };
        assert_eq!(value.pretty_print(&db), "99", "{fixture}");
    }
}

#[test]
fn semantic_ctfe_provider_edits_match_fresh_databases() {
    use salsa::Setter;

    let path = camino::Utf8PathBuf::from(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../fe/tests/fixtures/fe_test/const_trait_providers.fe"
    ));
    let original = std::fs::read_to_string(&path).expect("fixture should be readable");
    fn evaluate<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: fe_hir::hir_def::TopLevelMod<'db>,
    ) -> String {
        let func = find_func(db, top_mod, "answer");
        match eval_body_owner_const(
            db,
            BodyOwner::Func(func, None),
            GenericSubst::for_body_owner(db, BodyOwner::Func(func, None), vec![]),
        ) {
            EvalOutcome::Ready(value) => value.pretty_print(db),
            outcome => panic!("{outcome:?}"),
        }
    }
    let mut warm = HirAnalysisTestDb::default();
    let file = warm.new_stand_alone(path.clone(), &original);
    for (provider, number, expected) in [
        ("Twice", 7, "36"),
        ("Number", 7, "29"),
        ("Twice", 9, "40"),
        ("Twice", 7, "36"),
    ] {
        let source = original.replace(
            "Twice { value: 7 }",
            &format!("{provider} {{ value: {number} }}"),
        );
        file.set_text(&mut warm).to(source.clone());
        let (top_mod, _) = warm.top_mod(file);
        warm.assert_no_diags(top_mod);
        assert_eq!(evaluate(&warm, top_mod), expected, "{provider} {number}");

        let mut fresh = HirAnalysisTestDb::default();
        let fresh_file = fresh.new_stand_alone(path.clone(), &source);
        let (fresh_top, _) = fresh.top_mod(fresh_file);
        fresh.assert_no_diags(fresh_top);
        assert_eq!(evaluate(&fresh, fresh_top), expected, "{provider} {number}");
    }
}

#[test]
fn canonicalize_folds_const_calls_into_nested_aggregate_consts() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
const fn values() -> [u256; 4] {
    [1, 2, 3, 4]
}

fn wrap() {
    let args: ([u256; 4],) = (values(),)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "wrap"))
        .expect("expected wrap function");

    let semantic = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    assert!(std::ptr::eq(semantic.body(&db), semantic.body(&db)));
    let body = canonicalize_semantic_consts(&db, semantic)
        .expect("valid semantic body should be canonicalizable");
    assert!(std::ptr::eq(
        body,
        canonicalize_semantic_consts(&db, semantic)
            .expect("valid semantic body should remain canonicalizable")
    ));

    let found = body
        .blocks
        .iter()
        .flat_map(|block| block.stmts.iter())
        .any(|stmt| {
            let SStmtKind::Assign {
                expr: SExpr::Const(SConst::Value(value)),
                ..
            } = &stmt.kind
            else {
                return false;
            };
            let SemConstValue::Tuple { elems, .. } = value.value().value(&db) else {
                return false;
            };
            let [array] = elems.as_ref() else {
                return false;
            };
            matches!(
                array.value(&db),
                SemConstValue::Array { elems, .. } if elems.len() == 4
            )
        });

    assert!(
        found,
        "expected canonicalization to fold const call into tuple(array) semantic const"
    );
}

#[test]
fn semantic_ctfe_evaluates_fixed_string_primitives() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe_string.fe".into(),
        r#"
use core::concat

const fn padded_bytes() -> [u8; 8] {
    let s: String<8> = "COOL"
    s.as_bytes().to_array()
}

const fn roundtrip_bytes() -> [u8; 8] {
    let s: String<8> = "COOL"
    let bytes: core::PackedBytes<8> = s.as_bytes()
    let t: String<8> = String::from_bytes(bytes)
    t.as_bytes().to_array()
}

const fn cool_len() -> usize {
    let s: String<8> = "COOL"
    s.len()
}

const fn concat_bytes() -> [u8; 8] {
    let a: String<8> = "COOL"
    let b: String<8> = "COIN"
    let c: String<8> = concat(a, b)
    c.as_bytes().to_array()
}

const fn concat_uses_effective_len() -> [u8; 4] {
    let a: String<4> = "C"
    let b: String<4> = "O"
    let c: String<4> = concat(a, b)
    c.as_bytes().to_array()
}

const fn eq_true() -> bool {
    let a: String<8> = "COOL"
    let b: String<8> = "COOL"
    a == b
}

const fn eq_false() -> bool {
    let a: String<8> = "COOL"
    let b: String<8> = "COIN"
    a == b
}

const fn eq_from_bytes_matches_literal() -> bool {
    let bytes: [u8; 8] = [0, 0, 0, 0, 67, 79, 79, 76]
    let s: String<8> = String::from_bytes(core::PackedBytes::from_array(bytes))
    s == "COOL"
}

const fn from_bytes_value() -> String<8> {
    let bytes: [u8; 8] = [0, 0, 0, 0, 67, 79, 79, 76]
    String::from_bytes(core::PackedBytes::from_array(bytes))
}

const fn literal_value_4() -> String<4> {
    "COOL"
}

const fn literal_value_8() -> String<8> {
    "COOL"
}

const fn rhs_word_in_eq_from_bytes() -> u256 {
    let bytes: [u8; 8] = [0, 0, 0, 0, 67, 79, 79, 76]
    let s: String<8> = String::from_bytes(core::PackedBytes::from_array(bytes))
    let rhs = "COOL"
    let _ok: bool = s == rhs
    rhs as u256
}

const fn s_word_in_eq_from_bytes() -> u256 {
    let bytes: [u8; 8] = [0, 0, 0, 0, 67, 79, 79, 76]
    let s: String<8> = String::from_bytes(core::PackedBytes::from_array(bytes))
    s as u256
}

const fn rhs_value_in_eq_from_bytes() -> String<8> {
    let bytes: [u8; 8] = [0, 0, 0, 0, 67, 79, 79, 76]
    let s: String<8> = String::from_bytes(core::PackedBytes::from_array(bytes))
    let rhs = "COOL"
    let _ok: bool = s == rhs
    rhs
}

const fn s_value_in_eq_from_bytes() -> String<8> {
    let bytes: [u8; 8] = [0, 0, 0, 0, 67, 79, 79, 76]
    String::from_bytes(core::PackedBytes::from_array(bytes))
}

const fn high_word_string_roundtrip() -> u256 {
    (0x01000000434f4f4c as String<4>) as u256
}

const fn high_word_string_value() -> String<4> {
    0x01000000434f4f4c as String<4>
}

const fn high_word_string_as_bytes() -> [u8; 4] {
    let s: String<4> = 0x01000000434f4f4c as String<4>
    s.as_bytes().to_array()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);

    fn find_func<'db>(
        db: &'db HirAnalysisTestDb,
        top_mod: fe_hir::hir_def::TopLevelMod<'db>,
        name: &str,
    ) -> fe_hir::hir_def::Func<'db> {
        top_mod
            .all_funcs(db)
            .iter()
            .copied()
            .find(|func| matches!(func.name(db), Partial::Present(found) if found.data(db) == name))
            .unwrap_or_else(|| panic!("missing const fn `{name}`"))
    }

    fn eval_func<'db>(
        db: &'db HirAnalysisTestDb,
        func: fe_hir::hir_def::Func<'db>,
    ) -> EvalOutcome<'db, SemConstId<'db>> {
        eval_body_owner_const(
            db,
            BodyOwner::Func(func, None),
            GenericSubst::for_owner(db, func.into(), Vec::new()),
        )
    }

    fn eval_bytes<'db>(db: &'db HirAnalysisTestDb, func: fe_hir::hir_def::Func<'db>) -> Vec<u8> {
        let value = match eval_func(db, func) {
            EvalOutcome::Ready(value) => value,
            err => {
                let name = func
                    .name(db)
                    .to_opt()
                    .map_or("<anon>", |n| n.data(db).as_str());
                let (diags, _) = check_func_body(db, func).clone();
                let mut note = String::new();
                for diag in diags.iter() {
                    if let FuncBodyDiag::NameRes(fe_hir::analysis::name_resolution::diagnostics::PathResDiag::MethodNotFound { method_name, .. }) = diag {
                        note.push_str(&format!("method-not-found: {}\n", method_name.data(db)));
                    }
                }
                panic!("semantic CTFE failed for `{name}`: {err:?}\n{note}{diags:#?}");
            }
        };
        match value.value(db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Bytes(bytes),
                ..
            } => bytes.clone(),
            SemConstValue::Array { elems, .. } => elems
                .iter()
                .map(|elem| match elem.value(db) {
                    SemConstValue::Scalar {
                        value: SemConstScalar::Int { value },
                        ..
                    } => value
                        .to_u8()
                        .unwrap_or_else(|| panic!("expected u8 int const, got {value}")),
                    other => panic!("expected u8 scalar const element, got {other:?}"),
                })
                .collect(),
            other => panic!("expected bytes scalar const, got {other:?}"),
        }
    }

    fn eval_usize<'db>(db: &'db HirAnalysisTestDb, func: fe_hir::hir_def::Func<'db>) -> usize {
        let value = match eval_func(db, func) {
            EvalOutcome::Ready(value) => value,
            err => {
                let name = func
                    .name(db)
                    .to_opt()
                    .map_or("<anon>", |n| n.data(db).as_str());
                let (diags, _) = check_func_body(db, func).clone();
                panic!("semantic CTFE failed for `{name}`: {err:?}\n{diags:#?}");
            }
        };
        match value.value(db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Int { value },
                ..
            } => value
                .to_usize()
                .unwrap_or_else(|| panic!("expected usize-sized int const, got {value}")),
            other => panic!("expected int scalar const, got {other:?}"),
        }
    }

    fn eval_bool<'db>(db: &'db HirAnalysisTestDb, func: fe_hir::hir_def::Func<'db>) -> bool {
        let value = match eval_func(db, func) {
            EvalOutcome::Ready(value) => value,
            err => {
                let name = func
                    .name(db)
                    .to_opt()
                    .map_or("<anon>", |n| n.data(db).as_str());
                let (diags, _) = check_func_body(db, func).clone();
                panic!("semantic CTFE failed for `{name}`: {err:?}\n{diags:#?}");
            }
        };
        match value.value(db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Bool(flag),
                ..
            } => *flag,
            other => panic!("expected bool scalar const, got {other:?}"),
        }
    }

    let padded = eval_bytes(&db, find_func(&db, top_mod, "padded_bytes"));
    assert_eq!(padded, vec![0, 0, 0, 0, 67, 79, 79, 76]);

    let roundtrip = eval_bytes(&db, find_func(&db, top_mod, "roundtrip_bytes"));
    assert_eq!(roundtrip, padded);

    let len = eval_usize(&db, find_func(&db, top_mod, "cool_len"));
    assert_eq!(len, 4);

    let concat_bytes = eval_bytes(&db, find_func(&db, top_mod, "concat_bytes"));
    assert_eq!(concat_bytes, vec![67, 79, 79, 76, 67, 79, 73, 78]);

    let effective = eval_bytes(&db, find_func(&db, top_mod, "concat_uses_effective_len"));
    assert_eq!(effective, vec![0, 0, 67, 79]);

    assert!(eval_bool(&db, find_func(&db, top_mod, "eq_true")));
    assert!(!eval_bool(&db, find_func(&db, top_mod, "eq_false")));
    let eq_from_bytes = eval_bool(
        &db,
        find_func(&db, top_mod, "eq_from_bytes_matches_literal"),
    );

    let from_bytes_const = eval_func(&db, find_func(&db, top_mod, "from_bytes_value"))
        .into_ready()
        .expect("expected const evaluation success");
    let literal_4_const = eval_func(&db, find_func(&db, top_mod, "literal_value_4"))
        .into_ready()
        .expect("expected const evaluation success");
    let literal_8_const = eval_func(&db, find_func(&db, top_mod, "literal_value_8"))
        .into_ready()
        .expect("expected const evaluation success");
    let sem_eq = fe_hir::analysis::semantic::sem_const_eq(&db, from_bytes_const, literal_4_const);
    let sem_eq_lit8 =
        fe_hir::analysis::semantic::sem_const_eq(&db, from_bytes_const, literal_8_const);
    if !eq_from_bytes || !sem_eq {
        let from_dbg = match from_bytes_const.value(&db) {
            SemConstValue::Scalar {
                ty,
                value: SemConstScalar::Bytes(bytes),
            } => format!("{} {:?}", ty.pretty_print(&db), bytes),
            other => format!("{other:?}"),
        };
        let lit_dbg = match literal_4_const.value(&db) {
            SemConstValue::Scalar {
                ty,
                value: SemConstScalar::Bytes(bytes),
            } => format!("{} {:?}", ty.pretty_print(&db), bytes),
            other => format!("{other:?}"),
        };
        let rhs_word = eval_func(&db, find_func(&db, top_mod, "rhs_word_in_eq_from_bytes"))
            .into_ready()
            .and_then(|value| match value.value(&db) {
                SemConstValue::Scalar {
                    value: SemConstScalar::Int { value },
                    ..
                } => Some(value),
                _ => None,
            });
        let s_word = eval_func(&db, find_func(&db, top_mod, "s_word_in_eq_from_bytes"))
            .into_ready()
            .and_then(|value| match value.value(&db) {
                SemConstValue::Scalar {
                    value: SemConstScalar::Int { value },
                    ..
                } => Some(value),
                _ => None,
            });
        let rhs_value_eq = eval_func(&db, find_func(&db, top_mod, "rhs_value_in_eq_from_bytes"))
            .into_ready()
            .map(|value| value.value(&db));
        let s_value_eq = eval_func(&db, find_func(&db, top_mod, "s_value_in_eq_from_bytes"))
            .into_ready()
            .map(|value| value.value(&db));
        panic!(
            "unexpected equality results: eq_from_bytes_matches_literal={eq_from_bytes} sem_const_eq(lit4)={sem_eq} sem_const_eq(lit8)={sem_eq_lit8}\nfrom_bytes_value={from_dbg}\nliteral_value_4={lit_dbg}\nliteral_value_8={:?}\ns_word_in_eq_from_bytes={s_word:?}\nrhs_word_in_eq_from_bytes={rhs_word:?}\ns_value_in_eq_from_bytes={s_value_eq:?}\nrhs_value_in_eq_from_bytes={rhs_value_eq:?}",
            literal_8_const.value(&db),
        );
    }

    let high_roundtrip = eval_func(&db, find_func(&db, top_mod, "high_word_string_roundtrip"))
        .into_ready()
        .expect("expected const evaluation success");
    match high_roundtrip.value(&db) {
        SemConstValue::Scalar {
            value: SemConstScalar::Int { value },
            ..
        } => assert_eq!(*value, num_bigint::BigInt::from(0x01000000434f4f4cu64)),
        other => panic!("expected int scalar const, got {other:?}"),
    }

    let high_bytes = eval_bytes(&db, find_func(&db, top_mod, "high_word_string_as_bytes"));
    assert_eq!(high_bytes, vec![67, 79, 79, 76]);

    let high_word_const = eval_func(&db, find_func(&db, top_mod, "high_word_string_value"))
        .into_ready()
        .expect("expected const evaluation success");
    assert!(
        fe_hir::analysis::semantic::sem_const_eq(&db, high_word_const, literal_4_const),
        "CTFE string equality should ignore hidden high bytes outside String<N> capacity"
    );
}

#[test]
fn semantic_ctfe_fixed_string_concat_overflow_truncates() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe_string_overflow.fe".into(),
        r#"
use core::concat

const fn truncated_concat() -> [u8; 6] {
    let a: String<4> = "ABCD"
    let b: String<4> = "EFGH"
    let c: String<6> = concat(a, b)
    c.as_bytes().to_array()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .copied()
        .find(|func| {
            matches!(func.name(&db), Partial::Present(found) if found.data(&db) == "truncated_concat")
        })
        .expect("missing const fn `truncated_concat`");

    let value = eval_body_owner_const(
        &db,
        BodyOwner::Func(func, None),
        GenericSubst::for_owner(&db, func.into(), Vec::new()),
    )
    .into_ready()
    .unwrap();
    match value.value(&db) {
        SemConstValue::Scalar {
            value: SemConstScalar::Bytes(bytes),
            ..
        } => assert_eq!(*bytes, vec![65, 66, 67, 68, 69, 70]),
        SemConstValue::Array { elems, .. } => {
            let bytes = elems
                .iter()
                .map(|elem| match elem.value(&db) {
                    SemConstValue::Scalar {
                        value: SemConstScalar::Int { value },
                        ..
                    } => value
                        .to_u8()
                        .unwrap_or_else(|| panic!("expected u8 int const, got {value}")),
                    other => panic!("expected u8 scalar const element, got {other:?}"),
                })
                .collect::<Vec<_>>();
            assert_eq!(bytes, vec![65, 66, 67, 68, 69, 70]);
        }
        other => panic!("expected bytes scalar const, got {other:?}"),
    }
}

#[test]
fn const_fn_match_has_no_const_body_diagnostic() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        include_str!("../../test_files/ty_check/const_eval_const_fn_match.fe"),
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(
            |func| matches!(func.name(&db), Partial::Present(found) if found.data(&db) == "choose"),
        )
        .copied()
        .expect("missing const fn `choose`");

    let (diags, _) = check_func_body(&db, func).clone();

    assert!(
        !diags.iter().any(|diag| matches!(
            diag,
            FuncBodyDiag::Body(
                BodyDiag::ConstFnEffectsNotAllowed(_)
                    | BodyDiag::ConstFnNonConstCall { .. }
                    | BodyDiag::ConstFnEffectfulCall { .. }
            )
        )),
        "{diags:#?}"
    );
}

#[test]
fn invalid_const_fn_body_is_rejected_before_ctfe_lowering() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
const fn invalid_const() -> usize {
    pass
    missing_value
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "invalid_const"))
        .copied()
        .expect("missing const fn `invalid_const`");

    let result = eval_body_owner_const_with_args(
        &db,
        BodyOwner::Func(func, None),
        GenericSubst::for_owner(&db, func.into(), Vec::new()),
        Vec::new(),
    );

    assert!(
        matches!(
            result,
            EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::InvalidBody { .. }))
        ),
        "expected invalid body CTFE error, got {result:?}"
    );
}

#[test]
fn invalid_call_like_const_fn_body_is_rejected_before_ctfe_lowering() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
const fn value(_x: u8) -> u256 {
    1
}

const fn invalid_call_like_expr() -> u256 {
    value(1) (2)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "invalid_call_like_expr"))
        .copied()
        .expect("missing const fn `invalid_call_like_expr`");
    let (diags, _) = check_func_body(&db, func).clone();

    assert!(
        diags
            .iter()
            .any(|diag| matches!(diag, FuncBodyDiag::Body(BodyDiag::NotCallable(..)))),
        "expected not-callable body diagnostic, got {diags:#?}"
    );

    let result = eval_body_owner_const_with_args(
        &db,
        BodyOwner::Func(func, None),
        GenericSubst::for_owner(&db, func.into(), Vec::new()),
        Vec::new(),
    );

    assert!(
        matches!(
            result,
            EvalOutcome::Failed(EvalFailure::Ctfe(CtfeError::InvalidBody { .. }))
        ),
        "expected invalid body CTFE error, got {result:?}"
    );
}

#[test]
fn type_alias_len_preserves_specialized_bounds_failure() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "const_bounds_diagnostic.fe".into(),
        r#"
const fn first<const N: usize>() -> usize { [7 as usize; N][0] }
const BAD: usize = first<0>()
type ViaConst = [u8; BAD]
type Direct = [u8; first<0>()]
"#,
    );
    let (module, _) = db.top_mod(file);
    for alias in module.all_type_aliases(&db) {
        let diags = alias.diags(&db);
        assert!(
            diags.iter().any(|diag| matches!(
                diag,
                TyDiagCollection::Ty(TyLowerDiag::ConstEvalOutOfBounds(_))
            )),
            "expected a bounds diagnostic for {}: {diags:#?}",
            alias.name(&db).to_opt().unwrap().data(&db),
        );
    }
}

fn owner_name(db: &HirAnalysisTestDb, owner: BodyOwner<'_>) -> String {
    match owner {
        BodyOwner::Func(func, _) => match func.name(db) {
            Partial::Present(name) => name.data(db).to_string(),
            Partial::Absent => "<fn>".to_string(),
        },
        BodyOwner::Const(const_) => match const_.name(db) {
            Partial::Present(name) => name.data(db).to_string(),
            Partial::Absent => "<const>".to_string(),
        },
        BodyOwner::ModGenerate { mod_, .. } => match mod_.name(db) {
            Partial::Present(name) => format!("mod {}", name.data(db)),
            Partial::Absent => "<mod generator>".to_string(),
        },
        BodyOwner::AnonConstBody { .. } => "<anon const>".to_string(),
        BodyOwner::Closure { .. } => "<closure>".to_string(),
        BodyOwner::ContractInit { contract } => match contract.name(db) {
            Partial::Present(name) => format!("{}::__init__", name.data(db)),
            Partial::Absent => "<contract>::__init__".to_string(),
        },
        BodyOwner::ContractRecvArm {
            contract,
            recv_idx,
            arm_idx,
        } => match contract.name(db) {
            Partial::Present(name) => format!("{}::recv[{recv_idx}][{arm_idx}]", name.data(db)),
            Partial::Absent => format!("<contract>::recv[{recv_idx}][{arm_idx}]"),
        },
    }
}

/// A recv arm returns its message variant's `Return` type as the variant's
/// impl defines it, checked: a constant argument, such as the capacity of
/// `String<7>`, is evaluated.
#[test]
fn recv_arm_return_type_has_evaluated_constants() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "recv_return_const.fe".into(),
        r#"
msg LabelMsg {
    #[selector = 1]
    Label -> String<7>,
}

pub contract LabelBox {
    recv LabelMsg {
        Label -> String<7> { "deposit" }
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let arm = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(
            &db,
            BodyOwner::ContractRecvArm {
                contract: top_mod.all_contracts(&db)[0],
                recv_idx: 0,
                arm_idx: 0,
            },
        ),
    );
    let result = arm.normalized_result_ty(&db);
    let (_, args) = result.decompose_ty_app(&db);
    let [capacity] = args else {
        panic!("expected `String<7>`, got `{}`", result.pretty_print(&db));
    };
    assert!(
        matches!(
            capacity.data(&db),
            TyData::ConstTy(capacity) if matches!(capacity.data(&db), ConstTyData::Value(_))
        ),
        "the capacity of the arm's `{}` is not evaluated",
        result.pretty_print(&db)
    );
}

#[test]
fn contract_init_fixed_array_arg_fixture_has_no_type_level_semantic_consts() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        include_str!("../../../fe/tests/fixtures/fe_test/contract_init_fixed_array_arg.fe"),
    );
    let (top_mod, _) = db.top_mod(file);
    let mut pending = VecDeque::new();

    for item in top_mod.all_items(&db) {
        match item {
            ItemKind::Func(func) => pending.push_back(SemanticInstance::new(
                &db,
                identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
            )),
            ItemKind::Contract(contract) => {
                pending.push_back(SemanticInstance::new(
                    &db,
                    identity_semantic_instance_key(
                        &db,
                        BodyOwner::ContractInit {
                            contract: *contract,
                        },
                    ),
                ));
                for (recv_idx, recv) in contract.recvs(&db).data(&db).iter().enumerate() {
                    for arm_idx in 0..recv.arms.data(&db).len() {
                        pending.push_back(SemanticInstance::new(
                            &db,
                            identity_semantic_instance_key(
                                &db,
                                BodyOwner::ContractRecvArm {
                                    contract: *contract,
                                    recv_idx: recv_idx as u32,
                                    arm_idx: arm_idx as u32,
                                },
                            ),
                        ));
                    }
                }
            }
            ItemKind::Const(_)
            | ItemKind::Mod(_)
            | ItemKind::Struct(_)
            | ItemKind::Enum(_)
            | ItemKind::Trait(_)
            | ItemKind::Impl(_)
            | ItemKind::ImplTrait(_)
            | ItemKind::TypeAlias(_)
            | ItemKind::StaticAssert(_)
            | ItemKind::Use(_)
            | ItemKind::TopMod(_)
            | ItemKind::Body(_) => {}
        }
    }

    let mut seen = rustc_hash::FxHashSet::default();
    let mut offenders = Vec::new();
    while let Some(instance) = pending.pop_front() {
        if !seen.insert(instance.key(&db)) {
            continue;
        }
        let body = canonicalize_semantic_consts(&db, instance)
            .expect("valid semantic body should be canonicalizable");
        for stmt in body.blocks.iter().flat_map(|block| block.stmts.iter()) {
            if let SStmtKind::Assign {
                expr: SExpr::Const(SConst::Description(value) | SConst::Evidence(value)),
                ..
            } = &stmt.kind
                && matches!(value.value(&db), SemConstValue::Description(..))
            {
                offenders.push(format!(
                    "{} args={:?} {:?} ty={} {:?}",
                    owner_name(&db, instance.key(&db).owner(&db)),
                    instance
                        .key(&db)
                        .subst(&db)
                        .generic_args(&db)
                        .iter()
                        .map(|ty| ty.pretty_print(&db))
                        .collect::<Vec<_>>(),
                    stmt.origin,
                    match value.value(&db) {
                        SemConstValue::Description(term) => term.pretty_print_concrete(&db),
                        _ => "<non-typelevel>".to_string(),
                    },
                    value.value(&db)
                ));
            }
        }
        for callee in instance.callees(&db) {
            pending.push_back(SemanticInstance::new(&db, callee.key));
        }
    }

    assert!(
        offenders.is_empty(),
        "unexpected type-level semantic consts:\n{}",
        offenders.join("\n")
    );
}

#[test]
fn canonicalize_does_not_fold_abstract_checked_runtime_calls() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
fn test_add_overflow_u8() {
    let x: u8 = 255
    let y: u8 = x + 1
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| {
            matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "test_add_overflow_u8")
        })
        .expect("expected test_add_overflow_u8 function");

    let semantic = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    let body = canonicalize_semantic_consts(&db, semantic)
        .expect("valid semantic body should be canonicalizable");

    assert!(
        body.blocks
            .iter()
            .flat_map(|block| block.stmts.iter())
            .any(|stmt| {
                matches!(
                    &stmt.kind,
                    SStmtKind::Assign {
                        expr: SExpr::Call { .. } | SExpr::Binary { .. },
                        ..
                    }
                )
            }),
        "checked runtime arithmetic should remain executable after semantic const canonicalization:\n{body:#?}"
    );
}

#[test]
fn optional_fold_miss_keeps_runtime_input_and_independent_const_fact() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "optional_fold_miss.fe".into(),
        r#"
fn evaluate(x: u8) -> u8 {
    let y: u8 = 7
    let unknown: u8 = x + 1
    let known: u8 = y + 1
    known
}
"#,
    );
    let (module, _) = db.top_mod(file);
    let func = module.all_funcs(&db)[0];
    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
    );
    let body = canonicalize_semantic_consts(&db, instance).unwrap();
    let expressions = body
        .blocks
        .iter()
        .flat_map(|block| &block.stmts)
        .filter_map(|stmt| {
            let SStmtKind::Assign { expr, .. } = &stmt.kind else {
                return None;
            };
            Some(expr)
        });
    let mut runtime_operation = false;
    let mut folded_eight = false;
    for expr in expressions {
        runtime_operation |= matches!(expr, SExpr::Call { .. } | SExpr::Binary { .. });
        folded_eight |= matches!(
            expr,
            SExpr::Const(SConst::Value(value))
                if matches!(value.value().value(&db), SemConstValue::Scalar {
                    value: SemConstScalar::Int { value }, ..
                } if value.to_u8() == Some(8))
        );
    }
    assert!(
        runtime_operation,
        "unknown input operation must remain executable"
    );
    assert!(folded_eight, "independent constant fact must still fold");
}

#[test]
fn canonicalize_compares_semantically_equal_consts_structurally() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
fn signed_mul_no_overflow_i8_neg_neg() {
    let a: i8 = -6
    let b: i8 = -3
    let ok: bool = a * b == 18
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| {
            matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "signed_mul_no_overflow_i8_neg_neg")
        })
        .expect("expected signed_mul_no_overflow_i8_neg_neg function");

    let semantic = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    let body = canonicalize_semantic_consts(&db, semantic)
        .expect("valid semantic body should be canonicalizable");

    assert!(
        body.blocks
            .iter()
            .flat_map(|block| block.stmts.iter())
            .any(|stmt| {
                matches!(
                    &stmt.kind,
                    SStmtKind::Assign {
                        expr: SExpr::Const(SConst::Value(value)),
                        ..
                    } if matches!(
                        value.value().value(&db),
                        SemConstValue::Scalar {
                            value: SemConstScalar::Bool(true),
                            ..
                        }
                    )
                )
            }),
        "expected semantic CTFE to fold `a * b == 18` to `true`, got:\n{body:#?}"
    );
}

fn sem_const_has_type_level_leaf(db: &HirAnalysisTestDb, value: SemConstId<'_>) -> bool {
    match value.value(db) {
        SemConstValue::Unit
        | SemConstValue::Type(_)
        | SemConstValue::Meta { .. }
        | SemConstValue::Scalar { .. } => false,
        SemConstValue::Description(..) => true,
        SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => elems
            .iter()
            .copied()
            .any(|elem| sem_const_has_type_level_leaf(db, elem)),
        SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => fields
            .iter()
            .copied()
            .any(|field| sem_const_has_type_level_leaf(db, field)),
    }
}

fn sem_const_has_abstract_scalar_leaf(db: &HirAnalysisTestDb, value: SemConstId<'_>) -> bool {
    match value.value(db) {
        SemConstValue::Unit
        | SemConstValue::Type(_)
        | SemConstValue::Meta { .. }
        | SemConstValue::Description(..) => false,
        SemConstValue::Scalar { ty, .. } => ty.pretty_print(db) == "{integer}",
        SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => elems
            .iter()
            .copied()
            .any(|elem| sem_const_has_abstract_scalar_leaf(db, elem)),
        SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => fields
            .iter()
            .copied()
            .any(|field| sem_const_has_abstract_scalar_leaf(db, field)),
    }
}

#[test]
fn runtime_const_reification_removes_nested_type_level_leaves() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
fn first(xs: ref [u256; 2]) -> u256 {
    xs[0]
}

fn entry() -> u256 {
    first([10, 20])
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "entry"))
        .expect("expected entry function");

    let semantic = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    let body = canonicalize_semantic_consts(&db, semantic)
        .expect("valid semantic body should be canonicalizable");
    let array_expected_ty = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "first"))
        .and_then(|func| func.arg_tys(&db).first().copied())
        .map(|ty| ty.instantiate_identity())
        .expect("expected first(xs: ref [u256; 2]) parameter type");

    let array_const = body
        .blocks
        .iter()
        .flat_map(|block| block.stmts.iter())
        .find_map(|stmt| {
            let SStmtKind::Assign {
                expr: SExpr::Const(SConst::Value(value)),
                ..
            } = &stmt.kind
            else {
                return None;
            };
            matches!(value.value().value(&db), SemConstValue::Array { .. }).then_some(value.value())
        })
        .expect("expected array constant in canonicalized body");

    let reified = reify_runtime_const_for_ty(&db, semantic, array_expected_ty, array_const)
        .expect("array constant should reify");
    assert!(
        !sem_const_has_type_level_leaf(&db, reified),
        "reified runtime const should not contain nested descriptions: {:?}",
        reified.value(&db)
    );
    assert!(
        !sem_const_has_abstract_scalar_leaf(&db, reified),
        "reified runtime const should not contain nested abstract scalar leaves: {:?}",
        reified.value(&db)
    );
}

#[test]
fn canonicalize_invalidates_const_facts_for_mutating_calls() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
#[arithmetic(unchecked)]
fn increment(_ x: mut u8) {
    x += 1
}

#[arithmetic(unchecked)]
fn wraps_after_mutating_call() -> bool {
    var x: u8 = 255
    increment(mut x)
    x == 0
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| {
            matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "wraps_after_mutating_call")
        })
        .expect("expected wraps_after_mutating_call function");

    let semantic = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    let body = canonicalize_semantic_consts(&db, semantic)
        .expect("valid semantic body should be canonicalizable");

    let mut saw_comparison = false;
    let mut saw_const_false = false;
    for stmt in body.blocks.iter().flat_map(|block| block.stmts.iter()) {
        let SStmtKind::Assign { dst, expr } = &stmt.kind else {
            continue;
        };
        if !body.locals[dst.index()].ty.is_bool(&db) {
            continue;
        }
        saw_comparison |= matches!(
            expr,
            SExpr::Binary {
                op: BinaryOp::Comp(_),
                ..
            }
        );
        saw_const_false |= matches!(
            expr,
            SExpr::Const(SConst::Value(value))
                if matches!(
                    value.value().value(&db),
                    SemConstValue::Scalar {
                        value: SemConstScalar::Bool(false),
                        ..
                    }
                )
        );
    }

    assert!(
        saw_comparison,
        "expected the post-call comparison to stay dynamic in canonicalized semantic body"
    );
    assert!(
        !saw_const_false,
        "mutating call should invalidate caller const facts instead of folding comparison to false"
    );
}

#[test]
fn canonicalize_concretizes_negated_min_literal_comparisons() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
#[arithmetic(unchecked)]
fn negated_min_i8_compares_equal() -> bool {
    let x: i8 = -128
    let y: i8 = -x
    y == -128
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    let func = top_mod
        .all_funcs(&db)
        .iter()
        .find(|func| {
            matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "negated_min_i8_compares_equal")
        })
        .expect("expected negated_min_i8_compares_equal function");

    let semantic = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(*func, None)),
    );
    let body = canonicalize_semantic_consts(&db, semantic)
        .expect("valid semantic body should be canonicalizable");

    let mut saw_const_true = false;
    let mut saw_const_false = false;
    for stmt in body.blocks.iter().flat_map(|block| block.stmts.iter()) {
        let SStmtKind::Assign { dst, expr } = &stmt.kind else {
            continue;
        };
        if !body.locals[dst.index()].ty.is_bool(&db) {
            continue;
        }
        saw_const_true |= matches!(
            expr,
            SExpr::Const(SConst::Value(value))
                if matches!(
                    value.value().value(&db),
                    SemConstValue::Scalar {
                        value: SemConstScalar::Bool(true),
                        ..
                    }
                )
        );
        saw_const_false |= matches!(
            expr,
            SExpr::Const(SConst::Value(value))
                if matches!(
                    value.value().value(&db),
                    SemConstValue::Scalar {
                        value: SemConstScalar::Bool(false),
                        ..
                    }
                )
        );
    }

    assert!(
        saw_const_true,
        "expected the comparison against -128 to fold to true after deferred primitive resolution"
    );
    assert!(
        !saw_const_false,
        "negated minimum integer literal should not stay abstract and fold to false"
    );
}

#[test]
fn canonicalize_tracks_mutation_through_accesses() {
    for (name, operation, result, folds) in [
        ("field", "holder.value = 1", "holder.value == 1", false),
        (
            "access",
            "let alias = mut holder.value\n alias = 1",
            "holder.value == 1",
            false,
        ),
        (
            "array",
            "var values = [holder]\n values[index].value = 1",
            "values[0].value == 1",
            false,
        ),
        (
            "mut_argument",
            "write_mut(mut holder)",
            "holder.value == 1",
            false,
        ),
        (
            "mut_field_argument",
            "write_value(mut holder.value)",
            "holder.value == 1",
            false,
        ),
        (
            "direct_effect",
            "with (counter) { write_direct() }",
            "counter.value == 1",
            false,
        ),
        (
            "mutable_effect",
            "with (holder) { write_effect() }",
            "holder.value == 1",
            false,
        ),
        (
            "projection",
            "let alias = mut holder.value_mut()\n alias = 1",
            "holder.value == 1",
            false,
        ),
        (
            "loop",
            "while index == 0 { holder.value = 1\n break }",
            "holder.value == 1",
            false,
        ),
        (
            "reassigned_control",
            "holder.value = 1\n value = 1",
            "value == 1",
            true,
        ),
        (
            "unrelated_control",
            "holder.value = 1",
            "unrelated == 7",
            true,
        ),
        ("shared_control", "read(unrelated)", "unrelated == 7", true),
    ] {
        let mut db = HirAnalysisTestDb::default();
        let source = format!(
            r#"
struct Counter {{ value: u256 }}
struct Holder {{ value: u256 }}
impl Holder {{
    fn value_mut(mut self) -> mut u256 {{ mut self.value }}
}}
fn write_direct() uses (counter: mut Counter) {{ counter.value = 1 }}
fn write_effect() uses (holder: mut Holder) {{ holder.value = 1 }}
fn read(_ value: u256) -> u256 {{ value }}
fn write_mut(_ holder: mut Holder) {{ holder.value = 1 }}
fn write_value(_ value: mut u256) {{ value = 1 }}
fn probe(index: usize) -> bool {{
    let unrelated: u256 = 7
    var counter = Counter {{ value: 0 }}
    var value: u256 = 0
    var holder = Holder {{ value: 0 }}
    {operation}
    {result}
}}
"#
        );
        let file = db.new_stand_alone(format!("ctfe_{name}.fe").into(), &source);
        let (top_mod, _) = db.top_mod(file);
        for func in top_mod.all_funcs(&db) {
            let (diagnostics, _) = check_func_body(&db, *func).clone();
            assert!(diagnostics.is_empty(), "{name}: {diagnostics:#?}");
        }
        let func = top_mod.all_funcs(&db).iter().copied().find(|func| {
            matches!(func.name(&db), Partial::Present(name) if name.data(&db) == "probe")
        }).unwrap();
        let instance = SemanticInstance::new(
            &db,
            identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
        );
        let body = canonicalize_semantic_consts(&db, instance).unwrap();
        let mut constant_true = false;
        let mut dynamic_comparison = false;
        for statement in body.blocks.iter().flat_map(|block| &block.stmts) {
            if let SStmtKind::Assign { dst, expr } = &statement.kind
                && body.locals[dst.index()].ty.is_bool(&db)
            {
                match expr {
                    SExpr::Const(SConst::Value(value)) => {
                        assert!(
                            !matches!(
                                value.value().value(&db),
                                SemConstValue::Scalar {
                                    value: SemConstScalar::Bool(false),
                                    ..
                                }
                            ),
                            "{name}: stale comparison folded to false: {body:#?}"
                        );
                        constant_true |= matches!(
                            value.value().value(&db),
                            SemConstValue::Scalar {
                                value: SemConstScalar::Bool(true),
                                ..
                            }
                        );
                    }
                    SExpr::Binary {
                        op: BinaryOp::Comp(_),
                        ..
                    } => dynamic_comparison = true,
                    _ => {}
                }
            }
        }
        assert_eq!(constant_true, folds, "{name}: {body:#?}");
        assert!(
            folds || dynamic_comparison,
            "{name}: missing comparison: {body:#?}"
        );
    }
}

#[test]
fn selected_trait_const_results_keep_the_callers_generic_parameters() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "selected_trait_const.fe".into(),
        r#"
trait Pick<const N: usize> {
    const A: usize = N
    const B: usize = Self::A
}
struct Single<const N: usize> {}
impl<const N: usize> Pick<N> for Single<N> {}
struct Marker<const M: usize, const N: usize> {}
impl<const M: usize, const N: usize> Pick<N> for Marker<M, N> {}
const fn single() -> usize { Single<7>::B }
const fn first() -> usize { Marker<3, 7>::B }
const fn second() -> usize { Marker<7, 3>::B }
fn exact_length(_ value: [u8; Single<7>::B]) {}
fn check_length() {
    let value: [u8; 7] = [0; 7]
    exact_length(value)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
    for (name, expected) in [("single", 7), ("first", 7), ("second", 3)] {
        let func = find_func(&db, top_mod, name);
        let value = eval_body_owner_const(
            &db,
            BodyOwner::Func(func, None),
            GenericSubst::for_owner(&db, func.into(), Vec::new()),
        )
        .into_ready()
        .expect("selected associated constant should evaluate");
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value },
            ..
        } = value.value(&db)
        else {
            panic!(
                "expected an integer constant for {name}: {:?}",
                value.value(&db)
            );
        };
        assert_eq!(value.to_usize(), Some(expected));
    }
}

#[test]
fn generic_associated_const_records_are_typed_before_specialization() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "const_record_template.fe".into(),
        r#"
trait Build {
    type Value
    const VALUE: Self::Value
}
struct Marker<const N: usize> { value: u8 }
impl<const N: usize> Build for Marker<N> {
    type Value = Marker<N>
    const VALUE: Self::Value = Marker<N> { value: 7 }
}
impl<const N: usize> Marker<N> {
    const OTHER: Marker<N> = Marker<N> { value: 9 }
}
const fn first() -> u8 { Marker<2>::VALUE.value }
const fn second() -> u8 { Marker<3>::VALUE.value }
const fn inherent() -> u8 { Marker<3>::OTHER.value }
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
    for (name, expected) in [("first", 7), ("second", 7), ("inherent", 9)] {
        let func = find_func(&db, top_mod, name);
        let value = eval_body_owner_const(
            &db,
            BodyOwner::Func(func, None),
            GenericSubst::for_owner(&db, func.into(), Vec::new()),
        )
        .into_ready()
        .expect("generic const record should evaluate");
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value },
            ..
        } = value.value(&db)
        else {
            panic!("expected scalar for {name}");
        };
        assert_eq!(value.to_usize(), Some(expected));
    }
}

/// A generic impl's constant is evaluated in a body whose local types are
/// substituted but not normalized, like `(<u8 as Tr>::A, u16)`. CTFE must
/// label the value with the normalized type, so that a concrete aggregate
/// embedding it passes the child-type check.
#[test]
fn semantic_ctfe_normalizes_generic_impl_aggregate_types() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe.fe".into(),
        r#"
trait Tr {
    type A
    const V: Self::A
}
impl Tr for u8 {
    type A = (u32, u8)
    const V: (u32, u8) = (5, 6)
}

pub struct W<T> {}
trait Tr2 {
    type B
    const P: Self::B
}
impl<T> Tr2 for W<T> where T: Tr {
    type B = (T::A, u16)
    const P: Self::B = (T::V, 1)
}

trait Tr3 {
    type C
    const Q: Self::C
}
impl Tr3 for u16 {
    type C = (<W<u8> as Tr2>::B, bool)
    const Q: Self::C = (<W<u8> as Tr2>::P, true)
}

const fn answer() -> u32 {
    <u16 as Tr3>::Q.0.0.0
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
    let func = find_func(&db, top_mod, "answer");
    let value = match eval_body_owner_const(
        &db,
        BodyOwner::Func(func, None),
        GenericSubst::for_owner(&db, func.into(), Vec::new()),
    ) {
        EvalOutcome::Ready(value) => value,
        outcome => panic!("{outcome:?}"),
    };
    let SemConstValue::Scalar {
        value: SemConstScalar::Int { value },
        ..
    } = value.value(&db)
    else {
        panic!("expected scalar");
    };
    assert_eq!(value.to_usize(), Some(5));
}

#[test]
fn semantic_ctfe_int_match_extracts_symbolic_select_equivalently() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "semantic_ctfe_int_match.fe".into(),
        r#"
const fn from_match1<const N: usize>() -> usize {
    match N {
        0 => 1,
        _ => 2,
    }
}

const fn from_if1<const N: usize>() -> usize {
    if N == 0 { 1 } else { 2 }
}

const fn from_match2<const N: usize>() -> usize {
    match N {
        0 => 1,
        1 => 2,
        _ => 3,
    }
}

const fn from_if2<const N: usize>() -> usize {
    if N == 0 {
        1
    } else if N == 1 {
        2
    } else {
        3
    }
}

fn unify1<const N: usize>(x: [u8; from_match1<N>()]) -> [u8; from_if1<N>()] {
    x
}

fn unify2<const N: usize>(x: [u8; from_match2<N>()]) -> [u8; from_if2<N>()] {
    x
}

const fn check_concrete() -> usize {
    from_match2<0>() * 100 + from_match2<1>() * 10 + from_match2<9>()
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
    let func = find_func(&db, top_mod, "check_concrete");
    let value = match eval_body_owner_const(
        &db,
        BodyOwner::Func(func, None),
        GenericSubst::for_owner(&db, func.into(), Vec::new()),
    ) {
        EvalOutcome::Ready(value) => value,
        outcome => panic!("{outcome:?}"),
    };
    let SemConstValue::Scalar {
        value: SemConstScalar::Int { value },
        ..
    } = value.value(&db)
    else {
        panic!("expected scalar");
    };
    assert_eq!(value.to_usize(), Some(123));
}

#[test]
fn optional_fold_preserves_unmarked_runtime_call_while_const_context_evaluates_it() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "optional_fold_unmarked.fe".into(),
        r#"
fn bump(_ x: u256) -> u256 {
    x + 1
}

const CTFE_VAL: u256 = bump(1)

fn runtime_caller() -> u256 {
    bump(1)
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let caller = find_func(&db, top_mod, "runtime_caller");
    let runtime_instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(caller, None)),
    );
    let folded_body = canonicalize_semantic_consts(&db, runtime_instance).unwrap();
    assert!(
        folded_body
            .blocks
            .iter()
            .flat_map(|block| block.stmts.iter())
            .any(|stmt| matches!(
                &stmt.kind,
                SStmtKind::Assign {
                    expr: SExpr::Call { .. },
                    ..
                }
            )),
        "unmarked runtime call must not be opportunistically folded away:\n{folded_body:#?}"
    );

    let ctfe_const = top_mod
        .all_items(&db)
        .iter()
        .copied()
        .filter_map(|item| match item {
            ItemKind::Const(const_) => Some(const_),
            _ => None,
        })
        .find(|c| matches!(c.name(&db), Partial::Present(name) if name.data(&db) == "CTFE_VAL"))
        .expect("expected CTFE_VAL const");
    let owner = BodyOwner::Const(ctfe_const);
    let value =
        match eval_body_owner_const(&db, owner, GenericSubst::for_body_owner(&db, owner, vec![])) {
            EvalOutcome::Ready(value) => value,
            outcome => panic!("{outcome:?}"),
        };
    let SemConstValue::Scalar {
        value: SemConstScalar::Int { value },
        ..
    } = value.value(&db)
    else {
        panic!("expected scalar");
    };
    assert_eq!(value.to_usize(), Some(2));
}

#[test]
fn optional_fold_preserves_const_fn_call_with_mut_effect() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "optional_fold_mut_effect.fe".into(),
        r#"
struct Counter {
    value: u256,
}

const fn inc() uses (c: mut Counter) {
    c.value += 1
}

fn runtime_caller() -> u256 {
    var c = Counter { value: 1 }
    with (Counter = mut c) {
        inc()
    }
    c.value
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    let caller = find_func(&db, top_mod, "runtime_caller");
    let runtime_instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(caller, None)),
    );
    let folded_body = canonicalize_semantic_consts(&db, runtime_instance).unwrap();
    assert!(
        folded_body
            .blocks
            .iter()
            .flat_map(|block| block.stmts.iter())
            .any(|stmt| matches!(
                &stmt.kind,
                SStmtKind::Assign {
                    expr: SExpr::Call { .. },
                    ..
                }
            )),
        "mutating const fn call must not be opportunistically folded away:\n{folded_body:#?}"
    );
}

#[test]
fn const_ref_uses_own_step_budget_and_charges_caller_one_step() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "const_ref_step_budget.fe".into(),
        r#"
fn spin(_ n: u256) -> u256 {
    var i: u256 = 0
    while i < n {
        i += 1
    }
    i
}

const HEAVY: u256 = spin(30000)
const TWICE: u256 = HEAVY + spin(30000)
const THRICE: u256 = HEAVY + HEAVY + HEAVY
const HEAVY_A: u256 = spin(30000)
const HEAVY_B: u256 = spin(30000)
const BOTH_HEAVY: u256 = HEAVY_A + HEAVY_B + spin(30000)
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);

    for (name, expected) in [
        ("HEAVY", 30_000usize),
        ("TWICE", 60_000),
        ("THRICE", 90_000),
        ("BOTH_HEAVY", 90_000),
    ] {
        let const_def = top_mod
            .all_items(&db)
            .iter()
            .copied()
            .filter_map(|item| match item {
                ItemKind::Const(const_) => Some(const_),
                _ => None,
            })
            .find(|item| {
                matches!(
                    item.name(&db),
                    Partial::Present(ident) if ident.data(&db) == name
                )
            })
            .expect("const item should exist");
        let owner = BodyOwner::Const(const_def);
        let value = match eval_body_owner_const(
            &db,
            owner,
            GenericSubst::for_body_owner(&db, owner, vec![]),
        ) {
            EvalOutcome::Ready(value) => value,
            outcome => panic!("{name} failed: {outcome:?}"),
        };
        let SemConstValue::Scalar {
            value: SemConstScalar::Int { value },
            ..
        } = value.value(&db)
        else {
            panic!("expected scalar for {name}");
        };
        assert_eq!(value.to_usize(), Some(expected), "{name} value mismatch");
    }
}
