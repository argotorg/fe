//! The runtime body is the checked body with constant operations folded, cut
//! to the control flow the borrow check proved executable, with what relates
//! the two.

use cranelift_entity::EntityRef;
use fe_hir::analysis::semantic::{
    ExecutableBlock, NExpr, NStatementKind, NTerminatorKind, NormalizedBody, SemanticInstance,
    identity_semantic_instance_key, normalize_runtime_semantic_body, normalize_semantic_body,
    semantic_executable_control_flow,
};
use fe_hir::analysis::ty::ty_check::BodyOwner;
use fe_hir::test_db::{HirAnalysisTestDb, find_func};

fn binary_operations(body: &NormalizedBody<'_>) -> usize {
    body.blocks
        .iter()
        .flat_map(|block| &block.statements)
        .filter(|statement| {
            matches!(
                statement.kind,
                NStatementKind::Define {
                    expr: NExpr::Binary { .. },
                    ..
                }
            )
        })
        .count()
}

#[test]
fn runtime_body_is_the_checked_body_folded_and_cut() {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone(
        "runtime_body.fe".into(),
        r#"
use core::result::Result

enum Empty {}

fn abort() -> ! {
    core::panic()
}

fn cut(_ r: own Result<Empty, u256>, _ stop: bool) -> u256 {
    let x: u256 = 2 + 3
    if stop {
        abort()
    }
    match r {
        Result::Ok(v) => v + x
        Result::Err(e) => match e {}
    }
}
"#,
    );
    let (top_mod, _) = db.top_mod(file);
    db.assert_no_diags(top_mod);
    let func = find_func(&db, top_mod, "cut");
    let instance = SemanticInstance::new(
        &db,
        identity_semantic_instance_key(&db, BodyOwner::Func(func, None)),
    );
    let checked = normalize_semantic_body(&db, instance)
        .expect("a checked body")
        .body;
    let runtime = normalize_runtime_semantic_body(&db, instance).expect("a runtime body");
    let executable = semantic_executable_control_flow(&db, instance).expect("a checked body");
    assert_eq!(runtime.executable, executable);

    // `2 + 3` is folded; `v + x` is not.
    assert_eq!(binary_operations(&checked), 2);
    assert_eq!(binary_operations(&runtime.body), 1);

    // The edge into the arm of the uninhabited variant enters the block the
    // cut appends; the arm's block is emptied.
    let trap = runtime.correspondence.trap.expect("a trap block");
    assert_eq!(trap.index(), checked.blocks.len());
    assert_eq!(runtime.body.blocks.len(), checked.blocks.len() + 1);
    let trap_block = &runtime.body.blocks[trap.index()];
    assert!(trap_block.statements.is_empty());
    assert!(matches!(
        trap_block.terminator.kind,
        NTerminatorKind::Unreachable
    ));
    for (block, executable) in runtime.body.blocks.iter().zip(&executable.0) {
        match executable {
            ExecutableBlock::Unreachable => {
                assert!(block.statements.is_empty());
                assert!(matches!(
                    block.terminator.kind,
                    NTerminatorKind::Unreachable
                ));
            }
            // The block calling `abort` ends at the call.
            ExecutableBlock::Diverges(call) => {
                assert_eq!(
                    block
                        .statements
                        .last()
                        .and_then(|statement| statement.source),
                    Some(*call)
                );
                assert!(matches!(
                    block.terminator.kind,
                    NTerminatorKind::Unreachable
                ));
            }
            ExecutableBlock::TrapsAfter(_) | ExecutableBlock::Continues(_) => {}
        }
    }
    assert!(
        executable
            .0
            .iter()
            .any(|block| matches!(block, ExecutableBlock::Unreachable))
    );
    assert!(
        executable
            .0
            .iter()
            .any(|block| matches!(block, ExecutableBlock::Diverges(_)))
    );

    // Every value keeps a home, those of removed statements included.
    assert_eq!(
        runtime.layout_locals.value_locals.len(),
        runtime.body.values.len()
    );

    // Each runtime statement naming a raw statement corresponds to the
    // checked statement naming the same one.
    let named: Vec<_> = runtime
        .body
        .blocks
        .iter()
        .flat_map(|block| &block.statements)
        .filter(|statement| statement.source.is_some())
        .collect();
    assert_eq!(runtime.correspondence.statements.len(), named.len());
    for (&(runtime_id, checked_id), statement) in
        runtime.correspondence.statements.iter().zip(named)
    {
        assert_eq!(runtime_id, statement.id);
        let checked_statement = checked
            .blocks
            .iter()
            .flat_map(|block| &block.statements)
            .find(|checked| checked.id == checked_id)
            .expect("a checked statement");
        assert_eq!(checked_statement.source, statement.source);
    }
}
