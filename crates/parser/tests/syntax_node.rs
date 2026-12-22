use dir_test::{Fixture, dir_test};
use fe_parser::{RecoveryMode, SyntaxKind, SyntaxNode, parse_source_file};

use test_utils::{normalize::normalize_newlines, snap_test};

mod test_runner;
use test_runner::*;

#[test]
fn trait_items_and_trait_family_bounds_after_where_predicates() {
    for (source, traits, families) in [
        ("struct Wrapper<T>(T) where T: Copy\ntrait Next {}", 1, 0),
        (
            "struct Wrapper<T>(T) where T: Copy,\ntrait Next: Parent {}",
            1,
            0,
        ),
        (
            "struct Wrapper<T>(T) where T: Copy,\ntrait Family: Bound",
            0,
            1,
        ),
        (
            "struct Wrapper<T> where T: Copy,\ntrait Family: Bound {}",
            0,
            1,
        ),
    ] {
        let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{source}\n{errors:?}");
        let root = SyntaxNode::new_root(green);
        assert_eq!(root.to_string(), source);
        for (kind, count) in [
            (SyntaxKind::Trait, traits),
            (SyntaxKind::TraitFamilyType, families),
        ] {
            assert_eq!(
                root.descendants()
                    .filter(|node| node.kind() == kind)
                    .count(),
                count,
                "{source}",
            );
        }
    }
}

#[test]
fn bodyless_item_where_clause_followed_by_trait_item_does_not_expect_comma() {
    for source in [
        "struct U<T> where T: Copy\ntrait Next {}",
        "struct U<T> where T: Copy\ntrait Next: Parent {}",
        "fn f<T>() where T: Copy\ntrait Next {}",
    ] {
        let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
        let root = SyntaxNode::new_root(green);
        assert_eq!(root.to_string(), source);
        assert_eq!(
            root.descendants()
                .filter(|node| node.kind() == SyntaxKind::Trait)
                .count(),
            1,
            "{source}",
        );
        assert_eq!(errors.len(), 1, "{source}\n{errors:?}");
        assert!(
            !errors.iter().any(|err| err.msg().contains("','")),
            "{source}\n{errors:?}",
        );
    }
}

#[test]
fn constraint_kind_parses_with_and_without_parentheses() {
    for (source, kind_arrows, trait_refs) in [
        ("struct A<F: Constraint -> *> {}", 1, 0),
        ("struct A<F: (Constraint) -> *> {}", 1, 0),
        ("struct A<F: * -> Constraint> {}", 1, 0),
        ("fn f<F: Constraint -> *>() {}", 1, 0),
        ("struct A<F> where F: Constraint -> * {}", 1, 0),
        // Alone, `Constraint` names a trait.
        ("struct A<F: Constraint> {}", 0, 1),
    ] {
        let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{source}\n{errors:?}");
        let root = SyntaxNode::new_root(green);
        assert_eq!(root.to_string(), source);
        for (kind, count) in [
            (SyntaxKind::KindBoundAbs, kind_arrows),
            (SyntaxKind::TraitRef, trait_refs),
        ] {
            assert_eq!(
                root.descendants()
                    .filter(|node| node.kind() == kind)
                    .count(),
                count,
                "{source}",
            );
        }
    }
}

// `Constraint` starts a kind only as the argument of an arrow on its own line:
// before a newline it names a trait, as everywhere else, and the arrow is an
// error of its own.
#[test]
fn constraint_before_a_newline_names_a_trait() {
    for source in [
        "struct A<F> where F: Constraint\n-> * {}",
        "struct A<F: Constraint\n-> *> {}",
        "struct A<F: Constraint // comment\n-> *> {}",
    ] {
        let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(!errors.is_empty(), "{source}");
        let root = SyntaxNode::new_root(green);
        assert_eq!(root.to_string(), source);
        for (kind, count) in [(SyntaxKind::KindBoundAbs, 0), (SyntaxKind::TraitRef, 1)] {
            assert_eq!(
                root.descendants()
                    .filter(|node| node.kind() == kind)
                    .count(),
                count,
                "{source}",
            );
        }
    }
}

#[test]
fn trait_family_callable_shapes_accept_only_fn_and_fn_mut() {
    for source in [
        "fn f() { accept<trait Fn(u8) -> u16>() }",
        "fn f() { accept<trait Fn(u8) -> [u8; { 4 }]>() }",
        "fn f() { accept<<T as Trait<trait FnMut(u8) -> u16>>::Out>() }",
        "struct Fam<P: * -> Constraint> {}\nfn f(_ x: Fam<trait Fn(u8) -> u8>) {}",
        "struct Fam<P: * -> Constraint> {}\nfn f(_ x: Fam<trait FnMut(u8) -> u8>) {}",
    ] {
        let (green, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{source}\n{errors:?}");
        let root = SyntaxNode::new_root(green);
        assert_eq!(root.to_string(), source);
        assert_eq!(
            root.descendants()
                .filter(|node| node.kind() == SyntaxKind::TraitFamilyType)
                .count(),
            1,
            "{source}",
        );
    }

    for source in [
        "struct Fam<P: * -> Constraint> {}\nfn f(_ x: Fam<trait fn(u8) -> u8>) {}",
        "struct Fam<P: * -> Constraint> {}\nfn f(_ x: Fam<trait Foo(u8) -> u8>) {}",
    ] {
        let (_green, errors) = parse_source_file(source, RecoveryMode::Recover);
        assert!(!errors.is_empty(), "{source}");
    }
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/items",
    glob: "*.fe"
)]
fn test_item_list(fixture: Fixture<&str>) {
    let runner = TestRunner::item_list(true);
    let (cst, _) = runner.run(fixture.content());
    let node = format!("{cst:#?}");
    assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    snap_test!(node, fixture.path());
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/structs",
    glob: "*.fe"
)]
fn test_struct(fixture: Fixture<&str>) {
    let runner = TestRunner::item_list(true);
    let (cst, _) = runner.run(fixture.content());
    let node = format!("{cst:#?}");
    assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    snap_test!(node, fixture.path());
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/stmts",
    glob: "*.fe"
)]
fn test_stmt(fixture: Fixture<&str>) {
    let runner = TestRunner::stmt_list(true);
    let (cst, _) = runner.run(fixture.content());
    let node = format!("{cst:#?}");
    assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    snap_test!(node, fixture.path());
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/exprs",
    glob: "*.fe"
    postfix: "expr"
)]
fn test_expr(fixture: Fixture<&str>) {
    let runner = TestRunner::expr_list(true);
    let (cst, _) = runner.run(fixture.content());
    let node = format!("{cst:#?}");
    assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    snap_test!(node, fixture.path());
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/pats",
    glob: "*.fe"
)]
fn test_pat(fixture: Fixture<&str>) {
    let runner = TestRunner::pat_list(true);
    let (cst, _) = runner.run(fixture.content());
    let node = format!("{cst:#?}");
    assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    snap_test!(node, fixture.path());
}

#[test]
fn line_start_star_begins_a_dereference_statement() {
    let source = r#"
fn choose(value: u256, pointer: *u256) -> u256 {
    value
    *pointer
}
"#;
    let (syntax, _) = TestRunner::item_list(true).run(source);

    assert_eq!(
        syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::ExprStmt)
            .count(),
        2,
        "{syntax:#?}",
    );
    assert_eq!(
        syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::UnExpr)
            .count(),
        1,
        "{syntax:#?}",
    );
    assert!(
        syntax
            .descendants()
            .all(|node| node.kind() != SyntaxKind::BinExpr),
        "{syntax:#?}",
    );
}

#[test]
fn star_operator_continuations_remain_binary() {
    let source = r#"
fn update(var value: own u256, rhs: u256) -> u256 {
    value
        *= rhs
    value
        ** rhs
}
"#;
    let (syntax, _) = TestRunner::item_list(true).run(source);

    assert_eq!(
        syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::AugAssignExpr)
            .count(),
        1,
        "{syntax:#?}",
    );
    assert_eq!(
        syntax
            .descendants()
            .filter(|node| node.kind() == SyntaxKind::BinExpr)
            .count(),
        1,
        "{syntax:#?}",
    );
    assert!(
        syntax
            .descendants()
            .all(|node| node.kind() != SyntaxKind::UnExpr),
        "{syntax:#?}",
    );
}

#[cfg(target_family = "wasm")]
mod wasm {
    use super::*;
    use wasm_bindgen_test::wasm_bindgen_test;

    #[dir_test::dir_test(
        dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/items",
        glob: "*.fe"
        postfix: "wasm"
    )]
    #[dir_test_attr(
        #[wasm_bindgen_test]
    )]
    fn test_item_list(fixture: dir_test::Fixture<&str>) {
        let (cst, _) = TestRunner::item_list(true).run(fixture.content());
        assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    }

    #[dir_test::dir_test(
        dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/structs",
        glob: "*.fe"
        postfix: "wasm"
    )]
    #[dir_test_attr(
        #[wasm_bindgen_test]
    )]
    fn test_struct(fixture: dir_test::Fixture<&str>) {
        let (cst, _) = TestRunner::item_list(true).run(fixture.content());
        assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    }

    #[dir_test::dir_test(
        dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/stmts",
        glob: "*.fe"
        postfix: "wasm"
    )]
    #[dir_test_attr(
        #[wasm_bindgen_test]
    )]
    fn test_stmt(fixture: dir_test::Fixture<&str>) {
        let (cst, _) = TestRunner::stmt_list(true).run(fixture.content());
        assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    }

    #[dir_test::dir_test(
        dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/exprs",
        glob: "*.fe"
        postfix: "wasm"
    )]
    #[dir_test_attr(
        #[wasm_bindgen_test]
    )]
    fn test_expr(fixture: dir_test::Fixture<&str>) {
        let (cst, _) = TestRunner::expr_list(true).run(fixture.content());
        assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    }

    #[dir_test(
        dir: "$CARGO_MANIFEST_DIR/test_files/syntax_node/pats",
        glob: "*.fe"
        postfix: "wasm"
    )]
    #[dir_test_attr(
        #[wasm_bindgen_test]
    )]
    fn test_pat(fixture: Fixture<&str>) {
        let (cst, _) = TestRunner::pat_list(true).run(fixture.content());
        assert_eq!(normalize_newlines(fixture.content()), cst.to_string());
    }
}

#[test]
fn kind_and_type_arguments() {
    for (arg, expected) in [
        ("* -> *", true),
        ("Constraint -> *", true),
        ("(Constraint) -> *", true),
        ("((Constraint)) -> *", true),
        ("((Constraint -> *) -> *)", true),
        ("Constraint", false),
        ("(Constraint)", false),
        ("(((((((*)))))))", true),
        ("(((((((*u8)))))))", false),
    ] {
        let source = format!("fn f(_ x: Type<{arg}>) {{}}");
        let (green, errors) = parse_source_file(&source, RecoveryMode::Recover);
        assert!(errors.is_empty(), "{source}\n{errors:?}");
        let root = SyntaxNode::new_root(green);
        assert_eq!(
            root.descendants()
                .any(|node| node.kind() == SyntaxKind::KindGenericArg),
            expected,
            "{source}"
        );
    }
}
